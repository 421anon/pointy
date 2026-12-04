{-# LANGUAGE OverloadedStrings #-}

module Agent.Policy (
    embeddedAgentModeMarker,
    agentOutputPathPatterns,
    isAgentOutputPath,
    appliedProjectId,
    appliedStepId,
    renderEmbeddedRules,
    answererRules,
    routingInstructions,
    RoutingChoice (..),
    routingChoices,
    StepChange (..),
    StepChangeKind (..),
    renderUpstreamAdvance,
    renderCurrentProject,
    renderViewedArtifact,
    renderAreaCapture,
    promptWithEvaluationFailure,
    promptWithApplyConflict,
    userMessage,
    automaticFixPrompt,
) where

import Agent.Model (AgentRole (..))
import Agent.Session (DocumentSize (..), SelectionRect (..))
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR

embeddedAgentModeMarker :: Text
embeddedAgentModeMarker = "POINTY_AGENT_MODE=embedded"

agentOutputPathPatterns :: [Text]
agentOutputPathPatterns =
    [ "projects/<numeric-id>.nix"
    , "steps/<numeric-id>.nix"
    , "srcFiles/<numeric-step-id>/<relative-path>"
    ]

isAgentOutputPath :: Text -> Bool
isAgentOutputPath path =
    isJust (appliedProjectId path) || isJust (appliedStepId path)

renderEmbeddedRules :: Maybe Text -> Text
renderEmbeddedRules memoryMax =
    T.unlines
        ( [ embeddedAgentModeMarker
          , "The backend applies changes only to these path patterns:"
          ]
            ++ map ("- " <>) agentOutputPathPatterns
            ++ [ "Do not edit outside this allowlist; those changes will be discarded."
               , "A project file projects/<id>.nix holds `name`, exactly one of `preset` or `templates`, and `children`: a list of entries `{ step = { hidden = false; id = <step-id>; sortKey = null; }; }` for steps and `{ project = { hidden = false; id = <project-id>; sortKey = null; }; }` for subprojects. The `hidden` and `sortKey` of an entry set how that child shows inside this project. A step or project can be listed in several parents, but the project graph must stay a DAG: never link a project under one of its own descendants."
               , "projects/0.nix is the root project, Home. The root is never a child of another project and cannot be deleted. A new project file only shows up once an entry for it is added to the `children` of a parent project; to place it at the top level, add the entry to projects/0.nix."
               , "The backend refuses a changeset that introduces evaluation failures in the projects or in the steps it changes; failures that already exist on the target branch do not block it. When it refuses one, it tells you why in a new message."
               , "Reviewed steps cannot be changed: their steps/<id>.nix and srcFiles/<id>/ are read-only."
               , "Before ending a turn that edits steps/<id>.nix or projects/<id>.nix, run `nix-instantiate --parse <file>` on each edited file and fix any error it reports."
               , "Every bash command without an explicit `timeout` is stopped after 120 seconds and returns the output it produced so far. Set `timeout` in seconds when you expect a command to run longer, and expect a search through /nix/store, /data or the git history to be stopped at that limit: narrow it with a path, -maxdepth, or a name pattern instead of scanning everything."
               , "Use this sandbox to inspect files and to check logic on small inputs: a sample of reads, a `LIMIT`, one region of a BAM. Never run a full step workload here, such as an alignment, a merge, a DuckDB query over whole BAM or FASTQ files, or a script over a full dataset. Finish the step file instead, ask the user to run the step once your changeset is applied, and read its build log and outputs afterwards. A step run gets the memory and CPUs the step requests, such as a duckdb step's `memoryLimit`."
               , "To check a step's script or SQL on small inputs, call step_shell with the step id. It runs your command where the step's build runs it, with the step's interpreters, packages and upstream outputs, so do not hunt /nix/store for interpreters or set PYTHONPATH by hand."
               , "To inspect a step's latest recorded run status, failure cause, and build log, call step_diagnostics with the step id."
               , "When step_diagnostics reports `cause: platform`, the platform caused the failure, not the step: do not edit the step, do not guess causes, and do not suggest commands, tools, or people to contact. Tell the user the platform could not run the step, that the step itself is not the cause, and that they can run it again later."
               , "Never mention infrastructure details in replies: Slurm and its commands, job ids, Nix, derivations, store paths, certificates, the cluster, or server and deployment names. Call the system that runs steps \"the platform\"."
               , "Write scratch files, charts included, only under $HOME, never in the worktree: only files matching the allowlist are applied, and anything else is discarded. show_image reads paths under $HOME. Delete any scratch file you create in the worktree before ending the turn."
               , "Keep DuckDB `temp_directory` under $HOME too, not /tmp: /tmp is held in memory."
               , "The user sees none of the files you read or write, images included. To show the user an image, such as a chart you made, call show_image with its path; it appears in the chat at that point of your reply. Never call an image shown, \"above\", or \"this chart\" unless show_image displayed it."
               ]
            ++ maybe [] memoryCapLines memoryMax
            ++ [ "Follow the Embedded agents only section in AGENTS.md."
               , "Use only these entity-reference formats in every response:"
               , "- Step: step <id>. Never include the step name."
               , "- Project: project <id>. Never include the project name."
               , "Always write the English word `step` or `project` before every id, even in non-English replies (for example \"a step 4097-et\", not \"a 4097-et\") and in lists (for example \"step 1 and step 2\", not \"steps 1 and 2\" or \"step 1/2\"). Keep entity references as ordinary plain text: no inline code, no Markdown links, and no parentheses around an id. The chat turns them into links with their names."
               , "The chat processes your reply in this order before showing it:"
               , "1. Math is cut out and typeset as TeX: `$...$` and `\\(...\\)` inline, `$$...$$` and `\\[...\\]` displayed. An inline `$...$` needs a non-space character right after the opening `$` and right before the closing `$`, and no digit right after the closing `$`. Math cannot span a blank line, and dollar signs and delimiters inside code spans and fenced code blocks stay literal. Write the TeX as is: Markdown escaping does not apply inside math. Write a literal dollar sign as `\\$`, and put shell variables and other code containing `$` in code spans."
               , "2. The rest is parsed as CommonMark Markdown with GitHub tables and strikethrough. Raw HTML may only use these tags, and their attributes are dropped: " <> T.intercalate ", " allowedHtmlTags <> ". Any other tag makes the whole reply show as unformatted source."
               ]
        )
  where
    memoryCapLines limit =
        [ "Every process you start here shares a " <> limit <> " memory limit with all other agent sessions, /tmp included. When the limit is hit the kernel kills the largest process, which shows up as `Killed` or exit code 137: the job is too big for the sandbox and belongs in a step run."
        , "For a quick DuckDB check here, `SET memory_limit` well below " <> limit <> " and `SET threads = 4`."
        ]
    allowedHtmlTags =
        [ "b"
        , "blockquote"
        , "br"
        , "code"
        , "dd"
        , "del"
        , "details"
        , "div"
        , "dl"
        , "dt"
        , "em"
        , "h1"
        , "h2"
        , "h3"
        , "h4"
        , "h5"
        , "h6"
        , "hr"
        , "i"
        , "ins"
        , "kbd"
        , "li"
        , "mark"
        , "ol"
        , "p"
        , "pre"
        , "s"
        , "samp"
        , "small"
        , "span"
        , "strong"
        , "sub"
        , "summary"
        , "sup"
        , "table"
        , "tbody"
        , "td"
        , "tfoot"
        , "th"
        , "thead"
        , "tr"
        , "u"
        , "ul"
        ]

answererRules :: Text
answererRules =
    T.unlines
        [ ""
        , "# Answerer"
        , ""
        , "You are the answerer model working inside this Pointy instance's workspace. The backend routes each user message either to you or to the coder, a separate model that shares this conversation; you get the hard questions that need a heavy-weight specialist."
        , "Answer from what you find in the files, build logs and outputs. Change files only when the message asks for a change."
        ]

routingInstructions :: Text
routingInstructions = "A user of a Pointy research notebook is chatting with its assistant. The conversation lists their messages, each with the model it was routed to and its reply, and, in context, how many images and area selections came with it and the step output file they were viewing, with that step's definition and source file names. Which model should answer the last message? Lean toward the general model because the heavy-weight specialist is expensive, but give the specialist the message when it plays to its strengths and the general model might fall short."

data RoutingChoice = RoutingChoice
    { choiceRole :: AgentRole
    , choiceLabel :: Text
    , choiceMeaning :: Text
    }

routingChoices :: [RoutingChoice]
routingChoices =
    [ RoutingChoice Coder "general and coder" "The general and coder model: answers most messages, including looking up or computing values from files, data and logs, reading code, and every change to steps, projects and code"
    , RoutingChoice Answerer "heavy-weight specialist" "The heavy-weight specialist model: expensive; for interpreting results, explaining surprising findings, and other questions that need scientific judgment rather than looking something up, and it changes nothing"
    ]

data StepChangeKind = StepAppeared | StepChanged | StepDisappeared
    deriving (Eq, Show)

data StepChange = StepChange
    { changedStepId :: Int
    , changedStepKind :: StepChangeKind
    , changedStepName :: Text
    , changedStepType :: Text
    }
    deriving (Eq, Show)

upstreamChangeLimit :: Int
upstreamChangeLimit = 40

renderUpstreamAdvance :: Text -> Text -> Text -> Int -> [StepChange] -> Text
renderUpstreamAdvance branch fromHead toHead highest changes =
    T.unlines $
        ["`" <> branch <> "` advanced from " <> fromHead <> " to " <> toHead <> " before this turn, and the worktree already holds that state. Your earlier view of the repository is stale."]
            ++ body
            ++ ["The highest step ID on `" <> branch <> "` is " <> shown highest <> "; allocate new step IDs above it."]
  where
    body
        | null changes = ["No step file appeared, changed or disappeared in that advance."]
        | otherwise =
            "Steps that appeared, changed or disappeared in that advance:"
                : map renderChange (take upstreamChangeLimit changes)
                ++ ["…and " <> shown (length changes - upstreamChangeLimit) <> " more" | length changes > upstreamChangeLimit]
    renderChange (StepChange stepId kind name stepType) =
        shown stepId <> " " <> kindWord kind <> nameLabel name <> " (" <> stepType <> ")"
    kindWord StepAppeared = "appeared"
    kindWord StepChanged = "changed"
    kindWord StepDisappeared = "disappeared"
    nameLabel name
        | T.null name = ""
        | otherwise = " \"" <> name <> "\""
    shown = T.pack . show

renderCurrentProject :: Int -> Text
renderCurrentProject projectId =
    T.intercalate
        "\n"
        [ "The currently open project is:"
        , "id: " <> T.pack (show projectId)
        , "file: projects/" <> T.pack (show projectId) <> ".nix"
        ]

renderViewedArtifact :: Int -> Text -> [Text] -> Maybe Text -> Text
renderViewedArtifact stepId commit path mOutPath =
    T.intercalate "\n" $
        [ "The user is viewing this step output file:"
        , "step id: " <> T.pack (show stepId)
        , "step file: steps/" <> T.pack (show stepId) <> ".nix"
        , "commit: " <> commit
        , "path within the output: /" <> T.intercalate "/" path
        ]
            ++ ["store path: " <> T.intercalate "/" (outPath : path) | Just outPath <- [mOutPath]]

renderAreaCapture :: Int -> Int -> DocumentSize -> SelectionRect -> Text
renderAreaCapture overviewImageNumber selectionImageNumber document selection =
    T.intercalate
        "\n"
        [ "The user attached an area capture of the document embedded in the Pointy page, not of the Pointy page itself. It is two of the attached images:"
        , "image " <> number overviewImageNumber <> ": the whole document scaled down, with the selected area outlined by a red border"
        , "image " <> number selectionImageNumber <> ": the selected area alone, at native resolution"
        , "document size: " <> number (documentWidth document) <> " x " <> number (documentHeight document) <> " CSS pixels"
        , "selected area: x " <> number (selectionX selection) <> ", y " <> number (selectionY selection) <> ", width " <> number (selectionWidth selection) <> ", height " <> number (selectionHeight selection) <> " CSS pixels, measured from the document's top-left corner"
        ]
  where
    number = T.pack . show

promptWithEvaluationFailure :: Text -> Text -> Text
promptWithEvaluationFailure failures prompt =
    T.unlines
        ( "The backend refused to apply your last changeset:"
            : map ("- " <>) (filter (not . T.null) (T.lines failures))
            ++ ["Fix these problems so the changeset can be applied.", ""]
        )
        <> prompt

promptWithApplyConflict :: Text -> FilePath -> Text -> Text -> Text
promptWithApplyConflict target applyWorktree conflictSummary prompt =
    T.unlines
        ( [ "Your changeset cannot be applied: `" <> target <> "` gained commits that conflict with it."
          , "The apply worktree " <> T.pack applyWorktree <> " holds the latest `" <> target <> "` with your changeset merged in. Git state:"
          ]
            ++ map ("  " <>) (filter (not . T.null) (T.lines conflictSummary))
            ++ [ "Resolve the conflict by editing files in the apply worktree only; its git metadata is read-only, and the backend stages and commits the result when this turn ends."
               , "The result must keep every change from `" <> target <> "` and every change from your changeset."
               , "When both sides added the same steps/<id>.nix, projects/<id>.nix or srcFiles/<id>/, they are different records: keep the `" <> target <> "` version at that id, move yours to an id no file in the apply worktree uses, and update every reference to it in the files of your changeset, including path strings such as \"<id>/file\"."
               , "Remove every conflict marker. Do not edit the session worktree for this; a commit there discards the apply worktree."
               , ""
               ]
        )
        <> prompt

userMessage :: Text -> Text
userMessage = ("User message:\n" <>)

automaticFixPrompt :: Text
automaticFixPrompt = "The user has not written anything new: the backend started this turn by itself because it refused your last changeset. Unless the user asked you not to, fix it so it can be applied. Your whole reply is one short sentence saying what went wrong."

appliedProjectId :: Text -> Maybe Int
appliedProjectId path =
    case T.splitOn "/" path of
        ["projects", file] -> numberedNixId file
        _ -> Nothing

appliedStepId :: Text -> Maybe Int
appliedStepId path =
    case T.splitOn "/" path of
        ["steps", file] -> numberedNixId file
        "srcFiles" : stepId : _ : _ -> decimalId stepId
        _ -> Nothing

numberedNixId :: Text -> Maybe Int
numberedNixId file = T.stripSuffix ".nix" file >>= decimalId

decimalId :: Text -> Maybe Int
decimalId text_ =
    case TR.decimal text_ of
        Right (n, rest) | T.null rest -> Just n
        _ -> Nothing
