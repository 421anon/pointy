---
description: "Inspect inputs and parameters, ask the agent for changes, or edit and copy steps yourself."
---

# Steps

An analysis is usually more than one command. You bring in data, run a program, inspect the result, and pass it to the next program. Pointy calls each of these pieces a step. Folders group related steps so you can follow the analysis from inputs to results; the top-level folder is Home.

![The Example analysis folder: breadcrumbs, the search box, the listing header, and the folder and step rows with their statuses.](screenshots/light/folder-view.png)

The [Agent](agent.md) can create and connect steps for you. Try asking it to explain an existing step, make a copy with different parameters, or set up the same analysis for several samples. With **Auto-apply** on, the default, its changes are applied when a turn succeeds; turn it off to review each changeset first. The controls below let you check the resulting steps and make changes yourself.

Every step comes from a template, which supplies the program and the parameter form. Any template can be used in any folder; a folder's template selection decides which ones its **New** menu lists first, not which you can add. See [Folder templates](projects.md#folder-templates).

## Step types

Pointy has three kinds of step.

### File-upload steps

Use a file-upload step to bring in data from your computer, such as a sample table or sequencing reads. Choose **Upload files** and select the files. The file picker shows the formats accepted by that template.

![A file-upload step row: **Upload files** replaces **Run**, and **Create …** buttons offer steps that can use its data.](screenshots/light/step-file-upload-header.png)

Once the data is uploaded, you can select this step as an input to another step in the same folder.

### Analysis steps

An analysis step runs a program on your chosen inputs. Its form may ask you to select input steps, enter parameters, choose options, or edit a script. Some forms let you add several inputs or a row of settings for each sample.

Selecting another step as an input connects the two: the analysis uses that step's output files. Pointy runs any required input steps first.

![An analysis step row with **Run** and the other row actions.](screenshots/light/step-derivation-header.png)

### Download steps

A download step brings in a file from a web address. Enter an HTTP or HTTPS address and save the step. Pointy downloads the file and records which version it received, so later runs use the same content rather than silently accepting a changed file.

The form shows **Downloaded at**. Editing the step without changing the address does not download the file again. Changing the address fetches a new file.

Use **Run**, **Stop**, and the output browser as you would for an analysis step.

## Creating steps

Use the **New** menu in the [listing header](projects.md#the-listing-header) and pick the **New …** item for the kind of step you want. Its form opens above the listing: give the step a **Name**, fill in the fields, and choose **Save**. If the template list cannot be loaded, the folder shows **Step config failed to load**, the error, and a **Go home** link instead of waiting indefinitely.

Steps that can fill another step's input offer **Create …** shortcuts on their row. For example, a sample-table step may offer **Create Read QC** with the uploaded data already selected. A shortcut appears when the folder already holds a step of the target template and this step's output can fill one of its inputs. Choosing it opens the target's form with that input filled in.

To use a step that already exists instead of creating one, choose **Link existing** in the listing header. The same step then appears in both folders, and editing it in one place changes it in both. See [Moving, linking, and reordering](organize.md#moving-linking-and-reordering).

## Choosing inputs and parameters

When you create or edit a step, its form asks for the settings that program needs. For example, you might choose a set of reads, select single-end or paired-end data, and set a threshold.

Fill in the fields, choose from the dropdowns, and add list entries or sample rows as needed. Some fields suggest values as you type; you can still enter your own value.

![A step's edit form, with pickers for choosing its input steps.](screenshots/light/step-edit-form.png)

Step pickers list matching steps that are already in the current folder; steps from other folders are not offered. To use one of those, link it into this folder first (see [Moving, linking, and reordering](organize.md#moving-linking-and-reordering)). Pointy lists only steps whose output type fits the field, and never the step you are editing. The menu shows each candidate as its id, type, and name; a selected input shows its name, and hovering over it shows its id and type. A saved input that no longer exists is listed as missing until you replace it.

Read any notes beside the fields: they may explain an option or point out something to check. These notes come from the template and are guidance, not a check that your analysis is correct.

## Editing, inspecting, and duplicating

A step row offers **Edit** when you can change it, or **Inspect Parameters** when you can only look. Both open the same form; the read-only form ends with **Close** instead of **Save** and **Cancel**.

A reviewed step is locked: the row's edit button is disabled and its tooltip says **Remove review to edit**. Open the form read-only, or use **Duplicate** to try a variation without changing the reviewed result. A shared link to an older version is read-only as well; return to the current version with **Past · View current** in the status bar.

Saving a change does not alter what an existing share link shows. The row's **last modified** time tells you when the step was last changed; hover over it for the exact date and time.

![The last modified time on a step row, with the exact timestamp shown as a tooltip.](screenshots/light/step-last-modified-badge.png)

To change just the name, click the pencil beside it. Press Enter or click outside the field to save; Escape cancels.

![The Inspect Parameters form showing a step's configuration in read-only mode.](screenshots/light/step-inspect-form.png)

Use **Duplicate** when you want to try different parameters without changing the original step. It creates a separate, editable step with the same settings. The action is available on any step in an editable folder, including a reviewed step, and appends `(Clone)`, then `(Clone 2)`, and so on to the copy's name. **Duplicate** also appears in the actions for a selection of rows.

Duplicating also copies the step's **Source Files**, if it has any. You can edit the copied scripts and files without changing the original; source files are edited in the step's form (see [Source files](outputs.md#source-files)).

![The Duplicate button hovered on a step row, with the duplicated step below it.](screenshots/light/step-clone-button.png)

### Change highlighting while editing

A yellow border marks a field you have changed but not yet saved. Check these highlights before choosing **Save**, or use **Cancel** to leave the step unchanged. Closing the form without saving discards your edits.

### Notes on steps

Use **Note** to explain a decision, record a caveat, or leave a link for a colleague. The note stays with the step wherever it appears.

## Step history

Choose **History** on a saved step, or **History** under a step in [Storage](storage-panel.md). You can inspect a step even if it has never run. Each row shows one version: its commit, commit message, when it was saved and what kind of change it was: **Added**, **Edited**, **Input changed**, **Output changed** or **Deleted**. Hover the change to see what was edited (settings, source files, or both); hover the time for the author. **Settings** covers the saved step record, including its name, note, parameters, script and selected inputs. **Source files** refers to the files under Source Files. The dot at the start of the row shows whether that version's output is available now, as in the folder view.

![History for a step with two versions: each row shows the commit, its message, the kind of change and when it was saved, with the latest marked **Current**.](screenshots/light/step-history.png)

A changed output is not the same as someone running the step. For example, changing the data fed to a plot gives the plot a new output without changing the plot's settings; History calls that **Input changed**. A change to a shared template or package can give **Output changed** without a direct edit. If you undo a change, both edits remain in History, even when the first and last versions share an output.

- The commit opens the step in its folder at that version, [read-only](sharing.md#read-only-views). History there still lists every version, marking the one you are viewing with **Viewing** and the latest with **Current**.
- **View diff** shows changes to settings and source files from that version to the current version. An empty diff can still mean a different output because an input changed.
- **Run** appears on versions whose output is not available, and builds the step at that commit, including the inputs and templates from that commit. It does not roll back the notebook. **Rewarm** requests a frozen output when cold storage is configured.
- **Restore this version** asks for confirmation, then replaces just this step's settings and source files in a **new commit** on the current branch. Files added since that version are removed. It does not restore other steps, folder links, reviews, uploaded data or built outputs. Remove the current review before restoring a reviewed step. If the branch changes, refresh History and check the diff again before confirming.

Availability describes the output **now**. A gray dot does not distinguish an output that was never built from one that was deleted. **Refresh** checks again and picks up results of the background scan. Opening History and viewing diffs do not build, retain or rewarm outputs.

## Working with folders

A step can sit in several folders at once. Removing, hiding, moving, and reordering steps are folder operations: see [Removing and deleting](organize.md#removing-and-deleting), [Hidden items](organize.md#hidden-items), and [Moving, linking, and reordering](organize.md#moving-linking-and-reordering). To jump to a step anywhere in the instance, use [Searching for a step](search.md#searching-for-a-step).

For running steps, uploading files, inspecting outputs, and sharing results, continue with [Runs](execution.md), [Outputs](outputs.md), and [Sharing](sharing.md).
