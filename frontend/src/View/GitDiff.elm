module View.GitDiff exposing (view, viewTotals)

import Html exposing (Html)
import Html.Attributes exposing (attribute, class)
import Html.Extra as Html
import List.Extra as List


type alias DiffFile =
    { path : String
    , status : String
    , added : Int
    , removed : Int
    , lines : List String
    }


files : String -> List DiffFile
files diff =
    String.split "\ndiff --git " ("\n" ++ diff)
        |> List.drop 1
        |> List.map file


viewTotals : String -> Html msg
viewTotals diff =
    case files diff of
        [] ->
            Html.nothing

        parsed ->
            viewCount (List.sum (List.map .added parsed)) (List.sum (List.map .removed parsed))


view : String -> Html msg
view diff =
    Html.div [ class "git-diff" ]
        (case files diff of
            [] ->
                [ Html.text diff ]

            parsed ->
                List.map viewFile parsed
        )


file : String -> DiffFile
file chunk =
    let
        lines =
            String.lines chunk

        header =
            Maybe.withDefault "" (List.head lines)

        hunks =
            List.dropWhile (not << String.startsWith "@@") lines

        count prefix =
            List.length (List.filter (String.startsWith prefix) hunks)
    in
    { path = Maybe.withDefault header (List.last (String.split " b/" header))
    , status =
        if String.contains "\nnew file mode" chunk then
            "new"

        else if String.contains "\ndeleted file mode" chunk then
            "deleted"

        else if String.contains "\nrename to " chunk then
            "renamed"

        else
            ""
    , added = count "+"
    , removed = count "-"
    , lines = hunks
    }


viewFile : DiffFile -> Html msg
viewFile diffFile =
    Html.details [ class "git-diff__file", attribute "open" "" ]
        (Html.summary []
            [ Html.text diffFile.path
            , Html.viewIf (not (String.isEmpty diffFile.status))
                (Html.span [ class "git-diff__tag" ] [ Html.text diffFile.status ])
            , viewCount diffFile.added diffFile.removed
            ]
            :: List.map viewLine diffFile.lines
        )


viewCount : Int -> Int -> Html msg
viewCount added removed =
    Html.span [ class "git-diff__count" ]
        [ Html.span [ class "is-added" ] [ Html.text ("+" ++ String.fromInt added) ]
        , Html.span [ class "is-removed" ] [ Html.text ("-" ++ String.fromInt removed) ]
        ]


viewLine : String -> Html msg
viewLine line =
    Html.span [ class (lineClass line) ] [ Html.text line ]


lineClass : String -> String
lineClass line =
    case String.left 1 line of
        "@" ->
            "is-hunk"

        "+" ->
            "is-added"

        "-" ->
            "is-removed"

        _ ->
            ""
