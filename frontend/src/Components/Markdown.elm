module Components.Markdown exposing (Image, plain, toHtml, toHtmlWithImages)

import Array exposing (Array)
import Components.Markdown.Math as Math
import Html exposing (Html)
import Markdown.Block as Block
import Markdown.Html
import Markdown.Parser
import Markdown.Renderer


type alias Image =
    { alt : String
    , src : String
    , title : Maybe String
    }


toHtml : (String -> Html msg) -> String -> List (Html msg)
toHtml toText raw =
    toHtmlWithImages (\_ image -> Markdown.Renderer.defaultHtmlRenderer.image image) toText raw


toHtmlWithImages :
    (List String -> Image -> Html msg)
    -> (String -> Html msg)
    -> String
    -> List (Html msg)
toHtmlWithImages toImage toText raw =
    let
        protected =
            Math.protect raw
    in
    case Markdown.Parser.parse protected.markdown of
        Err _ ->
            [ Html.text raw ]

        Ok blocks ->
            let
                restoreMath =
                    Math.restore protected.spans

                imageUrls =
                    Block.inlineFoldl
                        (\inline acc ->
                            case inline of
                                Block.Image source _ _ ->
                                    restoreMath source :: acc

                                _ ->
                                    acc
                        )
                        []
                        blocks
                        |> List.reverse
            in
            Markdown.Renderer.render
                (renderer protected.spans toText (toImage imageUrls))
                blocks
                |> Result.withDefault [ Html.text raw ]


plain : String -> List (Html msg)
plain =
    toHtml Html.text


renderer : Array Math.Span -> (String -> Html msg) -> (Image -> Html msg) -> Markdown.Renderer.Renderer (Html msg)
renderer mathSpans toText toImage =
    let
        base =
            Markdown.Renderer.defaultHtmlRenderer

        restoreMath =
            Math.restore mathSpans
    in
    { base
        | html = htmlRenderer
        , text = Math.viewText mathSpans toText
        , codeSpan = restoreMath >> base.codeSpan
        , codeBlock = \block -> base.codeBlock { block | body = restoreMath block.body }
        , link = \link -> base.link { link | destination = restoreMath link.destination }
        , image = \image -> toImage { alt = restoreMath image.alt, src = restoreMath image.src, title = image.title }
    }


htmlRenderer : Markdown.Html.Renderer (List (Html msg) -> Html msg)
htmlRenderer =
    passthroughTags
        |> List.map (\tagName -> Markdown.Html.tag tagName (Html.node tagName []))
        |> Markdown.Html.oneOf


passthroughTags : List String
passthroughTags =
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
