module View.Posts exposing (..)

import Html exposing (Html, a, div, input, label, option, select, table, tbody, td, text, th, thead, tr)
import Html.Attributes exposing (checked, class, href, id, selected, title, type_, value)
import Html.Events exposing (onCheck, onInput)
import Model exposing (Msg(..))
import Model.Post exposing (Post)
import Model.PostsConfig exposing (Change(..), PostsConfig, SortBy(..), filterPosts, sortFromString, sortOptions, sortToCompareFn, sortToString)
import Time
import Util.Time


{-| Show posts as a HTML [table](https://developer.mozilla.org/en-US/docs/Web/HTML/Element/table)
...
-}
postTable : PostsConfig -> Time.Posix -> List Post -> Html Msg
postTable config now posts =
    let
        visiblePosts =
            filterPosts config posts
    in
    table [ Html.Attributes.style "border-collapse" "collapse", Html.Attributes.style "width" "100%" ]
        [ thead []
            [ tr []
                [ th [ Html.Attributes.style "border-bottom" "2px solid #333", Html.Attributes.style "padding" "10px" ] [ text "Score" ]
                , th [ Html.Attributes.style "border-bottom" "2px solid #333", Html.Attributes.style "padding" "10px" ] [ text "Title" ]
                , th [ Html.Attributes.style "border-bottom" "2px solid #333", Html.Attributes.style "padding" "10px" ] [ text "Type" ]
                , th [ Html.Attributes.style "border-bottom" "2px solid #333", Html.Attributes.style "padding" "10px" ] [ text "Posted Date" ]
                , th [ Html.Attributes.style "border-bottom" "2px solid #333", Html.Attributes.style "padding" "10px" ] [ text "Link" ]
                ]
            ]
        , tbody [] (List.map (postRow now) visiblePosts)
        ]


postRow : Time.Posix -> Post -> Html Msg
postRow now post =
    let
        tdStyle =
            [ Html.Attributes.style "padding" "10px"
            , Html.Attributes.style "border-bottom" "1px solid #ddd"
            , Html.Attributes.style "text-align" "left"
            ]

        fullDate =
            Util.Time.formatTime Time.utc post.time

        relativeTime =
            Util.Time.durationBetween post.time now
                |> Maybe.map Util.Time.formatDuration
                |> Maybe.withDefault fullDate
    in
    tr []
        [ td tdStyle [ text (String.fromInt post.score) ]
        , td tdStyle [ text post.title ]
        , td tdStyle [ text post.type_ ]
        , td (Html.Attributes.title fullDate :: tdStyle) [ text relativeTime ]
        , td tdStyle [ a [ Html.Attributes.href (Maybe.withDefault "#" post.url) ] [ text "Link" ] ]
        ]


postsConfigView : PostsConfig -> Html Msg
postsConfigView config =
    let
        containerStyle =
            [ Html.Attributes.style "display" "flex"
            , Html.Attributes.style "gap" "20px"
            , Html.Attributes.style "align-items" "center"
            , Html.Attributes.style "flex-wrap" "wrap"
            , Html.Attributes.style "margin-bottom" "20px"
            ]

        labelStyle =
            [ Html.Attributes.style "font-weight" "bold" ]

        selectAttrs extra =
            [ Html.Attributes.style "padding" "5px"
            , Html.Attributes.style "border-radius" "5px"
            , Html.Attributes.style "border" "1px solid #ccc"
            ] ++ extra
    in
    div containerStyle
        [ div []
            [ label labelStyle [ text "Posts per page: " ]
            , select (selectAttrs [ id "select-posts-per-page", onInput (\val -> ConfigChanged (SetLimitTo (String.toInt val |> Maybe.withDefault 10))) ])
                [ option [ value "10", selected (config.postsToShow == 10) ] [ text "10" ]
                , option [ value "25", selected (config.postsToShow == 25) ] [ text "25" ]
                , option [ value "50", selected (config.postsToShow == 50) ] [ text "50" ]
                ]
            ]
        , div []
            [ label labelStyle [ text "Sort by: " ]
            , select (selectAttrs [ id "select-sort-by", onInput (\val -> ConfigChanged (SetSortBy (sortFromString val |> Maybe.withDefault None))) ])
                [ option [ value "None", selected (config.sortBy == None) ] [ text "Unsorted" ]
                , option [ value "Score", selected (config.sortBy == Score) ] [ text "Score" ]
                , option [ value "Title", selected (config.sortBy == Title) ] [ text "Title" ]
                , option [ value "Posted", selected (config.sortBy == Posted) ] [ text "Date Posted" ]
                ]
            ]
        , div []
            [ label []
                [ input
                    [ id "checkbox-show-job-posts"
                    , type_ "checkbox"
                    , checked config.showJobs
                    , onCheck (\b -> ConfigChanged (SetShowJobs b))
                    ] []
                , text " Show job posts"
                ]
            ]
        , div []
            [ label []
                [ input
                    [ id "checkbox-show-text-only-posts"
                    , type_ "checkbox"
                    , checked config.showTextOnly
                    , onCheck (\b -> ConfigChanged (SetShowTextOnly b))
                    ] []
                , text " Show text-only posts (without URL)"
                ]
            ]
        ]
