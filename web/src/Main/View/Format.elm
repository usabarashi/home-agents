module Main.View.Format exposing (..)

import Api
import Html exposing (Html, div, span, text)
import Html.Attributes exposing (attribute, class)
import Main.Types exposing (..)
import Time
import TimeFormat


stateLabel : String -> String
stateLabel state =
    case state of
        "succeeded" ->
            "Succeeded"

        "failed" ->
            "Failed"

        "running" ->
            "Running"

        "queued" ->
            "Queued"

        "cancelling" ->
            "Cancelling"

        "cancelled" ->
            "Cancelled"

        "interrupted" ->
            "Interrupted"

        other ->
            other


stateClass : String -> String
stateClass state =
    "state-" ++ state


formatTimestamp : Time.Zone -> String -> String
formatTimestamp =
    TimeFormat.formatTimestamp


formatCompactTimestamp : Time.Zone -> String -> String
formatCompactTimestamp =
    TimeFormat.formatCompactTimestamp


displayTimestamp : Maybe Time.Zone -> String -> String
displayTimestamp =
    TimeFormat.displayTimestamp


displayCompactTimestamp : Maybe Time.Zone -> String -> String
displayCompactTimestamp =
    TimeFormat.displayCompactTimestamp


timeElement : Maybe Time.Zone -> String -> Html msg
timeElement maybeZone timestamp =
    Html.node "time"
        [ Html.Attributes.title timestamp
        , attribute "datetime" timestamp
        ]
        [ text (displayTimestamp maybeZone timestamp) ]


optionalTimeElement : Maybe Time.Zone -> String -> Maybe String -> Html msg
optionalTimeElement maybeZone fallback maybeTimestamp =
    case maybeTimestamp of
        Just timestamp ->
            timeElement maybeZone timestamp

        Nothing ->
            text fallback

definition : String -> String -> Html Msg
definition term value =
    div [ class "definition" ]
        [ Html.node "dt" [] [ text term ]
        , Html.node "dd" [] [ text value ]
        ]


definitionTimestamp : Maybe Time.Zone -> String -> String -> Html Msg
definitionTimestamp maybeZone term timestamp =
    div [ class "definition" ]
        [ Html.node "dt" [] [ text term ]
        , Html.node "dd" [] [ timeElement maybeZone timestamp ]
        ]


definitionPreformatted : String -> String -> Html Msg
definitionPreformatted term value =
    div [ class "definition" ]
        [ Html.node "dt" [] [ text term ]
        , Html.node "dd" [ class "preformatted" ] [ text value ]
        ]


attributeRole : String -> Html.Attribute msg
attributeRole role =
    Html.Attributes.attribute "role" role
