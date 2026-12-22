module Main.View.RunCard exposing (viewRunCard)

import Api
import Html exposing (Html, article, button, details, div, li, p, span, strong, summary, text, ul)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Main.Types exposing (..)
import Main.View.Attachments exposing (viewAttachmentThumbnail)
import Main.View.Format exposing (optionalTimeElement)
import Time


viewRunCard : Maybe Time.Zone -> Api.SessionDetail -> Bool -> Bool -> Int -> Api.Attempt -> Html Msg
viewRunCard maybeZone detail showAttachments current number attempt =
    article [ class ("attempt run-card" ++ (if current then " current" else "")) ]
        [ div [ class "run-heading" ]
            [ strong [] [ text ("Run #" ++ String.fromInt number) ]
            , span [ class "state" ] [ text attempt.state ]
            , if current then
                span [ class "current-badge" ] [ text "current" ]

              else
                text ""
            ]
        , if current && not (List.isEmpty detail.changedFiles) then
            ul [ class "run-files" ] (List.map (\file -> li [] [ text file ]) detail.changedFiles)

          else
            text ""
        , if not showAttachments || List.isEmpty attempt.attachments then
            text ""

          else
            div [ class "run-attachments" ] (List.map (viewAttachmentThumbnail detail.session.taskId) attempt.attachments)
        , details [ class "run-details" ]
            [ summary [] [ text "Execution details" ]
            , p [] [ text ("Attempt: " ++ attempt.attemptId) ]
            , p [ class "attempt-step" ] [ text ("step: " ++ Maybe.withDefault "not reported" attempt.step) ]
            , p [ class "attempt-times" ]
                [ text "started: "
                , optionalTimeElement maybeZone "not started" attempt.startedAt
                , text " / finished: "
                , optionalTimeElement maybeZone "not finished" attempt.finishedAt
                ]
            , button [ class "secondary", onClick LoadLogs ] [ text "Load logs" ]
            ]
        ]


