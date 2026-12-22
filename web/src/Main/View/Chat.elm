module Main.View.Chat exposing (..)

import Api
import Chat exposing (ChatEntry(..), ChatItem, ConversationItem(..), chatEntries, conversationItems, resumePromptText)
import Html exposing (Html, a, article, aside, button, details, div, h1, h2, h3, header, img, input, label, li, main_, nav, p, section, span, strong, summary, text, textarea, ul)
import Html.Attributes exposing (alt, attribute, autocomplete, autofocus, class, disabled, for, href, id, placeholder, rows, spellcheck, src, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn, stopPropagationOn)
import Json.Decode as Decode
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.Types exposing (..)
import Main.View.Attachments exposing (..)
import Main.View.Format exposing (..)
import Main.View.RunCard exposing (viewRunCard)
import Time


viewConversation : Maybe Time.Zone -> Api.SessionDetail -> List Api.LogEntry -> Html Msg
viewConversation maybeZone detail logs =
    div [ class "conversation-thread" ]
        (List.map (viewConversationItem maybeZone detail) (conversationItems detail logs))


viewConversationItem : Maybe Time.Zone -> Api.SessionDetail -> ConversationItem -> Html Msg
viewConversationItem maybeZone detail item =
    case item of
        ConversationUser number timestamp body ->
            let
                attemptAttachments =
                    case List.head (List.drop (number - 1) detail.attempts) of
                        Just attempt ->
                            viewUserAttachments detail attempt

                        Nothing ->
                            []
            in
            div [ class "user-turn" ]
                (div [ class "chat-message user-message" ]
                    [ span [ class "chat-message-label", Html.Attributes.title timestamp ] [ text ("You · " ++ displayCompactTimestamp maybeZone timestamp) ]
                    , div [ class "chat-message-body" ] [ text body ]
                    ]
                    :: attemptAttachments
                )

        ConversationResume _ timestamp ->
            div [ class "timeline-event" ]
                [ span [ class "timeline-label", Html.Attributes.title timestamp ] [ text ("Resume · " ++ displayCompactTimestamp maybeZone timestamp) ]
                , span [] [ text "Continuation requested for this task." ]
                ]

        ConversationChat chatItem ->
            viewChatEntry maybeZone chatItem

        ConversationRun number attempt current ->
            viewRunCard maybeZone detail False current number attempt


viewChat : Model -> String -> Html Msg
viewChat model taskId =
    if model.logsTaskId /= Just taskId then
        button [ class "secondary", onClick LoadLogs ] [ text "Load conversation" ]

    else
        case model.logsStatus of
            LogsLoading append ->
                if append && not (List.isEmpty model.logs) then
                    div [ class "chat-thread" ]
                        (List.map (viewChatEntry model.timeZone) (chatEntries model.logs))

                else
                    p [ class "hint" ] [ text "Loading conversation..." ]

            LogsFailed error ->
                div []
                    [ div [ class "error", attributeRole "alert" ]
                        [ strong [] [ text "Cannot load conversation" ]
                        , p [] [ text (Api.errorMessage error) ]
                        ]
                    , button [ class "secondary", onClick LoadLogs ] [ text "Try again" ]
                    ]

            _ ->
                let
                    entries =
                        chatEntries model.logs
                in
                if List.isEmpty entries then
                    p [ class "hint" ] [ text "No assistant messages were found in the loaded logs." ]

                else
                    div [ class "chat-thread" ] (List.map (viewChatEntry model.timeZone) entries)


viewChatEntry : Maybe Time.Zone -> ChatItem -> Html Msg
viewChatEntry maybeZone item =
    case item.chatEntry of
        ChatAssistant messageText ->
            div [ class "chat-message assistant-message" ]
                [ span [ class "chat-message-label", Html.Attributes.title item.chatTimestamp ] [ text ("Assistant · " ++ displayCompactTimestamp maybeZone item.chatTimestamp) ]
                , div [ class "chat-message-body" ] [ text messageText ]
                ]

        ChatTool tool ->
            div [ class "chat-tool" ]
                [ div [ class "chat-tool-heading" ]
                    [ span [ class "chat-tool-label", Html.Attributes.title item.chatTimestamp ] [ text ("Tool · " ++ displayCompactTimestamp maybeZone item.chatTimestamp) ]
                    , strong [] [ text tool.toolName ]
                    , if tool.toolDetail == "" then
                        text ""

                      else
                        span [ class "chat-tool-detail" ] [ text tool.toolDetail ]
                    ]
                , case tool.toolResult of
                    Nothing ->
                        text ""

                    Just result ->
                        details
                            [ class "chat-tool-result"
                            , on "toggle" (Decode.succeed ConversationLayoutChanged)
                            ]
                            [ summary [] [ text (if tool.toolIsError then "Error output" else "Output") ]
                            , div [ class "chat-tool-output" ] [ text result ]
                            ]
                ]

        ChatEvent eventText ->
            div [ class "chat-event" ] [ text eventText ]


viewLogs : Model -> String -> Html Msg
viewLogs model taskId =
    if model.logsTaskId /= Just taskId then
        button [ class "secondary", onClick LoadLogs ] [ text "Load logs" ]

    else
        case model.logsStatus of
            LogsLoading append ->
                if append && not (List.isEmpty model.logs) then
                    div [ class "logs" ]
                        [ viewLogEntries model.timeZone (recentLogEntries model.logs)
                        , p [ class "hint" ] [ text "Loading newer logs..." ]
                        ]

                else
                    p [ class "hint" ] [ text "Loading logs..." ]

            LogsFailed error ->
                div [ class "logs" ]
                    [ div [ class "error", attributeRole "alert" ]
                        [ strong [] [ text "Cannot load logs" ]
                        , p [] [ text (Api.errorMessage error) ]
                        ]
                    , button [ class "secondary", onClick LoadLogs ] [ text "Reload logs" ]
                    ]

            LogsIdle ->
                button [ class "secondary", onClick LoadLogs ] [ text "Load logs" ]

            LogsReady ->
                div [ class "logs" ]
                    [ if List.isEmpty model.logs then
                        p [ class "hint" ] [ text "No log entries." ]

                      else
                        viewLogEntries model.timeZone (recentLogEntries model.logs)
                    , button [ class "secondary", onClick LoadNewerLogs ] [ text "Load newer logs" ]
                    ]


recentLogEntries : List Api.LogEntry -> List Api.LogEntry
recentLogEntries entries =
    let
        count =
            List.length entries
    in
    List.drop (max 0 (count - 200)) entries


viewLogEntries : Maybe Time.Zone -> List Api.LogEntry -> Html Msg
viewLogEntries maybeZone entries =
    ul [ class "log-list" ] (List.map (viewLogEntry maybeZone) entries)


viewLogEntry : Maybe Time.Zone -> Api.LogEntry -> Html Msg
viewLogEntry maybeZone entry =
    li [ class "log-entry" ]
        [ span [ class "log-meta" ]
            [ text ("#" ++ String.fromInt entry.seq ++ " ")
            , timeElement maybeZone entry.ts
            , text (" " ++ entry.stream ++ " " ++ entry.level)
            ]
        , span [ class "log-message" ] [ text entry.message ]
        ]


viewAttempts : Maybe Time.Zone -> List Api.Attempt -> Html Msg
viewAttempts maybeZone attempts =
    let
        lastIndex =
            List.length attempts - 1
    in
    if List.isEmpty attempts then
        p [ class "hint" ] [ text "No attempts recorded." ]

    else
        ul [ class "attempts" ] <|
            List.indexedMap
                (\index attempt ->
                    let
                        current =
                            index == lastIndex
                    in
                    li [ class ("attempt" ++ (if current then " current" else "")) ]
                        [ div [ class "attempt-heading" ]
                            [ strong [] [ text attempt.attemptId ]
                            , span [ class "state" ] [ text attempt.state ]
                            , if current then
                                span [ class "current-badge" ] [ text "current" ]

                              else
                                text ""
                            ]
                        , case attempt.prompt of
                            Just prompt ->
                                p [ class "attempt-prompt" ] [ text prompt ]

                            Nothing ->
                                text ""
                        , p [ class "attempt-step" ]
                            [ text ("step: " ++ Maybe.withDefault "not reported" attempt.step) ]
                        , p [ class "attempt-times" ]
                            [ text "started: "
                            , optionalTimeElement maybeZone "not started" attempt.startedAt
                            , text " / finished: "
                            , optionalTimeElement maybeZone "not finished" attempt.finishedAt
                            ]
                        ]
                )
                attempts

