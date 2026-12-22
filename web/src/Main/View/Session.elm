module Main.View.Session exposing (..)

import Api
import Chat exposing (resumePromptText)
import Html exposing (Html, a, article, aside, button, details, div, h1, h2, h3, header, img, input, label, li, main_, nav, p, section, span, strong, summary, text, textarea, ul)
import Html.Attributes exposing (alt, attribute, autocomplete, autofocus, class, disabled, for, href, id, placeholder, rows, spellcheck, src, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn, stopPropagationOn)
import Html.Lazy as Lazy
import Json.Decode as Decode
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.Types exposing (..)
import Main.View.Attachments exposing (..)
import Main.View.Chat exposing (..)
import Main.View.Create exposing (optionalInt, optionalText, resourceIsValid)
import Main.View.Format exposing (..)
import Main.View.RunCard exposing (viewRunCard)
import Main.View.Workspace exposing (viewFiles)
import Time


viewStatus : Model -> Html Msg
viewStatus model =
    case model.status of
        Idle ->
            p [ class "hint" ] [ text "Enter a task ID to inspect its current state and attempt history." ]

        Loading taskId _ ->
            p [ class "hint" ] [ text ("Loading " ++ taskId ++ "...") ]

        Failed error ->
            div [ id "task-error", class "error", attributeRole "alert", attribute "tabindex" "-1" ]
                [ strong [] [ text "Cannot load task" ]
                , p [] [ text (Api.errorMessage error) ]
                ]

        Loaded detail ->
            viewSession model detail


viewSession : Model -> Api.SessionDetail -> Html Msg
viewSession model detail =
    section [ id "conversation-scroll", class "conversation-view" ]
        [ div [ class "conversation-scroll" ]
            [ div [ class "content-column" ]
                [ h2 [ id "task-detail-heading", class "sr-only", attribute "tabindex" "-1" ]
                    [ text "Task" ]
                , div [ class "conversation-section" ]
                    [ h3 [] [ text "Conversation" ]
                    , Lazy.lazy3 viewConversation model.timeZone detail model.logs
                    , case model.logsStatus of
                        LogsFailed error ->
                            div [ class "conversation-error error", attributeRole "alert" ]
                                [ strong [] [ text "Cannot load conversation" ]
                                , p [] [ text (Api.errorMessage error) ]
                                , button [ class "secondary", onClick LoadLogs ] [ text "Reload conversation" ]
                                ]

                        _ ->
                            text ""
                    ]
                , details [ class "task-details" ]
                    [ summary [] [ text "Task details" ]
                    , Html.node "dl" []
                        [ definitionTimestamp model.timeZone "Created" detail.session.createdAt
                        , definitionTimestamp model.timeZone "Updated" detail.session.updatedAt
                        , definition "Repository" (Maybe.withDefault "none" detail.session.repository)
                        ]
                    , h3 [] [ text "Changed files" ]
                    , if List.isEmpty detail.changedFiles then
                        p [ class "hint" ] [ text "No changed files." ]

                      else
                        ul [ class "files" ] (List.map (\file -> li [] [ text file ]) detail.changedFiles)
                    , p [ class "cursor" ] [ text ("Log cursor: " ++ detail.logCursor) ]
                    , h3 [] [ text "Raw logs" ]
                    , viewLogs model detail.session.taskId
                    , div [ class "task-resume" ]
                        [ h3 [] [ text "Resume" ]
                        , viewResume model detail
                        ]
                    ]
                , if detail.session.repository == Nothing then
                    text ""

                  else
                    div [ class "workspace-section" ]
                        [ h3 [] [ text "Workspace" ]
                        , viewFiles model detail
                        ]
                ]
            ]
        , viewComposer model detail
        ]


viewTimeline : Model -> Api.SessionDetail -> Html Msg
viewTimeline model detail =
    let
        attempts =
            detail.attempts

        lastIndex =
            List.length attempts - 1
    in
    if List.isEmpty attempts then
        p [ class "hint" ] [ text "No attempts recorded." ]

    else
        div [ class "timeline" ]
            (List.indexedMap (viewTimelineItem model detail lastIndex) attempts)


viewTimelineItem : Model -> Api.SessionDetail -> Int -> Int -> Api.Attempt -> Html Msg
viewTimelineItem model detail lastIndex index attempt =
    let
        prompt =
            Maybe.withDefault "Instruction not recorded" attempt.prompt

        isResume =
            attempt.prompt == Just resumePromptText
    in
    div [ class "timeline-item" ]
        ((if index == 0 then
            []

         else if isResume then
            [ div [ class "timeline-event" ]
                [ span [ class "timeline-label" ] [ text "Resume" ]
                , span [] [ text "Continuation requested for this task." ]
                ]
            ]

         else
            [ div [ class "message user-message" ]
                ([ span [ class "message-label" ] [ text "You" ]
                 , p [] [ text prompt ]
                 ]
                    ++ viewUserAttachments detail attempt
                )
            ]
         )
            ++ [ viewRunCard model.timeZone detail (index == 0) (index == lastIndex) (index + 1) attempt ]
        )


viewComposer : Model -> Api.SessionDetail -> Html Msg
viewComposer model detail =
    div [ class "composer-shell" ]
        [ div [ class "composer-status" ]
            [ div [ class "state-row task-summary" ]
                [ span [ class "state" ] [ text detail.session.state ]
                , span [] [ text detail.session.taskId ]
                , span [] [ text ("client: " ++ detail.session.client.label) ]
                , button
                    [ class "link-button refresh-button"
                    , onClick RefreshSession
                    , disabled
                        (model.refreshing
                            || model.cancelStatus
                            == CancelPending
                            || resumePending model detail.session.taskId
                            || instructionPending model detail.session.taskId
                        )
                    ]
                    [ text
                        (if model.refreshing then
                            "Refreshing..."

                         else
                            "Refresh"
                        )
                    ]
                , viewCancel model detail
                ]
            , case model.refreshError of
                Just error ->
                    div [ class "error", attributeRole "alert" ]
                        [ strong [] [ text "Cannot refresh task" ]
                        , p [] [ text (Api.errorMessage error) ]
                        ]

                Nothing ->
                    text ""
            ]
        , viewInstructions model detail
        ]



viewCancel : Model -> Api.SessionDetail -> Html Msg
viewCancel model detail =
    if not (cancellable detail.session.state) then
        case model.cancelStatus of
            CancelRequested ->
                span [ class "cancel-status" ] [ text ("Cancellation accepted. Current state: " ++ detail.session.state) ]

            CancelFailed error ->
                span [ class "cancel-error", attributeRole "alert" ]
                    [ text ("Cannot cancel task: " ++ Api.errorMessage error) ]

            _ ->
                text ""

    else
        case model.cancelStatus of
            CancelIdle ->
                if instructionBlocking model detail.session.taskId then
                    text ""

                else
                    button [ class "link-button cancel-button", onClick CancelTask ] [ text "Cancel task" ]

            CancelConfirming ->
                if instructionBlocking model detail.session.taskId then
                    text ""

                else
                    span [ class "cancel-confirm" ]
                        [ span [] [ text "Cancel this task?" ]
                        , button [ class "link-button cancel-confirm-button", onClick ConfirmCancel ] [ text "Confirm cancel" ]
                        , button [ class "link-button", onClick DismissCancel ] [ text "Keep running" ]
                        ]

            CancelPending ->
                span [ class "cancel-status" ] [ text "Requesting cancellation..." ]

            CancelFailed error ->
                span [ class "cancel-error", attributeRole "alert" ]
                    [ text ("Cannot cancel task: " ++ Api.errorMessage error)
                    , if instructionBlocking model detail.session.taskId then
                        text ""

                      else
                        button [ class "link-button", onClick CancelTask ] [ text "Try again" ]
                    ]

            CancelRequested ->
                span [ class "cancel-status" ] [ text ("Cancellation accepted. Current state: " ++ detail.session.state) ]


viewResume : Model -> Api.SessionDetail -> Html Msg
viewResume model detail =
    let
        status =
            resumeStatusFor model detail.session.taskId
    in
    if not (resumable detail.session.state) then
        case status of
            ResumeRequested attemptId ->
                p [ class "notice" ]
                    [ text ("Resume accepted for " ++ attemptId ++ ". Current state: " ++ detail.session.state) ]

            ResumePending _ ->
                p [ class "hint" ] [ text "Starting a new attempt..." ]

            ResumeFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot resume task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            ResumeRetryable error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot resume task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            ResumeUnknown _ ->
                viewResumeUnknown

            _ ->
                text ""

    else
        case status of
            ResumeIdle ->
                div [ class "actions" ]
                    [ button [ class "secondary", onClick ResumeTask ] [ text "Resume task" ]
                    , p [ class "hint" ] [ text "Continue without additional instructions." ]
                    ]

            ResumeConfirming ->
                div [ class "actions" ]
                    [ span [] [ text "Resume this finished task?" ]
                    , button [ onClick ConfirmResume ] [ text "Resume" ]
                    , button [ class "secondary", onClick DismissResume ] [ text "Keep finished" ]
                    ]

            ResumePending _ ->
                p [ class "hint" ] [ text "Starting a new attempt..." ]

            ResumeFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot resume task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            ResumeRetryable error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot resume task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    , if model.refreshing then
                        text ""

                      else
                        button [ class "secondary", onClick ResumeTask ] [ text "Try again" ]
                    ]

            ResumeRequested attemptId ->
                p [ class "notice" ]
                    [ text ("Resume accepted for " ++ attemptId ++ ". Current state: " ++ detail.session.state) ]

            ResumeUnknown _ ->
                viewResumeUnknown


viewResumeUnknown : Html Msg
viewResumeUnknown =
    div [ class "error", attributeRole "alert" ]
        [ strong [] [ text "Resume outcome unknown" ]
        , p [] [ text "The request may have succeeded. Refresh the task before trying again." ]
        , button [ class "secondary", onClick RefreshSession ] [ text "Refresh task" ]
        ]


viewInstructions : Model -> Api.SessionDetail -> Html Msg
viewInstructions model detail =
    let
        taskId =
            detail.session.taskId

        prompt =
            String.trim model.instructionDraft

        pending =
            instructionPending model taskId

        instructable =
            instructionAllowedState detail.session.state

        sendable =
            instructable
                && prompt /= ""
                && String.length prompt <= 131072
                && not (instructionBlocking model taskId)
                && not (resumePending model taskId)
                && model.cancelStatus /= CancelPending
                && not (fileDirty model)
    in
    div [ class "composer-wrap" ]
        [ div [ class "composer" ]
            ([ div [ class "composer-row additional-instructions" ]
                [ span [ class "composer-plus", attribute "aria-hidden" "true" ] [ text "+" ]
                , input
                    [ id "additional-instruction"
                    , type_ "text"
                    , attribute "aria-describedby" "additional-instruction-reason"
                    , value model.instructionDraft
                    , onInput InstructionChanged
                    , preventDefaultOn "keydown" promptShortcut
                    , disabled (pending || not instructable)
                    , placeholder
                        (if detail.session.state == "running" then
                            "Interrupt with instruction"

                         else if instructable then
                            "Send follow-up"

                         else
                            "Task is not ready for instructions"
                        )
                    ]
                    []
                , viewModelPicker model detail pending
                , button
                    [ class "send-button"
                    , type_ "button"
                    , onClick SendInstruction
                    , disabled (not sendable)
                    , attribute "aria-label" "Send follow-up"
                    , Html.Attributes.title "Send (⌘Enter)"
                    ]
                    [ text "↑" ]
                ]
             , p [ id "additional-instruction-reason", class "hint" ]
                [ text
                    (if not instructable then
                        "Additional instructions are available while a run is active or after the task finishes."

                     else if fileDirty model then
                        "Save or reload the edited file before sending an instruction."

                     else
                        ""
                    )
                ]
             ]
                ++ statusMessages model taskId
            )
        , div [ class "attachment-picker composer-attachment-picker" ]
            [ label [ for "instruction-attachments", class "secondary" ] [ text "Add images" ]
            , input [ id "instruction-attachments", type_ "file", class "sr-only", disabled model.instructionAttachmentsPending, attribute "accept" "image/png,image/jpeg,image/webp", attribute "multiple" "true" ] []
            , viewAttachmentChips RemoveInstructionAttachment model.instructionAttachments
            ]
        ]


viewModelPicker : Model -> Api.SessionDetail -> Bool -> Html Msg
viewModelPicker model detail pending =
    let
        name =
            modelDisplayName model
    in
    div [ class "model-picker" ]
        [ button
            [ id "model-trigger"
            , class "model-trigger"
            , type_ "button"
            , onClick ToggleModelMenu
            , disabled (pending || not (instructionAllowedState detail.session.state))
            , attribute "aria-expanded"
                (if model.modelMenuOpen then
                    "true"

                 else
                    "false"
                )
            , attribute "aria-controls" "model-menu"
            , attribute "aria-label" ("Model: " ++ name)
            , Html.Attributes.title name
            ]
            [ span [ class "model-dot", attribute "aria-hidden" "true" ] []
            , span [ class "model-name" ] [ text name ]
            , span [ class "model-chevron", attribute "aria-hidden" "true" ] [ text "⌄" ]
            ]
        , if model.modelMenuOpen then
            div [ class "model-menu-backdrop", onClick CloseModelMenu ] []

          else
            text ""
        , if model.modelMenuOpen then
            viewModelMenu model

          else
            text ""
        ]


viewModelMenu : Model -> Html Msg
viewModelMenu model =
    let
        isDefault =
            String.trim model.instructionModel == ""
    in
    div
        [ id "model-menu"
        , class "model-menu"
        , attribute "role" "dialog"
        , attribute "aria-label" "Model"
        ]
        [ div [ class "model-menu-title" ] [ text "Model" ]
        , button
            [ class "model-option"
            , type_ "button"
            , onClick SelectDefaultModel
            ]
            [ span [ class "model-option-check" ] [ text (if isDefault then "✓" else "") ]
            , span [ class "model-option-name" ] [ text "Default model" ]
            , span [ class "model-option-note" ] [ text "No override" ]
            ]
        , div [ class "model-menu-divider" ] []
        , label [ for "model-draft" ] [ text "Custom model ID" ]
        , input
            [ id "model-draft"
            , type_ "text"
            , value model.modelDraft
            , onInput ModelDraftChanged
            , on "keydown" modelInputKey
            , placeholder "provider/model-id"
            , autocomplete False
            , spellcheck False
            ]
            []
        , div [ class "model-menu-actions" ]
            [ button [ type_ "button", onClick ApplyModel ] [ text "Apply" ] ]
        , p [ class "model-menu-hint" ] [ text "For the next local attempt." ]
        ]


promptShortcut : Decode.Decoder ( Msg, Bool )
promptShortcut =
    Decode.map6
        (\key meta ctrl composing keyCode repeated ->
            if not composing && keyCode /= 229 && not repeated && key == "Enter" && (meta || ctrl) then
                ( SendInstruction, True )

            else
                ( NoOp, False )
        )
        (Decode.field "key" Decode.string)
        (booleanField "metaKey")
        (booleanField "ctrlKey")
        (booleanField "isComposing")
        (intField "keyCode")
        (booleanField "repeat")


booleanField : String -> Decode.Decoder Bool
booleanField name =
    Decode.oneOf [ Decode.field name Decode.bool, Decode.succeed False ]


intField : String -> Decode.Decoder Int
intField name =
    Decode.oneOf [ Decode.field name Decode.int, Decode.succeed 0 ]


modelInputKey : Decode.Decoder Msg
modelInputKey =
    Decode.map4
        (\key composing keyCode repeated ->
            if composing || keyCode == 229 || repeated then
                NoOp

            else if key == "Enter" then
                ApplyModel

            else if key == "Escape" then
                DismissModelMenu

            else
                NoOp
        )
        (Decode.field "key" Decode.string)
        (booleanField "isComposing")
        (intField "keyCode")
        (booleanField "repeat")


modelDisplayName : Model -> String
modelDisplayName model =
    case optionalText model.instructionModel of
        Just name ->
            name

        Nothing ->
            "Default model"


statusMessages : Model -> String -> List (Html Msg)
statusMessages model taskId =
    case instructionStatusFor model taskId of
        InstructionPending _ ->
            [ p [ class "hint" ] [ text "Starting a new attempt..." ] ]

        InstructionFailed error ->
            [ div [ class "error", attributeRole "alert" ]
                [ strong [] [ text "Cannot send instruction" ]
                , p [] [ text (Api.errorMessage error) ]
                ]
            ]

        InstructionRequested attemptId ->
            [ p [ class "notice" ] [ text ("Instruction accepted for " ++ attemptId ++ ".") ] ]

        InstructionUnknown _ ->
            [ div [ class "error", attributeRole "alert" ]
                [ strong [] [ text "Instruction outcome unknown" ]
                , p [] [ text "The request may have succeeded. Refresh the task before trying again." ]
                , div [ class "actions" ]
                    [ button [ class "secondary", onClick RefreshSession ] [ text "Refresh task" ]
                    , button [ class "danger", onClick DismissInstructionUnknown ] [ text "Dismiss and allow resend" ]
                    ]
                ]
            ]

        InstructionIdle ->
            []


