module Main.View.Create exposing (..)

import Api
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


submitCreate : Model -> ( Model, Maybe Api.TaskRequest )
submitCreate model =
    if model.createStatus == CreatePending || not model.createOpen then
        ( model, Nothing )

    else
        prepareCreate model


confirmCreate : Model -> ( Model, Maybe Api.TaskRequest )
confirmCreate model =
    case model.createStatus of
        CreateReview ->
            prepareCreate model

        _ ->
            ( model, Nothing )


prepareCreate : Model -> ( Model, Maybe Api.TaskRequest )
prepareCreate model =
    let
        prompt =
            String.trim model.createPrompt
    in
    if not (createRequestValid model) then
        ( { model | createStatus = CreateFailed Api.InvalidTaskRequest }, Nothing )

    else
        let
            requestId =
                model.createRequest + 1
        in
        ( { model
            | createStatus = CreatePending
            , createRequest = requestId
          }
        , Just
            { prompt = prompt
            , repository = optionalText model.createRepository
            , model = optionalText model.createModel
            , resources = createResources model
            , attachments = model.createAttachments
            }
        )


updateCreateField : Model -> ( Model, Cmd Msg )
updateCreateField model =
    let
        nextStatus =
            case model.createStatus of
                CreatePending ->
                    CreatePending

                CreateUnknown ->
                    CreateUnknown

                _ ->
                    CreateIdle
    in
    ( { model | createStatus = nextStatus }, Cmd.none )


ambiguousCreateError : Api.Error -> Bool
ambiguousCreateError error =
    case error of
        Api.BackendUnavailable ->
            True

        Api.InvalidResponse ->
            True

        Api.BackendError status ->
            status >= 500

        _ ->
            False


createRequestValid : Model -> Bool
createRequestValid model =
    let
        prompt =
            String.trim model.createPrompt
    in
    prompt
        /= ""
        && String.length prompt
        <= 131072
        && List.length model.createAttachments <= maxAttachments
        && not model.createAttachmentsPending
        && resourceIsValid model.createTimeout


resourceIsValid : String -> Bool
resourceIsValid value =
    case String.trim value of
        "" ->
            True

        text ->
            case String.toInt text of
                Just intValue ->
                    intValue > 0 && intValue <= maxResourceValue

                Nothing ->
                    False


maxResourceValue : Int
maxResourceValue =
    86400


createResources : Model -> Maybe Api.Resources
createResources model =
    let
        timeout =
            optionalInt model.createTimeout
    in
    if timeout == Nothing then
        Nothing

    else
        Just
            { cpu = Nothing
            , memoryMiB = Nothing
            , timeoutSeconds = timeout
            }


optionalInt : String -> Maybe Int
optionalInt value =
    String.trim value
        |> String.toInt


optionalText : String -> Maybe String
optionalText value =
    let
        trimmed =
            String.trim value
    in
    if trimmed == "" then
        Nothing

    else
        Just trimmed


viewAcceptedNotice : Model -> List (Html Msg)
viewAcceptedNotice model =
    case model.status of
        Loaded _ ->
            []

        _ ->
            if model.createOpen then
                []

            else
                case model.createStatus of
                    CreateAccepted taskId ->
                        [ div [ class "notice" ]
                            [ text ("Task accepted: " ++ taskId)
                            , button [ class "secondary", onClick (SelectSession taskId) ] [ text "Load task" ]
                            ]
                        ]

                    _ ->
                        []


viewCreate : Model -> Html Msg
viewCreate model =
    section [ class "create create-chat" ]
        [ div [ class "section-heading" ]
            [ h2 [] [ text "New task" ]
            , button [ class "secondary", type_ "button", onClick CloseCreate, disabled (model.createStatus == CreatePending) ] [ text "Cancel" ]
            ]
        , case model.createStatus of
            CreateAccepted taskId ->
                div [ class "notice" ]
                    [ text ("Task accepted: " ++ taskId)
                    , button [ class "secondary", onClick (SelectSession taskId) ] [ text "Load task" ]
                    ]

            CreateUnknown ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Task acceptance unknown" ]
                    , p [] [ text "The request may have succeeded. Check the task list; do not resend it automatically." ]
                    , button [ class "secondary", onClick RefreshSessions ] [ text "Refresh tasks" ]
                    ]

            _ ->
                text ""
        , case model.createStatus of
            CreateReview ->
                viewCreateReview model

            CreatePending ->
                p [ class "hint" ] [ text "Creating task..." ]

            CreateUnknown ->
                text ""

            _ ->
                viewCreateForm model
        ]


viewCreateForm : Model -> Html Msg
viewCreateForm model =
    div [ class "create-chat-form" ]
        [ label [ for "create-prompt", class "sr-only" ] [ text "Prompt" ]
        , textarea
            [ id "create-prompt"
            , class "create-prompt"
            , autofocus True
            , rows 4
            , value model.createPrompt
            , onInput CreatePromptChanged
            , placeholder "Describe the task"
            ]
            []
        , case model.createStatus of
            CreateFailed error ->
                div [ class "error", attributeRole "alert" ]
                    [ strong [] [ text "Cannot create task" ]
                    , p [] [ text (Api.errorMessage error) ]
                    ]

            _ ->
                text ""
        , div [ class "attachment-picker" ]
            [ label [ for "create-attachments", class "secondary" ] [ text "Add images" ]
            , input [ id "create-attachments", type_ "file", class "sr-only", disabled model.createAttachmentsPending, attribute "accept" "image/png,image/jpeg,image/webp", attribute "multiple" "true" ] []
            , viewAttachmentChips RemoveCreateAttachment model.createAttachments
            ]
        , details [ class "create-options" ]
            [ summary [] [ text "Options" ]
            , label [ for "create-repository" ] [ text "Repository (allowlist ID; optional)" ]
            , input
                [ id "create-repository"
                , type_ "text"
                , value model.createRepository
                , onInput CreateRepositoryChanged
                , placeholder "server default"
                ]
                []
            , label [ for "create-model" ] [ text "Model (optional)" ]
            , input
                [ id "create-model"
                , type_ "text"
                , value model.createModel
                , onInput CreateModelChanged
                , placeholder "server default"
                ]
                []
            , label [ for "create-timeout" ] [ text "Timeout (seconds; optional)" ]
            , input
                [ id "create-timeout"
                , type_ "text"
                , attribute "inputmode" "numeric"
                , value model.createTimeout
                , onInput CreateTimeoutChanged
                , placeholder "server default"
                ]
                []
            , p [ class "hint" ] [ text ("Enter 1-" ++ String.fromInt maxResourceValue ++ " seconds, or leave blank for the server default.") ]
            , p [ class "hint" ] [ text "CPU and memory overrides are not applied by the runner." ]
            ]
        , div [ class "actions create-actions" ]
            [ button [ class "create-submit", onClick SubmitCreate ] [ text "Start task" ]
            ]
        ]


viewCreateReview : Model -> Html Msg
viewCreateReview model =
    div []
        [ Html.node "dl" []
            [ definitionPreformatted "Prompt" (String.trim model.createPrompt)
            , definition "Repository" (Maybe.withDefault "server default" (optionalText model.createRepository))
            , definition "Model" (Maybe.withDefault "server default" (optionalText model.createModel))
            , definition "Timeout (seconds)" (Maybe.withDefault "server default" (Maybe.map String.fromInt (optionalInt model.createTimeout)))
            , definitionPreformatted "Attachments" (if List.isEmpty model.createAttachments then "None" else String.join ", " (List.map attachmentDisplayName model.createAttachments))
            ]
        , div [ class "actions" ]
            [ button [ onClick ConfirmCreate ] [ text "Create task" ]
            , button [ class "secondary", onClick EditCreate ] [ text "Edit task" ]
            ]
        ]


