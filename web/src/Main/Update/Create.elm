module Main.Update.Create exposing (update)

import Api
import Browser.Dom
import Json.Decode as Decode
import Main.Navigation exposing (navigateHome, openTask)
import Main.State exposing (resetDetailScroll)
import Main.State.File exposing (fileDirty)
import Main.State.Session exposing (instructionInFlight, selectedTaskId)
import Main.Types exposing (..)
import Main.View exposing (..)
import Main.View.Attachments exposing (..)
import Main.View.Create exposing (..)
import Task

update : Msg -> Model -> Maybe ( Model, Cmd Msg )
update msg model =
    case msg of
        CreatePromptChanged value ->
            Just <|
                updateCreateField { model | createPrompt = value }

        CreateRepositoryChanged value ->
            Just <|
                updateCreateField { model | createRepository = value }

        CreateModelChanged value ->
            Just <|
                updateCreateField { model | createModel = value }

        CreateTimeoutChanged value ->
            Just <|
                updateCreateField { model | createTimeout = value }

        AttachmentsPending value ->
            Just <|
                case Decode.decodeValue attachmentPendingDecoder value of
                    Ok pendingInfo ->
                        if pendingInfo.target == "create" then
                            if pendingInfo.pending then
                                ( { model | createAttachmentsPending = True, createAttachmentRequest = Maybe.withDefault model.createAttachmentRequest pendingInfo.requestId }, Cmd.none )

                            else if pendingInfo.requestId == Just model.createAttachmentRequest then
                                ( { model | createAttachmentsPending = False }, Cmd.none )

                            else
                                ( model, Cmd.none )

                        else if pendingInfo.target == "instruction" then
                            if pendingInfo.taskId /= Nothing && pendingInfo.taskId /= selectedTaskId model then
                                ( model, Cmd.none )

                            else if pendingInfo.pending then
                                ( { model | instructionAttachmentsPending = True, instructionAttachmentRequest = Maybe.withDefault model.instructionAttachmentRequest pendingInfo.requestId }, Cmd.none )

                            else if pendingInfo.requestId == Just model.instructionAttachmentRequest then
                                ( { model | instructionAttachmentsPending = False }, Cmd.none )

                            else
                                ( model, Cmd.none )

                        else
                            ( model, Cmd.none )

                    Err _ ->
                        ( model, Cmd.none )

        AttachmentsSelected value ->
            Just <|
                case Decode.decodeValue attachmentSelectionDecoder value of
                    Ok selection ->
                        applyAttachmentSelection model selection

                    Err _ ->
                        ( model, Cmd.none )

        RemoveCreateAttachment index ->
            Just <|
                ( { model | createAttachments = removeAt index model.createAttachments }, Cmd.none )

        RemoveInstructionAttachment index ->
            Just <|
                if instructionInFlight model then
                    ( model, Cmd.none )

                else
                    ( { model | instructionAttachments = removeAt index model.instructionAttachments }, Cmd.none )

        OpenAttachmentPreview url name focusId ->
            Just <|
                ( { model | attachmentPreview = Just { url = url, name = name }, attachmentPreviewReturnFocus = Just focusId }
                , Browser.Dom.focus "attachment-modal-close" |> Task.attempt (\_ -> NoOp)
                )

        CloseAttachmentPreview ->
            Just <|
                closeAttachmentPreview model

        OpenCreate ->
            Just <|
                if model.createStatus == CreatePending || model.createOpen || fileDirty model || instructionInFlight model then
                    ( model, Cmd.none )

                else
                    ( { model | createOpen = True, recentOpen = False, lookupOpen = False, createReturnRecent = model.recentOpen }
                    , Cmd.batch [ resetDetailScroll, Browser.Dom.focus "create-prompt" |> Task.attempt (\_ -> NoOp), navigateHome model ]
                    )

        CloseCreate ->
            Just <|
                if model.createStatus == CreatePending || instructionInFlight model then
                    ( model, Cmd.none )

                else
                    let
                        focusTarget =
                            if model.isMobile || model.sidebarCollapsed then
                                "sidebar-toggle"

                            else
                                "new-task"
                    in
                    ( { model | createOpen = False, recentOpen = model.createReturnRecent, createStatus = CreateIdle }
                    , Cmd.batch [ resetDetailScroll, Browser.Dom.focus focusTarget |> Task.attempt (\_ -> NoOp), navigateHome model ]
                    )

        ReviewCreate ->
            Just <|
                if model.createStatus == CreatePending || not model.createOpen then
                    ( model, Cmd.none )

                else if createRequestValid model then
                    ( { model | createStatus = CreateReview, createOpen = True }, Cmd.none )

                else
                    ( { model | createStatus = CreateFailed Api.InvalidTaskRequest, createOpen = True }, Cmd.none )

        EditCreate ->
            Just <|
                case model.createStatus of
                    CreateReview ->
                        ( { model | createStatus = CreateIdle }, Cmd.none )

                    CreateFailed _ ->
                        ( { model | createStatus = CreateIdle }, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        SubmitCreate ->
            Just <|
                let
                    ( updated, request ) =
                        submitCreate model
                in
                case request of
                    Nothing ->
                        ( updated, Cmd.none )

                    Just taskRequest ->
                        ( updated, Api.startTask taskRequest (GotCreate updated.createRequest) )

        ConfirmCreate ->
            Just <|
                let
                    ( updated, request ) =
                        confirmCreate model
                in
                case request of
                    Nothing ->
                        ( updated, Cmd.none )

                    Just taskRequest ->
                        ( updated, Api.startTask taskRequest (GotCreate updated.createRequest) )

        GotCreate requestId result ->
            Just <|
                if requestId /= model.createRequest then
                    ( model, Cmd.none )

                else
                    case result of
                        Ok accepted ->
                            openTask
                                { model
                                    | createStatus = CreateAccepted accepted.taskId
                                    , createPrompt = ""
                                    , createAttachments = []
                                    , createRepository = ""
                                    , createModel = ""
                                    , createTimeout = ""
                                }
                                accepted.taskId

                        Err error ->
                            if ambiguousCreateError error then
                                ( { model | createStatus = CreateUnknown }, Cmd.none )

                            else
                                ( { model | createStatus = CreateFailed error }, Cmd.none )

        _ ->
            Nothing




applyAttachmentSelection : Model -> AttachmentSelection -> ( Model, Cmd Msg )
applyAttachmentSelection model selection =
    let
        activeRequest =
            attachmentActiveRequest model selection.target

        stale =
            (selection.target == "instruction" && selection.taskId /= Nothing && selection.taskId /= selectedTaskId model)
                || selection.requestId /= activeRequest
    in
    if stale || (selection.target == "create" && (model.createStatus == CreatePending || model.createStatus == CreateUnknown)) then
        ( model, Cmd.none )

    else
        applyValidAttachmentSelection model selection


attachmentActiveRequest : Model -> String -> Maybe Int
attachmentActiveRequest model target =
    if target == "create" then
        Just model.createAttachmentRequest

    else if target == "instruction" then
        Just model.instructionAttachmentRequest

    else
        Nothing


applyValidAttachmentSelection : Model -> AttachmentSelection -> ( Model, Cmd Msg )
applyValidAttachmentSelection model selection =
    let
        existing =
            attachmentTargetExisting model selection.target

        combined =
            existing ++ selection.attachments

        totalBytes =
            List.foldl (\attachment sum -> sum + attachmentDecodedBytes attachment) 0 combined

        validationError =
            attachmentSelectionError selection combined totalBytes
    in
    case validationError of
        Just message ->
            rejectAttachmentSelection model selection.target message

        Nothing ->
            acceptAttachmentSelection model selection.target combined


attachmentTargetExisting : Model -> String -> List Api.AttachmentUpload
attachmentTargetExisting model target =
    if target == "create" then
        model.createAttachments

    else if target == "instruction" then
        model.instructionAttachments

    else
        []


attachmentSelectionError : AttachmentSelection -> List Api.AttachmentUpload -> Int -> Maybe String
attachmentSelectionError selection combined totalBytes =
    case selection.error of
        Just message ->
            Just message

        Nothing ->
            if List.length combined > maxAttachments then
                Just "Too many attachments (maximum 4)."

            else if totalBytes > maxAttachmentTotalBytes then
                Just "Attachments are too large in total (maximum 8 MiB)."

            else
                Nothing


rejectAttachmentSelection : Model -> String -> String -> ( Model, Cmd Msg )
rejectAttachmentSelection model target message =
    if target == "create" then
        ( { model | createAttachmentsPending = False, createStatus = CreateFailed (Api.AttachmentRejected message) }, Cmd.none )

    else if target == "instruction" then
        if instructionInFlight model then
            ( { model | instructionAttachmentsPending = False }, Cmd.none )

        else
            ( { model | instructionAttachmentsPending = False, instructionStatus = InstructionFailed (Api.AttachmentRejected message), instructionTaskId = selectedTaskId model }, Cmd.none )

    else
        ( model, Cmd.none )


acceptAttachmentSelection : Model -> String -> List Api.AttachmentUpload -> ( Model, Cmd Msg )
acceptAttachmentSelection model target combined =
    if target == "create" then
        ( { model | createAttachmentsPending = False, createAttachments = combined, createStatus = CreateIdle }, Cmd.none )

    else if target == "instruction" then
        if instructionInFlight model then
            ( { model | instructionAttachmentsPending = False }, Cmd.none )

        else
            ( { model | instructionAttachmentsPending = False, instructionAttachments = combined }, Cmd.none )

    else
        ( model, Cmd.none )


