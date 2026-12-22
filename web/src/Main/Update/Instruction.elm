module Main.Update.Instruction exposing (update)

import Api
import Browser.Dom
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.Types exposing (..)
import Main.View exposing (..)
import Main.View.Attachments exposing (..)
import Main.View.Create exposing (..)
import Sessions exposing (syncSummary)
import Task

sendInstruction : Model -> Api.SessionDetail -> ( Model, Cmd Msg )
sendInstruction model detail =
    let
        taskId =
            detail.session.taskId

        prompt =
            String.trim model.instructionDraft
    in
    if
        instructionAllowedState detail.session.state
            && prompt /= ""
            && String.length prompt <= 131072
            && List.length model.instructionAttachments <= maxAttachments
            && not model.instructionAttachmentsPending
            && not (instructionBlocking model taskId)
            && not (resumePending model taskId)
            && model.cancelStatus /= CancelPending
            && not (fileDirty model)
    then
        case currentAttemptId detail of
            Just baseline ->
                let
                    requestId =
                        model.instructionRequest + 1
                in
                ( { model
                    | instructionStatus = InstructionPending baseline
                    , instructionRequest = requestId
                    , instructionTaskId = Just taskId
                  }
                , Api.sendInstruction taskId prompt (optionalText model.instructionModel) model.instructionAttachments (GotInstruction requestId taskId)
                )

            Nothing ->
                ( model, Cmd.none )

    else
        ( model, Cmd.none )


update : Msg -> Model -> Maybe ( Model, Cmd Msg )
update msg model =
    case msg of
        InstructionChanged value ->
            Just <|
                case model.instructionStatus of
                    InstructionPending _ ->
                        ( model, Cmd.none )

                    _ ->
                        ( { model | instructionDraft = value }, Cmd.none )

        InstructionModelChanged value ->
            Just <|
                ( { model | instructionModel = value }, Cmd.none )

        ToggleModelMenu ->
            Just <|
                if model.modelMenuOpen then
                    ( { model | modelMenuOpen = False, modelDraft = model.instructionModel }, Cmd.none )

                else
                    ( { model | modelMenuOpen = True, modelDraft = model.instructionModel }
                    , Browser.Dom.focus "model-draft" |> Task.attempt (\_ -> NoOp)
                    )

        ModelDraftChanged value ->
            Just <|
                ( { model | modelDraft = value }, Cmd.none )

        ApplyModel ->
            Just <|
                ( { model
                    | instructionModel = String.trim model.modelDraft
                    , modelMenuOpen = False
                  }
                , focusModelTrigger
                )

        SelectDefaultModel ->
            Just <|
                ( { model | instructionModel = "", modelDraft = "", modelMenuOpen = False }
                , focusModelTrigger
                )

        CloseModelMenu ->
            Just <|
                ( { model | modelMenuOpen = False, modelDraft = model.instructionModel }, Cmd.none )

        DismissModelMenu ->
            Just <|
                ( { model | modelMenuOpen = False, modelDraft = model.instructionModel }
                , focusModelTrigger
                )

        DismissInstructionUnknown ->
            Just <|
                case model.instructionStatus of
                    InstructionUnknown _ ->
                        ( { model
                            | instructionStatus = InstructionIdle
                            , instructionTaskId = Nothing
                          }
                        , Cmd.none
                        )

                    _ ->
                        ( model, Cmd.none )

        SendInstruction ->
            Just <|
                case model.status of
                    Loaded detail ->
                        sendInstruction model detail

                    _ ->
                        ( model, Cmd.none )

        GotInstruction requestId taskId result ->
            Just <|
                if model.instructionRequest /= requestId || model.instructionTaskId /= Just taskId then
                    ( model, Cmd.none )

                else
                    applyGotInstruction model taskId result

        _ ->
            Nothing




applyGotInstruction : Model -> String -> Result Api.Error Api.ResumeTask -> ( Model, Cmd Msg )
applyGotInstruction model taskId result =
    case model.instructionStatus of
        InstructionPending baseline ->
            applyPendingInstruction model taskId baseline result

        _ ->
            ( model, Cmd.none )


applyPendingInstruction : Model -> String -> String -> Result Api.Error Api.ResumeTask -> ( Model, Cmd Msg )
applyPendingInstruction model taskId baseline result =
    let
        rawStatus =
            instructionRawStatus taskId baseline result

        status =
            reconcileInstructionStatus model taskId rawStatus

        updatedModel =
            { model | instructionStatus = status }
    in
    applyInstructionOutcome updatedModel taskId baseline result


instructionRawStatus : String -> String -> Result Api.Error Api.ResumeTask -> InstructionStatus
instructionRawStatus taskId baseline result =
    case result of
        Ok response ->
            if response.taskId == taskId then
                InstructionRequested response.attemptId

            else
                InstructionUnknown baseline

        Err error ->
            instructionErrorStatus baseline error


reconcileInstructionStatus : Model -> String -> InstructionStatus -> InstructionStatus
reconcileInstructionStatus model taskId rawStatus =
    case model.status of
        Loaded detail ->
            if detail.session.taskId == taskId then
                reconcileInstruction detail rawStatus

            else
                rawStatus

        _ ->
            rawStatus


applyInstructionOutcome : Model -> String -> String -> Result Api.Error Api.ResumeTask -> ( Model, Cmd Msg )
applyInstructionOutcome model taskId baseline result =
    case ( model.status, result ) of
        ( Loaded detail, Ok response ) ->
            if detail.session.taskId == taskId && response.taskId == taskId then
                applyLoadedInstructionResponse model taskId baseline detail response

            else
                ( model, Cmd.none )

        ( Loaded detail, Err error ) ->
            if detail.session.taskId == taskId && error == Api.TaskNotResumable then
                startRefresh model taskId

            else
                ( model, Cmd.none )

        _ ->
            ( model, Cmd.none )


applyLoadedInstructionResponse : Model -> String -> String -> Api.SessionDetail -> Api.ResumeTask -> ( Model, Cmd Msg )
applyLoadedInstructionResponse model taskId baseline detail response =
    let
        attemptChanged =
            currentAttemptId detail == Just baseline

        updated =
            if attemptChanged then
                applyResumeResponse detail response

            else
                detail

        base =
            { model
                | status = Loaded updated
                , sessions = syncSummary updated model.sessions
                , instructionDraft = ""
                , instructionAttachments = []
                , instructionAttachmentsPending = False
                , instructionAttachmentRequest = model.instructionAttachmentRequest + 1
            }
    in
    startRefresh
        (if attemptChanged then
            resetAttemptScopedState base

         else
            base
        )
        taskId


