module Main.Update.Resume exposing (update)

import Api
import Dict
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.Types exposing (..)
import Sessions exposing (syncSummary)

applyGotCancel : Model -> String -> Result Api.Error Api.CancelTask -> ( Model, Cmd Msg )
applyGotCancel model taskId result =
    case model.status of
        Loaded detail ->
            if detail.session.taskId == taskId then
                applyCancelResult model taskId detail result

            else
                ( model, Cmd.none )

        _ ->
            ( model, Cmd.none )


applyCancelResult : Model -> String -> Api.SessionDetail -> Result Api.Error Api.CancelTask -> ( Model, Cmd Msg )
applyCancelResult model taskId detail result =
    case result of
        Ok response ->
            let
                updated =
                    applyCancelResponse detail response
            in
            startRefresh
                { model
                    | status = Loaded updated
                    , cancelStatus = CancelRequested
                    , sessions = syncSummary updated model.sessions
                }
                taskId

        Err error ->
            if error == Api.TaskNotCancellable then
                startRefresh { model | cancelStatus = CancelFailed error } taskId

            else
                ( { model | cancelStatus = CancelFailed error }, Cmd.none )


confirmResume : Model -> Api.SessionDetail -> String -> ( Model, Cmd Msg )
confirmResume model detail baseline =
    if resumable detail.session.state then
        let
            taskId =
                detail.session.taskId

            requestId =
                model.resumeRequest + 1
        in
        ( { model
            | resumeStatuses =
                Dict.insert taskId (ResumePending baseline) model.resumeStatuses
            , resumeRequest = requestId
            , resumeTokens =
                Dict.insert taskId requestId model.resumeTokens
            , refreshRequest = model.refreshRequest + 1
            , refreshing = False
            , refreshError = Nothing
          }
        , Api.resumeTask taskId (GotResume requestId taskId)
        )

    else
        ( model, Cmd.none )


update : Msg -> Model -> Maybe ( Model, Cmd Msg )
update msg model =
    case msg of
        CancelTask ->
            Just <|
                case model.status of
                    Loaded detail ->
                        if cancellable detail.session.state && cancellableAction model.cancelStatus && not (instructionBlocking model detail.session.taskId) then
                            ( { model | cancelStatus = CancelConfirming }, Cmd.none )

                        else
                            ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        ConfirmCancel ->
            Just <|
                case model.status of
                    Loaded detail ->
                        if cancellable detail.session.state && model.cancelStatus == CancelConfirming && not (instructionBlocking model detail.session.taskId) then
                            let
                                requestId =
                                    model.cancelRequest + 1
                            in
                            ( { model
                                | cancelStatus = CancelPending
                                , cancelRequest = requestId
                                , refreshRequest = model.refreshRequest + 1
                                , refreshing = False
                                , refreshError = Nothing
                              }
                            , Api.cancelTask detail.session.taskId (GotCancel requestId detail.session.taskId)
                            )

                        else
                            ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        DismissCancel ->
            Just <|
                case model.cancelStatus of
                    CancelConfirming ->
                        ( { model | cancelStatus = CancelIdle }, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        GotCancel requestId taskId result ->
            Just <|
                if requestId /= model.cancelRequest then
                    ( model, Cmd.none )

                else
                    applyGotCancel model taskId result

        ResumeTask ->
            Just <|
                case model.status of
                    Loaded detail ->
                        if resumable detail.session.state && resumeActionable (resumeStatusFor model detail.session.taskId) then
                            ( { model
                                | resumeStatuses =
                                    Dict.insert detail.session.taskId ResumeConfirming model.resumeStatuses
                              }
                            , Cmd.none
                            )

                        else
                            ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        ConfirmResume ->
            Just <|
                case model.status of
                    Loaded detail ->
                        case ( resumeStatusFor model detail.session.taskId, currentAttemptId detail ) of
                            ( ResumeConfirming, Just baseline ) ->
                                confirmResume model detail baseline

                            _ ->
                                ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        DismissResume ->
            Just <|
                case model.status of
                    Loaded detail ->
                        if resumeStatusFor model detail.session.taskId == ResumeConfirming then
                            ( { model
                                | resumeStatuses =
                                    Dict.insert detail.session.taskId ResumeIdle model.resumeStatuses
                              }
                            , Cmd.none
                            )

                        else
                            ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        GotResume requestId taskId result ->
            Just <|
                if Dict.get taskId model.resumeTokens /= Just requestId then
                    ( model, Cmd.none )

                else
                    applyGotResume model taskId result

        _ ->
            Nothing




applyGotResume : Model -> String -> Result Api.Error Api.ResumeTask -> ( Model, Cmd Msg )
applyGotResume model taskId result =
    case Dict.get taskId model.resumeStatuses of
        Just (ResumePending baseline) ->
            applyPendingResume model taskId baseline result

        _ ->
            ( model, Cmd.none )


applyPendingResume : Model -> String -> String -> Result Api.Error Api.ResumeTask -> ( Model, Cmd Msg )
applyPendingResume model taskId baseline result =
    let
        rawStatus =
            resumeRawStatus taskId baseline result

        status =
            reconcileResumeStatus model taskId rawStatus

        updatedModel =
            { model
                | resumeStatuses =
                    Dict.insert taskId status model.resumeStatuses
            }
    in
    applyResumeOutcome updatedModel taskId baseline result


resumeRawStatus : String -> String -> Result Api.Error Api.ResumeTask -> ResumeStatus
resumeRawStatus taskId baseline result =
    case result of
        Ok response ->
            if response.taskId == taskId then
                ResumeRequested response.attemptId

            else
                ResumeUnknown baseline

        Err error ->
            resumeErrorStatus baseline error


reconcileResumeStatus : Model -> String -> ResumeStatus -> ResumeStatus
reconcileResumeStatus model taskId rawStatus =
    case model.status of
        Loaded detail ->
            if detail.session.taskId == taskId && needsResumeReconciliation rawStatus then
                reconcileResume detail rawStatus

            else
                rawStatus

        _ ->
            rawStatus


applyResumeOutcome : Model -> String -> String -> Result Api.Error Api.ResumeTask -> ( Model, Cmd Msg )
applyResumeOutcome model taskId baseline result =
    case ( model.status, result ) of
        ( Loaded detail, Ok response ) ->
            if detail.session.taskId == taskId && response.taskId == taskId then
                applyLoadedResumeResponse model taskId baseline detail response

            else
                ( model, Cmd.none )

        ( Loaded detail, Err error ) ->
            if detail.session.taskId == taskId && error == Api.TaskNotResumable then
                startRefresh model taskId

            else
                ( model, Cmd.none )

        _ ->
            ( model, Cmd.none )


applyLoadedResumeResponse : Model -> String -> String -> Api.SessionDetail -> Api.ResumeTask -> ( Model, Cmd Msg )
applyLoadedResumeResponse model taskId baseline detail response =
    let
        updated =
            if currentAttemptId detail == Just baseline then
                applyResumeResponse detail response

            else
                detail

        attemptChanged =
            currentAttemptId detail /= currentAttemptId updated

        base =
            { model
                | status = Loaded updated
                , sessions = syncSummary updated model.sessions
            }
    in
    startRefresh
        (if attemptChanged then
            resetAttemptScopedState base

         else
            base
        )
        taskId


