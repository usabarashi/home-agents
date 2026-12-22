module Main.State.Session exposing (..)

import Api
import Dict
import Main.Types exposing (..)
import Sessions


currentAttemptId : Api.SessionDetail -> Maybe String
currentAttemptId detail =
    Maybe.map .attemptId (Api.currentAttempt detail)


resumable : String -> Bool
resumable state =
    state == "succeeded" || state == "failed" || state == "cancelled"


instructionAllowedState : String -> Bool
instructionAllowedState state =
    resumable state || state == "running"


unfinishedTaskCount : List Api.SessionSummary -> Int
unfinishedTaskCount =
    Sessions.unfinishedTaskCount


staleUnfinishedTaskIds : List Api.SessionSummary -> List Api.SessionSummary -> List String
staleUnfinishedTaskIds =
    Sessions.staleUnfinishedTaskIds


resumeActionable : ResumeStatus -> Bool
resumeActionable status =
    case status of
        ResumeIdle ->
            True

        ResumeRetryable _ ->
            True

        _ ->
            False


resumePending : Model -> String -> Bool
resumePending model taskId =
    case resumeStatusFor model taskId of
        ResumePending _ ->
            True

        _ ->
            False


resumeStatusFor : Model -> String -> ResumeStatus
resumeStatusFor model taskId =
    Maybe.withDefault ResumeIdle (Dict.get taskId model.resumeStatuses)


instructionStatusFor : Model -> String -> InstructionStatus
instructionStatusFor model taskId =
    if model.instructionTaskId == Just taskId then
        model.instructionStatus

    else
        InstructionIdle


instructionPending : Model -> String -> Bool
instructionPending model taskId =
    case instructionStatusFor model taskId of
        InstructionPending _ ->
            True

        _ ->
            False


instructionBlocking : Model -> String -> Bool
instructionBlocking model taskId =
    case instructionStatusFor model taskId of
        InstructionPending _ ->
            True

        InstructionUnknown _ ->
            True

        _ ->
            False


instructionInFlight : Model -> Bool
instructionInFlight model =
    case selectedTaskId model of
        Just taskId ->
            instructionBlocking model taskId

        Nothing ->
            False


cancellable : String -> Bool
cancellable state =
    state == "queued" || state == "starting" || state == "running"


cancellableAction : CancelStatus -> Bool
cancellableAction status =
    case status of
        CancelIdle ->
            True

        CancelFailed _ ->
            True

        _ ->
            False


needsResumeReconciliation : ResumeStatus -> Bool
needsResumeReconciliation status =
    case status of
        ResumeRequested _ ->
            True

        ResumeUnknown _ ->
            True

        _ ->
            False


reconcileResume : Api.SessionDetail -> ResumeStatus -> ResumeStatus
reconcileResume detail status =
    case status of
        ResumeRequested attemptId ->
            if List.any (\attempt -> attempt.attemptId == attemptId) detail.attempts then
                ResumeIdle

            else
                status

        ResumeUnknown baseline ->
            case currentAttemptId detail of
                Just attemptId ->
                    if attemptId /= baseline then
                        ResumeIdle

                    else
                        status

                Nothing ->
                    status

        ResumeFailed error ->
            if error == Api.TaskNotResumable && resumable detail.session.state then
                ResumeRetryable error

            else
                status

        ResumeRetryable error ->
            if resumable detail.session.state then
                status

            else
                ResumeFailed error

        _ ->
            status


resumeErrorStatus : String -> Api.Error -> ResumeStatus
resumeErrorStatus baseline error =
    case error of
        Api.BackendUnavailable ->
            ResumeUnknown baseline

        Api.InvalidResponse ->
            ResumeUnknown baseline

        Api.BackendError status ->
            if status >= 500 then
                ResumeUnknown baseline

            else
                ResumeFailed error

        Api.ResumeOutcomeUnknown ->
            ResumeUnknown baseline

        _ ->
            ResumeFailed error


reconcileInstruction : Api.SessionDetail -> InstructionStatus -> InstructionStatus
reconcileInstruction detail status =
    case status of
        InstructionRequested attemptId ->
            if List.any (\attempt -> attempt.attemptId == attemptId) detail.attempts then
                InstructionIdle

            else
                status

        InstructionUnknown _ ->
            status

        _ ->
            status


instructionErrorStatus : String -> Api.Error -> InstructionStatus
instructionErrorStatus baseline error =
    case error of
        Api.BackendUnavailable ->
            InstructionUnknown baseline

        Api.InvalidResponse ->
            InstructionUnknown baseline

        Api.BackendError status ->
            if status >= 500 then
                InstructionUnknown baseline

            else
                InstructionFailed error

        Api.ResumeOutcomeUnknown ->
            InstructionUnknown baseline

        _ ->
            InstructionFailed error


applyResumeResponse : Api.SessionDetail -> Api.ResumeTask -> Api.SessionDetail
applyResumeResponse detail response =
    let
        session =
            detail.session
    in
    { detail
        | session = { session | state = response.state }
        , attempts =
            if List.any (\attempt -> attempt.attemptId == response.attemptId) detail.attempts then
                List.map
                    (\attempt ->
                        if attempt.attemptId == response.attemptId then
                            { attempt | state = response.state }

                        else
                            attempt
                    )
                    detail.attempts

            else
                detail.attempts
                    ++ [ { attemptId = response.attemptId
                         , state = response.state
                         , step = Nothing
                         , prompt = Nothing
                         , startedAt = Nothing
                         , finishedAt = Nothing
                    , attachments = []
                         }
                       ]
    }


applyCancelResponse : Api.SessionDetail -> Api.CancelTask -> Api.SessionDetail
applyCancelResponse detail response =
    let
        session =
            detail.session
    in
    { detail
        | session = { session | state = response.state }
        , attempts =
            List.map
                (\attempt ->
                    if attempt.attemptId == response.attemptId then
                        { attempt | state = response.state }

                    else
                        attempt
                )
                detail.attempts
    }


selectedTaskId : Model -> Maybe String
selectedTaskId model =
    case model.status of
        Loaded detail ->
            Just detail.session.taskId

        Loading taskId _ ->
            Just taskId

        _ ->
            Nothing


