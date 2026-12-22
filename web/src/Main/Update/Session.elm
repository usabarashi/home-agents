module Main.Update.Session exposing (update)

import Api
import Browser.Dom
import Browser.Events
import Dict
import Main.Navigation exposing (invalidTaskIdModel, loadSession, navigationBlocked, openTask)
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.State.Scroll exposing (..)
import Main.Types exposing (..)
import Main.View.Session exposing (..)
import Sessions exposing (mergePolledSessions, mergeRows, syncSummary)
import Task

pollSessions : Model -> ( Model, Cmd Msg )
pollSessions model =
    if model.pollSkip > 0 then
        ( { model | pollSkip = model.pollSkip - 1 }, Cmd.none )

    else if sessionsLoading model.sessionsStatus || model.pollInFlight then
        ( model, Cmd.none )

    else
        let
            requestId =
                model.pollRequest + 1
        in
        ( { model | pollRequest = requestId, pollInFlight = True }
        , Api.fetchSessions Nothing (GotPollSessions requestId)
        )


pollDetail : Model -> ( Model, Cmd Msg )
pollDetail model =
    if model.detailPollSkip > 0 then
        ( { model | detailPollSkip = model.detailPollSkip - 1 }, Cmd.none )

    else
        case model.status of
            Loaded detail ->
                if model.refreshing || model.cancelStatus == CancelPending || resumePending model detail.session.taskId || instructionPending model detail.session.taskId then
                    ( model, Cmd.none )

                else
                    startRefresh model detail.session.taskId

            _ ->
                ( model, Cmd.none )


pollLogs : Model -> ( Model, Cmd Msg )
pollLogs model =
    if model.logsPollSkip > 0 then
        ( { model | logsPollSkip = model.logsPollSkip - 1 }, Cmd.none )

    else
        case model.status of
            Loaded detail ->
                if
                    model.logsTaskId
                        == Just detail.session.taskId
                        && logsPollable model.logsStatus
                        && model.logsAutoRemaining
                        == 0
                then
                    loadLogs model detail.session.taskId (Just model.logCursor) True

                else
                    ( model, Cmd.none )

            _ ->
                ( model, Cmd.none )


applyPollPage : Model -> Api.SessionsPage -> ( Model, Cmd Msg )
applyPollPage model page =
    let
        currentIds =
            Dict.fromList (List.map (\row -> ( row.taskId, () )) model.sessions)

        emptyPage =
            List.isEmpty page.items

        disjoint =
            not emptyPage
                && not (List.isEmpty model.sessions)
                && not (List.any (\row -> Dict.get row.taskId currentIds /= Nothing) page.items)

        replaceList =
            emptyPage || disjoint || page.nextCursor == Nothing

        staleIds =
            if replaceList then
                []

            else
                staleUnfinishedTaskIds model.sessions page.items
    in
    ( { model
        | sessions =
            if replaceList then
                mergeRows model.sessions page.items

            else
                mergePolledSessions model.sessions page.items
        , sessionsStatus = SessionsReady
        , unfinishedCount = page.unfinishedCount
        , nextCursor =
            if List.isEmpty model.sessions || replaceList then
                page.nextCursor

            else
                model.nextCursor
        , pollInFlight = False
        , pollFailures = 0
        , pollSkip = 0
      }
    , Cmd.batch
        (List.map
            (\taskId -> Api.fetchSession taskId (GotPolledSummary taskId))
            staleIds
        )
    )


applySessionsPage : Model -> Bool -> Api.SessionsPage -> ( Model, Cmd Msg )
applySessionsPage model append page =
    let
        items =
            if append then
                model.sessions ++ page.items

            else
                page.items

        merged =
            case model.status of
                Loaded detail ->
                    syncSummary detail (mergeRows model.sessions items)

                _ ->
                    mergeRows model.sessions items
    in
    ( { model
        | sessions = merged
        , nextCursor = page.nextCursor
        , unfinishedCount = page.unfinishedCount
        , sessionsStatus = SessionsReady
      }
    , Cmd.none
    )


update : Msg -> Model -> Maybe ( Model, Cmd Msg )
update msg model =
    case msg of
        Load ->
            Just <|
                if navigationBlocked model then
                    ( model, Cmd.none )

                else
                    let
                        taskId =
                            String.trim model.input
                    in
                    if not (Api.isValidTaskId taskId) then
                        ( invalidTaskIdModel model taskId, Cmd.none )

                    else
                        let
                            ( loaded, command ) =
                                openTask { model | createStatus = CreateIdle } taskId
                        in
                        ( loaded, Cmd.batch [ selectionFocus model, command ] )

        GotSession requestId taskId result ->
            Just <|
                case model.status of
                    Loading loadingId activeRequest ->
                        if activeRequest == requestId && loadingId == taskId then
                            applyGotSession model taskId result

                        else
                            ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        RefreshSessions ->
            Just <|
                let
                    requestId =
                        model.sessionsRequest + 1
                in
                ( { model
                    | sessionsStatus = SessionsLoading False
                    , sessionsRequest = requestId
                    , pollRequest = model.pollRequest + 1
                    , pollInFlight = False
                    , pollFailures = 0
                    , pollSkip = 0
                  }
                , Api.fetchSessions Nothing (GotSessions requestId False)
                )

        LoadMoreSessions ->
            Just <|
                if sessionsLoading model.sessionsStatus then
                    ( model, Cmd.none )

                else
                    case model.nextCursor of
                        Nothing ->
                            ( model, Cmd.none )

                        Just cursor ->
                            let
                                requestId =
                                    model.sessionsRequest + 1
                            in
                            ( { model
                                | sessionsStatus = SessionsLoading True
                                , sessionsRequest = requestId
                                , pollRequest = model.pollRequest + 1
                                , pollInFlight = False
                                , pollFailures = 0
                                , pollSkip = 0
                              }
                            , Api.fetchSessions (Just cursor) (GotSessions requestId True)
                            )

        GotSessions requestId append result ->
            Just <|
                if requestId /= model.sessionsRequest then
                    ( model, Cmd.none )

                else
                    case result of
                        Ok page ->
                            applySessionsPage model append page

                        Err error ->
                            ( { model | sessionsStatus = SessionsFailed error }, Cmd.none )

        GotPollSessions requestId result ->
            Just <|
                if requestId /= model.pollRequest then
                    ( model, Cmd.none )

                else
                    case result of
                        Ok page ->
                            applyPollPage model page

                        Err _ ->
                            ( recordListPollFailure { model | pollInFlight = False }, Cmd.none )

        VisibilityChanged visibility ->
            case visibility of
                Browser.Events.Visible ->
                    update
                        Poll
                        { model
                            | pageVisible = True
                            , pollFailures = 0
                            , pollSkip = 0
                            , detailPollFailures = 0
                            , detailPollSkip = 0
                            , logsPollFailures = 0
                            , logsPollSkip = 0
                        }

                Browser.Events.Hidden ->
                    Just ( { model | pageVisible = False }, Cmd.none )

        Poll ->
            Just <|
                if not model.pageVisible then
                    ( model, Cmd.none )

                else
                    let
                        ( withSessions, sessionsCommand ) =
                            pollSessions model

                        ( withDetail, detailCommand ) =
                            pollDetail withSessions

                        ( withLogs, logsCommand ) =
                            pollLogs withDetail
                    in
                    ( withLogs, Cmd.batch [ sessionsCommand, detailCommand, logsCommand ] )

        GotPolledSummary taskId result ->
            Just <|
                case result of
                    Ok detail ->
                        ( { model | sessions = syncSummary detail model.sessions }, Cmd.none )

                    Err _ ->
                        ( model, Cmd.none )

        RefreshSession ->
            Just <|
                case model.status of
                    Loaded detail ->
                        if model.refreshing || model.cancelStatus == CancelPending || resumePending model detail.session.taskId || instructionPending model detail.session.taskId then
                            ( model, Cmd.none )

                        else
                            startRefresh model detail.session.taskId

                    _ ->
                        ( model, Cmd.none )

        GotRefresh requestId taskId result ->
            Just <|
                if requestId /= model.refreshRequest then
                    ( model, Cmd.none )

                else
                    applyRefreshResult model taskId result

        SelectSession taskId ->
            Just <|
                if model.createStatus == CreatePending then
                    ( model, Cmd.none )

                else
                    if fileDirty model then
                        ( model, Cmd.none )

                    else
                        let
                            ( loaded, command ) =
                                openTask { model | input = taskId, createStatus = CreateIdle } taskId
                        in
                        ( loaded, Cmd.batch [ selectionFocus model, command ] )

        _ ->
            Nothing




applyRefreshResult : Model -> String -> Result Api.Error Api.SessionDetail -> ( Model, Cmd Msg )
applyRefreshResult model taskId result =
    case model.status of
        Loaded detail ->
            if detail.session.taskId /= taskId then
                ( { model | refreshing = False }, Cmd.none )

            else
                applyRefreshForTask model taskId detail result

        _ ->
            ( { model | refreshing = False }, Cmd.none )


applyRefreshForTask : Model -> String -> Api.SessionDetail -> Result Api.Error Api.SessionDetail -> ( Model, Cmd Msg )
applyRefreshForTask model taskId detail result =
    case result of
        Ok refreshed ->
            applyRefreshedDetail model taskId detail refreshed

        Err error ->
            ( recordDetailPollFailure
                { model
                    | refreshing = False
                    , refreshError = Just error
                }
            , Cmd.none
            )


applyRefreshedDetail : Model -> String -> Api.SessionDetail -> Api.SessionDetail -> ( Model, Cmd Msg )
applyRefreshedDetail model taskId detail refreshed =
    let
        retainedDetail =
            if refreshed == detail then
                detail

            else
                refreshed

        resetCancel =
            currentAttemptId detail /= currentAttemptId retainedDetail

        becameTerminal =
            not (resumable detail.session.state) && resumable retainedDetail.session.state

        base =
            { model
                | status = Loaded retainedDetail
                , resumeStatuses =
                    Dict.update taskId (Maybe.map (reconcileResume retainedDetail)) model.resumeStatuses
                , instructionStatus =
                    reconcileInstruction retainedDetail model.instructionStatus
                , refreshing = False
                , refreshError = Nothing
                , detailPollFailures = 0
                , detailPollSkip = 0
                , sessions = syncSummary retainedDetail model.sessions
            }

        afterReset =
            if resetCancel then
                resetAttemptScopedState base

            else
                base

        updatedModel =
            if becameTerminal then
                { afterReset | forceLogScroll = True }

            else
                afterReset
    in
    if becameTerminal then
        requestConversationScroll ScrollForce False updatedModel

    else
        ( updatedModel, Cmd.none )


applyGotSession : Model -> String -> Result Api.Error Api.SessionDetail -> ( Model, Cmd Msg )
applyGotSession model taskId result =
    let
        loadedModel =
            { model
                | status =
                    case result of
                        Ok detail ->
                            Loaded detail

                        Err error ->
                            Failed error
                , sessions =
                    case result of
                        Ok detail ->
                            syncSummary detail model.sessions

                        Err _ ->
                            model.sessions
                , resumeStatuses =
                    case result of
                        Ok detail ->
                            Dict.update taskId (Maybe.map (reconcileResume detail)) model.resumeStatuses

                        Err _ ->
                            model.resumeStatuses
                , forceLogScroll = False
              }

        ( nextModel, scrollCommand ) =
            case result of
                Ok _ ->
                    requestConversationScroll ScrollForce False loadedModel

                Err _ ->
                    ( loadedModel, Cmd.none )

        focusCommand =
            case result of
                Ok _ ->
                    if shouldFocusTaskDetail model then
                        focusTaskDetail

                    else
                        Cmd.none

                Err _ ->
                    if shouldFocusTaskDetail model then
                        focusTaskError

                    else
                        Cmd.none
    in
    ( nextModel, Cmd.batch [ focusCommand, scrollCommand ] )
