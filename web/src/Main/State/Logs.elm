module Main.State.Logs exposing (..)

import Api
import Dict
import Main.Types exposing (..)


startRefresh : Model -> String -> ( Model, Cmd Msg )
startRefresh model taskId =
    let
        requestId =
            model.refreshRequest + 1
    in
    ( { model
        | refreshRequest = requestId
        , refreshing = True
        , refreshError = Nothing
      }
    , Api.fetchSession taskId (GotRefresh requestId taskId)
    )


nextLogsRequest : Model -> Maybe ( String, Maybe String )
nextLogsRequest model =
    case ( model.logsTaskId, model.logsStatus ) of
        ( Just taskId, LogsReady ) ->
            Just ( taskId, Just model.logCursor )

        _ ->
            Nothing


loadLogs : Model -> String -> Maybe String -> Bool -> ( Model, Cmd Msg )
loadLogs model taskId since append =
    let
        requestId =
            model.logsRequest + 1
    in
    ( { model
        | logs =
            if append then
                model.logs

            else
                []
        , logCursor =
            if append then
                model.logCursor

            else
                ""
        , logsStatus = LogsLoading append
        , logsRequest = requestId
        , logsTaskId = Just taskId
      }
    , Api.fetchLogs taskId since (GotLogs requestId taskId append)
    )


maxLogEntries : Int
maxLogEntries =
    5000


pollBackoffTicks : Int -> Int
pollBackoffTicks failures =
    min 12 ((2 ^ min 4 (max 1 failures)) - 1)


recordListPollFailure : Model -> Model
recordListPollFailure model =
    let
        nextFailures =
            min 4 (model.pollFailures + 1)
    in
    { model
        | pollFailures = nextFailures
        , pollSkip = pollBackoffTicks nextFailures
    }


recordDetailPollFailure : Model -> Model
recordDetailPollFailure model =
    let
        nextFailures =
            min 4 (model.detailPollFailures + 1)
    in
    { model
        | detailPollFailures = nextFailures
        , detailPollSkip = pollBackoffTicks nextFailures
    }


recordLogsPollFailure : Model -> Model
recordLogsPollFailure model =
    let
        nextFailures =
            min 4 (model.logsPollFailures + 1)
    in
    { model
        | logsPollFailures = nextFailures
        , logsPollSkip = pollBackoffTicks nextFailures
    }


trimLogs : List Api.LogEntry -> List Api.LogEntry
trimLogs entries =
    let
        count =
            List.length entries
    in
    if count <= maxLogEntries then
        entries

    else
        List.drop (count - maxLogEntries) entries


mergeLogs : List Api.LogEntry -> List Api.LogEntry -> List Api.LogEntry
mergeLogs existing incoming =
    if List.isEmpty incoming then
        trimLogs existing

    else
        let
            merged =
                List.foldl (\entry index -> Dict.insert entry.seq entry index) Dict.empty (existing ++ incoming)
                    |> Dict.values
                    |> trimLogs
        in
        if merged == existing then
            existing

        else
            merged


logsPollable : LogsStatus -> Bool
logsPollable status =
    case status of
        LogsReady ->
            True

        LogsFailed Api.LogCursorExpired ->
            False

        LogsFailed _ ->
            True

        _ ->
            False


logsLoading : LogsStatus -> Bool
logsLoading status =
    case status of
        LogsLoading _ ->
            True

        _ ->
            False


sessionsLoading : SessionsStatus -> Bool
sessionsLoading status =
    case status of
        SessionsLoading _ ->
            True

        _ ->
            False


