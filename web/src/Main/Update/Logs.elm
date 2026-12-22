module Main.Update.Logs exposing (update)

import Api
import Main.State exposing (..)
import Main.State.File exposing (..)
import Main.State.Logs exposing (..)
import Main.State.Session exposing (..)
import Main.State.Scroll exposing (..)
import Main.Types exposing (..)
import Task

applyLogsPage : Model -> Bool -> Api.LogsPage -> ( Model, Cmd Msg )
applyLogsPage model append page =
    let
        updated =
            { model
                | logs =
                    if append then
                        mergeLogs model.logs page.entries

                    else if List.isEmpty page.entries then
                        model.logs

                    else
                        trimLogs page.entries
                , logCursor = page.nextCursor
                , logsStatus = LogsReady
                , logsPollFailures = 0
                , logsPollSkip = 0
                , logsAutoRemaining =
                    if page.entries == [] || page.nextCursor == model.logCursor then
                        0

                    else
                        model.logsAutoRemaining
            }

        consumeForceScroll =
            updated.forceLogScroll && not (List.isEmpty page.entries)

        finalModel =
            if consumeForceScroll then
                { updated | forceLogScroll = False }

            else
                updated

        scrollMode =
            if not append || consumeForceScroll then
                ScrollForce

            else
                ScrollFollow

        ( scrolledModel, scrollCommand ) =
            if List.isEmpty page.entries then
                ( finalModel, Cmd.none )

            else
                requestConversationScroll scrollMode (finalModel.logsAutoRemaining > 0) finalModel
    in
    ( scrolledModel, scrollCommand )


update : Msg -> Model -> Maybe ( Model, Cmd Msg )
update msg model =
    case msg of
        LoadLogs ->
            Just <|
                case model.status of
                    Loaded detail ->
                        loadLogs { model | logsAutoRemaining = 0 } detail.session.taskId Nothing False

                    _ ->
                        ( model, Cmd.none )

        LoadNewerLogs ->
            Just <|
                case nextLogsRequest model of
                    Just ( taskId, since ) ->
                        loadLogs model taskId since True

                    Nothing ->
                        ( model, Cmd.none )

        GotLogs requestId taskId append result ->
            Just <|
                if requestId /= model.logsRequest || model.logsTaskId /= Just taskId then
                    ( model, Cmd.none )

                else
                    case result of
                        Ok page ->
                            applyLogsPage model append page

                        Err error ->
                            ( recordLogsPollFailure
                                { model | logsStatus = LogsFailed error, logsAutoRemaining = 0 }
                            , Cmd.none
                            )

        GotConversationScroll request result ->
            Just <|
                if request.requestId /= model.conversationScrollRequest || request.taskId /= model.logsTaskId then
                    ( model, Cmd.none )

                else
                    let
                        withMeasurement =
                            case result of
                                Ok measurement ->
                                    { model
                                        | conversationScrollTarget = Just measurement.target
                                        , conversationSceneHeight = measurement.sceneHeight
                                        , conversationFollowing = measurement.following
                                        , conversationScrollContinueLogs = False
                                    }

                                Err _ ->
                                    { model | conversationScrollContinueLogs = False }
                    in
                    if request.continueLogs && withMeasurement.logsStatus == LogsReady && withMeasurement.logsAutoRemaining > 0 then
                        case withMeasurement.logsTaskId of
                            Just taskId ->
                                loadLogs
                                    { withMeasurement | logsAutoRemaining = withMeasurement.logsAutoRemaining - 1 }
                                    taskId
                                    (Just withMeasurement.logCursor)
                                    True

                            Nothing ->
                                ( withMeasurement, Cmd.none )

                    else
                        ( withMeasurement, Cmd.none )

        GotConversationScrollObserved observationId result ->
            Just <|
                if observationId /= model.conversationScrollObservation || model.logsTaskId == Nothing then
                    ( model, Cmd.none )

                else
                    case result of
                        Ok measurement ->
                            ( { model
                                | conversationScrollTarget = Just measurement.target
                                , conversationSceneHeight = measurement.sceneHeight
                                , conversationFollowing = measurement.following
                              }
                            , Cmd.none
                            )

                        Err _ ->
                            ( model, Cmd.none )

        ConversationScrolled ->
            Just <|
                if model.logsTaskId == Nothing then
                    ( model, Cmd.none )

                else
                    let
                        observationId =
                            model.conversationScrollObservation + 1
                    in
                    ( { model | conversationScrollObservation = observationId }
                    , observeConversationScroll observationId
                    )

        ConversationLayoutChanged ->
            Just <|
                if model.logsTaskId == Nothing then
                    ( model, Cmd.none )

                else
                    requestConversationScroll ScrollLayoutChange False model

        _ ->
            Nothing


