module Main.State.Scroll exposing (..)

import Browser.Dom
import Main.Types exposing (..)
import Task


requestConversationScroll : ScrollMode -> Bool -> Model -> ( Model, Cmd Msg )
requestConversationScroll mode continueLogs model =
    let
        pendingContinue =
            model.conversationScrollContinueLogs || continueLogs

        request =
            { requestId = model.conversationScrollRequest + 1
            , taskId = model.logsTaskId
            , continueLogs = pendingContinue
            }
    in
    ( { model
        | conversationScrollRequest = request.requestId
        , conversationScrollContinueLogs = pendingContinue
      }
    , scrollConversation mode request model.conversationScrollTarget model.conversationFollowing model.conversationSceneHeight
    )


scrollConversation : ScrollMode -> ScrollRequest -> Maybe ScrollTarget -> Bool -> Float -> Cmd Msg
scrollConversation mode request previousTarget previousFollowing previousSceneHeight =
    Browser.Dom.getViewportOf "conversation-scroll"
        |> Task.andThen
            (\info ->
                if info.scene.height > info.viewport.height + 1 then
                    scrollElement mode request previousTarget previousFollowing previousSceneHeight info

                else
                    Browser.Dom.getViewport
                        |> Task.andThen (\windowInfo ->
                            scrollWindow mode request previousTarget previousFollowing previousSceneHeight windowInfo
                        )
            )
        |> Task.attempt (GotConversationScroll request)


scrollElement : ScrollMode -> ScrollRequest -> Maybe ScrollTarget -> Bool -> Float -> Browser.Dom.Viewport -> Task.Task Browser.Dom.Error ScrollMeasurement
scrollElement mode request previousTarget previousFollowing previousSceneHeight info =
    let
        follow =
            shouldFollowScroll mode previousTarget previousFollowing ElementScroll previousSceneHeight info
    in
    (if follow then
        Browser.Dom.setViewportOf "conversation-scroll" 0 info.scene.height

     else
        Task.succeed ()
    )
        |> Task.map (\_ -> { target = ElementScroll, sceneHeight = info.scene.height, following = follow })


scrollWindow : ScrollMode -> ScrollRequest -> Maybe ScrollTarget -> Bool -> Float -> Browser.Dom.Viewport -> Task.Task Browser.Dom.Error ScrollMeasurement
scrollWindow mode request previousTarget previousFollowing previousSceneHeight windowInfo =
    let
        follow =
            shouldFollowScroll mode previousTarget previousFollowing WindowScroll previousSceneHeight windowInfo
    in
    (if follow then
        Browser.Dom.setViewport 0 windowInfo.scene.height

     else
        Task.succeed ()
    )
        |> Task.map (\_ -> { target = WindowScroll, sceneHeight = windowInfo.scene.height, following = follow })


observeConversationScroll : Int -> Cmd Msg
observeConversationScroll observationId =
    Browser.Dom.getViewportOf "conversation-scroll"
        |> Task.andThen
            (\info ->
                if info.scene.height > info.viewport.height + 1 then
                    Task.succeed
                        { target = ElementScroll
                        , sceneHeight = info.scene.height
                        , following = nearBottomBefore info.scene.height info
                        }

                else
                    Browser.Dom.getViewport
                        |> Task.map
                            (\windowInfo ->
                                { target = WindowScroll
                                , sceneHeight = windowInfo.scene.height
                                , following = nearBottomBefore windowInfo.scene.height windowInfo
                                }
                            )
            )
        |> Task.attempt (GotConversationScrollObserved observationId)


shouldFollowScroll : ScrollMode -> Maybe ScrollTarget -> Bool -> ScrollTarget -> Float -> Browser.Dom.Viewport -> Bool
shouldFollowScroll mode previousTarget previousFollowing target previousSceneHeight info =
    mode == ScrollForce
        || (case previousTarget of
                Nothing ->
                    True

                Just previous ->
                    if previous == target then
                        nearBottomBefore (baselineFor mode previousSceneHeight info) info

                    else
                        previousFollowing
           )


baselineFor : ScrollMode -> Float -> Browser.Dom.Viewport -> Float
baselineFor mode previousSceneHeight info =
    case mode of
        ScrollLayoutChange ->
            min previousSceneHeight info.scene.height

        _ ->
            previousSceneHeight


nearBottomBefore : Float -> Browser.Dom.Viewport -> Bool
nearBottomBefore previousSceneHeight info =
    previousSceneHeight <= 0
        || info.viewport.y + info.viewport.height >= previousSceneHeight - 80
