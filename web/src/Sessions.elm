module Sessions exposing (compareSessions, isNewer, mergePolledSessions, mergeRows, sortSessions, staleUnfinishedTaskIds, syncSummary, unfinishedState, unfinishedTaskCount)

import Api
import Dict
import TimeFormat exposing (normalizeSortTimestamp, normalizeTimestamp)


unfinishedTaskCount : List Api.SessionSummary -> Int
unfinishedTaskCount sessions =
    List.length (List.filter (\session -> unfinishedState session.state) sessions)


unfinishedState : String -> Bool
unfinishedState state =
    state == "queued" || state == "starting" || state == "running" || state == "cancelling"


sortSessions : List Api.SessionSummary -> List Api.SessionSummary
sortSessions sessions =
    List.sortWith compareSessions sessions


compareSessions : Api.SessionSummary -> Api.SessionSummary -> Order
compareSessions left right =
    case ( unfinishedState left.state, unfinishedState right.state ) of
        ( True, False ) ->
            LT

        ( False, True ) ->
            GT

        _ ->
            case compare (normalizeSortTimestamp right.updatedAt) (normalizeSortTimestamp left.updatedAt) of
                EQ ->
                    compare right.taskId left.taskId

                order ->
                    order


mergePolledSessions : List Api.SessionSummary -> List Api.SessionSummary -> List Api.SessionSummary
mergePolledSessions current pageItems =
    let
        currentById =
            Dict.fromList (List.map (\row -> ( row.taskId, row )) current)

        pageIds =
            Dict.fromList (List.map (\row -> ( row.taskId, () )) pageItems)

        mergedPage =
            List.map
                (\row ->
                    case Dict.get row.taskId currentById of
                        Just existing ->
                            if isNewer row.updatedAt existing.updatedAt then
                                row

                            else
                                existing

                        Nothing ->
                            row
                )
                pageItems

        rest =
            List.filter (\row -> Dict.get row.taskId pageIds == Nothing) current
    in
    mergedPage ++ rest


staleUnfinishedTaskIds : List Api.SessionSummary -> List Api.SessionSummary -> List String
staleUnfinishedTaskIds current pageItems =
    let
        pageIds =
            Dict.fromList (List.map (\row -> ( row.taskId, () )) pageItems)
    in
    List.filterMap
        (\row ->
            if unfinishedState row.state && Dict.get row.taskId pageIds == Nothing then
                Just row.taskId

            else
                Nothing
        )
        current


mergeRows : List Api.SessionSummary -> List Api.SessionSummary -> List Api.SessionSummary
mergeRows current items =
    let
        byTask =
            List.foldl
                (\row index ->
                    case Dict.get row.taskId index of
                        Just existing ->
                            if isNewer row.updatedAt existing.updatedAt then
                                Dict.insert row.taskId row index

                            else
                                index

                        Nothing ->
                            Dict.insert row.taskId row index
                )
                Dict.empty
                (current ++ items)

        addUnique row (seen, acc) =
            if Dict.member row.taskId seen then
                ( seen, acc )

            else
                ( Dict.insert row.taskId () seen
                , Maybe.withDefault row (Dict.get row.taskId byTask) :: acc
                )
    in
    List.reverse (Tuple.second (List.foldl addUnique ( Dict.empty, [] ) items))


syncSummary : Api.SessionDetail -> List Api.SessionSummary -> List Api.SessionSummary
syncSummary detail =
    List.map
        (\summary ->
            if summary.taskId == detail.session.taskId && not (isNewer summary.updatedAt detail.session.updatedAt) then
                { summary
                    | state = detail.session.state
                    , updatedAt = detail.session.updatedAt
                }

            else
                summary
        )


isNewer : String -> String -> Bool
isNewer candidate baseline =
    case ( normalizeTimestamp candidate, normalizeTimestamp baseline ) of
        ( Just candidateValue, Just baselineValue ) ->
            candidateValue > baselineValue

        _ ->
            False
