module Chat exposing (ChatBuild, ChatEntry(..), ChatItem, ChatLogEvent(..), ChatToolEntry, ConversationItem(..), addChatEntry, applyToolResults, attemptBoundaries, attemptStartTimestamp, chatAttemptNumber, chatEntries, chatLogEventDecoder, chatTextPartDecoder, conversationAttempt, conversationItems, conversationSortKey, decodeChatLogEvent, firstLine, toolEndDecoder, toolResultDecoder, toolStartDecoder, toolSummary, resumePromptText, truncateChat)

import Api
import Dict
import Json.Decode as Decode
import Json.Encode as Encode
import TimeFormat exposing (normalizeSortTimestamp)


type ChatEntry
    = ChatAssistant String
    | ChatTool ChatToolEntry
    | ChatEvent String


type ConversationItem
    = ConversationUser Int String String
    | ConversationResume Int String
    | ConversationChat ChatItem
    | ConversationRun Int Api.Attempt Bool


type alias ChatItem =
    { chatTimestamp : String
    , chatSeq : Int
    , chatEntry : ChatEntry
    }


type alias ChatToolEntry =
    { toolId : String
    , toolName : String
    , toolDetail : String
    , toolResult : Maybe String
    , toolIsError : Bool
    }


type ChatLogEvent
    = ChatLogAssistant String
    | ChatLogToolStart String String String
    | ChatLogToolEnd String String Bool String


type alias ChatBuild =
    { items : List ChatItem
    , toolResults : Dict.Dict String ( String, Bool, String )
    }


maxChatLogEntries : Int
maxChatLogEntries =
    5000


recentLogs : List Api.LogEntry -> List Api.LogEntry
recentLogs logs =
    let
        count =
            List.length logs
    in
    if count <= maxChatLogEntries then
        logs

    else
        List.drop (count - maxChatLogEntries) logs


chatEntries : List Api.LogEntry -> List ChatItem
chatEntries logs =
    let
        built =
            List.foldl addChatEntry { items = [], toolResults = Dict.empty } (recentLogs logs)
    in
    List.map (applyToolResults built.toolResults) (List.reverse built.items)


addChatEntry : Api.LogEntry -> ChatBuild -> ChatBuild
addChatEntry entry build =
    let
        item value =
            { chatTimestamp = entry.ts
            , chatSeq = entry.seq
            , chatEntry = value
            }
    in
    if entry.stream == "stderr" || entry.level == "error" then
        { build | items = item (ChatEvent (truncateChat 2000 entry.message)) :: build.items }

    else
        case decodeChatLogEvent entry.message of
            Just (ChatLogAssistant text) ->
                { build | items = item (ChatAssistant (truncateChat 20000 text)) :: build.items }

            Just (ChatLogToolStart toolId toolName detail) ->
                { build
                    | items =
                        item
                            (ChatTool
                                { toolId = toolId
                                , toolName = toolName
                                , toolDetail = detail
                                , toolResult = Nothing
                                , toolIsError = False
                                }
                            )
                            :: build.items
                }

            Just (ChatLogToolEnd toolId toolName isError result) ->
                { build
                    | toolResults =
                        Dict.insert toolId ( toolName, isError, truncateChat 6000 result ) build.toolResults
                }

            Nothing ->
                build


applyToolResults : Dict.Dict String ( String, Bool, String ) -> ChatItem -> ChatItem
applyToolResults results item =
    case item.chatEntry of
        ChatTool tool ->
            case Dict.get tool.toolId results of
                Just ( toolName, isError, result ) ->
                    { item
                        | chatEntry =
                            ChatTool
                                { tool
                                    | toolName =
                                        if tool.toolName == "" then
                                            toolName

                                        else
                                            tool.toolName
                                    , toolResult = Just result
                                    , toolIsError = isError
                                }
                    }

                Nothing ->
                    item

        _ ->
            item


decodeChatLogEvent : String -> Maybe ChatLogEvent
decodeChatLogEvent raw =
    Decode.decodeString chatLogEventDecoder raw
        |> Result.toMaybe


chatLogEventDecoder : Decode.Decoder ChatLogEvent
chatLogEventDecoder =
    Decode.oneOf
        [ assistantMessageDecoder
        , toolStartDecoder
        , toolEndDecoder
        ]


assistantMessageDecoder : Decode.Decoder ChatLogEvent
assistantMessageDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "message_end" then
                    Decode.field "message"
                        (Decode.map2 Tuple.pair
                            (Decode.field "role" Decode.string)
                            (Decode.field "content" (Decode.list (Decode.maybe chatTextPartDecoder)))
                        )
                        |> Decode.andThen
                            (\( role, parts ) ->
                                let
                                    text =
                                        String.join "\n" (List.filterMap identity parts)
                                in
                                if role == "assistant" && text /= "" then
                                    Decode.succeed (ChatLogAssistant text)

                                else
                                    Decode.fail "not an assistant text message"
                            )

                else
                    Decode.fail "not a message end"
            )


chatTextPartDecoder : Decode.Decoder String
chatTextPartDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "text" then
                    Decode.field "text" Decode.string

                else
                    Decode.fail "not a text part"
            )


toolStartDecoder : Decode.Decoder ChatLogEvent
toolStartDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "tool_execution_start" then
                    Decode.map3
                        (\toolId toolName args -> ChatLogToolStart toolId toolName (toolSummary toolName args))
                        (Decode.field "toolCallId" Decode.string)
                        (Decode.field "toolName" Decode.string)
                        (Decode.field "args" Decode.value)

                else
                    Decode.fail "not a tool start"
            )


toolEndDecoder : Decode.Decoder ChatLogEvent
toolEndDecoder =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "tool_execution_end" then
                    Decode.map4
                        (\toolId toolName isError result -> ChatLogToolEnd toolId toolName isError result)
                        (Decode.field "toolCallId" Decode.string)
                        (Decode.field "toolName" Decode.string)
                        (Decode.field "isError" Decode.bool)
                        (Decode.field "result" toolResultDecoder)

                else
                    Decode.fail "not a tool end"
            )


toolResultDecoder : Decode.Decoder String
toolResultDecoder =
    let
        structured =
            Decode.field "structuredContent" (Decode.field "output" Decode.string)
    in
    Decode.oneOf
        [ Decode.field "content" (Decode.list (Decode.maybe chatTextPartDecoder))
            |> Decode.map (String.join "\n" << List.filterMap identity)
            |> Decode.andThen
                (\contentText ->
                    if String.trim contentText == "" then
                        structured

                    else
                        Decode.succeed contentText
                )
        , structured
        , Decode.succeed ""
        ]


toolSummary : String -> Decode.Value -> String
toolSummary toolName args =
    case Decode.decodeValue (Decode.field "command" Decode.string) args of
        Ok command ->
            truncateChat 220 (firstLine command)

        Err _ ->
            truncateChat 220 (Encode.encode 0 args)


firstLine : String -> String
firstLine text =
    String.split "\n" text
        |> List.head
        |> Maybe.withDefault text


truncateChat : Int -> String -> String
truncateChat limit text =
    if String.length text > limit then
        String.left limit text ++ "…"

    else
        text


conversationItems : Api.SessionDetail -> List Api.LogEntry -> List ConversationItem
conversationItems detail logs =
    let
        boundaries =
            attemptBoundaries detail

        chat =
            List.map ConversationChat (chatEntries logs)

        attempts =
            List.indexedMap (conversationAttempt detail boundaries) detail.attempts
                |> List.concat

        keyed =
            List.map (\item -> ( conversationSortKey boundaries item, item )) (chat ++ attempts)
    in
    List.map Tuple.second (List.sortBy Tuple.first keyed)


attemptBoundaries : Api.SessionDetail -> List ( Int, String )
attemptBoundaries detail =
    List.indexedMap
        (\index attempt ->
            ( index + 1
            , normalizeSortTimestamp (attemptStartTimestamp detail index attempt)
            )
        )
        detail.attempts


conversationSortKey : List ( Int, String ) -> ConversationItem -> ( String, Int, Int )
conversationSortKey boundaries item =
    case item of
        ConversationChat chatItem ->
            ( normalizeSortTimestamp chatItem.chatTimestamp
            , chatAttemptNumber boundaries chatItem.chatTimestamp * 4 + 1
            , chatItem.chatSeq
            )

        ConversationUser number timestamp _ ->
            ( normalizeSortTimestamp timestamp, number * 4, 0 )

        ConversationResume number timestamp ->
            ( normalizeSortTimestamp timestamp, number * 4, 0 )

        ConversationRun number attempt _ ->
            ( normalizeSortTimestamp (Maybe.withDefault "9999-12-31T23:59:59Z" attempt.finishedAt), number * 4 + 2, 0 )


chatAttemptNumber : List ( Int, String ) -> String -> Int
chatAttemptNumber boundaries timestamp =
    let
        normalized =
            normalizeSortTimestamp timestamp
    in
    List.foldl
        (\(number, startTs) best ->
            if startTs <= normalized && number > best then
                number

            else
                best
        )
        0
        boundaries


attemptStartTimestamp : Api.SessionDetail -> Int -> Api.Attempt -> String
attemptStartTimestamp detail index attempt =
    if index == 0 then
        detail.session.createdAt

    else
        case attempt.startedAt of
            Just timestamp ->
                timestamp

            Nothing ->
                detail.attempts
                    |> List.take index
                    |> List.reverse
                    |> List.filterMap
                        (\previous ->
                            case previous.finishedAt of
                                Just timestamp ->
                                    Just timestamp

                                Nothing ->
                                    previous.startedAt
                        )
                    |> List.head
                    |> Maybe.withDefault detail.session.createdAt


conversationAttempt : Api.SessionDetail -> List ( Int, String ) -> Int -> Api.Attempt -> List ConversationItem
conversationAttempt detail boundaries index attempt =
    let
        number =
            index + 1

        promptTs =
            case List.head (List.drop index boundaries) of
                Just ( _, timestamp ) ->
                    timestamp

                Nothing ->
                    detail.session.createdAt

        promptText =
            if index == 0 then
                detail.session.prompt

            else
                Maybe.withDefault "Instruction not recorded" attempt.prompt

        isResume =
            attempt.prompt == Just resumePromptText

        userItems =
            if isResume then
                [ ConversationResume number promptTs ]

            else
                [ ConversationUser number promptTs promptText ]
    in
    userItems
        ++ [ ConversationRun number attempt (index == List.length detail.attempts - 1) ]
resumePromptText : String
resumePromptText =
    "Continue the previous task from where it stopped."
