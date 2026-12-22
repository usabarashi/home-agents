module Main.View.Attachments exposing (..)

import Api
import Browser.Dom
import Html exposing (Html, a, article, aside, button, details, div, h1, h2, h3, header, img, input, label, li, main_, nav, p, section, span, strong, summary, text, textarea, ul)
import Html.Attributes exposing (alt, attribute, autocomplete, autofocus, class, disabled, for, href, id, placeholder, rows, spellcheck, src, type_, value)
import Html.Events exposing (on, onClick, onInput, preventDefaultOn, stopPropagationOn)
import Json.Decode as Decode
import Main.Types exposing (..)
import Task


closeAttachmentPreview : Model -> ( Model, Cmd Msg )
closeAttachmentPreview model =
    let
        focusCommand =
            case model.attachmentPreviewReturnFocus of
                Just focusId ->
                    Browser.Dom.focus focusId |> Task.attempt (\_ -> NoOp)

                Nothing ->
                    Cmd.none
    in
    ( { model | attachmentPreview = Nothing, attachmentPreviewReturnFocus = Nothing }, focusCommand )


viewAttachmentPreviewModal : Maybe AttachmentPreview -> Html Msg
viewAttachmentPreviewModal maybePreview =
    case maybePreview of
        Nothing ->
            text ""

        Just preview ->
            div
                [ class "attachment-modal-backdrop"
                , onClick CloseAttachmentPreview
                , attribute "role" "dialog"
                , attribute "aria-modal" "true"
                , attribute "aria-label" preview.name
                ]
                [ div
                    [ class "attachment-modal-content"
                    , stopPropagationOn "click" (Decode.succeed ( NoOp, True ))
                    ]
                    [ button
                        [ id "attachment-modal-close"
                        , type_ "button"
                        , class "attachment-modal-close"
                        , onClick CloseAttachmentPreview
                        , attribute "aria-label" "Close image preview"
                        ]
                        [ text "×" ]
                    , img [ src preview.url, alt preview.name, class "attachment-modal-image" ] []
                    ]
                ]


maxAttachments : Int
maxAttachments =
    4


maxAttachmentTotalBytes : Int
maxAttachmentTotalBytes =
    8 * 1024 * 1024


attachmentDecodedBytes : Api.AttachmentUpload -> Int
attachmentDecodedBytes attachment =
    let
        data =
            attachment.data

        padding =
            if String.endsWith "==" data then
                2

            else if String.endsWith "=" data then
                1

            else
                0
    in
    (String.length data * 3 // 4) - padding


type alias AttachmentSelection =
    { target : String
    , taskId : Maybe String
    , requestId : Maybe Int
    , attachments : List Api.AttachmentUpload
    , error : Maybe String
    }


attachmentSelectionDecoder : Decode.Decoder AttachmentSelection
attachmentSelectionDecoder =
    Decode.map5 AttachmentSelection
        (Decode.field "target" Decode.string)
        (Decode.maybe (Decode.field "taskId" Decode.string))
        (Decode.maybe (Decode.field "requestId" Decode.int))
        (Decode.field "attachments"
            (Decode.list
                (Decode.map3
                    (\name mediaType data -> { name = name, mediaType = mediaType, data = data })
                    (Decode.maybe (Decode.field "name" Decode.string))
                    (Decode.field "media_type" Decode.string)
                    (Decode.field "data" Decode.string)
                )
            )
        )
        (Decode.maybe (Decode.field "error" Decode.string))


removeAt : Int -> List a -> List a
removeAt index items =
    List.take index items ++ List.drop (index + 1) items


attachmentDisplayName : Api.AttachmentUpload -> String
attachmentDisplayName attachment =
    Maybe.withDefault "image" attachment.name ++ " (" ++ attachment.mediaType ++ ")"


type alias AttachmentPending =
    { target : String
    , taskId : Maybe String
    , requestId : Maybe Int
    , pending : Bool
    }


attachmentPendingDecoder : Decode.Decoder AttachmentPending
attachmentPendingDecoder =
    Decode.map4 AttachmentPending
        (Decode.field "target" Decode.string)
        (Decode.maybe (Decode.field "taskId" Decode.string))
        (Decode.maybe (Decode.field "requestId" Decode.int))
        (Decode.field "pending" Decode.bool)


viewAttachmentChips : (Int -> Msg) -> List Api.AttachmentUpload -> Html Msg
viewAttachmentChips removeMsg attachments =
    if List.isEmpty attachments then
        text ""

    else
        ul [ class "attachment-chips" ]
            (List.indexedMap
                (\index attachment ->
                    li [ class "attachment-chip" ]
                        [ img
                            [ src ("data:" ++ attachment.mediaType ++ ";base64," ++ attachment.data)
                            , alt (Maybe.withDefault "attachment preview" attachment.name)
                            , class "attachment-chip-preview"
                            ]
                            []
                        , span [] [ text (attachmentDisplayName attachment) ]
                        , button [ type_ "button", class "secondary", onClick (removeMsg index), attribute "aria-label" "Remove attachment" ] [ text "×" ]
                        ]
                )
                attachments
            )


viewAttachmentThumbnail : String -> Api.Attachment -> Html Msg
viewAttachmentThumbnail taskId attachment =
    button
        [ id ("attachment-thumbnail-" ++ taskId ++ "-" ++ attachment.id)
        , type_ "button"
        , class "attachment-thumbnail"
        , onClick (OpenAttachmentPreview (Api.attachmentUrl taskId attachment.id) (Maybe.withDefault "attachment" attachment.name) ("attachment-thumbnail-" ++ taskId ++ "-" ++ attachment.id))
        , attribute "aria-label" ("Preview " ++ Maybe.withDefault "attachment" attachment.name)
        ]
        [ img [ src (Api.attachmentUrl taskId attachment.id), alt (Maybe.withDefault "attachment" attachment.name), attribute "loading" "lazy", attribute "decoding" "async" ] [] ]


viewUserAttachments : Api.SessionDetail -> Api.Attempt -> List (Html Msg)
viewUserAttachments detail attempt =
    if List.isEmpty attempt.attachments then
        []

    else
        [ div [ class "run-attachments message-attachments" ]
            (List.map (viewAttachmentThumbnail detail.session.taskId) attempt.attachments)
        ]

