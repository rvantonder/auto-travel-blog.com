port module Main exposing (main)

import Browser
import Browser.Dom as Dom
import File exposing (File)
import File.Select as Select
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (on, onClick, preventDefaultOn)
import Html.Parser
import Html.Parser.Util
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Task


-- PORTS


port scrollToBottom : String -> Cmd msg


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }


type alias Flags =
    { width : Int
    , height : Int
    , serverUrl : String
    }


type alias Model =
    { serverUrl : String
    , files : List File
    , uploadStatus : UploadStatus
    , isDragOver : Bool
    , progressMessages : List String
    , processedPhotos : List String
    , blogResult : Maybe BlogResult
    }


type UploadStatus
    = Idle
    | Uploading
    | Processing String
    | Completed
    | Error String


type alias UploadResponse =
    { postName : String
    , photoCount : Int
    , status : String
    }


type alias BlogResult =
    { htmlContent : String
    , rawMarkdown : String
    , title : String
    , date : String
    , authors : String
    , photos : List String
    , postName : String
    }


type Msg
    = SelectFiles
    | FilesSelected (List File)
    | FileUpload (Result Http.Error UploadResponse)
    | OnSseMessage SseData
    | BlogResultLoaded (Result Http.Error BlogResult)
    | DragEnter
    | DragLeave
    | DragOver
    | Drop (List File)
    | Reset
    | ScrollComplete (Result Dom.Error ())


type alias SseData =
    { status : String
    , message : Maybe String
    , hasBlog : Maybe Bool
    , photoName : Maybe String
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    ( { serverUrl = flags.serverUrl
      , files = []
      , uploadStatus = Idle
      , isDragOver = False
      , progressMessages = []
      , processedPhotos = []
      , blogResult = Nothing
      }
    , Cmd.none
    )


scrollToBottomCmd : Cmd Msg
scrollToBottomCmd =
    Dom.getViewportOf "progress-log"
        |> Task.andThen
            (\info ->
                Dom.setViewportOf "progress-log" 0 info.scene.height
            )
        |> Task.attempt ScrollComplete


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        SelectFiles ->
            ( model
            , Select.files [ "image/jpeg", "image/jpg" ] (\first rest -> FilesSelected (first :: rest))
            )

        FilesSelected files ->
            ( { model | files = files, uploadStatus = Uploading }
            , uploadFiles model.serverUrl files
            )

        FileUpload result ->
            case result of
                Ok response ->
                    ( { model
                        | uploadStatus = Processing response.postName
                        , files = []
                        , progressMessages = [ "Upload complete. Starting blog generation..." ]
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( { model | uploadStatus = Error "Upload failed" }
                    , Cmd.none
                    )

        OnSseMessage data ->
            case data.status of
                "connected" ->
                    ( { model | progressMessages = model.progressMessages ++ [ "Connected to server..." ] }
                    , Cmd.none
                    )

                "progress" ->
                    let
                        updatedModel =
                            case data.message of
                                Just message ->
                                    { model | progressMessages = model.progressMessages ++ [ message ] }

                                Nothing ->
                                    model

                        finalModel =
                            case data.photoName of
                                Just photoName ->
                                    -- Only add photo if not already in list (avoid duplicates)
                                    if List.member photoName updatedModel.processedPhotos then
                                        updatedModel
                                    else
                                        { updatedModel | processedPhotos = updatedModel.processedPhotos ++ [ photoName ] }

                                Nothing ->
                                    updatedModel
                    in
                    ( finalModel, scrollToBottomCmd )

                "completed" ->
                    case model.uploadStatus of
                        Processing postName ->
                            ( { model
                                | uploadStatus = Completed
                                , progressMessages = model.progressMessages ++ [ "Blog generation complete!" ]
                              }
                            , Cmd.batch
                                [ fetchBlogResult model.serverUrl postName
                                , scrollToBottomCmd
                                ]
                            )

                        _ ->
                            ( model, Cmd.none )

                "error" ->
                    ( { model
                        | uploadStatus = Error (data.message |> Maybe.withDefault "Unknown error")
                        , progressMessages = model.progressMessages ++ [ "Error: " ++ (data.message |> Maybe.withDefault "Unknown error") ]
                      }
                    , Cmd.none
                    )

                _ ->
                    ( model, Cmd.none )

        BlogResultLoaded result ->
            case result of
                Ok blogResult ->
                    ( { model | blogResult = Just blogResult }
                    , Cmd.none
                    )

                Err _ ->
                    ( { model | uploadStatus = Error "Failed to load blog result" }
                    , Cmd.none
                    )

        DragEnter ->
            ( { model | isDragOver = True }, Cmd.none )

        DragLeave ->
            ( { model | isDragOver = False }, Cmd.none )

        DragOver ->
            ( { model | isDragOver = True }, Cmd.none )

        Drop files ->
            ( { model | isDragOver = False, files = files, uploadStatus = Uploading }
            , uploadFiles model.serverUrl files
            )

        Reset ->
            ( { model
                | uploadStatus = Idle
                , files = []
                , progressMessages = []
                , processedPhotos = []
                , blogResult = Nothing
              }
            , Cmd.none
            )

        ScrollComplete _ ->
            -- Ignore scroll result
            ( model, Cmd.none )


view : Model -> Html Msg
view model =
    div
        [ style "font-family" "system-ui, -apple-system, sans-serif"
        , style "max-width" "1200px"
        , style "margin" "0 auto"
        , style "padding" "20px"
        ]
        [ h1 [ style "text-align" "center", style "color" "#333" ]
            [ text "Auto Travel Blogger" ]
        , viewContent model
        ]


viewContent : Model -> Html Msg
viewContent model =
    case model.uploadStatus of
        Idle ->
            viewUploadArea model

        Uploading ->
            viewProcessing "Uploading photos..."

        Processing postName ->
            div []
                [ viewProcessing "Generating blog post..."
                , viewProgressMessages model.progressMessages
                , viewProcessedPhotos model.serverUrl postName model.processedPhotos
                , node "sse-listener"
                    [ attribute "url" (model.serverUrl ++ "/api/blog/" ++ postName ++ "/progress")
                    , on "sse-message" (Decode.field "detail" sseDataDecoder |> Decode.map OnSseMessage)
                    ]
                    []
                ]

        Completed ->
            case model.blogResult of
                Just result ->
                    viewBlogResult result model

                Nothing ->
                    viewProcessing "Loading blog result..."

        Error errorMsg ->
            viewError errorMsg


viewUploadArea : Model -> Html Msg
viewUploadArea model =
    div
        [ style "border" (if model.isDragOver then "3px dashed #4CAF50" else "3px dashed #ccc")
        , style "border-radius" "8px"
        , style "padding" "60px 20px"
        , style "text-align" "center"
        , style "background-color" (if model.isDragOver then "#f0f9ff" else "#fafafa")
        , style "transition" "all 0.3s ease"
        , style "cursor" "pointer"
        , preventDefaultOn "dragenter" (Decode.succeed ( DragEnter, True ))
        , preventDefaultOn "dragover" (Decode.succeed ( DragOver, True ))
        , preventDefaultOn "dragleave" (Decode.succeed ( DragLeave, True ))
        , preventDefaultOn "drop" (Decode.map (\files -> ( Drop files, True )) dropDecoder)
        , onClick SelectFiles
        ]
        [ div [ style "font-size" "48px", style "margin-bottom" "20px" ]
            [ text "📸" ]
        , h2 [ style "margin" "0 0 10px 0", style "color" "#333" ]
            [ text "Drop Photos Here" ]
        , p [ style "color" "#666", style "margin" "0" ]
            [ text "or click to select photos from your computer" ]
        , p [ style "color" "#999", style "font-size" "14px", style "margin-top" "10px" ]
            [ text "JPG/JPEG images only" ]
        ]


viewProcessing : String -> Html Msg
viewProcessing message =
    div
        [ style "text-align" "center"
        , style "padding" "40px 20px"
        ]
        [ div [ style "font-size" "32px", style "margin-bottom" "20px" ]
            [ text "⏳" ]
        , h2 [ style "color" "#333" ]
            [ text message ]
        ]


viewProgressMessages : List String -> Html Msg
viewProgressMessages messages =
    div
        [ style "background-color" "#f5f5f5"
        , style "border-radius" "8px"
        , style "padding" "20px"
        , style "margin-top" "20px"
        , style "max-height" "400px"
        , style "overflow-y" "auto"
        , id "progress-log"
        ]
        [ h3 [ style "margin-top" "0" ]
            [ text "Progress Log" ]
        , div [ style "font-family" "monospace", style "font-size" "13px" ]
            (List.map viewProgressMessage messages)
        ]


viewProgressMessage : String -> Html Msg
viewProgressMessage message =
    div [ style "padding" "4px 0", style "color" "#333" ]
        [ text message ]


viewProcessedPhotos : String -> String -> List String -> Html Msg
viewProcessedPhotos serverUrl postName photos =
    if List.isEmpty photos then
        text ""

    else
        div
            [ style "margin-top" "20px"
            ]
            [ h3 []
                [ text ("Processed Photos (" ++ String.fromInt (List.length photos) ++ ")") ]
            , div
                [ style "display" "grid"
                , style "grid-template-columns" "repeat(auto-fill, minmax(150px, 1fr))"
                , style "gap" "10px"
                , style "margin-top" "10px"
                ]
                (List.map (viewPhotoThumbnail serverUrl postName) photos)
            ]


viewPhotoThumbnail : String -> String -> String -> Html Msg
viewPhotoThumbnail serverUrl postName photoName =
    img
        [ src (serverUrl ++ "/api/blog/" ++ postName ++ "/photo/" ++ photoName)
        , style "width" "100%"
        , style "height" "150px"
        , style "object-fit" "cover"
        , style "border-radius" "8px"
        , style "box-shadow" "0 2px 4px rgba(0,0,0,0.1)"
        , alt photoName
        ]
        []


viewError : String -> Html Msg
viewError errorMsg =
    div
        [ style "text-align" "center"
        , style "padding" "40px 20px"
        ]
        [ div [ style "font-size" "32px", style "margin-bottom" "20px" ]
            [ text "❌" ]
        , h2 [ style "color" "#d32f2f" ]
            [ text "Error" ]
        , p [ style "color" "#666" ]
            [ text errorMsg ]
        , button
            [ onClick Reset
            , style "margin-top" "20px"
            , style "padding" "12px 24px"
            , style "background-color" "#4CAF50"
            , style "color" "white"
            , style "border" "none"
            , style "border-radius" "4px"
            , style "cursor" "pointer"
            , style "font-size" "16px"
            ]
            [ text "Try Again" ]
        ]


viewBlogResult : BlogResult -> Model -> Html Msg
viewBlogResult result model =
    div []
        [ div [ style "text-align" "center", style "margin-bottom" "30px" ]
            [ h2 [ style "color" "#4CAF50" ]
                [ text "✅ Blog Post Generated Successfully!" ]
            , button
                [ onClick Reset
                , style "margin-top" "10px"
                , style "padding" "10px 20px"
                , style "background-color" "#2196F3"
                , style "color" "white"
                , style "border" "none"
                , style "border-radius" "4px"
                , style "cursor" "pointer"
                ]
                [ text "Create Another Post" ]
            ]
        , viewProgressMessages model.progressMessages
        , viewProcessedPhotos model.serverUrl result.postName model.processedPhotos
        , div [ style "background-color" "#f5f5f5", style "padding" "20px", style "margin" "20px 0", style "border-radius" "8px" ]
            [ h3 [] [ text "DEBUG: Raw Markdown (ALL)" ]
            , pre [ style "white-space" "pre-wrap", style "word-wrap" "break-word", style "font-size" "12px", style "background-color" "white", style "padding" "10px", style "border" "1px solid #ddd", style "max-height" "400px", style "overflow-y" "auto" ]
                [ text result.rawMarkdown ]
            ]
        , div [ style "background-color" "#f5f5f5", style "padding" "20px", style "margin" "20px 0", style "border-radius" "8px" ]
            [ h3 [] [ text "DEBUG: Parsed HTML (ALL)" ]
            , pre [ style "white-space" "pre-wrap", style "word-wrap" "break-word", style "font-size" "12px", style "background-color" "white", style "padding" "10px", style "border" "1px solid #ddd", style "max-height" "400px", style "overflow-y" "auto" ]
                [ text result.htmlContent ]
            ]
        , div [ class "article" ]
            [ div [ class "article-header" ]
                [ h1 [ class "article-title" ]
                    [ text result.title ]
                , div [ class "article-meta" ]
                    [ text (formatDate result.date ++ formatAuthors result.authors) ]
                ]
            , div [ class "article-content" ]
                (parseHtml result.htmlContent)
            ]
        ]


parseHtml : String -> List (Html Msg)
parseHtml html =
    case Html.Parser.run html of
        Ok nodes ->
            Html.Parser.Util.toVirtualDom nodes

        Err _ ->
            [ text "Error parsing blog content" ]


formatDate : String -> String
formatDate dateStr =
    if String.isEmpty dateStr then
        ""

    else
        dateStr


formatAuthors : String -> String
formatAuthors authors =
    if String.isEmpty authors then
        ""

    else
        " • " ++ authors


viewPhoto : String -> String -> String -> Html Msg
viewPhoto serverUrl postName photoName =
    img
        [ src (serverUrl ++ "/api/blog/" ++ postName ++ "/photo/" ++ photoName)
        , style "width" "100%"
        , style "height" "200px"
        , style "object-fit" "cover"
        , style "border-radius" "8px"
        , style "box-shadow" "0 2px 4px rgba(0,0,0,0.1)"
        ]
        []



-- DECODERS


uploadResponseDecoder : Decode.Decoder UploadResponse
uploadResponseDecoder =
    Decode.map3 UploadResponse
        (Decode.field "post_name" Decode.string)
        (Decode.field "photo_count" Decode.int)
        (Decode.field "status" Decode.string)


sseDataDecoder : Decode.Decoder SseData
sseDataDecoder =
    Decode.map4 SseData
        (Decode.field "status" Decode.string)
        (Decode.maybe (Decode.field "message" Decode.string))
        (Decode.maybe (Decode.field "has_blog" Decode.bool))
        (Decode.maybe (Decode.field "photo_name" Decode.string))


blogResultDecoder : Decode.Decoder BlogResult
blogResultDecoder =
    Decode.map7 BlogResult
        (Decode.field "html_content" Decode.string)
        (Decode.field "raw_markdown" Decode.string)
        (Decode.field "title" Decode.string)
        (Decode.field "date" Decode.string)
        (Decode.field "authors" Decode.string)
        (Decode.field "photos" (Decode.list Decode.string))
        (Decode.field "post_name" Decode.string)


dropDecoder : Decode.Decoder (List File)
dropDecoder =
    Decode.at [ "dataTransfer", "files" ] (Decode.list File.decoder)



-- HTTP


uploadFiles : String -> List File -> Cmd Msg
uploadFiles serverUrl files =
    Http.post
        { url = serverUrl ++ "/api/upload"
        , body = Http.multipartBody (List.map (\file -> Http.filePart "photos" file) files)
        , expect = Http.expectJson FileUpload uploadResponseDecoder
        }


fetchBlogResult : String -> String -> Cmd Msg
fetchBlogResult serverUrl postName =
    Http.get
        { url = serverUrl ++ "/api/blog/" ++ postName ++ "/result"
        , expect = Http.expectJson BlogResultLoaded blogResultDecoder
        }
