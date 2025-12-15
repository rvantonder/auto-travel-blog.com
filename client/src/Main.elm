module Main exposing (main)

import Browser
import File exposing (File)
import File.Select as Select
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (on, onClick, preventDefaultOn)
import Http
import Json.Decode as Decode
import Json.Encode as Encode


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
    { blogContent : String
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


type alias SseData =
    { status : String
    , message : Maybe String
    , hasBlog : Maybe Bool
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    ( { serverUrl = flags.serverUrl
      , files = []
      , uploadStatus = Idle
      , isDragOver = False
      , progressMessages = []
      , blogResult = Nothing
      }
    , Cmd.none
    )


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
                    case data.message of
                        Just message ->
                            ( { model | progressMessages = model.progressMessages ++ [ message ] }
                            , Cmd.none
                            )

                        Nothing ->
                            ( model, Cmd.none )

                "completed" ->
                    case model.uploadStatus of
                        Processing postName ->
                            ( { model
                                | uploadStatus = Completed
                                , progressMessages = model.progressMessages ++ [ "Blog generation complete!" ]
                              }
                            , fetchBlogResult model.serverUrl postName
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
                , blogResult = Nothing
              }
            , Cmd.none
            )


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
        , div
            [ style "background-color" "#fff"
            , style "border" "1px solid #ddd"
            , style "border-radius" "8px"
            , style "padding" "30px"
            , style "margin-bottom" "30px"
            ]
            [ h3 [ style "margin-top" "0" ]
                [ text "Blog Post Content" ]
            , pre
                [ style "white-space" "pre-wrap"
                , style "font-family" "Georgia, serif"
                , style "line-height" "1.6"
                , style "color" "#333"
                ]
                [ text result.blogContent ]
            ]
        , if not (List.isEmpty result.photos) then
            div []
                [ h3 []
                    [ text "Photos" ]
                , div [ style "display" "grid", style "grid-template-columns" "repeat(auto-fill, minmax(200px, 1fr))", style "gap" "15px" ]
                    (List.map (viewPhoto model.serverUrl result.postName) result.photos)
                ]

          else
            text ""
        , viewProgressMessages model.progressMessages
        ]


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
    Decode.map3 SseData
        (Decode.field "status" Decode.string)
        (Decode.maybe (Decode.field "message" Decode.string))
        (Decode.maybe (Decode.field "has_blog" Decode.bool))


blogResultDecoder : Decode.Decoder BlogResult
blogResultDecoder =
    Decode.map3 BlogResult
        (Decode.field "blog_content" Decode.string)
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
