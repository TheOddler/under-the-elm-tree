module Main exposing (Msg(..), main, update, view)

import Browser
import Browser.Navigation as Nav
import Dict
import File exposing (File)
import Html exposing (..)
import Html.Attributes as A
import Html.Events as E
import Json.Decode as Decode
import Json.Encode as Encode
import Memory exposing (Memory)
import Ports
import Time
import Url


type alias Flags =
    { memory : Maybe String
    }


type alias Model =
    { selectedFile : Maybe File
    , currentTime : Float
    , duration : Float
    , playing : Bool
    , memory : Memory
    , errors : List String
    }


main : Program Flags Model Msg
main =
    Browser.application
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        , onUrlRequest = \_ -> NoOp
        , onUrlChange = \_ -> NoOp
        }


type Msg
    = NoOp
    | SeekTo Float
    | TogglePlay
    | SaveMemory
    | OnFileSelected File
    | OnTimeUpdate Float
    | OnDurationChange Float
    | OnPlayingChanged Bool


init : Flags -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init flags _ _ =
    let
        decodeFlag : Maybe String -> Decode.Decoder a -> ( Maybe a, List String )
        decodeFlag mFlagValue decoder =
            case mFlagValue of
                Nothing ->
                    ( Nothing, [] )

                Just flagValue ->
                    case Decode.decodeString decoder flagValue of
                        Ok parsedRoots ->
                            ( Just parsedRoots, [] )

                        Err err ->
                            ( Nothing, [ Decode.errorToString err ] )

        withFallback : a -> ( Maybe a, List String ) -> ( a, List String )
        withFallback fallback =
            Tuple.mapFirst (Maybe.withDefault fallback)

        ( memory, memoryDecodeErrors ) =
            decodeFlag flags.memory Memory.decode
                |> withFallback Dict.empty
    in
    ( { selectedFile = Nothing
      , currentTime = 0
      , duration = 0
      , playing = False
      , memory = memory
      , errors = memoryDecodeErrors
      }
    , Cmd.none
    )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Time.every (30 * 1000) <| \_ -> SaveMemory
        , Ports.windowBeforeUnload <| \_ -> SaveMemory
        ]


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        seekAction time =
            Ports.SetProperty
                { elementId = audioId
                , propertyName = "currentTime"
                , value = Encode.float time
                }

        updateMemory playSession =
            case model.selectedFile of
                Just file ->
                    Memory.update file playSession model.memory

                Nothing ->
                    model.memory

        saveCmd memory =
            Ports.setLocalStorage
                { key = "memory"
                , data = Encode.encode 0 <| Memory.encode memory
                }
    in
    case msg of
        NoOp ->
            ( model, Cmd.none )

        SeekTo time ->
            ( { model
                | -- This is just an optimistic update of the Elm model, we still need the Cmd, and we'll get an time update from the element for the real value
                  currentTime = time
                , memory = updateMemory <| Memory.Seek { to = time }
              }
            , Ports.doInJs [ seekAction time ]
            )

        TogglePlay ->
            ( model
            , Ports.doInJs
                [ Ports.CallFunction
                    { elementId = audioId
                    , functionName =
                        if model.playing then
                            "pause"

                        else
                            "play"
                    , parameters = []
                    }
                ]
            )

        SaveMemory ->
            ( model
            , saveCmd model.memory
            )

        OnFileSelected file ->
            let
                startTime =
                    Dict.get file.name model.memory
                        |> Maybe.map .currentTime
                        |> Maybe.withDefault 0
            in
            ( { model | selectedFile = Just file }
            , Ports.doInJs
                [ Ports.SetProperty
                    { elementId = audioId
                    , propertyName = "src"
                    , value = file.raw
                    }
                , seekAction startTime
                ]
            )

        OnTimeUpdate time ->
            ( { model
                | currentTime = time
                , memory = updateMemory <| Memory.Play { time = time }
              }
            , Cmd.none
            )

        OnDurationChange duration ->
            ( { model | duration = duration }
            , Cmd.none
            )

        OnPlayingChanged playing ->
            ( { model | playing = playing }
            , Cmd.none
            )


audioId : String
audioId =
    "audio-player"


fileSelectorId : String
fileSelectorId =
    "file-selector"


view : Model -> Browser.Document Msg
view model =
    let
        title =
            "Under the Elm tree"

        body =
            [ -- Some hidden elements that we'll control with other elements
              input
                [ A.type_ "file"
                , A.id fileSelectorId
                , A.class "hidden"
                , -- Some files are considered video files, but they play just fine as audio, so allow them as well.
                  -- Don't use `audio/*,video/*` because then it asks to record audio and/or use the camera.
                  A.accept ".aac,.aif,.aiff,.amr,.flac,.m4a,.m4b,.mid,.midi,.mp3,.oga,.ogg,.opus,.wav,.weba,.avi,.m2v,.m4v,.mkv,.mov,.mp4,.mpeg,.mpg,.ogv,.webm,.wmv"
                , A.multiple False
                , E.on "change" (Decode.map OnFileSelected File.inputSingleFileDecoder)
                ]
                [ text "Folder Picker"
                ]
            , audio
                [ A.id audioId
                , A.class "hidden"
                , A.controls False
                , A.autoplay True
                , E.on "timeupdate"
                    (fromTargetDecoder "currentTime" Decode.float
                        |> Decode.map OnTimeUpdate
                    )
                , E.on "durationchange"
                    (fromTargetDecoder "duration" Decode.float
                        |> Decode.map OnDurationChange
                    )
                , E.on "play" (Decode.succeed <| OnPlayingChanged True)
                , E.on "pause" (Decode.succeed <| OnPlayingChanged False)
                ]
                []
            , -- Top Menu
              div [ A.class "row" ]
                [ label [ A.for fileSelectorId ]
                    [ i [ A.class "fa-solid fa-folder-open" ] []
                    , text " "
                    , text <|
                        case model.selectedFile of
                            Nothing ->
                                "Choose file"

                            Just _ ->
                                "Change file"
                    ]
                , div [ A.class "grow" ] []
                ]
            , -- Display
              div [ A.class "display" ]
                [ label
                    [ A.for fileSelectorId
                    , A.class "title grow"
                    , A.class <|
                        case model.selectedFile of
                            Nothing ->
                                ""

                            Just _ ->
                                "playing"
                    ]
                    [ case model.selectedFile of
                        Nothing ->
                            div []
                                [ i [ A.class "fa-solid fa-folder-open" ] []
                                , text " Select file please"
                                ]

                        Just selectedFile ->
                            div []
                                [ i [ A.class "fa-solid fa-compact-disc" ] []
                                , text " Playing: "
                                , text selectedFile.name
                                ]
                    ]
                , div [] [ text "Bookmarks:" ]
                , let
                    mMemory =
                        model.selectedFile
                            |> Maybe.andThen (\file -> Dict.get file.name model.memory)

                    mkBookmark session =
                        button [ E.onClick <| SeekTo session.end ]
                            [ i [ A.class "fa-regular fa-bookmark" ] []
                            , text <| showSecondsAsTime session.end
                            ]
                  in
                  case mMemory of
                    Nothing ->
                        text ""

                    Just fileInfo ->
                        div [ A.class "bookmarks" ] <|
                            List.map mkBookmark fileInfo.playSessions
                , div [ A.class "time" ]
                    [ text <| showSecondsAsTime model.currentTime ]
                , -- Progress bar
                  input
                    [ A.type_ "range"
                    , A.class "fill-width"
                    , A.min "0"
                    , A.max <| String.fromFloat model.duration
                    , A.value <| String.fromFloat model.currentTime
                    , E.on "input" <| Decode.map SeekTo (valueChangeDecoder String.toFloat)
                    , -- Send some variables to css to do custom styling
                      -- Note that using multiple calls to `A.attribute "style"` overwrite each other
                      [ ( "duration", String.fromFloat model.duration ) ]
                        |> List.map (\( var, val ) -> "--" ++ var ++ ": " ++ val)
                        |> String.join "; "
                        |> (\s -> s ++ ";")
                        |> A.attribute "style"
                    ]
                    []
                ]
            , -- Play & Seek
              let
                playButton =
                    button
                        [ E.onClick TogglePlay
                        , A.class "play"
                        , A.class <|
                            if model.playing then
                                "playing"

                            else
                                "paused"
                        ]
                        [ i [ A.class "fa-solid fa-play" ] []
                        ]

                seekButton seconds faClass =
                    button
                        [ E.onClick <| SeekTo (model.currentTime + seconds)
                        , A.class "seek"
                        ]
                        [ i [ A.class "fa-solid", A.class faClass ] [] ]

                hoursToSecs h =
                    h * 60 * 60

                minsToSecs m =
                    m * 60
              in
              div [ A.class "play-and-seek" ]
                [ div [ A.class "label" ] [ text "PLAY/PAUSE" ]
                , div [ A.class "label" ] [ text "15s" ]
                , div [ A.class "label" ] [ text "10m" ]
                , div [ A.class "label" ] [ text "1h" ]
                , playButton
                , seekButton 15 "fa-caret-right"
                , seekButton (minsToSecs 10) "fa-chevron-right"
                , seekButton (hoursToSecs 1) "fa-angles-right"
                , seekButton -15 "fa-caret-left"
                , seekButton (minsToSecs -10) "fa-chevron-left"
                , seekButton (hoursToSecs -1) "fa-angles-left"
                ]
            ]
    in
    { title = title
    , body = body
    }


fromTargetDecoder : String -> Decode.Decoder a -> Decode.Decoder a
fromTargetDecoder fieldName typeDecoder =
    Decode.at [ "target", fieldName ] typeDecoder


valueChangeDecoder : (String -> Maybe a) -> Decode.Decoder a
valueChangeDecoder fromString =
    Decode.at [ "target", "value" ] Decode.string
        |> Decode.andThen
            (\str ->
                case fromString str of
                    Just parsed ->
                        Decode.succeed parsed

                    Nothing ->
                        Decode.fail <| "Failed parsing value: " ++ str
            )


showSecondsAsTime : Float -> String
showSecondsAsTime currentTime =
    let
        totalSeconds =
            round currentTime

        hours =
            totalSeconds // (60 * 60)

        minutes =
            (totalSeconds - hours * 60 * 60) // 60

        seconds =
            modBy 60 totalSeconds

        showInt i =
            if i < 10 then
                "0" ++ String.fromInt i

            else
                String.fromInt i
    in
    showInt hours ++ ":" ++ showInt minutes ++ ":" ++ showInt seconds
