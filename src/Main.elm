module Main exposing (Msg(..), main, update, view)

import Browser
import Browser.Navigation as Nav
import File exposing (File)
import Html exposing (..)
import Html.Attributes as A
import Html.Events as E
import Json.Decode as Decode
import Json.Encode as Encode
import Ports
import Url


type alias Flags =
    ()


type alias Model =
    { selectedFile : Maybe File
    , currentTime : Float
    , duration : Float
    , playing : Bool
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
    | OnFileSelected File
    | OnTimeUpdate Float
    | OnDurationChange Float
    | SeekTo Float
    | TogglePlay
    | OnPlayingChanged Bool


init : Flags -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init _ _ _ =
    ( { selectedFile = Nothing
      , currentTime = 0
      , duration = 0
      , playing = False
      }
    , Cmd.none
    )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        seekAction time =
            Ports.SetProperty
                { elementId = audioId
                , propertyName = "currentTime"
                , value = Encode.float time
                }
    in
    case msg of
        NoOp ->
            ( model, Cmd.none )

        OnFileSelected file ->
            ( { model | selectedFile = Just file }
            , Ports.doInJs
                [ Ports.SetProperty
                    { elementId = audioId
                    , propertyName = "src"
                    , value = file.raw
                    }
                , seekAction 15
                ]
            )

        OnTimeUpdate time ->
            ( { model | currentTime = time }
            , Cmd.none
            )

        OnDurationChange duration ->
            ( { model | duration = duration }
            , Cmd.none
            )

        SeekTo time ->
            ( -- This is just an optimistic update of the Elm model, we still need the Cmd, and we'll get an time update from the element for the real value
              { model | currentTime = time }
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
              div [ A.class "buttons-row" ]
                [ div [ A.class "grow" ] []
                , label [ A.for fileSelectorId ]
                    [ i [ A.class "fa-solid fa-folder-open" ] []
                    , text " "
                    , text <|
                        case model.selectedFile of
                            Nothing ->
                                "Choose file"

                            Just _ ->
                                "Change file"
                    ]
                ]
            , -- Middle
              label
                [ A.for fileSelectorId
                , A.class "open-file-button grow fill-width"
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
            , -- Play/pause toggle
              div [ A.class "buttons-row" ]
                [ button
                    [ E.onClick TogglePlay
                    , A.class "large"
                    ]
                    [ if model.playing then
                        i [ A.class "fa-solid fa-pause" ] []

                      else
                        i [ A.class "fa-solid fa-play" ] []
                    ]
                ]
            , -- Seek buttons
              let
                seekButton seconds faClass =
                    button
                        [ E.onClick <| SeekTo (model.currentTime + seconds)
                        , A.class "small"
                        ]
                        [ i [ A.class "fa-solid", A.class faClass ] [] ]

                hoursToSecs h =
                    h * 60 * 60

                minsToSecs m =
                    m * 60
              in
              div [ A.class "buttons-row" ]
                [ seekButton (hoursToSecs -1) "fa-angles-left"
                , seekButton (minsToSecs -10) "fa-chevron-left"
                , seekButton -15 "fa-caret-left"
                , seekButton 15 "fa-caret-right"
                , seekButton (minsToSecs 10) "fa-chevron-right"
                , seekButton (hoursToSecs 1) "fa-angles-right"
                ]
            , -- Progress bar
              input
                [ A.type_ "range"
                , A.class "fill-width"
                , A.min "0"
                , A.max <| String.fromFloat model.duration
                , A.value <| String.fromFloat model.currentTime
                , E.on "input" <| Decode.map SeekTo (valueChangeDecoder String.toFloat)
                ]
                []
            , div []
                [ let
                    totalSeconds =
                        round model.currentTime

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
                  text <| showInt hours ++ ":" ++ showInt minutes ++ ":" ++ showInt seconds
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
