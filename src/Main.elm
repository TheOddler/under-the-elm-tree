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
    , volume : Float
    , play : Bool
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
    | ChangeVolume Float
    | OnVolumeChanged Float


init : Flags -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init _ _ _ =
    ( { selectedFile = Nothing
      , currentTime = 0
      , duration = 0
      , volume = 1
      , play = True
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
            ( model
            , Ports.doInJs [ seekAction time ]
            )

        TogglePlay ->
            ( model
            , Ports.doInJs
                [ Ports.CallFunction
                    { elementId = audioId
                    , functionName =
                        if model.play then
                            "pause"

                        else
                            "play"
                    , parameters = []
                    }
                ]
            )

        OnPlayingChanged playing ->
            ( { model | play = playing }
            , Cmd.none
            )

        ChangeVolume amount ->
            ( { model | volume = clamp 0 1 (model.volume + amount) }
            , Cmd.none
            )

        OnVolumeChanged newVolume ->
            ( { model | volume = newVolume }
            , Cmd.none
            )


audioId : String
audioId =
    "audio-player"


view : Model -> Browser.Document Msg
view model =
    let
        title =
            "Under the Elm tree"

        body =
            [ input
                [ A.type_ "file"
                , -- Some files are considered video files, but they play just fine as audio, so allow them as well
                  A.accept "audio/*,video/*"
                , A.multiple False
                , E.on "change" (Decode.map OnFileSelected File.inputSingleFileDecoder)
                ]
                [ text "Folder Picker"
                ]
            , audio
                [ A.id audioId
                , A.controls False -- I'll add my own
                , A.autoplay True
                , A.property "volume" <| Encode.float model.volume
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
                , E.on "volumechange" (Decode.map OnVolumeChanged Decode.float)

                -- Events to (maybe) add:
                -- loadeddata
                -- loadedmetadata
                ]
                []
            , input
                [ A.type_ "range"
                , A.min "0"
                , A.max <| String.fromFloat model.duration
                , A.value <| String.fromFloat model.currentTime
                , E.on "input" <| Decode.map SeekTo (valueChangeDecoder String.toFloat)
                ]
                []
            , div []
                [ text <| String.fromFloat model.currentTime
                , text " of "
                , text <| String.fromFloat model.duration
                , text "; "
                , if model.play then
                    text "playing"

                  else
                    text "paused"
                , text "; "
                , button
                    [ E.onClick TogglePlay
                    ]
                    [ text "toggle play" ]
                , button
                    [ E.onClick <| ChangeVolume 0.1
                    ]
                    [ text "+" ]
                , button
                    [ E.onClick <| ChangeVolume -0.1
                    ]
                    [ text "-" ]
                , text "; "
                , text "volume: "
                , text <| String.fromFloat model.volume
                ]
            , case model.selectedFile of
                Nothing ->
                    div [] [ text "No file selected." ]

                Just file ->
                    div []
                        [ text "File selected: "
                        , text file.name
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
