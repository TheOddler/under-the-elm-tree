module Main exposing (Msg(..), main, update, view)

import Browser
import Browser.Navigation as Nav
import File exposing (File)
import Html exposing (..)
import Html.Attributes as A
import Html.Events as E
import Json.Decode as Decode
import Json.Encode as Encode
import Url


type alias Flags =
    ()


type alias TimeData =
    { currentTime : Float
    , duration : Float
    }


type alias Model =
    { selectedFile : Maybe File
    , time : TimeData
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
    | OnTimeUpdate TimeData
    | TogglePlay
    | OnPlayingChanged Bool
    | ChangeVolume Float
    | OnVolumeChanged Float


init : Flags -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init _ _ _ =
    ( { selectedFile = Nothing
      , time = TimeData 0 0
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
    case msg of
        NoOp ->
            ( model, Cmd.none )

        OnFileSelected file ->
            ( { model | selectedFile = Just file }
            , Cmd.none
            )

        OnTimeUpdate time ->
            ( { model | time = time }
            , Cmd.none
            )

        TogglePlay ->
            ( { model | play = not model.play }
            , Cmd.none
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


view : Model -> Browser.Document Msg
view model =
    let
        title =
            "Under the Elm tree"

        body =
            [ input
                [ A.type_ "file"
                , A.accept "audio/*"
                , A.multiple False
                , E.on "change" (Decode.map OnFileSelected File.inputSingleFileDecoder)
                ]
                [ text "Folder Picker"
                ]
            , node "elm-audio"
                [ A.property "file" <|
                    case model.selectedFile of
                        Nothing ->
                            Encode.null

                        Just selectedFile ->
                            selectedFile.raw
                , A.property "playing" <| Encode.bool model.play
                ]
                [ audio
                    [ A.controls False -- I'll add my own
                    , A.autoplay model.play
                    , A.property "currentTime" <| Encode.float model.time.currentTime
                    , A.property "volume" <| Encode.float model.volume
                    , E.on "timeupdate" (Decode.map OnTimeUpdate timeUpdateDecoder)
                    , E.on "play" (Decode.succeed <| OnPlayingChanged True)
                    , E.on "pause" (Decode.succeed <| OnPlayingChanged False)
                    , E.on "volumechange" (Decode.map OnVolumeChanged Decode.float)

                    -- Events to (maybe) add:
                    -- durationchange
                    -- loadeddata
                    -- loadedmetadata
                    ]
                    []
                ]
            , input
                [ A.type_ "range"
                , A.min "0"
                , A.max <| String.fromFloat model.time.duration
                , A.value <| String.fromFloat model.time.currentTime
                , let
                    time =
                        model.time
                  in
                  E.on "input" <| Decode.map (\f -> OnTimeUpdate { time | currentTime = Debug.log "f" f }) (valueChangeDecoder String.toFloat)
                ]
                []
            , div []
                [ text <| String.fromFloat model.time.currentTime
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


timeUpdateDecoder : Decode.Decoder TimeData
timeUpdateDecoder =
    Decode.map2 TimeData
        (Decode.at [ "target", "currentTime" ] Decode.float)
        (Decode.at [ "target", "duration" ] Decode.float)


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
