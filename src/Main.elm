module Main exposing (Msg(..), main, update, view)

import Browser
import Browser.Navigation as Nav
import Dict
import Directory exposing (Directory(..))
import File exposing (File)
import Html exposing (..)
import Html.Attributes as A
import Html.Events as E
import Json.Decode as Decode
import Json.Encode as Encode
import List.Extra as List
import Url


type alias Flags =
    ()


type alias Model =
    { directory : Directory
    , currentDirPath : Directory.DirPath
    , selectedFile : Maybe File
    , currentTime : Maybe Float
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
    | OnFilesChanged (List File)
    | SelectFile File
    | OnTimeUpdate TimeUpdate
    | TogglePlay
    | OnPlayingChanged Bool
    | ChangeVolume Float
    | OnVolumeChanged Float
    | OpenSubDir Directory.DirName
    | OpenParentDir


init : Flags -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init _ _ _ =
    ( { directory = Directory.empty
      , currentDirPath = []
      , selectedFile = Nothing
      , currentTime = Nothing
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

        OnFilesChanged files ->
            let
                (Directory newDirectory) =
                    Directory.parse files
            in
            ( { model
                | directory = Directory newDirectory
                , currentDirPath =
                    case Dict.keys newDirectory.subDirs of
                        [ onlyDirName ] ->
                            [ onlyDirName ]

                        _ ->
                            []
              }
            , Cmd.none
            )

        SelectFile file ->
            ( { model | selectedFile = Just file }
            , Cmd.none
            )

        OnTimeUpdate event ->
            ( { model | currentTime = Just event.currentTime }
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

        OpenSubDir subDirName ->
            ( { model
                | currentDirPath =
                    model.currentDirPath ++ [ subDirName ]
              }
            , Cmd.none
            )

        OpenParentDir ->
            ( { model
                | currentDirPath =
                    List.init model.currentDirPath |> Maybe.withDefault []
              }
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
                , A.property "webkitdirectory" (Encode.bool True)
                , A.property "directory" (Encode.bool True)
                , A.multiple True
                , E.on "change" (File.inputFilesDecoder |> Decode.map OnFilesChanged)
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
                    [ A.controls True
                    , A.autoplay model.play
                    , A.property "volume" <| Encode.float model.volume
                    , E.on "timeupdate" (timeUpdateDecoder |> Decode.map OnTimeUpdate)
                    , E.on "play" (Decode.succeed <| OnPlayingChanged True)
                    , E.on "pause" (Decode.succeed <| OnPlayingChanged False)

                    -- , E.on "volumechange" (Decode.succeed <| OnPlayingChanged False)
                    ]
                    []
                ]
            , div []
                [ case model.currentTime of
                    Nothing ->
                        text "No time yet"

                    Just currentTime ->
                        text <| String.fromFloat currentTime
                , if model.play then
                    text "playing"

                  else
                    text "paused"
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
                ]
            , case Directory.getAt model.currentDirPath model.directory of
                Nothing ->
                    div [] [ text "Directory not found." ]

                Just (Directory dir) ->
                    div []
                        [ text "Files"
                        , ol [] <|
                            List.map
                                (\f ->
                                    li []
                                        [ button
                                            [ E.onClick <| SelectFile f
                                            ]
                                            [ text f.name
                                            ]
                                        ]
                                )
                                (Dict.values dir.audioFiles)
                        , span []
                            [ text "Sub Directories"
                            , button [ E.onClick OpenParentDir ] [ text "^ Open parent directory" ]
                            ]
                        , ol [] <|
                            List.map
                                (\subDirName ->
                                    li []
                                        [ button
                                            [ E.onClick <| OpenSubDir subDirName
                                            ]
                                            [ text subDirName
                                            ]
                                        ]
                                )
                                (Dict.keys dir.subDirs)
                        ]
            ]
    in
    { title = title
    , body = body
    }


type alias TimeUpdate =
    { currentTime : Float
    }


timeUpdateDecoder : Decode.Decoder TimeUpdate
timeUpdateDecoder =
    Decode.map TimeUpdate
        (Decode.at [ "srcElement", "currentTime" ] Decode.float)
