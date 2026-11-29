module Main exposing (Msg(..), main, update, view)

import Browser
import Browser.Navigation as Nav
import File exposing (File)
import Html exposing (..)
import Html.Attributes as A
import Html.Events as E
import Json.Decode as Decode
import Json.Encode as Encode
import List
import List.Extra as List
import Url


type alias Flags =
    ()


type alias Model =
    { files : List File
    , selectedFile : Maybe File
    , currentTime : Maybe Float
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


init : Flags -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init _ _ _ =
    ( { files = []
      , selectedFile = Nothing
      , currentTime = Nothing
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
            ( { model | files = files }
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
                ]
                [ audio
                    [ A.controls True
                    , A.autoplay True
                    , E.on "timeupdate" (timeUpdateDecoder |> Decode.map OnTimeUpdate)
                    ]
                    []
                ]
            , div []
                [ case model.currentTime of
                    Nothing ->
                        text "No time yet"

                    Just currentTime ->
                        text <| String.fromFloat currentTime
                ]
            , ol [] <|
                List.map
                    (\file ->
                        li
                            [ E.onClick <| SelectFile file
                            ]
                            [ text file.webkitRelativePath
                            ]
                    )
                    model.files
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
