module Main exposing (Msg(..), main, update, view)

import Browser
import Browser.Navigation as Nav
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
    { filePlaying : Maybe File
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
    | OnFileChanged (List File)


init : Flags -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init _ _ _ =
    ( { filePlaying = Nothing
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

        OnFileChanged files ->
            let
                isAudio f =
                    String.startsWith "audio/" f.type_
                        || -- Some files are considered video files, but they play just fine as audio, so consider them the same here
                           String.startsWith "video/" f.type_

                mFirstAudio =
                    List.head files
            in
            ( { filePlaying = mFirstAudio }
            , Cmd.none
            )


type alias File =
    Encode.Value


filesDecoder : Decode.Decoder (List File)
filesDecoder =
    Decode.at [ "target", "files" ] (Decode.list Decode.value)


directoryInputId : String
directoryInputId =
    "directory-input"


audioPlayerId : String
audioPlayerId =
    "audio-player"


view : Model -> Browser.Document Msg
view model =
    let
        title =
            "Under the Elm tree"

        body =
            [ input
                [ A.id directoryInputId
                , A.type_ "file"
                , A.property "webkitdirectory" (Encode.bool True)
                , A.property "directory" (Encode.bool True)
                , A.multiple True
                , E.on "change" (filesDecoder |> Decode.map OnFileChanged)
                ]
                [ text "Folder Picker"
                ]
            , node "elm-audio"
                [ A.property "file" <|
                    case model.filePlaying of
                        Nothing ->
                            Encode.null

                        Just filePlaying ->
                            filePlaying
                ]
                [ audio
                    [ A.id audioPlayerId
                    , A.controls True
                    , A.autoplay True
                    ]
                    []
                ]
            ]
    in
    { title = title
    , body = body
    }
