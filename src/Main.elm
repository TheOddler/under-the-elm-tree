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
    { files : List File
    , selectedFile : Maybe File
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


init : Flags -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init _ _ _ =
    ( { files = []
      , selectedFile = Nothing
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


type alias File =
    { name : String
    , size : Int
    , type_ : String
    , lastModified : Int
    , webkitRelativePath : String

    -- | Raw js value, not decoded/re-encoded, as the file object from js includes more than we have in Elm that is needed to convert to an objectURL
    , raw : Encode.Value
    }


fileDecoder : Decode.Decoder File
fileDecoder =
    Decode.map6 File
        (Decode.field "name" Decode.string)
        (Decode.field "size" Decode.int)
        (Decode.field "type" Decode.string)
        (Decode.field "lastModified" Decode.int)
        (Decode.field "webkitRelativePath" Decode.string)
        Decode.value


inputFilesDecoder : Decode.Decoder (List File)
inputFilesDecoder =
    Decode.at [ "target", "files" ] (Decode.list fileDecoder)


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
                , E.on "change" (inputFilesDecoder |> Decode.map OnFilesChanged)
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
                    [ A.id audioPlayerId
                    , A.controls True
                    , A.autoplay True
                    ]
                    []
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
