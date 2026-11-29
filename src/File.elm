module File exposing (..)

import Json.Decode as Decode
import Json.Encode as Encode
import String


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


isAudioFile : File -> Bool
isAudioFile file =
    String.startsWith "audio/" file.type_


isImageFile : File -> Bool
isImageFile file =
    String.startsWith "image/" file.type_
