module File exposing (..)

import Json.Decode as Decode
import Json.Encode as Encode


type alias Name =
    String


type alias File =
    { name : Name
    , size : Int
    , type_ : String
    , lastModified : Int

    -- | Raw js value, not decoded/re-encoded, as the file object from js includes more than we have in Elm that is needed to convert to an objectURL
    , raw : Encode.Value
    }


fileDecoder : Decode.Decoder File
fileDecoder =
    Decode.map5 File
        (Decode.field "name" Decode.string)
        (Decode.field "size" Decode.int)
        (Decode.field "type" Decode.string)
        (Decode.field "lastModified" Decode.int)
        Decode.value


inputSingleFileDecoder : Decode.Decoder File
inputSingleFileDecoder =
    Decode.at [ "target", "files" ] (Decode.index 0 fileDecoder)
