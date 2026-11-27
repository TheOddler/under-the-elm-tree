port module Ports exposing (..)

import Json.Encode as Encode


type alias PlayAudioData =
    { directoryInputId : String
    , audioPlayerId : String
    , webkitRelativePath : Encode.Value
    }


port playAudio : PlayAudioData -> Cmd msg
