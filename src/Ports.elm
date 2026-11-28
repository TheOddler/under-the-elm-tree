port module Ports exposing (..)

import Json.Encode as Encode


type alias PlayAudioData =
    { directoryInputId : String
    , audioPlayerId : String
    , file : Encode.Value
    }


port playAudio : PlayAudioData -> Cmd msg
