port module Ports exposing (..)


type alias PlayAudioData =
    { directoryInputId : String
    , audioPlayerId : String
    , webkitRelativePath : String
    }


port playAudio : PlayAudioData -> Cmd msg
