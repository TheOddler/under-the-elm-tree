port module Ports exposing (..)

import Json.Encode as Encode


port callFunction : { elementId : String, functionName : String, parameters : List Encode.Value } -> Cmd msg


port setProperty : { elementId : String, propertyName : String, value : Encode.Value } -> Cmd msg
