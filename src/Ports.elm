port module Ports exposing (..)

import Json.Encode as Encode


type alias LocalStorageKeyAndData =
    { key : String
    , data : String
    }


port setLocalStorage : LocalStorageKeyAndData -> Cmd msg


port windowBeforeUnload : (Encode.Value -> msg) -> Sub msg


type JSAction
    = CallFunction
        { elementId : String
        , functionName : String
        , parameters : List Encode.Value
        }
    | SetProperty
        { elementId : String
        , propertyName : String
        , value : Encode.Value
        }


encodeJSAction : JSAction -> Encode.Value
encodeJSAction action =
    case action of
        CallFunction data ->
            Encode.object
                [ ( "action", Encode.string "CallFunction" )
                , ( "elementId", Encode.string data.elementId )
                , ( "functionName", Encode.string data.functionName )
                , ( "parameters", Encode.list identity data.parameters )
                ]

        SetProperty data ->
            Encode.object
                [ ( "action", Encode.string "SetProperty" )
                , ( "elementId", Encode.string data.elementId )
                , ( "propertyName", Encode.string data.propertyName )
                , ( "value", data.value )
                ]


doInJs : List JSAction -> Cmd msg
doInJs actions =
    doInJsPort <| List.map encodeJSAction actions


port doInJsPort : List Encode.Value -> Cmd msg
