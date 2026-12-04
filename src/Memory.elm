module Memory exposing (..)

import Dict exposing (Dict)
import File exposing (File)
import Json.Decode as Decode
import Json.Encode as Encode
import List.Extra as List
import Maybe.Extra as Maybe


type alias PlaySession =
    { start : Float, end : Float }


encodePlaySession : PlaySession -> Encode.Value
encodePlaySession session =
    Encode.object
        [ ( "start", Encode.float session.start )
        , ( "end", Encode.float session.end )
        ]


decodePlaySession : Decode.Decoder PlaySession
decodePlaySession =
    Decode.map2 PlaySession
        (Decode.field "start" Decode.float)
        (Decode.field "end" Decode.float)


type alias FileInfo =
    { -- Stable current time that I'll try to never change, so if I move away from playSessions as a concept I won't loose progress
      currentTime : Float
    , playSessions : List PlaySession
    , -- Used to guess files when they are renamed
      type_ : String
    , size : Int
    }


encodeFileInfo : FileInfo -> Encode.Value
encodeFileInfo info =
    Encode.object
        [ ( "currentTime", Encode.float info.currentTime )
        , ( "playSessions", Encode.list encodePlaySession info.playSessions )
        , ( "type", Encode.string info.type_ )
        , ( "size", Encode.int info.size )
        ]


decodeFileInfo : Decode.Decoder FileInfo
decodeFileInfo =
    Decode.map4
        (\currentTime playSessions type_ size ->
            { currentTime = currentTime
            , playSessions = playSessions
            , type_ = type_
            , size = size
            }
        )
        (Decode.field "currentTime" Decode.float)
        (Decode.oneOf
            [ Decode.field "playSessions" (Decode.list decodePlaySession)

            -- If playSessions is missing or fails to decode, just fall back to empty list
            , Decode.succeed []
            ]
        )
        (Decode.field "type" Decode.string)
        (Decode.field "size" Decode.int)


type alias Memory =
    Dict File.Name FileInfo


encode : Memory -> Encode.Value
encode memory =
    Dict.toList memory
        |> List.map
            (\( name, info ) ->
                ( name, encodeFileInfo info )
            )
        |> Encode.object


decode : Decode.Decoder Memory
decode =
    let
        -- We want to decode as much as we can. So if one fails to decode, the whole list shouldn't.
        safeDecoder : Decode.Decoder (Maybe FileInfo)
        safeDecoder =
            Decode.oneOf
                [ Decode.map Just decodeFileInfo
                , Decode.succeed Nothing
                ]

        ifJust : ( String, Maybe a ) -> Maybe ( String, a )
        ifJust ( str, m ) =
            Maybe.map (\v -> ( str, v )) m
    in
    Decode.keyValuePairs safeDecoder
        |> Decode.map (List.filterMap ifJust)
        |> Decode.map Dict.fromList


empty : Memory
empty =
    Dict.empty


type TimeUpdateEvent
    = Play { time : Float }
    | Seek { to : Float }


update : File -> TimeUpdateEvent -> Memory -> Memory
update file event memory =
    let
        isWithin : number -> number -> number -> Bool
        isWithin amount a b =
            abs (a - b) <= amount

        addEvent : List PlaySession -> List PlaySession
        addEvent sessions =
            case event of
                Play { time } ->
                    case sessions of
                        [] ->
                            [ { start = time, end = time } ]

                        latest :: rest ->
                            if isWithin 1 latest.end time then
                                { start = latest.start, end = time } :: rest

                            else
                                { start = time, end = time } :: latest :: rest

                Seek { to } ->
                    { start = to, end = to } :: sessions

        isShort : PlaySession -> Bool
        isShort { start, end } =
            isWithin 5 start end

        cleanShortSessions : List PlaySession -> List PlaySession
        cleanShortSessions events =
            case events of
                [] ->
                    []

                -- Always keep the latest one, even if it's short
                first :: rest ->
                    first :: List.filter (not << isShort) rest

        limitSize : List PlaySession -> List PlaySession
        limitSize =
            List.take 10

        finish : List PlaySession -> Memory
        finish playSessions =
            Dict.insert file.name
                { currentTime =
                    case event of
                        Play { time } ->
                            time

                        Seek { to } ->
                            to
                , playSessions = playSessions
                , type_ = file.type_
                , size = file.size
                }
                memory
    in
    Dict.get file.name memory
        |> Maybe.unwrap [] .playSessions
        |> addEvent
        |> cleanShortSessions
        |> limitSize
        |> finish
