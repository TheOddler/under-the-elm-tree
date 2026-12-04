module Memory exposing (..)

import Dict exposing (Dict)
import File exposing (File)
import List.Extra as List
import Maybe.Extra as Maybe


type alias PlaySession =
    { start : Float, end : Float }


type alias FileInfo =
    { -- Stable current time that I'll try to never change, so if I move away from playSessions as a concept I won't loose progress
      currentTime : Float
    , playSessions : List PlaySession
    , -- Used to guess files when they are renamed
      type_ : String
    , size : Int
    }


type alias Memory =
    Dict File.Name FileInfo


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
