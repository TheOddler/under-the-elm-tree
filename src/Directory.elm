module Directory exposing (..)

import Dict exposing (Dict)
import File exposing (File)
import Maybe.Extra as Maybe


type alias DirName =
    String


type alias FileName =
    String


type Directory
    = Directory
        { audioFiles : Dict FileName File
        , image : Maybe File
        , subDirs : Dict DirName Directory
        }


type alias DirPath =
    List DirName


empty : Directory
empty =
    Directory
        { audioFiles = Dict.empty
        , image = Nothing
        , subDirs = Dict.empty
        }


parse : List File -> Directory
parse files =
    let
        filePath : File -> List String
        filePath file =
            String.split "/" file.webkitRelativePath

        addFile : File -> Directory -> Directory
        addFile file =
            addFileAt (filePath file) file

        addFileAt : List String -> File -> Directory -> Directory
        addFileAt path file (Directory dir) =
            case path of
                [] ->
                    Directory dir

                [ fileName ] ->
                    if File.isAudioFile file then
                        Directory
                            { dir
                                | audioFiles = Dict.insert fileName file dir.audioFiles
                            }

                    else if File.isImageFile file && Maybe.isNothing dir.image then
                        Directory
                            { dir
                                | image = Just file
                            }

                    else
                        -- Discard other files
                        Directory dir

                dirName :: restOfPath ->
                    let
                        subDir : Directory
                        subDir =
                            Dict.get dirName dir.subDirs
                                |> Maybe.withDefault empty

                        updatedSubDir : Directory
                        updatedSubDir =
                            addFileAt restOfPath file subDir
                    in
                    Directory
                        { dir
                            | subDirs = Dict.insert dirName updatedSubDir dir.subDirs
                        }
    in
    List.foldl addFile empty files


getAt : List String -> Directory -> Maybe Directory
getAt path (Directory dir) =
    case path of
        [] ->
            Just <| Directory dir

        dirName :: restOfPath ->
            Dict.get dirName dir.subDirs |> Maybe.andThen (getAt restOfPath)
