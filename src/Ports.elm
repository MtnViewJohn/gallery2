-- Ports.elm
port module Ports exposing (..)

port scrollToElement : String -> Cmd msg

port scrolledToElement : (String -> msg) -> Sub msg
