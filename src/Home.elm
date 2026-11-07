module Home exposing (main)

import Html exposing (..)
import Html.Attributes exposing (..)
import Json.Decode as JD
import Http
import Browser

main : Program String Model Msg
main =
  Browser.element
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }

type alias DesignList = List Int

type alias Model = 
  { backend: String
  , designs: DesignList
  }

init : String -> ( Model, Cmd Msg )
init backend_ =
  ( { backend = backend_
    , designs = [51, 43, 395, 404, 256, 519, 185, 904, 772, 621, 960, 865]
    }
  , getFaves backend_ 12
  )


type Msg =
  NewFaves (Result Http.Error DesignList)

update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
  case msg of
    NewFaves favesResult ->
      case favesResult of
        Ok faves ->
          ( {model | designs = faves}
          , Cmd.none
          )
        Err _ -> (model, Cmd.none)


subscriptions : Model -> Sub Msg
subscriptions _ = Sub.none

faveItem : String -> Int -> Html Msg
faveItem backend fave =
  td []
  [ a [href ("/gallery2/index.html#design/" ++ String.fromInt fave) ]
    [ img [src (backend ++ "/data/smallthumb/" ++ String.fromInt fave), alt "art"] []
    ]
  ]

faveRows : String -> DesignList -> List (Html Msg)
faveRows backend faves =
  case faves of
    left :: right :: rest ->
      (tr [] [(faveItem backend left), (faveItem backend right)])
      :: (faveRows backend rest)
    _ -> []

view : Model -> Html Msg
view model =
  table [class "art"]
  (faveRows model.backend model.designs)


getFaves : String -> Int -> Cmd Msg
getFaves backend num =
  Http.request
  { method = "GET"
  , headers = []
  , url = backend ++ "/home/" ++ String.fromInt num
  , body = Http.emptyBody
  , expect = Http.expectJson NewFaves decodeFaveList
  , timeout = Nothing
  , tracker = Nothing
  }

decodeFaveList : JD.Decoder DesignList
decodeFaveList =
  JD.field "thumbids" (JD.list JD.int)
