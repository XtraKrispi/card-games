module Main exposing (main)

import Browser
import Cards.Model exposing (Rank(..), Suit(..))
import Cards.View exposing (renderCard)
import Flags exposing (StaticUrls)
import Game.Scoundrel as S
import Game.Scoundrel.Model as S
import Html exposing (..)
import Html.Attributes exposing (attribute, class, src)
import Html.Events exposing (onClick)
import Svg exposing (svg, use)
import Svg.Attributes as SA



-- Card games:
-- Scoundrel (http://stfj.net/art/2011/Scoundrel.pdf)
-- Regicide (https://www.regicidegame.com/site_files/33132/upload_files/RegicideRulesA4.pdf)


main : Program StaticUrls Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }


type alias RegicideModel =
    {}


type Game
    = Scoundrel
    | Regicide


type Page
    = GameSelectionP
    | ScoundrelP S.Model
    | RegicideP RegicideModel


type alias Model =
    { page : Page
    , staticUrls : StaticUrls
    }


init : StaticUrls -> ( Model, Cmd Msg )
init flags =
    ( { page = GameSelectionP, staticUrls = flags }, Cmd.none )


type Msg
    = SelectGame Game
    | ScoundrelGameMsg S.Msg


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        SelectGame Scoundrel ->
            let
                ( mdl, cmd ) =
                    S.init
            in
            ( { model | page = ScoundrelP mdl }, Cmd.map ScoundrelGameMsg cmd )

        SelectGame Regicide ->
            ( model, Cmd.none )

        ScoundrelGameMsg sMsg ->
            case model.page of
                ScoundrelP sMdl ->
                    let
                        ( newMdl, newCmd ) =
                            S.update sMsg sMdl
                    in
                    ( { model | page = ScoundrelP newMdl }, Cmd.map ScoundrelGameMsg newCmd )

                _ ->
                    ( model, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.none


view : Model -> Html Msg
view model =
    div []
        [ case model.page of
            GameSelectionP ->
                div []
                    [ div [ class "hidden" ]
                        [ img [ src model.staticUrls.cardBackUrl ] []
                        , div [] [ img [ src model.staticUrls.cardFrontUrl ] [] ]
                        ]
                    , button [ onClick (SelectGame Scoundrel) ] [ text "Scoundrel" ]
                    , button [ onClick (SelectGame Regicide) ] [ text "Regicide" ]
                    ]

            ScoundrelP scoundrelModel ->
                Html.map ScoundrelGameMsg (S.view model.staticUrls scoundrelModel)

            RegicideP regicideModel ->
                div [] []
        ]



{-
   <svg viewBox="0 948 238 332" width="238" height="332"><use xlink:href="/card-fronts.svg"></use></svg>
-}
