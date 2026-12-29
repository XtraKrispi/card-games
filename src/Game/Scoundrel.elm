module Game.Scoundrel exposing (..)

import Cards.Logic exposing (emptyDeck)
import Cards.Model exposing (Rank(..), Suit(..))
import Game.Scoundrel.Model exposing (..)
import Game.Scoundrel.Update exposing (gameUpdate)
import Game.Scoundrel.View exposing (gameView)
import Html exposing (Html, div)
import Process
import Random
import Random.List as Random
import Task


init : ( Model, Cmd Msg )
init =
    ( Initializing, Random.generate DeckShuffled (Random.shuffle deck) )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        DeckShuffled d ->
            ( Initialized
                { dungeon = d
                , health = Health 20
                , roomAvoided = False
                , card1 = Nothing
                , card2 = Nothing
                , card3 = Nothing
                , card4 = Nothing
                , selectedCard = Nothing
                , discardPile = emptyDeck
                , weapon = Nothing
                , hasHealed = False
                , log = []
                }
            , Task.perform
                (always
                    (InitializedMsg DealFirstCard)
                )
                (Process.sleep 500)
            )

        InitializedMsg msg_ ->
            case model of
                Initialized mdl ->
                    gameUpdate msg_ mdl |> Tuple.mapBoth Initialized (Cmd.map InitializedMsg)

                _ ->
                    ( model, Cmd.none )


view : Model -> Html Msg
view model =
    case model of
        Initializing ->
            div [] []

        Initialized gameModel ->
            gameModel |> gameView |> Html.map InitializedMsg
