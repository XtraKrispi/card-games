module Game.Scoundrel exposing (..)

import Cards.Logic exposing (emptyDeck)
import Cards.Model exposing (Rank(..), Suit(..))
import Flags exposing (StaticUrls)
import Game.Scoundrel.Model exposing (..)
import Game.Scoundrel.Update exposing (gameUpdate)
import Game.Scoundrel.View exposing (gameView)
import Html exposing (Html, div, span, text)
import Html.Attributes exposing (class)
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
                    let
                        ( updatedModel, cmd, isGameOver ) =
                            gameUpdate msg_ mdl
                    in
                    if isGameOver then
                        ( GameOver updatedModel, Cmd.map InitializedMsg cmd )

                    else
                        ( Initialized updatedModel, Cmd.map InitializedMsg cmd )

                _ ->
                    ( model, Cmd.none )

        GameOverMsg msg_ ->
            ( model, Cmd.none )


view : StaticUrls -> Model -> Html Msg
view urls model =
    case model of
        Initializing ->
            div [] []

        Initialized gameModel ->
            div []
                [ div [ class "hidden" ] []
                , div [ class "transition-all" ] [ gameModel |> gameView urls False |> Html.map InitializedMsg ]
                ]

        GameOver gameModel ->
            div []
                [ div [ class "z-20 absolute h-screen w-screen flex items-center justify-center" ] [ span [ class "text-2xl bg-white p-4 rounded-md drop-shadow-md" ] [ text "Game Over" ] ]
                , div [ class "transition-all blur-xs" ] [ gameModel |> gameView urls True |> Html.map GameOverMsg ]
                ]
