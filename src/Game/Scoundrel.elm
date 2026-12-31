module Game.Scoundrel exposing (..)

import Cards.Logic exposing (emptyDeck)
import Cards.Model exposing (Rank(..), Suit(..))
import Flags exposing (StaticUrls)
import Game.Scoundrel.Model exposing (..)
import Game.Scoundrel.Update exposing (gameUpdate)
import Game.Scoundrel.View exposing (gameView)
import Html exposing (Html, button, div, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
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

        GameOverMsg _ ->
            ( model, Cmd.none )

        PlayAgain ->
            init

        GoHome ->
            ( model, Cmd.none )


view : StaticUrls -> Model -> Html Msg
view urls model =
    case model of
        Initializing ->
            div [] []

        Initialized gameModel ->
            div []
                [ div [ class "z-20 absolute top-2 left-2" ] [ button [ onClick GoHome, class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer" ] [ text "Go Home" ] ]
                , div [ class "transition-all" ] [ gameModel |> gameView urls False |> Html.map InitializedMsg ]
                ]

        GameOver gameModel ->
            div []
                [ div [ class "z-20 absolute h-screen w-screen flex flex-col gap-2 items-center justify-center" ]
                    [ div [ class "bg-white p-4 rounded-md drop-shadow-md flex flex-col gap-2" ]
                        [ div [ class "text-2xl text-center" ]
                            [ text "Game Over"
                            ]
                        , div [ class "flex gap-2" ]
                            [ button [ onClick PlayAgain, class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer" ] [ text "Play Again" ]
                            , button [ onClick GoHome, class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer" ] [ text "Go Home" ]
                            ]
                        ]
                    ]
                , div [ class "transition-all blur-xs" ] [ gameModel |> gameView urls True |> Html.map GameOverMsg ]
                ]
