module Game.Scoundrel exposing (..)

import Cards.Logic exposing (deal, emptyDeck, placeOnBottom)
import Cards.Model exposing (Rank(..), Suit(..))
import Game.Scoundrel.Model exposing (..)
import Game.Scoundrel.View exposing (gameView)
import Html exposing (Html, div)
import Process
import Random
import Random.List as Random
import Task


init : ( Model, Cmd Msg )
init =
    ( Initializing, Random.generate DeckShuffled (Random.shuffle deck) )


initializedUpdate : GameMsg -> GameModel -> ( GameModel, Cmd GameMsg )
initializedUpdate msg model =
    case msg of
        DealFirstCard ->
            model.dungeon
                |> deal
                |> Maybe.map
                    (\( card, newDungeon ) ->
                        ( { model
                            | dungeon = newDungeon
                            , room = DealingSecondCard (toScoundrelCard card)
                          }
                        , Task.perform (always DealSecondCard) (Process.sleep 500)
                        )
                    )
                |> Maybe.withDefault ( model, Cmd.none )

        DealSecondCard ->
            case model.room of
                DealingSecondCard firstCard ->
                    model.dungeon
                        |> deal
                        |> Maybe.map
                            (\( card, newDungeon ) ->
                                ( { model
                                    | dungeon = newDungeon
                                    , room = DealingThirdCard firstCard (toScoundrelCard card)
                                  }
                                , Task.perform (always DealThirdCard) (Process.sleep 500)
                                )
                            )
                        |> Maybe.withDefault ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        DealThirdCard ->
            case model.room of
                DealingThirdCard firstCard secondCard ->
                    model.dungeon
                        |> deal
                        |> Maybe.map
                            (\( card, newDungeon ) ->
                                ( { model
                                    | dungeon = newDungeon
                                    , room = DealingFourthCard firstCard secondCard (toScoundrelCard card)
                                  }
                                , Task.perform (always DealFourthCard) (Process.sleep 500)
                                )
                            )
                        |> Maybe.withDefault ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        DealFourthCard ->
            case model.room of
                DealingFourthCard firstCard secondCard thirdCard ->
                    model.dungeon
                        |> deal
                        |> Maybe.map
                            (\( card, newDungeon ) ->
                                ( { model
                                    | dungeon = newDungeon
                                    , room = ReadyToPlay (ReadyToPlayState [ ( firstCard, False ), ( secondCard, False ), ( thirdCard, False ), ( toScoundrelCard card, False ) ])
                                  }
                                , Cmd.none
                                )
                            )
                        |> Maybe.withDefault ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        SkipRoom ->
            case ( model.room, model.roomAvoided ) of
                ( ReadyToPlay r, False ) ->
                    ( { model
                        | roomAvoided = True
                        , dungeon = placeOnBottom (List.map (toCard << Tuple.first) r.cards) model.dungeon
                        , room = DealingFirstCard
                        , hasHealed = False
                      }
                    , Task.perform (always DealFirstCard) (Process.sleep 500)
                    )

                _ ->
                    ( model, Cmd.none )

        SelectCard card ->
            case model.room of
                ReadyToPlay r ->
                    ( { model
                        | room =
                            ReadyToPlay
                                { r
                                    | cards =
                                        r.cards
                                            |> List.map
                                                (\( c, s ) ->
                                                    if card == c then
                                                        ( c, not s )

                                                    else
                                                        ( c, False )
                                                )
                                }
                      }
                    , Cmd.none
                    )

                _ ->
                    ( model, Cmd.none )

        PlayCard Nothing ->
            ( model, Cmd.none )

        PlayCard (Just behavior) ->
            ( model, Cmd.none )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        DeckShuffled d ->
            ( Initialized
                { dungeon = d
                , health = Health 20
                , roomAvoided = False
                , room = DealingFirstCard
                , discardPile = emptyDeck
                , weapon = Nothing
                , hasHealed = False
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
                    initializedUpdate msg_ mdl |> Tuple.mapBoth Initialized (Cmd.map InitializedMsg)

                _ ->
                    ( model, Cmd.none )


view : Model -> Html Msg
view model =
    case model of
        Initializing ->
            div [] []

        Initialized gameModel ->
            gameModel |> gameView |> Html.map InitializedMsg
