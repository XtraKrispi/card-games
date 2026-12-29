module Game.Scoundrel.Update exposing (..)

import Cards.Logic exposing (deal, placeOnBottom)
import Game.Scoundrel.Model exposing (..)
import List.Extra as LE
import Process
import Task


gameUpdate : GameMsg -> GameModel -> ( GameModel, Cmd GameMsg )
gameUpdate msg model =
    case msg of
        DealFirstCard ->
            case model.room of
                DealingFirstCard (Just card) ->
                    ( { model
                        | dungeon = model.dungeon
                        , room = DealingSecondCard card
                      }
                    , Task.perform (always DealSecondCard) (Process.sleep 500)
                    )

                DealingFirstCard Nothing ->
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

                _ ->
                    ( model, Cmd.none )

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
                                    , room = ReadyToPlay (ReadyToPlayState [ firstCard, secondCard, thirdCard, toScoundrelCard card ] Nothing)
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
                        , dungeon = placeOnBottom (List.map toCard r.cards) model.dungeon
                        , room = DealingFirstCard Nothing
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
                                    | selectedCard = Just card
                                }
                      }
                    , Cmd.none
                    )

                _ ->
                    ( model, Cmd.none )

        PlayCard behavior ->
            playCard model behavior


playCard model mBehavior =
    let
        applySelection cards card =
            case ( ( model.room, card, mBehavior ), model.weapon ) of
                ( ( ReadyToPlay r, Monster mc, Just WithWeapon ), Just weapon ) ->
                    if currentWeaponDamage weapon > mc.damage then
                        ( { model
                            | room =
                                FirstCardPlayed
                                    { played = card, remaining = cards, selectedCard = Nothing }
                            , weapon = Just { weapon | monsters = mc :: weapon.monsters }
                          }
                        , Cmd.none
                        )

                    else
                        ( model, Cmd.none )

                ( ( ReadyToPlay r, Monster mc, _ ), _ ) ->
                    ( { model
                        | discardPile = mc.originalCard :: model.discardPile
                        , room =
                            FirstCardPlayed
                                { played = card, remaining = cards, selectedCard = Nothing }
                      }
                    , Cmd.none
                    )

                ( ( ReadyToPlay r, Weapon wc, _ ), _ ) ->
                    ( model, Cmd.none )

                ( ( ReadyToPlay r, HealthPotion hp, _ ), _ ) ->
                    ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )
    in
    case model.room of
        ReadyToPlay r ->
            r.selectedCard
                |> Maybe.map (applySelection r.cards)
                |> Maybe.withDefault ( model, Cmd.none )

        _ ->
            ( model, Cmd.none )


currentWeaponDamage : CurrentWeapon -> Int
currentWeaponDamage { weaponCard, monsters } =
    case monsters of
        x :: _ ->
            -- Only monsters with LESS damage can be fought
            x.damage - 1

        _ ->
            weaponCard.damage
