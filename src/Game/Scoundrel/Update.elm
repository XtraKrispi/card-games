module Game.Scoundrel.Update exposing (..)

import Cards.Logic exposing (deal, isEmpty, placeOnBottom)
import Game.Scoundrel.Model exposing (..)
import Maybe.Extra exposing (values)
import Process
import Task


gameUpdate : GameMsg -> GameModel -> ( GameModel, Cmd GameMsg, Bool )
gameUpdate msg model =
    case msg of
        DealFirstCard ->
            -- TODO : When dealing cards,
            -- keep cards where they were instead of moving them to the front
            case [ model.card1, model.card2, model.card3, model.card4 ] |> values of
                [ card ] ->
                    ( { model
                        | card1 = Just card
                        , card2 = Nothing
                        , card3 = Nothing
                        , card4 = Nothing
                      }
                    , Task.perform (always DealSecondCard) (Process.sleep 500)
                    , False
                    )

                [] ->
                    model.dungeon
                        |> deal
                        |> Maybe.map
                            (\( card, newDungeon ) ->
                                ( { model
                                    | dungeon = newDungeon
                                    , card1 = Just card
                                    , card2 = Nothing
                                    , card3 = Nothing
                                    , card4 = Nothing
                                  }
                                , Task.perform (always DealSecondCard) (Process.sleep 500)
                                , False
                                )
                            )
                        |> Maybe.withDefault ( model, Cmd.none, False )

                _ ->
                    ( model, Cmd.none, False )

        DealSecondCard ->
            model.dungeon
                |> deal
                |> Maybe.map
                    (\( card, newDungeon ) ->
                        ( { model
                            | dungeon = newDungeon
                            , card2 = Just card
                          }
                        , Task.perform (always DealThirdCard) (Process.sleep 500)
                        , False
                        )
                    )
                |> Maybe.withDefault ( model, Cmd.none, False )

        DealThirdCard ->
            model.dungeon
                |> deal
                |> Maybe.map
                    (\( card, newDungeon ) ->
                        ( { model
                            | dungeon = newDungeon
                            , card3 = Just card
                          }
                        , Task.perform (always DealFourthCard) (Process.sleep 500)
                        , False
                        )
                    )
                |> Maybe.withDefault ( model, Cmd.none, False )

        DealFourthCard ->
            model.dungeon
                |> deal
                |> Maybe.map
                    (\( card, newDungeon ) ->
                        ( { model
                            | dungeon = newDungeon
                            , card4 = Just card
                          }
                        , Cmd.none
                        , False
                        )
                    )
                |> Maybe.withDefault ( model, Cmd.none, False )

        SkipRoom ->
            if model.roomAvoided then
                ( model, Cmd.none, False )

            else
                ( { model
                    | roomAvoided = True
                    , dungeon =
                        placeOnBottom
                            (values
                                [ model.card1
                                , model.card2
                                , model.card3
                                , model.card4
                                ]
                            )
                            model.dungeon
                    , hasHealed = False
                    , card1 = Nothing
                    , card2 = Nothing
                    , card3 = Nothing
                    , card4 = Nothing
                  }
                , Task.perform (always DealFirstCard) (Process.sleep 500)
                , False
                )

        SelectCard card ->
            ( { model | selectedCard = Just card }, Cmd.none, False )

        PlayCard behavior ->
            playCard model behavior


playCard model mBehavior =
    let
        applySelection card =
            case ( card, mBehavior, model.weapon ) of
                ( Monster mc, Just WithWeapon, Just weapon ) ->
                    if currentWeaponDamage weapon > mc.damage then
                        removeCard card
                            { model
                                | weapon =
                                    Just { weapon | monsters = mc :: weapon.monsters }
                                , log = ("Attacked the monster with your weapon! Weapon is now worth " ++ String.fromInt (mc.damage - 1) ++ " damage.") :: model.log
                            }

                    else
                        model

                ( Monster mc, _, _ ) ->
                    removeCard card
                        { model
                            | discardPile = Monster mc :: model.discardPile
                            , health = maxHealth (Health 0) (subtractHealth model.health (Health mc.damage))
                            , log = ("Monster attacked you for " ++ String.fromInt mc.damage ++ " damage!") :: model.log
                        }

                ( Weapon wc, _, _ ) ->
                    removeCard card
                        { model
                            | weapon = Just { weaponCard = wc, monsters = [] }
                            , log = ("Equipped a " ++ String.fromInt wc.damage ++ " damage weapon") :: model.log
                        }

                ( HealthPotion hp, _, _ ) ->
                    if model.hasHealed then
                        removeCard card
                            { model
                                | discardPile = HealthPotion hp :: model.discardPile
                                , log = "You've already healed... discarding the health potion" :: model.log
                            }

                    else
                        removeCard card
                            { model
                                | hasHealed = True
                                , discardPile = HealthPotion hp :: model.discardPile
                                , health = minHealth (Health 20) (addHealth hp.health model.health)
                                , log = ("You used the " ++ String.fromInt (toInt hp.health) ++ " health potion") :: model.log
                            }

        newModel =
            model.selectedCard
                |> Maybe.map applySelection
                |> Maybe.withDefault model
    in
    if newModel.health == Health 0 then
        ( { newModel
            | log = "Game Over, you've died." :: newModel.log
            , roomAvoided = False
            , hasHealed = False
            , selectedCard = Nothing
          }
        , Cmd.none
        , True
        )

    else
        case List.length (values [ newModel.card1, newModel.card2, newModel.card3, newModel.card4 ]) of
            1 ->
                if isEmpty newModel.dungeon then
                    ( { newModel
                        | log = "Game Over, you've won!" :: newModel.log
                        , roomAvoided = False
                        , hasHealed = False
                        , selectedCard = Nothing
                      }
                    , Cmd.none
                    , True
                    )

                else
                    ( { newModel
                        | log = "Room complete, next room" :: newModel.log
                        , roomAvoided = False
                        , hasHealed = False
                        , selectedCard = Nothing
                      }
                    , Task.perform (always DealFirstCard) (Process.sleep 500)
                    , False
                    )

            _ ->
                ( { newModel | selectedCard = Nothing }, Cmd.none, False )


removeCard : ScoundrelCard -> GameModel -> GameModel
removeCard card model =
    { model
        | card1 =
            if model.card1 == Just card then
                Nothing

            else
                model.card1
        , card2 =
            if model.card2 == Just card then
                Nothing

            else
                model.card2
        , card3 =
            if model.card3 == Just card then
                Nothing

            else
                model.card3
        , card4 =
            if model.card4 == Just card then
                Nothing

            else
                model.card4
    }


currentWeaponDamage : CurrentWeapon -> Int
currentWeaponDamage { weaponCard, monsters } =
    case monsters of
        x :: _ ->
            -- Only monsters with LESS damage can be fought
            x.damage - 1

        _ ->
            weaponCard.damage
