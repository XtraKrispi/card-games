module Game.Scoundrel.Update exposing (..)

import Cards.Logic exposing (deal, placeOnBottom)
import Game.Scoundrel.Model exposing (..)
import Maybe.Extra exposing (values)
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
                                    , room =
                                        ReadyToPlay
                                            { firstCard = firstCard
                                            , secondCard = secondCard
                                            , thirdCard = thirdCard
                                            , fourthCard = toScoundrelCard card
                                            , selectedCard = Nothing
                                            }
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
                        , dungeon =
                            placeOnBottom
                                (List.map toCard
                                    [ r.firstCard
                                    , r.secondCard
                                    , r.thirdCard
                                    , r.fourthCard
                                    ]
                                )
                                model.dungeon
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

                FirstCardPlayed r ->
                    ( { model
                        | room =
                            FirstCardPlayed
                                { r
                                    | selectedCard = Just card
                                }
                      }
                    , Cmd.none
                    )

                SecondCardPlayed r ->
                    ( { model
                        | room =
                            SecondCardPlayed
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
        applySelection card =
            case ( ( model.room, card, mBehavior ), model.weapon ) of
                ( ( ReadyToPlay r, Monster mc, Just WithWeapon ), Just weapon ) ->
                    if currentWeaponDamage weapon > mc.damage then
                        ( { model
                            | room = transitionFromReady card r
                            , weapon = Just { weapon | monsters = mc :: weapon.monsters }
                            , log = ("Attacked the monster with your weapon! Weapon is now worth " ++ String.fromInt (mc.damage - 1) ++ " damage.") :: model.log
                          }
                        , Cmd.none
                        )

                    else
                        ( model, Cmd.none )

                ( ( ReadyToPlay r, Monster mc, _ ), _ ) ->
                    ( { model
                        | discardPile = mc.originalCard :: model.discardPile
                        , room = transitionFromReady card r
                        , health = maxHealth (Health 0) (subtractHealth model.health (Health mc.damage))
                        , log = ("Monster attacked you for " ++ String.fromInt mc.damage ++ " damage!") :: model.log
                      }
                    , Cmd.none
                    )

                ( ( ReadyToPlay r, Weapon wc, _ ), _ ) ->
                    ( { model
                        | weapon =
                            Just
                                { weaponCard = wc
                                , monsters = []
                                }
                        , room = transitionFromReady card r
                        , log = ("Equipped a " ++ String.fromInt wc.damage ++ " damage weapon") :: model.log
                      }
                    , Cmd.none
                    )

                ( ( ReadyToPlay r, HealthPotion hp, _ ), _ ) ->
                    if model.hasHealed then
                        ( { model
                            | discardPile = hp.originalCard :: model.discardPile
                            , room = transitionFromReady card r
                            , log = "You've already healed... discarding the health potion" :: model.log
                          }
                        , Cmd.none
                        )

                    else
                        ( { model
                            | hasHealed = True
                            , discardPile = hp.originalCard :: model.discardPile
                            , room = transitionFromReady card r
                            , health = minHealth (Health 20) (addHealth hp.health model.health)
                            , log = ("You used the " ++ String.fromInt (toInt hp.health) ++ " health potion") :: model.log
                          }
                        , Cmd.none
                        )

                ( ( FirstCardPlayed r, Monster mc, Just WithWeapon ), Just weapon ) ->
                    if currentWeaponDamage weapon > mc.damage then
                        ( { model
                            | room = nextPlayedCardState card r |> Maybe.withDefault (FirstCardPlayed r)
                            , weapon = Just { weapon | monsters = mc :: weapon.monsters }
                            , log = ("Attacked the monster with your weapon! Weapon is now worth " ++ String.fromInt (mc.damage - 1) ++ " damage.") :: model.log
                          }
                        , Cmd.none
                        )

                    else
                        ( model, Cmd.none )

                ( ( FirstCardPlayed r, Monster mc, _ ), _ ) ->
                    ( { model
                        | discardPile = mc.originalCard :: model.discardPile
                        , room = nextPlayedCardState card r |> Maybe.withDefault (FirstCardPlayed r)
                        , health = maxHealth (Health 0) (subtractHealth model.health (Health mc.damage))
                        , log = ("Monster attacked you for " ++ String.fromInt mc.damage ++ " damage!") :: model.log
                      }
                    , Cmd.none
                    )

                _ ->
                    ( model, Cmd.none )

        selected =
            case model.room of
                ReadyToPlay r ->
                    r.selectedCard

                FirstCardPlayed r ->
                    r.selectedCard

                SecondCardPlayed r ->
                    r.selectedCard

                _ ->
                    Nothing
    in
    selected
        |> Maybe.map applySelection
        |> Maybe.withDefault ( model, Cmd.none )


currentWeaponDamage : CurrentWeapon -> Int
currentWeaponDamage { weaponCard, monsters } =
    case monsters of
        x :: _ ->
            -- Only monsters with LESS damage can be fought
            x.damage - 1

        _ ->
            weaponCard.damage


transitionFromReady : ScoundrelCard -> ReadyToPlayState -> RoomState
transitionFromReady playedCard { firstCard, secondCard, thirdCard, fourthCard } =
    FirstCardPlayed
        { played = playedCard
        , firstCard =
            if playedCard == firstCard then
                Nothing

            else
                Just firstCard
        , secondCard =
            if playedCard == secondCard then
                Nothing

            else
                Just secondCard
        , thirdCard =
            if playedCard == thirdCard then
                Nothing

            else
                Just thirdCard
        , fourthCard =
            if playedCard == fourthCard then
                Nothing

            else
                Just fourthCard
        , selectedCard = Nothing
        }


nextPlayedCardState : ScoundrelCard -> PlayedCardState -> Maybe RoomState
nextPlayedCardState playedCard { firstCard, secondCard, thirdCard, fourthCard } =
    let
        model =
            { played = playedCard
            , firstCard =
                if Just playedCard == firstCard then
                    Nothing

                else
                    firstCard
            , secondCard =
                if Just playedCard == secondCard then
                    Nothing

                else
                    secondCard
            , thirdCard =
                if Just playedCard == thirdCard then
                    Nothing

                else
                    thirdCard
            , fourthCard =
                if Just playedCard == fourthCard then
                    Nothing

                else
                    fourthCard
            , selectedCard = Nothing
            }
    in
    case List.length (values [ model.firstCard, model.secondCard, model.thirdCard, model.fourthCard ]) of
        2 ->
            Just (SecondCardPlayed model)

        3 ->
            Just (ThirdCardPlayed model)

        _ ->
            Nothing



-- type alias ReadyToPlayState =
--     { firstCard : ScoundrelCard
--     , secondCard : ScoundrelCard
--     , thirdCard : ScoundrelCard
--     , fourthCard : ScoundrelCard
--     , selectedCard : Maybe ScoundrelCard
--     }
-- type alias PlayedCardState =
--     { played : ScoundrelCard
--     , firstCard : Maybe ScoundrelCard
--     , secondCard : Maybe ScoundrelCard
--     , thirdCard : Maybe ScoundrelCard
--     , fourthCard : Maybe ScoundrelCard
--     , selectedCard : Maybe ScoundrelCard
--     }
