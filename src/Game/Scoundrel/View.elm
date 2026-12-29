module Game.Scoundrel.View exposing (..)

import Cards.Logic exposing (isEmpty)
import Cards.View exposing (renderCard, renderCardBack)
import Game.Scoundrel.Model exposing (..)
import Game.Scoundrel.Update exposing (currentWeaponDamage)
import Html exposing (Html, button, div, text)
import Html.Attributes exposing (class, classList, style)
import Html.Events exposing (onClick)
import Maybe.Extra as ME


renderScoundrelCard : ScoundrelCard -> Html msg
renderScoundrelCard scoundrelCard =
    let
        description =
            case scoundrelCard of
                Monster m ->
                    "Monster"

                Weapon w ->
                    "Weapon"

                HealthPotion h ->
                    "Health Potion"
    in
    div [ class "flex flex-col items-center" ] [ div [ class "text-white uppercase" ] [ text description ], renderCard (toCard scoundrelCard) ]


renderWeapon : CurrentWeapon -> Html msg
renderWeapon { weaponCard, monsters } =
    (List.map (toCard << Monster) monsters ++ [ toCard (Weapon weaponCard) ])
        |> List.reverse
        |> List.indexedMap (\i c -> div [ class "absolute", style "transform" ("translateX(" ++ String.fromInt (20 * i) ++ "px)") ] [ renderCard c ])
        |> div [ class "relative" ]


gameView : GameModel -> Html GameMsg
gameView model =
    div [ class "felt-table flex flex-col gap-4 items-center h-screen w-screen justify-center" ]
        [ div [ class "flex gap-4" ]
            [ div []
                [ div [ class "invisible" ] [ text "spacer" ]
                , div [ class "h-48 w-34.5" ]
                    [ if isEmpty model.dungeon then
                        div [ class "text-white border border-dashed rounded-md h-full w-full flex justify-center items-center" ] [ text "Dungeon" ]

                      else
                        renderCardBack
                    ]
                ]
            , room model.room
            , div []
                [ div [ class "invisible" ] [ text "spacer" ]
                , div [ class "h-48 w-34.5" ]
                    [ if isEmpty model.discardPile then
                        div [ class "text-white border border-dashed rounded-md h-full w-full flex justify-center items-center" ] [ text "Discard" ]

                      else
                        renderCardBack
                    ]
                ]
            ]
        , div [ class "flex flex-col items-center gap-4 w-full" ]
            [ weaponSection model.weapon
            , div [ class "w-1/2" ] [ healthSection model.health ]
            ]
        , actions model
        , div [ class "absolute left-4 w-1/6" ]
            [ div [ class "text-white" ] [ text "Log" ]
            , div [ class "bg-white h-24 scroll-auto overflow-auto rounded-md p-4" ]
                [ model.log
                    |> List.map (\s -> div [] [ text s ])
                    |> div []
                ]
            ]
        ]


actions : GameModel -> Html GameMsg
actions model =
    let
        selectedCard =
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
    div [ class "absolute right-8 flex flex-col gap-2" ]
        (let
            skipRoomVisible =
                case model.room of
                    ReadyToPlay _ ->
                        not model.roomAvoided

                    _ ->
                        False
         in
         div [ class "text-right" ]
            [ button
                [ classList
                    [ ( "opacity-0", not skipRoomVisible )
                    , ( "opacity-100", skipRoomVisible )
                    ]
                , class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                , onClick SkipRoom
                ]
                [ text "Skip Room" ]
            ]
            :: (case selectedCard of
                    Just (Monster monsterCard) ->
                        [ button
                            [ classList
                                [ ( "opacity-0", ME.isNothing selectedCard )
                                , ( "opacity-100", ME.isJust selectedCard )
                                ]
                            , class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                            , onClick (PlayCard (Just BareHanded))
                            ]
                            [ text "Fight this monster barehanded" ]
                        , model.weapon
                            |> Maybe.andThen
                                (\w ->
                                    if currentWeaponDamage w >= monsterCard.damage then
                                        Just
                                            (button
                                                [ classList
                                                    [ ( "opacity-0", ME.isNothing selectedCard )
                                                    , ( "opacity-100", ME.isJust selectedCard )
                                                    ]
                                                , class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                                                , onClick (PlayCard (Just WithWeapon))
                                                ]
                                                [ text "Fight this monster with your weapon" ]
                                            )

                                    else
                                        Nothing
                                )
                            |> Maybe.withDefault (text "")
                        ]

                    Just (Weapon weaponCard) ->
                        [ button
                            [ classList
                                [ ( "opacity-0", ME.isNothing selectedCard )
                                , ( "opacity-100", ME.isJust selectedCard )
                                ]
                            , class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                            , onClick (PlayCard Nothing)
                            ]
                            [ text "Equip this weapon" ]
                        ]

                    Just (HealthPotion healthPotionCard) ->
                        [ button
                            [ classList
                                [ ( "opacity-0", ME.isNothing selectedCard )
                                , ( "opacity-100", ME.isJust selectedCard )
                                ]
                            , class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                            , onClick (PlayCard Nothing)
                            ]
                            [ text "Use this health potion" ]
                        ]

                    Nothing ->
                        []
               )
        )


weaponSection : Maybe CurrentWeapon -> Html msg
weaponSection mWeapon =
    div [ class "h-48 w-34.5" ]
        [ case mWeapon of
            Just w ->
                renderWeapon w

            Nothing ->
                div [ class "text-white border border-dashed rounded-md h-full w-full flex justify-center items-center" ] [ text "No Weapon" ]
        ]


healthSection : Health -> Html msg
healthSection (Health health) =
    div [ class "w-full" ]
        [ div [ class "text-white" ] [ text ("HP: " ++ String.fromInt health) ]
        , div [ class "w-full border bg-gray-200" ]
            [ let
                hpCalc =
                    "calc(100% * " ++ String.fromInt health ++ " / 20)"
              in
              div [ style "width" hpCalc, class "h-8 bg-red-600 p-2" ] []
            ]
        ]


room : RoomState -> Html GameMsg
room roomState =
    let
        ( cards, selectedCard ) =
            case roomState of
                NotStarted ->
                    ( [ Nothing, Nothing, Nothing, Nothing ], Nothing )

                DealingFirstCard mCard ->
                    ( [ mCard, Nothing, Nothing, Nothing ], Nothing )

                DealingSecondCard firstCard ->
                    ( [ Just firstCard, Nothing, Nothing, Nothing ], Nothing )

                DealingThirdCard firstCard secondCard ->
                    ( [ Just firstCard
                      , Just secondCard
                      , Nothing
                      , Nothing
                      ]
                    , Nothing
                    )

                DealingFourthCard firstCard secondCard thirdCard ->
                    ( [ Just firstCard
                      , Just secondCard
                      , Just thirdCard
                      , Nothing
                      ]
                    , Nothing
                    )

                ReadyToPlay p ->
                    ( [ Just p.firstCard
                      , Just p.secondCard
                      , Just p.thirdCard
                      , Just p.fourthCard
                      ]
                    , p.selectedCard
                    )

                FirstCardPlayed p ->
                    ( [ p.firstCard, p.secondCard, p.thirdCard, p.fourthCard ], p.selectedCard )

                SecondCardPlayed p ->
                    ( [ p.firstCard, p.secondCard, p.thirdCard, p.fourthCard ], p.selectedCard )

                ThirdCardPlayed p ->
                    ( [ p.firstCard, p.secondCard, p.thirdCard, p.fourthCard ], p.selectedCard )

        renderCard isSelected mC =
            mC
                |> Maybe.map
                    (\c ->
                        div
                            [ onClick (SelectCard c)
                            , classList [ ( "scale-105 bg-blue-400 rounded-md drop-shadow-lg", isSelected ) ]
                            , class "hover:scale-105 hover:cursor-pointer hover:drop-shadow-lg h-48 w-34.5 transition-all"
                            ]
                            [ renderScoundrelCard c ]
                    )
                |> Maybe.withDefault
                    (div []
                        [ div [ class "invisible" ] [ text "spacer" ]
                        , div [ class "h-48 w-34.5" ] [ div [ class "text-white border border-dashed rounded-md h-full w-full flex justify-center items-center" ] [] ]
                        ]
                    )
    in
    cards
        |> List.map (\c -> renderCard (selectedCard == c) c)
        |> div [ class "flex gap-4" ]
