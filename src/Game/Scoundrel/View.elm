module Game.Scoundrel.View exposing (..)

import Cards.Logic exposing (isEmpty)
import Cards.View exposing (renderCard, renderCardBack)
import Game.Scoundrel.Model exposing (..)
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
        ]


actions : GameModel -> Html GameMsg
actions model =
    let
        selectedCard =
            case model.room of
                ReadyToPlay r ->
                    r.cards
                        |> List.filter Tuple.second
                        |> List.head
                        |> Maybe.map Tuple.first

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
                        , case model.weapon of
                            Just w ->
                                -- Check if the weapon would work against this monster
                                if True then
                                    button
                                        [ classList
                                            [ ( "opacity-0", ME.isNothing selectedCard )
                                            , ( "opacity-100", ME.isJust selectedCard )
                                            ]
                                        , class "text-white p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                                        , onClick (PlayCard (Just WithWeapon))
                                        ]
                                        [ text "Fight this monster with your weapon" ]

                                else
                                    text ""

                            Nothing ->
                                text ""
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
                div [] []

            Nothing ->
                div [ class "text-white border border-dashed rounded-md h-full w-full flex justify-center items-center" ] [ text "No Weapon" ]
        ]


healthSection : Health -> Html msg
healthSection (Health health) =
    div [ class "w-full" ]
        [ div [ class "text-white" ] [ text ("HP: " ++ String.fromInt health) ]
        , div [ class "w-full border" ]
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
        cards =
            case roomState of
                NotStarted ->
                    [ Nothing, Nothing, Nothing, Nothing ]

                DealingFirstCard ->
                    [ Nothing, Nothing, Nothing, Nothing ]

                DealingSecondCard firstCard ->
                    [ Just ( firstCard, False ), Nothing, Nothing, Nothing ]

                DealingThirdCard firstCard secondCard ->
                    [ Just ( firstCard, False )
                    , Just ( secondCard, False )
                    , Nothing
                    , Nothing
                    ]

                DealingFourthCard firstCard secondCard thirdCard ->
                    [ Just ( firstCard, False )
                    , Just ( secondCard, False )
                    , Just ( thirdCard, False )
                    , Nothing
                    ]

                ReadyToPlay p ->
                    List.map Just p.cards

                FirstCardPlayed p ->
                    List.map Just p.remaining

                SecondCardPlayed p ->
                    List.map Just p.remaining

                ThirdCardPlayed p ->
                    List.map Just p.remaining

        renderCard mC =
            mC
                |> Maybe.map
                    (\( c, isSelected ) ->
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
        |> List.map renderCard
        |> div [ class "flex gap-4" ]
