module Game.Scoundrel.View exposing (..)

import Cards.Logic exposing (isEmpty)
import Cards.View exposing (renderCard, renderCardBack)
import Flags exposing (StaticUrls)
import Game.Scoundrel.Model exposing (..)
import Game.Scoundrel.Update exposing (currentWeaponDamage)
import Html exposing (Html, button, div, text)
import Html.Attributes exposing (class, classList, style)
import Html.Events exposing (onClick)
import Maybe.Extra as ME


renderScoundrelCard : StaticUrls -> ScoundrelCard -> Html msg
renderScoundrelCard urls scoundrelCard =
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
    div [ class "flex flex-col items-center" ] [ div [ class "text-white uppercase" ] [ text description ], renderCard urls (toCard scoundrelCard) ]


renderWeapon : StaticUrls -> CurrentWeapon -> Html msg
renderWeapon urls { weaponCard, monsters } =
    (List.map (toCard << Monster) monsters ++ [ toCard (Weapon weaponCard) ])
        |> List.reverse
        |> List.indexedMap (\i c -> div [ class "absolute", style "transform" ("translateX(" ++ String.fromInt (20 * i) ++ "px)") ] [ renderCard urls c ])
        |> div [ class "relative" ]


gameView : StaticUrls -> Bool -> GameModel -> Html GameMsg
gameView urls readonly model =
    div [ class "felt-table flex flex-col gap-4 items-center h-screen w-screen justify-center" ]
        [ div [ class "flex gap-4" ]
            [ div []
                [ div [ class "invisible" ] [ text "spacer" ]
                , div [ class "h-48 w-34.5" ]
                    [ if isEmpty model.dungeon then
                        div [ class "text-white border border-dashed rounded-md h-full w-full flex justify-center items-center" ] [ text "Dungeon" ]

                      else
                        renderCardBack urls
                    ]
                ]
            , room urls readonly model
            , div []
                [ div [ class "invisible" ] [ text "spacer" ]
                , div [ class "h-48 w-34.5" ]
                    [ if isEmpty model.discardPile then
                        div [ class "text-white border border-dashed rounded-md h-full w-full flex justify-center items-center" ] [ text "Discard" ]

                      else
                        renderCardBack urls
                    ]
                ]
            ]
        , div [ class "flex flex-col items-center gap-4 w-full" ]
            [ weaponSection urls model.weapon
            , div [ class "w-1/2" ] [ healthSection model.health ]
            ]
        , if readonly then
            text ""

          else
            actions model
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
    div [ class "absolute right-8 flex flex-col gap-2" ]
        (let
            skipRoomVisible =
                [ model.card1, model.card2, model.card3, model.card4 ]
                    |> ME.values
                    |> List.length
                    |> (\l -> l == 4 && not model.roomAvoided)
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
            :: (case model.selectedCard of
                    Just (Monster monsterCard) ->
                        [ button
                            [ class "text-white p-2 opacity-100 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                            , onClick (PlayCard (Just BareHanded))
                            ]
                            [ text "Fight this monster barehanded" ]
                        , model.weapon
                            |> Maybe.andThen
                                (\w ->
                                    if currentWeaponDamage w >= monsterCard.damage then
                                        Just
                                            (button
                                                [ class "text-white opacity-100 p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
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
                            [ class "text-white opacity-100 p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                            , onClick (PlayCard Nothing)
                            ]
                            [ text "Equip this weapon" ]
                        ]

                    Just (HealthPotion healthPotionCard) ->
                        [ button
                            [ class "text-white opacity-100 p-2 rounded-md bg-blue-600 hover:bg-blue-700 transition-all shadow-md active:shadow-none active:translate-y-0.5 cursor-pointer"
                            , onClick (PlayCard Nothing)
                            ]
                            [ text "Use this health potion" ]
                        ]

                    Nothing ->
                        []
               )
        )


weaponSection : StaticUrls -> Maybe CurrentWeapon -> Html msg
weaponSection urls mWeapon =
    div [ class "h-48 w-34.5" ]
        [ case mWeapon of
            Just w ->
                renderWeapon urls w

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
              div [ style "width" hpCalc, class "h-8 bg-red-600" ] []
            ]
        ]


room : StaticUrls -> Bool -> GameModel -> Html GameMsg
room urls readonly model =
    let
        renderCard isSelected mC =
            mC
                |> Maybe.map
                    (\c ->
                        div
                            ([ classList
                                [ ( "scale-105 bg-blue-400 rounded-md drop-shadow-lg", isSelected )
                                , ( "hover:scale-105 hover:cursor-pointer hover:drop-shadow-lg", not readonly )
                                ]
                             , class " h-48 w-34.5 transition-all"
                             ]
                                ++ (if readonly then
                                        []

                                    else
                                        [ onClick (SelectCard c) ]
                                   )
                            )
                            [ renderScoundrelCard urls c ]
                    )
                |> Maybe.withDefault
                    (div []
                        [ div [ class "invisible" ] [ text "spacer" ]
                        , div [ class "h-48 w-34.5" ] [ div [ class "text-white border border-dashed rounded-md h-full w-full flex justify-center items-center" ] [] ]
                        ]
                    )
    in
    [ model.card1, model.card2, model.card3, model.card4 ]
        |> List.map (\c -> renderCard (model.selectedCard == c) c)
        |> div [ class "flex gap-4" ]
