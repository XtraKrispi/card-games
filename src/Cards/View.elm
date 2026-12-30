module Cards.View exposing (..)

import Cards.Logic exposing (isRed)
import Cards.Model exposing (..)
import Flags exposing (StaticUrls)
import Html exposing (Html, div, text)
import Html.Attributes exposing (attribute, class, style)
import List.Extra as LE
import Svg exposing (svg, use)
import Svg.Attributes as SA


suitsRanked =
    [ Clubs
    , Hearts
    , Spades
    , Diamonds
    ]


ranksRanked =
    [ Ace
    , Two
    , Three
    , Four
    , Five
    , Six
    , Seven
    , Eight
    , Nine
    , Ten
    , Jack
    , Queen
    , King
    ]


cardWidth =
    238


cardHeight =
    332


startingX =
    0


startingY =
    948


gapBetweenCards =
    50


gapBetweenSuits =
    25


startingColumnForRank : Rank -> Int
startingColumnForRank rank =
    ranksRanked
        |> LE.elemIndex rank
        |> Maybe.map (\idx -> startingX + (cardWidth + gapBetweenCards) * idx)
        |> Maybe.withDefault 0


startingRowForSuit : Suit -> Int
startingRowForSuit suit =
    suitsRanked
        |> LE.elemIndex suit
        |> Maybe.map (\idx -> startingY + (cardHeight + gapBetweenSuits) * idx)
        |> Maybe.withDefault 0



{-
   SA.height "332", SA.width "238", SA.viewBox "0 948 238 332"
-}


renderCardBack : StaticUrls -> Html msg
renderCardBack urls =
    svg [ SA.height "100%", SA.width "100%", SA.viewBox "15 1087 238 332" ]
        [ use [ attribute "href" urls.cardBackUrl ] []
        ]


renderCard : StaticUrls -> Card -> Html msg
renderCard urls { suit, rank } =
    let
        viewBox =
            String.fromInt (startingColumnForRank rank) ++ " " ++ String.fromInt (startingRowForSuit suit) ++ " " ++ String.fromInt cardWidth ++ " " ++ String.fromInt cardHeight
    in
    div [ class "h-full w-full" ]
        [ svg [ SA.height "100%", SA.width "100%", SA.viewBox viewBox ]
            [ use [ attribute "href" urls.cardFrontUrl ] []
            ]
        ]


renderCard_ : Card -> Html msg
renderCard_ { suit, rank } =
    let
        suitCode =
            case suit of
                Spades ->
                    0x00

                Hearts ->
                    0x10

                Diamonds ->
                    0x20

                Clubs ->
                    0x30

        rankCode =
            case rank of
                Ace ->
                    0x01

                Two ->
                    0x02

                Three ->
                    0x03

                Four ->
                    0x04

                Five ->
                    0x05

                Six ->
                    0x06

                Seven ->
                    0x07

                Eight ->
                    0x08

                Nine ->
                    0x09

                Ten ->
                    0x0A

                Jack ->
                    0x0B

                Queen ->
                    0x0D

                King ->
                    0x0E
    in
    div
        [ style "color"
            (if isRed suit then
                "red"

             else
                "black"
            )
        ]
        [ (0x0001F0A0 + suitCode + rankCode)
            |> Char.fromCode
            |> String.fromChar
            |> text
        ]
