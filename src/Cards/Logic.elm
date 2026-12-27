module Cards.Logic exposing (..)

import Cards.Model exposing (..)


suits : List Suit
suits =
    [ Hearts, Clubs, Spades, Diamonds ]


ranks : List Rank
ranks =
    [ Two, Three, Four, Five, Six, Seven, Eight, Nine, Ten, Jack, Queen, King, Ace ]


fullDeck : Deck
fullDeck =
    suits
        |> List.map (\s -> ranks |> List.map (\r -> { rank = r, suit = s }))
        |> List.concat


emptyDeck : Deck
emptyDeck =
    []


isRed : Suit -> Bool
isRed suit =
    case suit of
        Diamonds ->
            True

        Hearts ->
            True

        _ ->
            False


isFaceCard : Rank -> Bool
isFaceCard rank =
    case rank of
        Jack ->
            True

        Queen ->
            True

        King ->
            True

        _ ->
            False


deal : Deck -> Maybe ( Card, Deck )
deal deck =
    case deck of
        [] ->
            Nothing

        x :: xs ->
            Just ( x, xs )


isEmpty : Deck -> Bool
isEmpty =
    List.isEmpty


placeOnBottom : List Card -> Deck -> Deck
placeOnBottom cards deck =
    deck ++ cards
