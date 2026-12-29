module Cards.Logic exposing (..)

import Cards.Model exposing (..)


suits : List Suit
suits =
    [ Hearts, Clubs, Spades, Diamonds ]


ranks : List Rank
ranks =
    [ Two, Three, Four, Five, Six, Seven, Eight, Nine, Ten, Jack, Queen, King, Ace ]


fullDeck : Deck Card
fullDeck =
    suits
        |> List.map (\s -> ranks |> List.map (\r -> { rank = r, suit = s }))
        |> List.concat


emptyDeck : Deck card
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


deal : Deck card -> Maybe ( card, Deck card )
deal deck =
    case deck of
        [] ->
            Nothing

        x :: xs ->
            Just ( x, xs )


isEmpty : Deck card -> Bool
isEmpty =
    List.isEmpty


placeOnBottom : List card -> Deck card -> Deck card
placeOnBottom cards deck =
    deck ++ cards
