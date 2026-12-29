module Cards.Model exposing (..)


type Rank
    = Two
    | Three
    | Four
    | Five
    | Six
    | Seven
    | Eight
    | Nine
    | Ten
    | Jack
    | Queen
    | King
    | Ace


type Suit
    = Hearts
    | Clubs
    | Spades
    | Diamonds


type alias Card =
    { rank : Rank, suit : Suit }


type alias Deck card =
    List card
