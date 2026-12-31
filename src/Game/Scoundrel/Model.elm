module Game.Scoundrel.Model exposing (..)

import Cards.Logic exposing (fullDeck, isFaceCard, isRed)
import Cards.Model exposing (Card, Deck, Rank(..), Suit(..))


deck : Deck ScoundrelCard
deck =
    fullDeck
        |> List.filter
            (\c -> not (isRed c.suit && (isFaceCard c.rank || c.rank == Ace)))
        |> List.map toScoundrelCard


rankToNumber : Rank -> Int
rankToNumber rank =
    case rank of
        Two ->
            2

        Three ->
            3

        Four ->
            4

        Five ->
            5

        Six ->
            6

        Seven ->
            7

        Eight ->
            8

        Nine ->
            9

        Ten ->
            10

        Jack ->
            11

        Queen ->
            12

        King ->
            13

        Ace ->
            14


toScoundrelCard : Cards.Model.Card -> ScoundrelCard
toScoundrelCard ({ suit, rank } as card) =
    case suit of
        Spades ->
            Monster { damage = rankToNumber rank, originalCard = card }

        Clubs ->
            Monster { damage = rankToNumber rank, originalCard = card }

        Hearts ->
            HealthPotion { health = Health (rankToNumber rank), originalCard = card }

        Diamonds ->
            Weapon { damage = rankToNumber rank, originalCard = card }


toCard : ScoundrelCard -> Card
toCard s =
    case s of
        Monster { originalCard } ->
            originalCard

        Weapon { originalCard } ->
            originalCard

        HealthPotion { originalCard } ->
            originalCard


type ScoundrelCard
    = Monster MonsterCard
    | Weapon WeaponCard
    | HealthPotion HealthPotionCard


type alias MonsterCard =
    { damage : Int, originalCard : Card }


type alias WeaponCard =
    { damage : Int, originalCard : Card }


type alias HealthPotionCard =
    { health : Health, originalCard : Card }


type Model
    = Initializing
    | Initialized GameModel
    | GameOver GameModel


type Health
    = Health Int


addHealth : Health -> Health -> Health
addHealth (Health i) (Health j) =
    Health (i + j)


subtractHealth : Health -> Health -> Health
subtractHealth (Health i) (Health j) =
    Health (i - j)


minHealth : Health -> Health -> Health
minHealth (Health i) (Health j) =
    Health (min i j)


maxHealth : Health -> Health -> Health
maxHealth (Health i) (Health j) =
    Health (max i j)


toInt : Health -> Int
toInt (Health i) =
    i


type alias GameModel =
    { dungeon : Deck ScoundrelCard
    , health : Health
    , roomAvoided : Bool
    , card1 : Maybe ScoundrelCard
    , card2 : Maybe ScoundrelCard
    , card3 : Maybe ScoundrelCard
    , card4 : Maybe ScoundrelCard
    , selectedCard : Maybe ScoundrelCard
    , discardPile : Deck ScoundrelCard
    , weapon : Maybe CurrentWeapon
    , hasHealed : Bool
    , log : List String
    }


type alias CurrentWeapon =
    { weaponCard : WeaponCard, monsters : List MonsterCard }


type RoomState
    = NotStarted
    | DealingFirstCard (Maybe ScoundrelCard)
    | DealingSecondCard ScoundrelCard
    | DealingThirdCard ScoundrelCard ScoundrelCard
    | DealingFourthCard ScoundrelCard ScoundrelCard ScoundrelCard
    | ReadyToPlay ReadyToPlayState
    | FirstCardPlayed PlayedCardState
    | SecondCardPlayed PlayedCardState
    | ThirdCardPlayed PlayedCardState


type alias ReadyToPlayState =
    { firstCard : ScoundrelCard
    , secondCard : ScoundrelCard
    , thirdCard : ScoundrelCard
    , fourthCard : ScoundrelCard
    , selectedCard : Maybe ScoundrelCard
    }


type alias PlayedCardState =
    { played : ScoundrelCard
    , firstCard : Maybe ScoundrelCard
    , secondCard : Maybe ScoundrelCard
    , thirdCard : Maybe ScoundrelCard
    , fourthCard : Maybe ScoundrelCard
    , selectedCard : Maybe ScoundrelCard
    }


type Msg
    = DeckShuffled (Deck ScoundrelCard)
    | InitializedMsg GameMsg
    | GameOverMsg GameMsg
    | PlayAgain
    | GoHome


type GameMsg
    = DealFirstCard
    | DealSecondCard
    | DealThirdCard
    | DealFourthCard
    | SkipRoom
    | SelectCard ScoundrelCard
    | PlayCard (Maybe MonsterBehavior)


type MonsterBehavior
    = BareHanded
    | WithWeapon
