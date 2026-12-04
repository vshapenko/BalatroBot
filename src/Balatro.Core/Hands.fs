module Balatro.Core.Hands

open System.Numerics
open Balatro.Core.Domain

type HandRules =
    { FourFingers: bool
      Shortcut: bool
      Smeared: bool
      Splash: bool
      Pareidolia: bool }

module HandRules =
    let none =
        { FourFingers = false
          Shortcut = false
          Smeared = false
          Splash = false
          Pareidolia = false }

let private isStone (card: Card) =
    match card.Enhancement with
    | Some Enhancement.Stone -> true
    | _ -> false

let private suitOrder suit =
    match suit with
    | Diamonds -> 1
    | Clubs -> 2
    | Hearts -> 3
    | Spades -> 4

// The suits a card counts for, as bits: Spades 1, Hearts 2, Clubs 4, Diamonds 8.
// A Wild card matches every suit unless debuffed; a Stone card matches none.
let private suitsOf rules (card: Card) =
    match card.Enhancement with
    | Some Enhancement.Stone -> 0
    | Some Enhancement.Wild when not card.Debuffed -> 15
    | _ ->
        match card.Suit with
        | Hearts
        | Diamonds when rules.Smeared -> 10
        | Spades
        | Clubs when rules.Smeared -> 5
        | Spades -> 1
        | Hearts -> 2
        | Clubs -> 4
        | Diamonds -> 8

// Hand types in the order they are tried, best first; bit i of a type mask is handTypes[i]
let private handTypes =
    [| FlushFive
       FlushHouse
       FiveOfAKind
       StraightFlush
       FourOfAKind
       FullHouse
       Flush
       Straight
       ThreeOfAKind
       TwoPair
       Pair
       HighCard |]

// The rank bits (bit = rank id) of the straight, or 0.
// Ace counts at both ends; with Shortcut a single missing rank may be skipped
let private straightRanks rules need (present: int) =
    let mutable id = 1
    let mutable length = 0
    let mutable skipped = false
    let mutable found = false
    let mutable taken = 0
    let mutable finished = false

    while not finished && id <= 14 do
        let bit = 1 <<< (if id = 1 then 14 else id)

        if (present &&& bit) = 0 then
            if rules.Shortcut && not skipped && id <> 14 then
                skipped <- true
            elif found then
                finished <- true
            else
                length <- 0
                skipped <- false
                taken <- 0
        else
            length <- length + 1
            skipped <- false
            found <- found || length >= need
            taken <- taken ||| bit

        id <- id + 1

    if found then taken else 0

// What a hand contains: the hand types, the best one, and which cards score for it:
// every non-Stone card of a rank in Ranks, every card matching Suit, the card at Only
[<Struct>]
type private Found =
    { Best: HandType
      Types: int
      Ranks: int
      Suit: int
      Only: int }

let private highest (mask: int) = 1 <<< BitOperations.Log2(uint32 mask)

let private evaluate rules (cards: Card list) =
    let need = if rules.FourFingers then 4 else 5
    let mutable n = 0
    let mutable seen1 = 0
    let mutable seen2 = 0
    let mutable seen3 = 0
    let mutable seen4 = 0
    let mutable seen5 = 0
    let mutable seen6 = 0
    let mutable suitCounts = 0
    let mutable best = -1
    let mutable bestKey = -1

    for card in cards do
        let matched = suitsOf rules card

        suitCounts <-
            suitCounts
            + ((matched &&& 1) ||| ((matched &&& 2) <<< 3) ||| ((matched &&& 4) <<< 6) ||| ((matched &&& 8) <<< 9))

        if not (isStone card) then
            let id = Rank.id card.Rank
            let bit = 1 <<< id
            seen6 <- seen6 ||| (seen5 &&& bit)
            seen5 <- seen5 ||| (seen4 &&& bit)
            seen4 <- seen4 ||| (seen3 &&& bit)
            seen3 <- seen3 ||| (seen2 &&& bit)
            seen2 <- seen2 ||| (seen1 &&& bit)
            seen1 <- seen1 ||| bit
            // Stone cards always rank below every other card; the first of equal cards wins
            let key = id * 8 + suitOrder card.Suit

            if key > bestKey then
                best <- n
                bestKey <- key

        n <- n + 1

    let five = seen5 &&& ~~~seen6
    let four = seen4 &&& ~~~seen5
    let three = seen3 &&& ~~~seen4
    let two = seen2 &&& ~~~seen3
    let pairs = BitOperations.PopCount(uint32 two)
    let triples = BitOperations.PopCount(uint32 three)
    let sized = n <= 5 && n >= need

    let flushSuit =
        if not sized then 0
        elif ((suitCounts >>> 0) &&& 15) >= need then 1
        elif ((suitCounts >>> 4) &&& 15) >= need then 2
        elif ((suitCounts >>> 8) &&& 15) >= need then 4
        elif ((suitCounts >>> 12) &&& 15) >= need then 8
        else 0

    let straight = if sized then straightRanks rules need seen1 else 0
    let flush = flushSuit <> 0
    let flag condition shift = if condition then 1 <<< shift else 0

    let types =
        flag (five <> 0 && flush) 0
        ||| flag (three <> 0 && two <> 0 && flush) 1
        ||| flag (five <> 0) 2
        ||| flag (flush && straight <> 0) 3
        ||| flag (four <> 0) 4
        ||| flag (three <> 0 && two <> 0) 5
        ||| flag flush 6
        ||| flag (straight <> 0) 7
        ||| flag (three <> 0) 8
        ||| flag (pairs = 2 || (triples = 1 && pairs = 1)) 9
        ||| flag (two <> 0) 10
        ||| flag (n > 0) 11

    let bestType = if types = 0 then HighCard else handTypes[BitOperations.TrailingZeroCount types]

    let found ranks suit only =
        { Best = bestType
          Types = types
          Ranks = ranks
          Suit = suit
          Only = only }

    match bestType with
    | FlushFive
    | FiveOfAKind -> found (highest five) 0 -1
    | FlushHouse
    | FullHouse -> found (highest three ||| highest two) 0 -1
    | StraightFlush -> found straight flushSuit -1
    | FourOfAKind -> found (highest four) 0 -1
    | Flush -> found 0 flushSuit -1
    | Straight -> found straight 0 -1
    | ThreeOfAKind -> found (highest three) 0 -1
    // three of a kind with a pair would be a Full House
    | TwoPair -> found two 0 -1
    | Pair -> found (highest two) 0 -1
    | HighCard -> found 0 0 best

let inline private scores rules (found: Found) index (card: Card) =
    isStone card
    || (found.Ranks &&& (1 <<< Rank.id card.Rank)) <> 0
    || (suitsOf rules card &&& found.Suit) <> 0
    || index = found.Only

let private scoringCards rules (cards: Card list) (found: Found) =
    let mutable picked = []
    let mutable index = 0

    for card in cards do
        if scores rules found index card then
            picked <- card :: picked

        index <- index + 1

    List.rev picked

let private containedSets =
    let lower upper below types =
        if Set.contains upper types then Set.add below types else types

    Array.init 4096 (fun mask ->
        [ for i in 0..11 do
              if ((mask >>> i) &&& 1) = 1 then
                  yield handTypes[i] ]
        |> Set.ofList
        |> lower FiveOfAKind FourOfAKind
        |> lower FourOfAKind ThreeOfAKind
        |> lower ThreeOfAKind Pair)

let classifyWith (rules: HandRules) (cards: Card list) : HandType * Card list =
    let found = evaluate rules cards
    found.Best, scoringCards rules cards found

let classify (cards: Card list) : HandType * Card list = classifyWith HandRules.none cards

let contained (rules: HandRules) (cards: Card list) : Set<HandType> =
    containedSets[(evaluate rules cards).Types]

// classifyWith and contained from one evaluation
let classifyContained (rules: HandRules) (cards: Card list) : HandType * Card list * Set<HandType> =
    let found = evaluate rules cards
    found.Best, scoringCards rules cards found, containedSets[found.Types]
