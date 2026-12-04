module Balatro.Tests.HandsSpeedTests

open System
open Xunit
open Balatro.Core
open Balatro.Core.Domain
open Balatro.Core.Hands
open Balatro.Tests.HandsTests

// The classification as it stood before it was sped up, kept to prove the new one returns the same
module private Reference =
    let private isStone (card: Card) =
        match card.Enhancement with
        | Some Enhancement.Stone -> true
        | _ -> false

    let private isRed suit = suit = Hearts || suit = Diamonds

    let private matchesSuit rules suit (card: Card) =
        let isWild =
            match card.Enhancement with
            | Some Enhancement.Wild -> true
            | _ -> false

        not (isStone card)
        && ((isWild && not card.Debuffed)
            || (rules.Smeared && isRed card.Suit = isRed suit)
            || card.Suit = suit)

    let private suitOrder suit =
        match suit with
        | Diamonds -> 1
        | Clubs -> 2
        | Hearts -> 3
        | Spades -> 4

    let private highCardKey (_, card: Card) = Rank.id card.Rank * 8 + suitOrder card.Suit

    let private suits = [ Spades; Hearts; Clubs; Diamonds ]

    let private flushCards rules (indexed: (int * Card) list) =
        let need = if rules.FourFingers then 4 else 5

        if indexed.Length > 5 || indexed.Length < need then
            None
        else
            let matching suit =
                indexed |> List.filter (fun (_, card) -> matchesSuit rules suit card)

            suits
            |> List.tryFind (fun suit ->
                (indexed |> List.sumBy (fun (_, card) -> if matchesSuit rules suit card then 1 else 0)) >= need)
            |> Option.map matching

    let private straightCards rules (indexed: (int * Card) list) =
        let need = if rules.FourFingers then 4 else 5

        if indexed.Length > 5 || indexed.Length < need then
            None
        else
            let byRank = Array.create 15 []

            for (_, card) as entry in List.rev indexed do
                if not (isStone card) then
                    let id = Rank.id card.Rank
                    byRank[id] <- entry :: byRank[id]

            let rec walk id length skipped found taken =
                if id > 14 then
                    found, taken
                else
                    match byRank[if id = 1 then 14 else id] with
                    | [] when rules.Shortcut && not skipped && id <> 14 -> walk (id + 1) length true found taken
                    | [] when found -> found, taken
                    | [] -> walk (id + 1) 0 false false []
                    | cards ->
                        let length = length + 1
                        walk (id + 1) length false (found || length >= need) (taken @ cards)

            match walk 1 0 false false [] with
            | true, taken -> Some taken
            | false, _ -> None

    let private evaluate rules (cards: Card list) =
        let indexed = List.indexed cards
        let ranked = indexed |> List.filter (fun (_, card) -> not (isStone card))

        let counts = Array.zeroCreate 15
        let groups = Array.create 15 []

        for (_, card) as entry in List.rev ranked do
            let id = Rank.id card.Rank
            counts[id] <- counts[id] + 1
            groups[id] <- entry :: groups[id]

        let groupsOf size =
            [ for id in 14..-1..2 do
                  if counts[id] = size then
                      yield groups[id] ]

        let five = groupsOf 5
        let four = groupsOf 4
        let three = groupsOf 3
        let two = groupsOf 2
        let flush = flushCards rules indexed
        let straight = straightCards rules indexed

        [ if not five.IsEmpty && flush.IsSome then
              yield FlushFive, five.Head
          if not three.IsEmpty && not two.IsEmpty && flush.IsSome then
              yield FlushHouse, three.Head @ two.Head
          if not five.IsEmpty then
              yield FiveOfAKind, five.Head
          match flush, straight with
          | Some f, Some s -> yield StraightFlush, f @ (s |> List.filter (fun x -> not (List.contains x f)))
          | _ -> ()
          if not four.IsEmpty then
              yield FourOfAKind, four.Head
          if not three.IsEmpty && not two.IsEmpty then
              yield FullHouse, three.Head @ two.Head
          match flush with
          | Some f -> yield Flush, f
          | None -> ()
          match straight with
          | Some s -> yield Straight, s
          | None -> ()
          if not three.IsEmpty then
              yield ThreeOfAKind, three.Head
          if two.Length = 2 then
              yield TwoPair, two.Head @ two.Tail.Head
          elif three.Length = 1 && two.Length = 1 then
              yield TwoPair, two.Head @ three.Head
          if not two.IsEmpty then
              yield Pair, two.Head
          if not cards.IsEmpty then
              yield
                  HighCard,
                  match ranked with
                  | [] -> []
                  | first :: rest ->
                      [ rest |> List.fold (fun best c -> if highCardKey c > highCardKey best then c else best) first ] ]

    let private classifyFound (cards: Card list) (found: (HandType * (int * Card) list) list) =
        let handType, scoring =
            match found with
            | best :: _ -> best
            | [] -> HighCard, []

        let stones = List.indexed cards |> List.filter (fun (_, card) -> isStone card)

        let scoringCards =
            scoring @ stones
            |> List.distinctBy fst
            |> List.sortBy fst
            |> List.map snd

        handType, scoringCards

    let private containedIn (found: (HandType * (int * Card) list) list) : Set<HandType> =
        let lower upper below types =
            if Set.contains upper types then Set.add below types else types

        found
        |> List.map fst
        |> Set.ofList
        |> lower FiveOfAKind FourOfAKind
        |> lower FourOfAKind ThreeOfAKind
        |> lower ThreeOfAKind Pair

    let classifyWith (rules: HandRules) (cards: Card list) : HandType * Card list =
        classifyFound cards (evaluate rules cards)

    let classify (cards: Card list) : HandType * Card list = classifyWith HandRules.none cards

    let contained (rules: HandRules) (cards: Card list) : Set<HandType> = containedIn (evaluate rules cards)

    let classifyContained (rules: HandRules) (cards: Card list) : HandType * Card list * Set<HandType> =
        let found = evaluate rules cards
        let handType, scoringCards = classifyFound cards found
        handType, scoringCards, containedIn found

let private allRanks = [| Two; Three; Four; Five; Six; Seven; Eight; Nine; Ten; Jack; Queen; King; Ace |]
let private allSuits = [| Spades; Hearts; Clubs; Diamonds |]

let private fullDeck =
    [| for suit in allSuits do
           for rank in allRanks -> card rank suit |]

let private enhancements =
    [| Enhancement.Bonus; Enhancement.Mult; Enhancement.Wild; Enhancement.Glass; Enhancement.Steel; Enhancement.Stone; Enhancement.Gold; Enhancement.Lucky |]

let private allRules =
    [ for a in [ false; true ] do
          for b in [ false; true ] do
              for c in [ false; true ] do
                  for d in [ false; true ] do
                      for e in [ false; true ] ->
                          { FourFingers = a
                            Shortcut = b
                            Smeared = c
                            Splash = d
                            Pareidolia = e } ]

let private decorate (rng: Random) (c: Card) =
    { c with
        Enhancement = if rng.Next 4 = 0 then Some enhancements[rng.Next enhancements.Length] else None
        Debuffed = rng.Next 10 = 0 }

// Plain draws from a full deck, plus draws that favour pairs, straights and flushes
let private drawCards (rng: Random) (size: int) =
    let cards =
        match rng.Next 4 with
        | 0 ->
            let deck = Array.copy fullDeck
            rng.Shuffle deck
            deck[.. size - 1]
        | 1 ->
            let low = rng.Next(0, allRanks.Length - 4)
            Array.init size (fun _ -> card allRanks[low + rng.Next 5] allSuits[rng.Next 4])
        | 2 ->
            let pool = allSuits[.. rng.Next(0, 2)]
            Array.init size (fun _ -> card allRanks[rng.Next allRanks.Length] pool[rng.Next pool.Length])
        | _ ->
            let pool = allRanks[.. rng.Next(1, 4)]
            Array.init size (fun _ -> card pool[rng.Next pool.Length] allSuits[rng.Next 4])

    cards |> Array.map (decorate rng) |> List.ofArray

let private same (rules: HandRules) (cards: Card list) =
    Hands.classifyWith rules cards = Reference.classifyWith rules cards
    && Hands.contained rules cards = Reference.contained rules cards
    && Hands.classifyContained rules cards = Reference.classifyContained rules cards
    && (rules <> HandRules.none || Hands.classify cards = Reference.classify cards)

let private check (seed: int) (minSize: int) (maxSize: int) (perRules: int) =
    let rng = Random(seed)

    for rules in allRules do
        for i in 1..perRules do
            let cards = drawCards rng (rng.Next(minSize, maxSize + 1))
            Assert.True(same rules cards, $"seed {seed} rules {rules} case {i}: {cards}")

[<Fact>]
let ``classification equals the reference on 1 to 8 random cards under every rule combination`` () =
    check 6801 1 8 1000

[<Fact>]
let ``classification equals the reference on 1 to 5 random cards under every rule combination`` () =
    check 6802 1 5 1000

[<Fact>]
let ``classification equals the reference on 5 random cards without rules`` () =
    let rng = Random(6803)

    for i in 1..5000 do
        let cards = drawCards rng 5
        Assert.True(same HandRules.none cards, $"case {i}: {cards}")

let private stone c = withEnhancement Enhancement.Stone c
let private wild c = withEnhancement Enhancement.Wild c

[<Fact>]
let ``classification equals the reference on the edge cases`` () =
    let cases =
        [ []
          [ card Ace Spades ]
          [ stone (card Ace Spades) ]
          List.replicate 5 (stone (card Two Hearts))
          List.replicate 8 (stone (card Two Hearts))
          [ card Ace Spades; card Two Hearts; card Three Clubs; card Four Diamonds; card Five Spades ]
          [ card Ten Spades; card Jack Hearts; card Queen Clubs; card King Diamonds; card Ace Spades ]
          [ card King Spades; card Ace Hearts; card Two Clubs; card Three Diamonds; card Four Spades ]
          [ card Two Spades; card Three Hearts; card Five Clubs; card Six Diamonds; card Seven Spades ]
          [ card Two Spades; card Four Hearts; card Six Clubs; card Eight Diamonds; card Ten Spades ]
          [ card Ace Spades; card Three Hearts; card Four Clubs; card Five Diamonds; card Six Spades ]
          [ card Queen Spades; card King Hearts; card Two Clubs; card Three Diamonds; card Ace Spades ]
          [ card Two Spades; card Three Spades; card Four Spades; card Five Spades ]
          [ card Two Spades; card Three Spades; card Four Spades; card Five Hearts ]
          [ card Two Spades; card Three Spades; card Four Spades; card Six Spades ]
          [ card Two Spades; card Three Spades; card Four Hearts; card Five Spades; card Nine Spades ]
          List.replicate 5 (card Ace Spades)
          List.replicate 5 (card Ace Spades) @ [ card Two Hearts ]
          [ card Ace Spades; card Ace Hearts; card Ace Clubs; card Ace Diamonds; card Ace Spades ]
          [ card Seven Diamonds; card Seven Diamonds; card Seven Diamonds; card Four Diamonds; card Four Diamonds ]
          [ card Seven Diamonds; card Seven Hearts; card Seven Diamonds; card Four Diamonds; card Four Diamonds ]
          [ card Seven Diamonds; card Seven Hearts; card Seven Clubs; card Four Diamonds; card Four Spades ]
          [ card Seven Diamonds; card Seven Hearts; card Seven Clubs; card Seven Spades; card Four Spades ]
          [ card Seven Diamonds; card Seven Hearts; card Seven Clubs; card Four Diamonds; card Nine Spades ]
          [ card Seven Diamonds; card Seven Hearts; card Four Clubs; card Four Diamonds; card Nine Spades ]
          [ card Seven Diamonds; card Seven Hearts; card Four Clubs; card Four Diamonds; stone (card Nine Spades) ]
          [ card Two Spades; card Three Hearts; card Four Clubs; card Five Diamonds; wild (card Six Spades) ]
          [ card Two Hearts; card Three Hearts; card Four Hearts; card Five Diamonds; card Six Diamonds ]
          [ card Two Hearts; card Three Diamonds; card Four Hearts; card Five Diamonds; card Six Hearts ]
          [ card Two Hearts; wild (card Three Spades); card Four Hearts; card Five Hearts; card Six Hearts ]
          [ card Two Hearts; { wild (card Three Spades) with Debuffed = true }; card Four Hearts; card Five Hearts; card Six Hearts ]
          [ stone (card Two Hearts); card Three Hearts; card Four Hearts; card Five Hearts; card Six Hearts ]
          [ stone (card Two Hearts); stone (card Two Hearts); card Two Spades; card Five Hearts; card Five Clubs ]
          [ card Nine Spades; stone (card Ace Hearts); card Nine Clubs; stone (card Ace Hearts); card Four Clubs; card Three Clubs ]
          [ card Nine Spades; card Nine Clubs; card Three Clubs; card Three Hearts; card Three Spades; card Ace Clubs ]
          [ card Nine Spades; card Nine Clubs; card Nine Hearts; card Three Hearts; card Three Spades; card Three Diamonds ]
          [ card Nine Spades; card Nine Clubs; card Nine Hearts; card Nine Diamonds; card Three Spades; card Three Diamonds ]
          [ card Two Spades; card Two Hearts; card Three Clubs; card Three Diamonds; card Four Spades; card Four Hearts; card Five Clubs; card Five Diamonds ] ]

    for rules in allRules do
        for cards in cases do
            Assert.True(same rules cards, $"rules {rules}: {cards}")
