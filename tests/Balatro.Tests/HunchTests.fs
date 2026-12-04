namespace Balatro.Tests

open System
open System.IO
open System.Text.Json
open Xunit
open Balatro.Bot
open Balatro.Bot.Decision

[<Collection("Intuition")>]
type HunchTests() =
    let sigma (t: float) = 1.0 / (1.0 + exp (-t))

    let features ante margin =
        Features.names
        |> List.map (fun n ->
            match n with
            | "ante" -> ante
            | "log_boss_margin" -> margin
            | _ -> 0.0)

    let load name =
        let text = File.ReadAllText(AppContext.BaseDirectory + "fixtures/gamestate." + name + ".json")

        match Api.decodeGameState (JsonDocument.Parse(text).RootElement) with
        | Ok g -> g
        | Error e -> failwithf "%s: %s" name e

    let shop () =
        let offered = (load "SHOP.with_joker").Jokers.Cards.Head
        let g = load "SHOP"
        { g with Shop = { g.Shop with Cards = { offered with Cost = { offered.Cost with Buy = 2 } } :: g.Shop.Cards } }

    let decision: Decision =
        { Seq = 1
          Ante = 1
          Round = 1
          Phase = "Shop"
          Chosen = "x"
          Rule = "because"
          Candidates = []
          Seen = []
          Experts = []
          Predicted = None }

    [<Fact>]
    member _.``early antes ignore the margin`` () =
        for m in [ 0.0; 0.7; 1.5 ] do
            Assert.Equal(sigma -1.5, Hunch.chance (features 2.0 m), 12)

    [<Fact>]
    member _.``ante 8 with margin 1 adds 3.2 to the base`` () =
        Assert.Equal(sigma (-1.25 + 3.2), Hunch.chance (features 8.0 1.0), 12)

    [<Fact>]
    member _.``the margin is clamped to 0 and 1.5`` () =
        Assert.Equal(Hunch.chance (features 6.0 1.5), Hunch.chance (features 6.0 4.0), 12)
        Assert.Equal(Hunch.chance (features 6.0 0.0), Hunch.chance (features 6.0 -2.0), 12)

    [<Fact>]
    member _.``ante 9 behaves as ante 8`` () =
        Assert.Equal(Hunch.chance (features 8.0 1.0), Hunch.chance (features 9.0 1.0), 12)

    [<Fact>]
    member _.``contributions sum to the logit and are sorted`` () =
        let terms = Hunch.contributions (features 6.0 1.0)

        Assert.Equal(-2.85 + 0.8 * 2.0, terms |> List.sumBy snd, 12)
        Assert.Equal<string list>([ "ante"; "log_boss_margin" ], terms |> List.map fst)

        let big = Hunch.contributions (features 8.0 1.5)
        Assert.Equal<string list>([ "log_boss_margin"; "ante" ], big |> List.map fst)

    [<Fact>]
    member _.``with the hunch annotate appends a note and after useModel None it does not`` () =
        Intuition.useHunch ()

        try
            let note = (Intuition.annotate (shop ()) Policy.NextRound decision).Rule

            Assert.Matches(
                @"^because; intuition: win chance \d+% now, \d+% after this; it would (keep|buy .+) \(\d+%\); mainly \w+ [+-]\d\.\d\d, \w+ [+-]\d\.\d\d$",
                note
            )
        finally
            Intuition.useModel None

        Assert.Equal(decision, Intuition.annotate (shop ()) Policy.NextRound decision)
