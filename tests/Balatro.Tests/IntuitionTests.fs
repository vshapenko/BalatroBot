namespace Balatro.Tests

open System
open System.IO
open System.Text.Json
open Xunit
open Balatro.Bot
open Balatro.Bot.Decision

[<CollectionDefinition("Intuition", DisableParallelization = true)>]
type IntuitionCollection() = class end

[<Collection("Intuition")>]
type IntuitionTests() =
    let load name =
        let text = File.ReadAllText(AppContext.BaseDirectory + "fixtures/gamestate." + name + ".json")

        match Api.decodeGameState (JsonDocument.Parse(text).RootElement) with
        | Ok g -> g
        | Error e -> failwithf "%s: %s" name e

    // the empty shop fixture with the owned joker of the other fixture on offer for $2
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

    let model weights : WinChance.Model =
        { Names = Features.names
          Mean = List.replicate 16 0.0
          Std = List.replicate 16 1.0
          Weights = weights
          Intercept = 0.0
          Lambda = 0.0
          TrainRuns = 0
          TrainRows = 0 }

    let onlyJokers weight =
        model (Features.names |> List.map (fun n -> if n = "jokers" then weight else 0.0))

    let withModel m f =
        Intuition.useModel (Some m)

        try
            f ()
        finally
            Intuition.useModel None

    let format =
        @"^because; intuition: win chance \d+% now, \d+% after this; it would (keep|buy .+) \(\d+%\); mainly \w+ [+-]\d\.\d\d, \w+ [+-]\d\.\d\d$"

    [<Fact>]
    member _.``without a model the decision is returned unchanged`` () =
        Intuition.useModel None
        let before = Intuition.summary ()

        Assert.Equal(decision, Intuition.annotate (shop ()) Policy.NextRound decision)
        Assert.Equal(before, Intuition.summary ())

    [<Fact>]
    member _.``a model that likes jokers picks the buy where the bot keeps`` () =
        withModel (onlyJokers 1.0) (fun () ->
            let c0, a0 = Intuition.summary ()
            let note = (Intuition.annotate (shop ()) Policy.NextRound decision).Rule

            Assert.Matches(format, note)
            Assert.Contains("it would buy ", note)
            Assert.Contains("now, 50% after this", note)
            Assert.Equal((c0 + 1, a0), Intuition.summary ()))

    [<Fact>]
    member _.``agreement counts when the pick equals the choice`` () =
        withModel (onlyJokers 1.0) (fun () ->
            let c0, a0 = Intuition.summary ()
            let note = (Intuition.annotate (shop ()) (Policy.BuyCard 0) decision).Rule

            Assert.Matches(format, note)
            Assert.Contains("now, 73% after this; it would buy ", note)
            Assert.Contains("mainly jokers +1.00", note)
            Assert.Equal((c0 + 1, a0 + 1), Intuition.summary ()))

    [<Fact>]
    member _.``a model that dislikes jokers picks keep`` () =
        withModel (onlyJokers -1.0) (fun () ->
            let c0, a0 = Intuition.summary ()
            let kept = (Intuition.annotate (shop ()) Policy.NextRound decision).Rule

            Assert.Matches(format, kept)
            Assert.Contains("it would keep", kept)
            Assert.Equal((c0 + 1, a0 + 1), Intuition.summary ())

            let bought = (Intuition.annotate (shop ()) (Policy.BuyCard 0) decision).Rule
            Assert.Contains("it would keep", bought)
            Assert.Equal((c0 + 2, a0 + 1), Intuition.summary ()))

    [<Fact>]
    member _.``actions that are not compared get the chance now only and are not counted`` () =
        withModel (onlyJokers 1.0) (fun () ->
            let before = Intuition.summary ()
            let g = shop ()

            for action in [ Policy.BuyCard 1; Policy.Reroll; Policy.BuyPack 0; Policy.SellJoker 0; Policy.UsePlanet 0 ] do
                Assert.Matches(@"^because; intuition: win chance \d+% now$", (Intuition.annotate g action decision).Rule)

            Assert.Equal(before, Intuition.summary ()))

    [<Fact>]
    member _.``a failure inside leaves the decision unchanged and uncounted`` () =
        withModel { onlyJokers 1.0 with Weights = [ 1.0 ] } (fun () ->
            let before = Intuition.summary ()

            Assert.Equal(decision, Intuition.annotate (shop ()) Policy.NextRound decision)
            Assert.Equal(before, Intuition.summary ()))

    [<Fact>]
    member _.``the bought option's features equal those of the next blind select after the purchase`` () =
        let template = (load "SHOP.with_joker").Jokers.Cards.Head
        let owned = { template with Key = "j_abstract"; Label = "Abstract Joker"; Value = { template.Value with Effect = "+3 Mult (Currently +3 Mult)" } }

        let offered =
            { template with
                Id = 99
                Key = "j_joker"
                Label = "Joker"
                Value = { template.Value with Effect = "+4 Mult" }
                Cost = { template.Cost with Buy = 2 } }

        let g = load "SHOP"

        let shop =
            { g with
                Jokers = { g.Jokers with Count = 1; Cards = [ owned ] }
                Shop = { g.Shop with Cards = offered :: g.Shop.Cards } }

        let blinds = g.Blinds.Value

        let next =
            { shop with
                State = Api.State.BlindSelect
                Money = shop.Money - 2
                Jokers =
                    { shop.Jokers with
                        Count = 2
                        Cards = [ { owned with Value = { owned.Value with Effect = "+3 Mult (Currently +6 Mult)" } }; offered ] }
                Blinds = Some { blinds with Big = { blinds.Big with Status = Api.BlindStatus.Select } } }

        Assert.Equal(String.Join(",", Features.ofState next), String.Join(",", Intuition.buyFeatures shop (Policy.shopBuild shop) offered))
