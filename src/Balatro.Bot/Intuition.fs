module Balatro.Bot.Intuition

open System.Threading
open Balatro.Bot.Decision

type private Estimator =
    { Chance: float list -> float
      Contributions: float list -> (string * float) list }

let mutable private model: Estimator option = None

let useModel (m: WinChance.Model option) =
    model <-
        m
        |> Option.map (fun m ->
            { Chance = WinChance.chance m
              Contributions = WinChance.contributions m })

let useHunch () =
    model <-
        Some
            { Chance = Hunch.chance
              Contributions = Hunch.contributions }

// compared shop decisions, those where the intuition's pick equals the bot's choice
let private counts = [| 0; 0 |]

let summary () = counts[0], counts[1]

let private percent (p: float) = sprintf "%.0f%%" (p * 100.0)

// what the next blind's features will be once the card is bought, as the bot's own valuation sees the build
let buyFeatures (g: Api.GameState) (build: Shop.Build) (c: Api.Card) : float list =
    let slot = if c.Modifier.Edition = Some Api.Edition.Negative then 1 else 0
    let paid = g.Money - c.Cost.Buy

    let after =
        Shop.revalue
            { build with
                Jokers = build.Jokers @ [ Mapping.joker c ]
                Situation =
                    { build.Situation with
                        Money = paid
                        JokerSlots = build.Situation.JokerSlots + slot } }

    Features.ofShop g after paid

let annotate (g: Api.GameState) (action: Policy.Action) (d: Decision) : Decision =
    match model with
    | None -> d
    | Some m ->
        try
            let build = Policy.shopBuild g
            let keep = Features.ofShop g build g.Money
            let now = m.Chance keep

            let bought =
                g.Shop.Cards
                |> List.indexed
                |> List.filter (fun (_, c) ->
                    c.Set = Api.CardSet.Joker && c.Cost.Buy <= g.Money && build.Jokers.Length < build.Situation.JokerSlots)

            let options =
                (None, "keep", keep)
                :: [ for i, c in bought ->
                         Some i, "buy " + c.Label, buyFeatures g build c ]

            let choice =
                match action with
                | Policy.NextRound -> Some None
                | Policy.BuyCard i when bought |> List.exists (fun (j, _) -> j = i) -> Some(Some i)
                | _ -> None

            match choice with
            | None -> { d with Rule = sprintf "%s; intuition: win chance %s now" d.Rule (percent now) }
            | Some key ->
                let _, _, chosen = options |> List.find (fun (k, _, _) -> k = key)
                let pickKey, pickText, pick = options |> List.maxBy (fun (_, _, f) -> m.Chance f)

                let drivers =
                    m.Contributions chosen
                    |> List.truncate 2
                    |> List.map (fun (name, term) -> sprintf "%s %+.2f" name term)
                    |> String.concat ", "

                let rule =
                    sprintf
                        "%s; intuition: win chance %s now, %s after this; it would %s (%s); mainly %s"
                        d.Rule
                        (percent now)
                        (percent (m.Chance chosen))
                        pickText
                        (percent (m.Chance pick))
                        drivers

                Interlocked.Increment(&counts[0]) |> ignore
                if pickKey = key then Interlocked.Increment(&counts[1]) |> ignore
                { d with Rule = rule }
        with _ ->
            d
