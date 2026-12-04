module Balatro.Bot.Features

open System
open System.Globalization
open System.IO
open System.Text.Json
open Balatro.Core.Domain

let names =
    [ "ante"
      "blind"
      "money"
      "jokers"
      "deck"
      "enhanced"
      "hand_size"
      "hands"
      "levels_above_one"
      "max_level"
      "strength"
      "target"
      "boss_target"
      "log_margin"
      "log_boss_margin"
      "consumables" ]

// Build keeps hand levels as chips and mult, so the level is the first one that reaches the chips
let private level (handType: HandType) (hand: HandLevel) =
    Seq.initInfinite ((+) 1) |> Seq.find (fun n -> (handLevel handType n).Chips >= hand.Chips)

let ofBuild
    (ante: int)
    (blind: int)
    (money: int)
    (targets: float * float * float)
    (consumables: int)
    (build: Shop.Build)
    : float list =
    let small, big, boss = targets
    let target = [ small; big; boss ][blind]
    let levels = build.Levels |> Map.toList |> List.map (fun (t, l) -> level t l)
    let strength = Shop.roundScore 1 (fst Policy.shopSamples) build

    [ float ante
      float blind
      float money
      float build.Jokers.Length
      float build.Deck.Length
      build.Deck |> List.filter (fun c -> c.Enhancement.IsSome || c.Edition.IsSome || c.Seal.IsSome) |> List.length |> float
      float build.HandSize
      float build.Hands
      levels |> List.sumBy (fun l -> float (l - 1))
      float (List.max levels)
      strength
      target
      boss
      log (max strength 1.0 / target)
      log (max strength 1.0 / boss)
      float consumables ]

let ofState (g: Api.GameState) : float list =
    let blinds = g.Blinds.Value
    let all = [ blinds.Small; blinds.Big; blinds.Boss ]
    let blind = all |> List.findIndex (fun b -> b.Status = Api.BlindStatus.Select)

    ofBuild
        g.AnteNum
        blind
        g.Money
        (float blinds.Small.Score, float blinds.Big.Score, float blinds.Boss.Score)
        g.Consumables.Cards.Length
        (Policy.shopBuild g)

// The next blind is the first one still to be played this ante; a state without one throws
let ofShop (g: Api.GameState) (build: Shop.Build) (money: int) : float list =
    let blinds = g.Blinds.Value
    let all = [ blinds.Small; blinds.Big; blinds.Boss ]
    let blind = all |> List.findIndex (fun b -> b.Status = Api.BlindStatus.Select || b.Status = Api.BlindStatus.Upcoming)

    ofBuild
        g.AnteNum
        blind
        money
        (float blinds.Small.Score, float blinds.Big.Score, float blinds.Boss.Score)
        g.Consumables.Cards.Length
        build

let exportRuns (runs: string) (out: string) : int * int * int =
    let kindOf (e: JsonElement) = e.GetProperty("kind").GetString()
    let number (v: float) = v.ToString(CultureInfo.InvariantCulture)

    // None for a run that is unfinished, aborted, without features or unreadable
    let rowsOf (dir: string) =
        try
            let all =
                File.ReadAllLines(Path.Combine(dir, "trace.jsonl")) |> Array.map (fun l -> JsonDocument.Parse(l).RootElement)

            let outcome =
                all |> Array.tryFind (fun e -> kindOf e = "result") |> Option.map (fun e -> e.GetProperty("outcome").GetString())

            let features =
                all
                |> Array.filter (fun e -> kindOf e = "features")
                |> Array.map (fun e -> e.GetProperty("seq").GetInt32(), [ for v in e.GetProperty("values").EnumerateArray() -> v.GetDouble() ])
                |> Array.sortBy fst

            match outcome with
            | Some o when not (o.StartsWith "aborted") && features.Length > 0 ->
                let finalAnte = features |> Array.map (fun (_, v) -> v[0]) |> Array.max
                let won = if o = "won" then "1" else "0"

                features
                |> Array.map (fun (seq, values) ->
                    String.Join(",", [ Path.GetFileName dir; string seq ] @ (values |> List.map number) @ [ won; number finalAnte ]))
                |> Some
            | _ -> None
        with _ ->
            None

    let results =
        Directory.GetDirectories runs
        |> Array.sort
        |> Array.filter (fun d -> File.Exists(Path.Combine(d, "trace.jsonl")))
        |> Array.map rowsOf

    let rows = results |> Array.choose id |> Array.concat
    File.WriteAllLines(out, Array.append [| String.Join(",", [ "run"; "seq" ] @ names @ [ "won"; "final_ante" ]) |] rows)
    rows.Length, (results |> Array.choose id).Length, (results |> Array.filter Option.isNone).Length
