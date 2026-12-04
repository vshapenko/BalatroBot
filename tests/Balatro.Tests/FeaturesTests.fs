module Balatro.Tests.FeaturesTests

open System
open System.IO
open System.Text.Json
open Xunit
open Balatro.Core
open Balatro.Core.Domain
open Balatro.Bot
open Balatro.Tests.HandsTests

let private load name =
    let text = File.ReadAllText(AppContext.BaseDirectory + "fixtures/gamestate." + name + ".json")

    match Api.decodeGameState (JsonDocument.Parse(text).RootElement) with
    | Ok g -> g
    | Error e -> failwithf "%s: %s" name e

let private tempDir () =
    Path.Combine(Path.GetTempPath(), "balatro-features-" + Guid.NewGuid().ToString("N"))

let private handTypes =
    [ FlushFive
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
      HighCard ]

let private joker key : Jokers.Joker =
    { Key = key
      Name = key
      Edition = None
      Debuffed = false
      Value = None
      SellValue = 0
      Text = "" }

let private build: Shop.Build =
    let deck =
        [ for suit in [ Spades; Hearts; Clubs; Diamonds ] do
              for rank in [ Two; Three; Four; Five; Six; Seven; Eight; Nine; Ten; Jack; Queen; King; Ace ] do
                  yield card rank suit ]

    { Jokers = [ joker "j_joker" ]
      Levels =
        handTypes
        |> List.map (fun t -> t, handLevel t (if t = Pair then 4 elif t = Flush then 2 else 1))
        |> Map.ofList
      Deck =
        { deck[0] with Enhancement = Some Enhancement.Bonus }
        :: { deck[1] with Seal = Some Seal.Red }
        :: { deck[2] with Edition = Some Foil; Enhancement = Some Enhancement.Glass }
        :: List.skip 3 deck
      HandSize = 8
      Hands = 4
      Situation = { Jokers.Situation.empty with JokerSlots = 5 } }

[<Fact>]
let ``names and values have the same length`` () =
    Assert.Equal(16, Features.names.Length)
    Assert.Equal(16, (Features.ofBuild 1 0 4 (300.0, 450.0, 600.0) 2 build).Length)

[<Fact>]
let ``a hand-made build gives its summary`` () =
    let values = Features.ofBuild 3 1 12 (300.0, 450.0, 600.0) 2 build |> List.zip Features.names |> Map.ofList
    Assert.Equal(3.0, values["ante"])
    Assert.Equal(1.0, values["blind"])
    Assert.Equal(12.0, values["money"])
    Assert.Equal(1.0, values["jokers"])
    Assert.Equal(52.0, values["deck"])
    Assert.Equal(3.0, values["enhanced"])
    Assert.Equal(8.0, values["hand_size"])
    Assert.Equal(4.0, values["hands"])
    Assert.Equal(4.0, values["levels_above_one"])
    Assert.Equal(4.0, values["max_level"])
    Assert.Equal(450.0, values["target"])
    Assert.Equal(600.0, values["boss_target"])
    Assert.Equal(2.0, values["consumables"])
    Assert.Equal(log (max values["strength"] 1.0 / 450.0), values["log_margin"], 9)
    Assert.Equal(log (max values["strength"] 1.0 / 600.0), values["log_boss_margin"], 9)

[<Fact>]
let ``a blind select state gives its ante, money and targets`` () =
    let g = load "BLIND_SELECT"
    let blinds = g.Blinds.Value
    let values = Features.ofState g |> List.zip Features.names |> Map.ofList
    Assert.Equal(float g.AnteNum, values["ante"])
    Assert.Equal(float g.Money, values["money"])
    Assert.Equal(0.0, values["blind"])
    Assert.Equal(float blinds.Small.Score, values["target"])
    Assert.Equal(float blinds.Boss.Score, values["boss_target"])

[<Fact>]
let ``a run writes one features line per blind select to the json trace only`` () =
    let over = load "GAME_OVER"
    let unexpected name _ : Result<Api.GameState, Api.ApiError> = failwithf "unexpected call: %s" name

    let game: Game.Game =
        { Menu = fun () -> Ok over
          Start = fun _ _ _ -> Ok(load "BLIND_SELECT")
          State = unexpected "State"
          Select = fun () -> Ok over
          Play = unexpected "Play"
          Discard = unexpected "Discard"
          Buy = unexpected "Buy"
          Sell = unexpected "Sell"
          Reroll = unexpected "Reroll"
          CashOut = unexpected "CashOut"
          NextRound = unexpected "NextRound"
          Pack = unexpected "Pack"
          Use = fun _ _ -> failwith "unexpected call: Use"
          Rearrange = unexpected "Rearrange" }

    let dir = tempDir ()

    match Runner.runOne None game Api.Deck.Red Api.Stake.White "F1" dir with
    | Error e -> failwithf "%A" e
    | Ok _ ->
        let json = File.ReadAllLines(Path.Combine(dir, "trace.jsonl")) |> Array.map (fun l -> JsonDocument.Parse(l).RootElement)
        let text = File.ReadAllLines(Path.Combine(dir, "trace.txt"))
        let kinds = json |> Array.map (fun e -> e.GetProperty("kind").GetString())
        Assert.Equal(1, kinds |> Array.filter (fun k -> k = "features") |> Array.length)
        Assert.Equal(0, text |> Array.filter (fun l -> l.Contains "features") |> Array.length)
        Assert.Equal(text.Length, kinds |> Array.filter (fun k -> k <> "features") |> Array.length)
        Assert.Equal("features", kinds[0])
        Assert.Equal(16, json[0].GetProperty("values").GetArrayLength())

[<Fact>]
let ``export writes one row per features line with the labels`` () =
    let runs = tempDir ()

    let write name (lines: string list) =
        let dir = Path.Combine(runs, name)
        Directory.CreateDirectory dir |> ignore
        File.WriteAllLines(Path.Combine(dir, "trace.jsonl"), lines)

    let features seq ante =
        let values = [ for i in 0..15 -> if i = 0 then float ante else float i + 0.5 ]
        JsonSerializer.Serialize {| kind = "features"; seq = seq; names = Features.names; values = values |}

    let result outcome =
        JsonSerializer.Serialize {| kind = "result"; outcome = outcome |}

    write "A-won" [ features 1 1; "{\"kind\":\"decision\"}"; features 9 2; result "won" ]
    write "B-lost" [ features 1 1; features 5 3; result "lost" ]
    write "C-open" [ features 1 1 ]
    write "D-aborted" [ features 1 1; result "aborted: x" ]
    write "E-empty" [ result "lost" ]
    write "F-cut" [ features 1 1; result "lost"; "{\"kind\":\"fea" ]
    let csv = Path.Combine(runs, "out.csv")
    Assert.Equal((4, 2, 4), Features.exportRuns runs csv)
    let lines = File.ReadAllLines csv
    Assert.Equal("run,seq," + String.Join(",", Features.names) + ",won,final_ante", lines[0])
    let cells = lines |> Array.skip 1 |> Array.map (fun l -> l.Split ',')
    let column i = cells |> Array.map (fun c -> c[i]) |> List.ofArray
    Assert.Equal<string list>([ "A-won"; "A-won"; "B-lost"; "B-lost" ], column 0)
    Assert.Equal<string list>([ "1"; "9"; "1"; "5" ], column 1)
    Assert.Equal<string list>([ "1"; "1"; "0"; "0" ], column 18)
    Assert.Equal<string list>([ "2"; "2"; "3"; "3" ], column 19)
    Assert.Equal("1.5", cells[0][3])

[<Fact>]
let ``a failed summary does not end the run`` () =
    let over = load "GAME_OVER"
    let unexpected name _ : Result<Api.GameState, Api.ApiError> = failwithf "unexpected call: %s" name
    let start = { load "BLIND_SELECT" with Blinds = None }

    let game: Game.Game =
        { Menu = fun () -> Ok over
          Start = fun _ _ _ -> Ok start
          State = unexpected "State"
          Select = fun () -> Ok over
          Play = unexpected "Play"
          Discard = unexpected "Discard"
          Buy = unexpected "Buy"
          Sell = unexpected "Sell"
          Reroll = unexpected "Reroll"
          CashOut = unexpected "CashOut"
          NextRound = unexpected "NextRound"
          Pack = unexpected "Pack"
          Use = fun _ _ -> failwith "unexpected call: Use"
          Rearrange = unexpected "Rearrange" }

    let dir = tempDir ()

    match Runner.runOne None game Api.Deck.Red Api.Stake.White "F2" dir with
    | Error e -> failwithf "%A" e
    | Ok r ->
        Assert.Equal(Runner.Lost, r.Outcome)
        Assert.DoesNotContain("features", File.ReadAllText(Path.Combine(dir, "trace.jsonl")))
