module Balatro.Tests.WinChanceTests

open System
open System.IO
open Xunit
open Balatro.Bot

let private truth = [ 1.0; -0.8; 0.3 ]

let private synthetic () =
    let rng = Random 7
    let gauss () = sqrt (-2.0 * log (1.0 - rng.NextDouble())) * cos (2.0 * Math.PI * rng.NextDouble())

    [ for _ in 1..5000 do
          let x = [ gauss (); gauss (); gauss () ]
          let logit = 0.5 + List.fold2 (fun s w v -> s + w * v) 0.0 truth x
          x, rng.NextDouble() < 1.0 / (1.0 + exp (-logit)) ]

[<Fact>]
let ``fit without penalty recovers the weights of the generating model`` () =
    let m = WinChance.fit 0.0 (synthetic ())

    List.iter2 (fun (w: float) t -> Assert.InRange(w, t - 0.1, t + 0.1)) m.Weights truth
    Assert.InRange(m.Intercept, 0.4, 0.6)

[<Fact>]
let ``a large penalty shrinks the weights toward zero`` () =
    let rows = synthetic ()
    let free = WinChance.fit 0.0 rows
    let shrunk = WinChance.fit 1e6 rows

    Assert.All(shrunk.Weights, fun w -> Assert.True(abs w < 0.05))
    Assert.True(List.sumBy abs shrunk.Weights < List.sumBy abs free.Weights)

[<Fact>]
let ``a constant feature gets weight zero and fitting still works`` () =
    let rows = synthetic () |> List.map (fun (x, y) -> 3.0 :: x, y)
    let m = WinChance.fit 0.0 rows

    Assert.Equal(0.0, m.Weights.Head)
    List.iter2 (fun (w: float) t -> Assert.InRange(w, t - 0.1, t + 0.1)) m.Weights.Tail truth
    Assert.Equal(0.0, (WinChance.contributions m [ 99.0; 0.0; 0.0; 0.0 ] |> List.find (fun (n, _) -> n = "ante")) |> snd)

[<Fact>]
let ``a duplicated or shifted column leaves the chances of the fit without it`` () =
    let rows = synthetic ()
    let plain, plainConverged = WinChance.fitReport 0.0001 rows

    for shift in [ 0.0; -0.5 ] do
        let wide = rows |> List.map (fun (x, y) -> x @ [ x.Head + shift ], y)
        let m, converged = WinChance.fitReport 0.0001 wide

        Assert.True(plainConverged && converged)
        Assert.All(m.Weights, fun w -> Assert.True(abs w < 100.0))

        for x, _ in List.truncate 200 rows do
            Assert.InRange(WinChance.chance m (x @ [ x.Head + shift ]), WinChance.chance plain x - 1e-3, WinChance.chance plain x + 1e-3)

[<Fact>]
let ``separable data with a penalty ends with finite numbers`` () =
    let rows = [ for i in -20..20 do if i <> 0 then [ float i; 1.0 ], i > 0 ]
    let m = WinChance.fit 0.001 rows

    Assert.All(m.Intercept :: m.Weights, fun w -> Assert.True(Double.IsFinite w))
    Assert.True(Double.IsFinite(WinChance.chance m [ 5.0; 1.0 ]))
    Assert.True(WinChance.chance m [ 5.0; 1.0 ] > 0.9)

[<Fact>]
let ``chance is the logistic of the intercept plus the contributions`` () =
    let m = WinChance.fit 1.0 (synthetic ())
    let x = [ 0.4; -1.2; 2.0 ]
    let parts = WinChance.contributions m x

    Assert.Equal(1.0 / (1.0 + exp (-(m.Intercept + List.sumBy snd parts))), WinChance.chance m x, 12)
    Assert.Equal<float list>(parts |> List.map (snd >> abs) |> List.sortDescending, parts |> List.map (snd >> abs))

[<Fact>]
let ``a saved model loads with the same chances`` () =
    let m = { WinChance.fit 1.0 (List.init 200 (fun i -> List.init Features.names.Length (fun j -> float ((i * (j + 3)) % 11)), i % 3 = 0)) with TrainRuns = 4 }
    let path = Path.Combine(Path.GetTempPath(), "balatro-winchance-" + Guid.NewGuid().ToString("N") + ".json")

    try
        WinChance.save path m
        let back = WinChance.load path
        let x = List.init Features.names.Length (fun j -> float (j * 2))

        Assert.Equal(m, back)
        Assert.Equal(WinChance.chance m x, WinChance.chance back x)
    finally
        File.Delete path

[<Fact>]
let ``loading a file with other feature names is refused`` () =
    let path = Path.Combine(Path.GetTempPath(), "balatro-winchance-" + Guid.NewGuid().ToString("N") + ".json")

    try
        File.WriteAllText(path, """{"names":["a"],"mean":[0],"std":[1],"weights":[0],"intercept":0,"lambda":0,"trainRuns":0,"trainRows":0}""")
        let e = Assert.Throws<Exception>(fun () -> WinChance.load path |> ignore)
        Assert.Contains("feature names differ", e.Message)
    finally
        File.Delete path

[<Fact>]
let ``the split by run is stable and covers a fifth of the runs`` () =
    let runs = [ for i in 1..1000 -> sprintf "WHITE-SIM%04d" i ]
    let first = runs |> List.map WinChance.isTestRun
    let again = runs |> List.map WinChance.isTestRun
    let share = float (first |> List.filter id |> List.length) / 1000.0

    Assert.Equal<bool list>(first, again)
    Assert.Equal<bool list>([ false; true; true ], [ "WHITE-SIM0001"; "WHITE-SIM0003"; "WHITE-SIM0008" ] |> List.map WinChance.isTestRun)
    Assert.InRange(share, 0.15, 0.25)

[<Fact>]
let ``every row of a run lands on the same side`` () =
    let path = Path.Combine(Path.GetTempPath(), "balatro-winchance-" + Guid.NewGuid().ToString("N") + ".json")
    let csv = Path.ChangeExtension(path, ".csv")

    let line (run: string) (seq: int) =
        String.Join(",", [ run; string seq ] @ List.init Features.names.Length (fun j -> string (j + seq)) @ [ (if int run[2..] % 2 = 0 then "1" else "0"); "8" ])

    let header = String.Join(",", [ "run"; "seq" ] @ Features.names @ [ "won"; "final_ante" ])
    let runs = [ for i in 1..40 -> sprintf "R%02d" i ]

    try
        File.WriteAllLines(csv, header :: [ for r in runs do for s in 1..3 -> line r s ])
        let code = WinChance.train csv path
        let model = WinChance.load path
        let expected = runs |> List.filter (WinChance.isTestRun >> not) |> List.length

        Assert.Equal(0, code)
        Assert.Equal(expected, model.TrainRuns)
        Assert.Equal(expected * 3, model.TrainRows)
    finally
        File.Delete csv
        File.Delete path

[<Fact>]
let ``AUC is one for a perfect ranking and zero for a reversed one`` () =
    let ys = [ false; false; true; true ]

    Assert.Equal(Some 1.0, WinChance.auc [ 0.1; 0.2; 0.8; 0.9 ] ys)
    Assert.Equal(Some 0.0, WinChance.auc [ 0.9; 0.8; 0.2; 0.1 ] ys)
    Assert.Equal(None, WinChance.auc [ 0.1; 0.2 ] [ true; true ])
