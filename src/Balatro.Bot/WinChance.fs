module Balatro.Bot.WinChance

open System
open System.Globalization
open System.IO
open System.Text.Json

type Model =
    { Names: string list
      Mean: float list
      Std: float list
      Weights: float list
      Intercept: float
      Lambda: float
      TrainRuns: int
      TrainRows: int }

let private lambdas = [ 0.0001; 0.001; 0.01; 0.1; 1.0 ]

let private sigmoid (t: float) = 1.0 / (1.0 + exp (-t))

let private nameOf (i: int) =
    if i < Features.names.Length then Features.names[i] else sprintf "x%d" i

let private solve (a: float[,]) (b: float[]) =
    let n = b.Length
    let a = Array2D.copy a
    let b = Array.copy b

    for c in 0 .. n - 1 do
        let p = [ c .. n - 1 ] |> List.maxBy (fun r -> abs a[r, c])

        if p <> c then
            for k in 0 .. n - 1 do
                let t = a[c, k]
                a[c, k] <- a[p, k]
                a[p, k] <- t

            let t = b[c]
            b[c] <- b[p]
            b[p] <- t

        let pivot = if abs a[c, c] < 1e-12 then 1e-12 else a[c, c]

        for r in c + 1 .. n - 1 do
            let f = a[r, c] / pivot

            for k in c .. n - 1 do
                a[r, k] <- a[r, k] - f * a[c, k]

            b[r] <- b[r] - f * b[c]

    let x = Array.zeroCreate n

    for r in n - 1 .. -1 .. 0 do
        let mutable s = b[r]

        for k in r + 1 .. n - 1 do
            s <- s - a[r, k] * x[k]

        x[r] <- s / (if abs a[r, r] < 1e-12 then 1e-12 else a[r, r])

    x

// the penalty is lambda times the row count, so lambda means the same at any data size
let fitReport (lambda: float) (rows: (float list * bool) list) : Model * bool =
    let n = rows.Length
    let penalty = lambda * float n
    let d = (fst rows.Head).Length
    let xs = rows |> List.map (fst >> Array.ofList) |> Array.ofList
    let ys = rows |> List.map (fun (_, y) -> if y then 1.0 else 0.0) |> Array.ofList
    let mean = Array.init d (fun j -> (xs |> Array.sumBy (fun x -> x[j])) / float n)

    let std =
        Array.init d (fun j ->
            let s = sqrt ((xs |> Array.sumBy (fun x -> (x[j] - mean[j]) ** 2.0)) / float n)
            if s < 1e-12 then 0.0 else s)

    let active = [| for j in 0 .. d - 1 do if std[j] > 0.0 then j |]
    let k = active.Length + 1
    let z = xs |> Array.map (fun x -> Array.init k (fun c -> if c = 0 then 1.0 else (x[active[c - 1]] - mean[active[c - 1]]) / std[active[c - 1]]))
    let beta = Array.zeroCreate k
    let mutable iteration = 0
    let mutable moved = infinity

    while iteration < 50 && moved >= 1e-8 do
        let grad = Array.init k (fun c -> if c = 0 then 0.0 else -penalty * beta[c])
        let hess = Array2D.init k k (fun a b -> if a = b && a > 0 then penalty else 0.0)

        for i in 0 .. n - 1 do
            let p = sigmoid (Array.fold2 (fun s zi bi -> s + zi * bi) 0.0 z[i] beta)
            let w = max (p * (1.0 - p)) 1e-10

            for a in 0 .. k - 1 do
                grad[a] <- grad[a] + z[i][a] * (ys[i] - p)

                for b in 0 .. k - 1 do
                    hess[a, b] <- hess[a, b] + w * z[i][a] * z[i][b]

        let step = solve hess grad
        for c in 0 .. k - 1 do
            beta[c] <- beta[c] + step[c]

        moved <- step |> Array.map abs |> Array.max
        iteration <- iteration + 1

    let weights = Array.zeroCreate d

    for c in 1 .. k - 1 do
        weights[active[c - 1]] <- beta[c]

    { Names = List.init d nameOf
      Mean = List.ofArray mean
      Std = List.ofArray std
      Weights = List.ofArray weights
      Intercept = beta[0]
      Lambda = lambda
      TrainRuns = 0
      TrainRows = n },
    moved < 1e-8

let fit (lambda: float) (rows: (float list * bool) list) : Model = fst (fitReport lambda rows)

let contributions (m: Model) (features: float list) : (string * float) list =
    List.zip3 m.Names features (List.zip3 m.Mean m.Std m.Weights)
    |> List.map (fun (name, x, (mean, std, w)) -> name, (if std = 0.0 then 0.0 else w * (x - mean) / std))
    |> List.sortByDescending (snd >> abs)

let chance (m: Model) (features: float list) : float =
    sigmoid (m.Intercept + (contributions m features |> List.sumBy snd))

let private number (v: float) = v.ToString("R", CultureInfo.InvariantCulture)

let private numbers (vs: float list) = "[" + String.Join(",", vs |> List.map number) + "]"

let save (path: string) (m: Model) =
    let names = String.Join(",", m.Names |> List.map (fun n -> "\"" + n + "\""))

    File.WriteAllText(
        path,
        sprintf
            "{\"names\":[%s],\"mean\":%s,\"std\":%s,\"weights\":%s,\"intercept\":%s,\"lambda\":%s,\"trainRuns\":%d,\"trainRows\":%d}"
            names
            (numbers m.Mean)
            (numbers m.Std)
            (numbers m.Weights)
            (number m.Intercept)
            (number m.Lambda)
            m.TrainRuns
            m.TrainRows
    )

let load (path: string) : Model =
    let root = JsonDocument.Parse(File.ReadAllText path).RootElement
    let list (name: string) = [ for v in root.GetProperty(name).EnumerateArray() -> v.GetDouble() ]
    let names = [ for v in root.GetProperty("names").EnumerateArray() -> v.GetString() ]

    if names <> Features.names then
        failwithf "%s: feature names differ from the current ones (file has %s)" path (String.Join(",", names))

    { Names = names
      Mean = list "mean"
      Std = list "std"
      Weights = list "weights"
      Intercept = root.GetProperty("intercept").GetDouble()
      Lambda = root.GetProperty("lambda").GetDouble()
      TrainRuns = root.GetProperty("trainRuns").GetInt32()
      TrainRows = root.GetProperty("trainRows").GetInt32() }

let private hash (s: string) =
    Text.Encoding.UTF8.GetBytes s |> Array.fold (fun h b -> (h ^^^ uint32 b) * 16777619u) 2166136261u

let isTestRun (run: string) = hash run % 5u = 0u

let private foldOf (run: string) = int (hash (run + "#fold") % 5u)

let private clamp (p: float) = min (1.0 - 1e-15) (max 1e-15 p)

let logLoss (ps: float list) (ys: bool list) =
    List.map2 (fun p y -> if y then -log (clamp p) else -log (1.0 - clamp p)) ps ys |> List.average

let brier (ps: float list) (ys: bool list) =
    List.map2 (fun p y -> (p - (if y then 1.0 else 0.0)) ** 2.0) ps ys |> List.average

let auc (scores: float list) (ys: bool list) : float option =
    let wins = ys |> List.filter id |> List.length
    let losses = ys.Length - wins

    if wins = 0 || losses = 0 then
        None
    else
        let pairs = List.zip scores ys
        let negatives = pairs |> List.filter (snd >> not) |> List.map fst

        let sum =
            pairs
            |> List.filter snd
            |> List.sumBy (fun (s, _) ->
                negatives |> List.sumBy (fun t -> if s > t then 1.0 elif s = t then 0.5 else 0.0))

        Some(sum / (float wins * float losses))

type private Row = { Run: string; X: float list; Won: bool }

// five-fold over runs; with no usable fold (too few runs) 0.01 is taken
let private chooseLambda (cols: int list) (rows: Row list) =
    let pick (r: Row) = cols |> List.map (fun c -> r.X[c])

    let scored =
        lambdas
        |> List.map (fun lambda ->
            let losses =
                [ 0..4 ]
                |> List.choose (fun f ->
                    let test, train = rows |> List.partition (fun r -> foldOf r.Run = f)

                    if test.IsEmpty || train.IsEmpty then
                        None
                    else
                        let m = fit lambda (train |> List.map (fun r -> pick r, r.Won))
                        Some(logLoss (test |> List.map (fun r -> chance m (pick r))) (test |> List.map (fun r -> r.Won))))

            lambda, losses)

    if scored |> List.exists (snd >> List.isEmpty) then
        0.01
    else
        scored |> List.minBy (snd >> List.average) |> fst

let private readRows (csv: string) =
    let lines = File.ReadAllLines csv
    let header = lines[0].Split ',' |> List.ofArray
    let index (name: string) = List.findIndex ((=) name) header
    let run, won = index "run", index "won"
    let cols = Features.names |> List.map index

    [ for l in lines |> Array.skip 1 do
          if l <> "" then
              let f = l.Split ','
              { Run = f[run]
                X = cols |> List.map (fun c -> Double.Parse(f[c], CultureInfo.InvariantCulture))
                Won = f[won] = "1" } ]

let train (csv: string) (out: string) : int =
    let test, training = readRows csv |> List.partition (fun r -> isTestRun r.Run)
    let runs (rows: Row list) = rows |> List.map (fun r -> r.Run) |> List.distinct |> List.length
    printfn "train: %d rows from %d runs; test: %d rows from %d runs" training.Length (runs training) test.Length (runs test)

    if training.IsEmpty then
        eprintfn "no training rows"
        1
    else
        let all = List.init Features.names.Length id
        let lambda = chooseLambda all training
        let fitted, converged = fitReport lambda (training |> List.map (fun r -> r.X, r.Won))
        let model = { fitted with TrainRuns = runs training }
        if not converged then printfn "model: not converged after 50 iterations"
        printfn "lambda %s" (number lambda)

        if test.IsEmpty then
            printfn "test set is empty, no metrics"
        else
            let ys = test |> List.map (fun r -> r.Won)
            let rate = float (training |> List.filter (fun r -> r.Won) |> List.length) / float training.Length
            let small = chooseLambda [ 0; 1 ] training
            let baseline, baselineConverged = fitReport small (training |> List.map (fun r -> r.X[0..1], r.Won))
            if not baselineConverged then printfn "ante and blind baseline: not converged after 50 iterations"

            let report (label: string) (ps: float list) =
                let a = auc ps ys |> Option.map (sprintf "%.4f") |> Option.defaultValue "undefined (test set has no win or no loss)"
                printfn "%-22s log-loss %.4f  Brier %.4f  AUC %s" label (logLoss ps ys) (brier ps ys) a

            report "model" (test |> List.map (fun r -> chance model r.X))
            report "constant win rate" (test |> List.map (fun _ -> rate))
            report "ante and blind only" (test |> List.map (fun r -> chance baseline r.X[0..1]))

        printfn "weights (standardized):"

        List.zip model.Names model.Weights
        |> List.sortByDescending (snd >> abs)
        |> List.iter (fun (n, w) -> printfn "  %-18s %+.4f" n w)

        save out model
        printfn "saved %s" out
        0
