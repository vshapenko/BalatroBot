module Balatro.Bot.Hunch

let private feature (name: string) (features: float list) =
    features[List.findIndex ((=) name) Features.names]

// the build's margin over the boss target matters little before ante 5 and decides the run after it
let contributions (features: float list) : (string * float) list =
    let a = int (System.Math.Round(feature "ante" features)) |> max 1 |> min 8
    let m = feature "log_boss_margin" features |> max 0.0 |> min 1.5
    let late = float (max 0 (a - 4))

    let baseTerm =
        match a with
        | 5 -> -2.3
        | 6 -> -2.85
        | 7 -> -1.75
        | 8 -> -1.25
        | _ -> -1.5

    [ "ante", baseTerm; "log_boss_margin", 0.8 * late * m ] |> List.sortByDescending (snd >> abs)

let chance (features: float list) : float =
    1.0 / (1.0 + exp (-(contributions features |> List.sumBy snd)))
