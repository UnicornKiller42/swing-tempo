module Example exposing (Example, all, samples)

{-| Example swings for screens without a motion sensor. Each one is a
smooth backswing, a fast downswing to the hit, and a follow-through, sampled
60 times a second like a phone would report it.
-}

import Tempo exposing (Sample)


type alias Example =
    { key : String
    , name : String
    , backswing : Float
    , downswing : Float
    }


all : List Example
all =
    [ { key = "1", name = "smooth", backswing = 0.9, downswing = 0.3 }
    , { key = "2", name = "rushed", backswing = 0.62, downswing = 0.27 }
    , { key = "3", name = "slow top", backswing = 1.35, downswing = 0.3 }
    ]


rate : Float
rate =
    60


{-| Rotation speed on the main axis at time u (seconds from start).
-}
profile : Example -> Float -> Float
profile ex u =
    let
        lead =
            0.5

        b =
            ex.backswing

        d =
            ex.downswing

        follow =
            0.45

        backPeak =
            80 * pi / b

        downPeak =
            (160 / 0.375) / d
    in
    if u < lead then
        0

    else if u < lead + b then
        -backPeak * sin (pi * (u - lead) / b)

    else if u < lead + b + d then
        let
            k =
                (u - lead - b) / d
        in
        downPeak * k * k * (1.5 - 0.5 * k)

    else if u < lead + b + d + follow then
        let
            k =
                (u - lead - b - d) / follow
        in
        downPeak * (1 + cos (pi * k)) / 2

    else
        0


{-| Small steady wobble so the example reads like a real sensor.
-}
wobble : Int -> Float
wobble i =
    3 * sin (toFloat i * 1.7) + 2 * sin (toFloat i * 0.61)


samples : Example -> List Sample
samples ex =
    let
        length =
            0.5 + ex.backswing + ex.downswing + 0.45 + 0.8

        count =
            round (length * rate)
    in
    List.range 0 count
        |> List.map
            (\i ->
                let
                    u =
                        toFloat i / rate

                    v =
                        profile ex u
                in
                { t = u * 1000
                , x = 0.12 * v + wobble (i + 3)
                , y = v + wobble i
                , z = -0.08 * v + wobble (i + 7)
                }
            )
