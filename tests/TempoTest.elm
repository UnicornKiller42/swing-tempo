port module TempoTest exposing (main)

import Example
import History
import Tempo exposing (Sample)


port report : List String -> Cmd msg


type alias Check =
    ( String, Bool )


near : Float -> Float -> Float -> Bool
near tol want got =
    abs (want - got) <= tol


runAll : List Sample -> Maybe (Result String Tempo.Swing)
runAll samples =
    List.foldl
        (\s ( det, found ) ->
            let
                ( d2, f ) =
                    Tempo.step s det
            in
            ( d2
            , case f of
                Just _ ->
                    f

                Nothing ->
                    found
            )
        )
        ( Tempo.idle, Nothing )
        samples
        |> Tuple.second


exampleChecks : List Check
exampleChecks =
    Example.all
        |> List.concatMap
            (\ex ->
                let
                    want =
                        ex.backswing / ex.downswing
                in
                case runAll (Example.samples ex) of
                    Just (Ok sw) ->
                        [ ( "example " ++ ex.name ++ " ratio near " ++ String.fromFloat want ++ " (got " ++ String.fromFloat sw.ratio ++ ")", near 0.25 want sw.ratio )
                        , ( "example " ++ ex.name ++ " backswing time", near 0.06 ex.backswing sw.backswing )
                        , ( "example " ++ ex.name ++ " downswing time", near 0.04 ex.downswing sw.downswing )
                        ]

                    other ->
                        [ ( "example " ++ ex.name ++ " detected (" ++ Debug.toString other ++ ")", False ) ]
            )


{-| A clean triangle swing: back 600 ms at -100, down 200 ms rising to +600.
-}
handSwing : Float -> List Sample
handSwing sign =
    List.range 0 150
        |> List.map
            (\i ->
                let
                    t =
                        toFloat i * 10

                    v =
                        if t < 200 then
                            0

                        else if t < 800 then
                            -100

                        else if t < 1000 then
                            600 * (t - 800) / 200

                        else if t < 1200 then
                            600 * (1200 - t) / 200

                        else
                            0
                in
                { t = t, x = 0, y = 0, z = sign * v }
            )


otherChecks : List Check
otherChecks =
    [ case runAll (handSwing 1) of
        Just (Ok sw) ->
            ( "simple swing on z axis is 3:1 (got " ++ String.fromFloat sw.ratio ++ ")", near 0.15 3 sw.ratio )

        other ->
            ( "simple swing detected " ++ Debug.toString other, False )
    , case runAll (handSwing -1) of
        Just (Ok sw) ->
            ( "mirrored swing (other hand) still 3:1 (got " ++ String.fromFloat sw.ratio ++ ")", near 0.15 3 sw.ratio )

        other ->
            ( "mirrored swing detected " ++ Debug.toString other, False )
    , ( "slow wobble is not a swing"
      , runAll (List.map (\i -> { t = toFloat i * 10, x = 80 * sin (toFloat i / 20), y = 0, z = 0 }) (List.range 0 300)) == Nothing
      )
    , ( "a jab with no backswing is refused"
      , case runAll (List.map (\i -> { t = toFloat i * 10, x = 0, y = 0, z = if i > 20 && i < 40 then 500 else 0 }) (List.range 0 100)) of
            Just (Err _) ->
                True

            _ ->
                False
      )
    , ( "verdict on tempo at 3.0", String.startsWith "On tempo" (Tempo.verdict 3.0) )
    , ( "verdict quick at 2.2", String.contains "quick" (Tempo.verdict 2.2) )
    , ( "verdict slow at 3.8", String.contains "slow" (Tempo.verdict 3.8) )
    , ( "ratio bar marks 3:1 under the 3:1 label"
      , case Tempo.ratioBar 3 of
            [ labels, _, mark ] ->
                String.indexes "3:1" labels == [ 20 ]
                    && String.startsWith (String.repeat 20 " " ++ "^") mark

            _ ->
                False
      )
    , ( "angle adds up speed over time"
      , near 10 -60 (Tempo.angleAt 800 (List.map (\i -> ( toFloat i * 100, if i >= 2 && i < 8 then -100 else 0 )) (List.range 0 10)))
      )
    ]


hist : List Float -> List History.Entry
hist ratios =
    List.foldl (\r acc -> History.add { ratio = r, name = "swing" } acc) [] ratios


historyChecks : List Check
historyChecks =
    let
        three =
            hist [ 3.0, 2.2, 4.4 ]

        twelve =
            hist (List.map toFloat (List.range 1 12))

        block =
            String.join "\n" (History.lines three)
    in
    [ ( "history keeps newest swing first"
      , List.map .ratio three == [ 4.4, 2.2, 3.0 ]
      )
    , ( "history keeps only the last 10 (got " ++ String.fromInt (List.length twelve) ++ ")"
      , List.length twelve == 10 && List.map .ratio twelve == [ 12, 11, 10, 9, 8, 7, 6, 5, 4, 3 ]
      )
    , ( "history average of 3.0, 2.2, 4.4 is 3.2 (got " ++ Debug.toString (History.average three) ++ ")"
      , case History.average three of
            Just a ->
                near 0.0001 3.2 a

            Nothing ->
                False
      )
    , ( "history average of nothing is nothing", History.average [] == Nothing )
    , ( "on-tempo band is 2.6 to 3.4 inclusive"
      , List.map History.inBand [ 2.59, 2.6, 3.0, 3.4, 3.41 ] == [ False, True, True, True, False ]
      )
    , ( "on-tempo count of 3.0, 2.2, 4.4 is 1", History.onTempoCount three == 1 )
    , ( "on-tempo count includes both edges", History.onTempoCount (hist [ 2.6, 3.4, 2.0 ]) == 2 )
    , ( "history block shows average and on-tempo count"
      , String.contains "average 3.2:1     on tempo 1 of 3" block
      )
    , ( "history block lists newest swing as #3 on top"
      , case List.filter (String.contains ":1  ") (String.lines block) |> List.filter (String.contains "swing") of
            first :: _ ->
                String.contains "  3   4.4:1" first

            [] ->
                False
      )
    , ( "history chart marks one * per swing (got " ++ String.fromInt (List.sum (List.map (\l -> List.length (String.indexes "*" l)) (History.chart twelve))) ++ ")"
      , List.sum (List.map (\l -> List.length (String.indexes "*" l)) (History.chart twelve)) == 10
      )
    , ( "history chart puts 5:1 above 1:1, oldest on the left"
      , case List.filter (\l -> String.contains "|" l) (History.chart (hist [ 5.0, 1.0 ])) of
            [ five, _, _, _, one ] ->
                String.startsWith "  5 |* ." five && String.startsWith "  1 |. *" one

            _ ->
                False
      )
    , ( "history chart clamps ratios outside 1:1 to 5:1 to the edge, oldest on the left"
      , case List.filter (\l -> String.contains "|" l) (History.chart (hist [ 0.4, 7.0 ])) of
            [ five, _, _, _, one ] ->
                String.startsWith "  5 |. *" five && String.startsWith "  1 |* ." one

            _ ->
                False
      )
    , ( "empty history says no swings yet", History.lines [] == [ "  (no swings yet)" ] )
    ]


main : Program () () ()
main =
    Platform.worker
        { init =
            \_ ->
                ( ()
                , report
                    (List.map
                        (\( name, ok ) ->
                            (if ok then
                                "ok   "

                             else
                                "FAIL "
                            )
                                ++ name
                        )
                        (exampleChecks ++ otherChecks ++ historyChecks)
                    )
                )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
