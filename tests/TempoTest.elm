port module TempoTest exposing (main)

import Example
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
                        (exampleChecks ++ otherChecks)
                    )
                )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
