module Tempo exposing
    ( Detector
    , Sample
    , Swing
    , analyze
    , angleAt
    , idle
    , ratioBar
    , step
    , timingMarks
    , verdict
    )

{-| Swing detection and tempo math.

A sample is the phone's rotation speed around its three axes, in degrees
per second, at time `t` in milliseconds.

A swing is read from the axis that turned fastest. The backswing turns one
way, the top of the swing is where the turn reverses, and the hit is where
the downswing is fastest. Tempo is backswing time divided by downswing time.

-}


type alias Sample =
    { t : Float
    , x : Float
    , y : Float
    , z : Float
    }


type alias Swing =
    { start : Float
    , top : Float
    , hit : Float
    , backswing : Float
    , downswing : Float
    , ratio : Float
    , path : List ( Float, Float )
    }


{-| Speeds in degrees per second, times in milliseconds.
-}
startSpeed : Float
startSpeed =
    40


fastSpeed : Float
fastSpeed =
    250


backSpeed : Float
backSpeed =
    10


quietTime : Float
quietTime =
    300


preRoll : Float
preRoll =
    1500


maxLength : Float
maxLength =
    5000


type Detector
    = Waiting (List Sample)
    | Recording { samples : List Sample, peak : Float, quietSince : Maybe Float, began : Float }


idle : Detector
idle =
    Waiting []


speed : Sample -> Float
speed s =
    sqrt (s.x * s.x + s.y * s.y + s.z * s.z)


{-| Feed one sample. Returns the new detector and, when a swing has just
finished, the result of reading it (a swing or a reason it was not one).
-}
step : Sample -> Detector -> ( Detector, Maybe (Result String Swing) )
step s det =
    case det of
        Waiting recent ->
            let
                kept =
                    s :: List.filter (\r -> s.t - r.t <= preRoll) recent
            in
            if speed s >= startSpeed then
                ( Recording { samples = kept, peak = speed s, quietSince = Nothing, began = s.t }, Nothing )

            else
                ( Waiting kept, Nothing )

        Recording r ->
            let
                v =
                    speed s

                samples =
                    s :: r.samples

                peak =
                    max r.peak v

                quietSince =
                    if v < startSpeed then
                        case r.quietSince of
                            Nothing ->
                                Just s.t

                            q ->
                                q

                    else
                        Nothing

                quietLongEnough =
                    case quietSince of
                        Just q ->
                            s.t - q >= quietTime

                        Nothing ->
                            False

                tooLong =
                    s.t - r.began > maxLength
            in
            if quietLongEnough || tooLong then
                if peak < fastSpeed then
                    -- a slow wobble, not a swing; ignore it
                    ( Waiting [], Nothing )

                else
                    ( Waiting [], Just (analyze (List.reverse samples)) )

            else
                ( Recording { r | samples = samples, peak = peak, quietSince = quietSince }, Nothing )


{-| Read a swing from samples in time order.
-}
analyze : List Sample -> Result String Swing
analyze samples =
    let
        peakOf f =
            List.foldl (\s m -> max m (abs (f s))) 0 samples

        axes =
            [ ( peakOf .x, .x ), ( peakOf .y, .y ), ( peakOf .z, .z ) ]

        ( _, axis ) =
            List.foldl
                (\( p, f ) ( bp, bf ) ->
                    if p > bp then
                        ( p, f )

                    else
                        ( bp, bf )
                )
                ( -1, .y )
                axes

        raw =
            List.map (\s -> ( s.t, axis s )) samples

        hitRaw =
            List.foldl
                (\( t, v ) ( bt, bv ) ->
                    if abs v > abs bv then
                        ( t, v )

                    else
                        ( bt, bv )
                )
                ( 0, 0 )
                raw

        sign =
            if Tuple.second hitRaw < 0 then
                -1

            else
                1

        path =
            List.map (\( t, v ) -> ( t, sign * v )) raw

        hit =
            Tuple.first hitRaw

        beforeHit =
            List.filter (\( t, _ ) -> t <= hit) path
                |> List.reverse

        -- walk back from the hit while the turn is forward: that is the downswing
        ( downPart, rest ) =
            span (\( _, v ) -> v > 0) beforeHit

        -- keep walking back while the turn is backward: that is the backswing
        ( backPart, _ ) =
            span (\( _, v ) -> v < backSpeed) rest

        backMoving =
            List.filter (\( _, v ) -> v < -backSpeed) backPart
    in
    case ( lastOf downPart, List.head rest, lastOf backMoving ) of
        ( Just ( tDown, vDown ), Just ( tBack, vBack ), Just ( tStart, _ ) ) ->
            let
                -- where the turn crosses zero, between the two samples
                top =
                    tBack + (tDown - tBack) * (-vBack / (vDown - vBack))

                backswing =
                    (top - tStart) / 1000

                downswing =
                    (hit - top) / 1000
            in
            if downswing <= 0.05 then
                Err "That was too sudden to read. Swing back first, then through."

            else if backswing < 0.2 then
                Err "No backswing found. Take the phone back slowly, then swing through."

            else if backswing > 3 then
                Err "The backswing was very long. Try one smooth swing."

            else
                Ok
                    { start = tStart
                    , top = top
                    , hit = hit
                    , backswing = backswing
                    , downswing = downswing
                    , ratio = backswing / downswing
                    , path = path
                    }

        _ ->
            Err "No backswing found. Take the phone back slowly, then swing through."


span : (a -> Bool) -> List a -> ( List a, List a )
span pred list =
    case list of
        [] ->
            ( [], [] )

        x :: xs ->
            if pred x then
                let
                    ( a, b ) =
                        span pred xs
                in
                ( x :: a, b )

            else
                ( [], list )


lastOf : List a -> Maybe a
lastOf list =
    List.head (List.reverse list)


{-| Turned angle in degrees at time t, adding up speed over time from the
first sample. 0 is where the swing started.
-}
angleAt : Float -> List ( Float, Float ) -> Float
angleAt t path =
    let
        go prev acc rest =
            case ( prev, rest ) of
                ( _, [] ) ->
                    acc

                ( Nothing, p :: ps ) ->
                    go (Just p) acc ps

                ( Just ( t0, v0 ), ( t1, v1 ) :: ps ) ->
                    if t1 <= t then
                        go (Just ( t1, v1 )) (acc + (v0 + v1) / 2 * (t1 - t0) / 1000) ps

                    else if t0 < t then
                        acc + v0 * (t - t0) / 1000

                    else
                        acc
    in
    go Nothing 0 path


{-| A plain-language read of a tempo ratio.
-}
verdict : Float -> String
verdict r =
    if r < 2.0 then
        "Very quick back. Take the club back slower."

    else if r < 2.6 then
        "A little quick back. Ease the take-back."

    else if r <= 3.4 then
        "On tempo. That is the 3:1 most good golfers swing at."

    else if r <= 4.2 then
        "A little slow back, or an easy downswing."

    else
        "Very slow back. Keep it flowing to the top."


{-| A scale from 1:1 to 5:1 with a mark where the ratio sits.
-}
ratioBar : Float -> List String
ratioBar r =
    let
        width =
            40

        clamped =
            clamp 1 5 r

        pos =
            round ((clamped - 1) / 4 * width)
    in
    [ "1:1       2:1       3:1       4:1       5:1"
    , String.fromList (List.map barChar (List.range 0 width))
    , String.repeat pos " " ++ "^ " ++ fmt1 r ++ ":1"
    ]


{-| The scale line: a tick every 1:1, and = over the on-tempo zone
(2.6:1 to 3.4:1).
-}
barChar : Int -> Char
barChar i =
    if modBy 10 i == 0 then
        '|'

    else if i >= 16 && i <= 24 then
        '='

    else
        '-'


{-| Two timing marks drawn to scale: backswing then downswing.
-}
timingMarks : Swing -> List String
timingMarks s =
    let
        width =
            40

        total =
            s.backswing + s.downswing

        back =
            max 1 (round (s.backswing / total * width))

        down =
            max 1 (width - back)
    in
    [ "start" ++ String.repeat (max 1 (back - 5)) " " ++ "top" ++ String.repeat (max 1 (down - 3)) " " ++ "hit"
    , "|" ++ String.repeat (back - 1) "-" ++ "|" ++ String.repeat (down - 1) "=" ++ "|"
    , "back " ++ fmt2 s.backswing ++ " s" ++ String.repeat (max 1 (back - 11)) " " ++ "down " ++ fmt2 s.downswing ++ " s"
    ]


fmt1 : Float -> String
fmt1 x =
    let
        n =
            round (x * 10)
    in
    String.fromInt (n // 10) ++ "." ++ String.fromInt (modBy 10 n)


fmt2 : Float -> String
fmt2 x =
    let
        n =
            round (x * 100)

        frac =
            modBy 100 n
    in
    String.fromInt (n // 100)
        ++ "."
        ++ (if frac < 10 then
                "0"

            else
                ""
           )
        ++ String.fromInt frac
