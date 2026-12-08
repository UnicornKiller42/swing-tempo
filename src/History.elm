module History exposing (Entry, add, average, chart, inBand, lines, onTempoCount, size)

{-| The session history: the last few swings of this visit, newest first,
with their average and how many were on tempo. Kept in memory only.
-}


type alias Entry =
    { ratio : Float
    , name : String
    }


{-| How many swings the history keeps.
-}
size : Int
size =
    10


{-| The on-tempo band, the same 2.6:1 to 3.4:1 the ratio bar marks.
-}
inBand : Float -> Bool
inBand r =
    r >= 2.6 && r <= 3.4


{-| Add a swing at the front and drop anything past the last ten.
-}
add : Entry -> List Entry -> List Entry
add entry entries =
    List.take size (entry :: entries)


average : List Entry -> Maybe Float
average entries =
    case entries of
        [] ->
            Nothing

        _ ->
            Just (List.sum (List.map .ratio entries) / toFloat (List.length entries))


onTempoCount : List Entry -> Int
onTempoCount entries =
    List.length (List.filter (\e -> inBand e.ratio) entries)


{-| The whole history block as plain text lines (without the clear button).
-}
lines : List Entry -> List String
lines entries =
    case entries of
        [] ->
            [ "  (no swings yet)" ]

        _ ->
            let
                count =
                    List.length entries

                numbered =
                    List.indexedMap (\i e -> ( count - i, e )) entries

                rows =
                    List.map
                        (\( n, e ) ->
                            "  " ++ padLeft 2 (String.fromInt n) ++ "   " ++ padRight 9 (fmt1 e.ratio ++ ":1") ++ e.name
                        )
                        numbered

                avg =
                    case average entries of
                        Just a ->
                            fmt1 a ++ ":1"

                        Nothing ->
                            "-"
            in
            [ "  (newest first)"
                , "   #   tempo    swing"
                ]
                ++ rows
                ++ [ "" ]
                ++ chart entries
                ++ [ ""
                   , "  average " ++ avg ++ "     on tempo " ++ String.fromInt (onTempoCount entries) ++ " of " ++ String.fromInt count
                   ]


{-| A small ASCII chart, oldest swing on the left, newest on the right.
Each row is one tempo step from 5:1 down to 1:1; the 3:1 row is drawn
with = so the target is easy to see. Swings outside 1:1 to 5:1 sit on
the edge.
-}
chart : List Entry -> List String
chart entries =
    let
        oldestFirst =
            List.reverse entries

        levels =
            [ 5, 4, 3, 2, 1 ]

        cell level e =
            let
                hit =
                    round (clamp 1 5 e.ratio) == level
            in
            (if hit then
                "*"

             else if level == 3 then
                "="

             else
                "."
            )
                ++ " "

        row level =
            "  "
                ++ String.fromInt level
                ++ " |"
                ++ String.concat (List.map (cell level) oldestFirst)
                ++ (if level == 3 then
                        " 3:1"

                    else
                        ""
                   )
    in
    [ "  tempo chart, oldest -> newest" ]
        ++ List.map row levels


padLeft : Int -> String -> String
padLeft n s =
    String.repeat (max 0 (n - String.length s)) " " ++ s


padRight : Int -> String -> String
padRight n s =
    s ++ String.repeat (max 0 (n - String.length s)) " "


fmt1 : Float -> String
fmt1 x =
    let
        n =
            round (x * 10)
    in
    String.fromInt (n // 10) ++ "." ++ String.fromInt (modBy 10 n)
