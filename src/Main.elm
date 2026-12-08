port module Main exposing (main)

import Browser
import Browser.Events
import Example exposing (Example)
import History
import Html exposing (Html, button, div, pre, text)
import Html.Attributes exposing (attribute, class, id)
import Html.Events exposing (onClick)
import Json.Decode as D
import Process
import Task
import Tempo exposing (Sample, Swing)


port motion : (Sample -> msg) -> Sub msg


port sensor : (String -> msg) -> Sub msg


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }



-- MODEL


type alias Flags =
    { touch : Bool }


type Sensor
    = Off
    | Asking
    | On
    | Denied
    | Unsupported
    | NoData


type alias Playback =
    { label : String
    , clock : Float
    , until : Float
    , path : List ( Float, Float )
    , zero : Float
    , hit : Float
    , pending : List Sample
    }


type alias Model =
    { touch : Bool
    , sensor : Sensor
    , detector : Tempo.Detector
    , samplesSeen : Int
    , liveSpeed : Float
    , playback : Maybe Playback
    , last : Maybe ( String, Result String Swing )
    , history : List History.Entry
    , angle : Float
    , phase : String
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    ( { touch = flags.touch
      , sensor = Off
      , detector = Tempo.idle
      , samplesSeen = 0
      , liveSpeed = 0
      , playback = Nothing
      , last = Nothing
      , history = []
      , angle = 0
      , phase = "address"
      }
    , if flags.touch then
        Cmd.none

      else
        Process.sleep 700 |> Task.perform (\_ -> Play "1")
    )



-- UPDATE


type Msg
    = Play String
    | Frame Float
    | Motion Sample
    | SensorStatus String
    | StartPhone
    | CheckData
    | ClearHistory
    | Ignore


exampleFor : String -> Maybe Example
exampleFor key =
    List.head (List.filter (\e -> e.key == key) Example.all)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Play key ->
            case exampleFor key of
                Just ex ->
                    let
                        samples =
                            Example.samples ex

                        end =
                            List.foldl (\s m -> max m s.t) 0 samples
                    in
                    ( { model
                        | playback =
                            Just
                                { label = "example: " ++ ex.name
                                , clock = 0
                                , until = end
                                , path = List.map (\s -> ( s.t, s.y )) samples
                                , zero = 0
                                , hit = (0.5 + ex.backswing + ex.downswing) * 1000
                                , pending = samples
                                }
                        , detector = Tempo.idle
                        , angle = 0
                        , phase = "address"
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        Frame dt ->
            case model.playback of
                Nothing ->
                    ( model, Cmd.none )

                Just pb ->
                    let
                        clock =
                            pb.clock + dt

                        ( due, later ) =
                            List.partition (\s -> s.t <= clock) pb.pending

                        ( det, found ) =
                            feed due model.detector Nothing

                        withResult =
                            case found of
                                Just r ->
                                    record pb.label r model

                                Nothing ->
                                    model

                        angle =
                            Tempo.angleAt clock pb.path - Tempo.angleAt pb.zero pb.path
                    in
                    if clock > pb.until then
                        ( { withResult | playback = Nothing, detector = det, angle = 0, phase = "done" }, Cmd.none )

                    else
                        ( { withResult
                            | playback = Just { pb | clock = clock, pending = later }
                            , detector = det
                            , angle = angle
                            , phase = phaseAt clock pb
                          }
                        , Cmd.none
                        )

        Motion s ->
            if model.sensor /= On && model.sensor /= NoData then
                ( model, Cmd.none )

            else
                let
                    ( det, found ) =
                        Tempo.step s model.detector

                    speedNow =
                        sqrt (s.x * s.x + s.y * s.y + s.z * s.z)

                    base =
                        { model
                            | detector = det
                            , samplesSeen = model.samplesSeen + 1
                            , liveSpeed = speedNow
                            , sensor = On
                        }
                in
                case found of
                    Just ((Ok swing) as r) ->
                        let
                            withResult =
                                record "your swing" r base
                        in
                        ( { withResult
                            | playback =
                                Just
                                    { label = "replay of your swing"
                                    , clock = swing.start - 300
                                    , until = swing.hit + 700
                                    , path = swing.path
                                    , zero = swing.start
                                    , hit = swing.hit
                                    , pending = []
                                    }
                          }
                        , Cmd.none
                        )

                    Just r ->
                        ( record "your swing" r base, Cmd.none )

                    Nothing ->
                        ( base, Cmd.none )

        SensorStatus status ->
            case status of
                "on" ->
                    ( { model | sensor = On, samplesSeen = 0, detector = Tempo.idle }
                    , Process.sleep 2500 |> Task.perform (\_ -> CheckData)
                    )

                "denied" ->
                    ( { model | sensor = Denied }, Cmd.none )

                _ ->
                    ( { model | sensor = Unsupported }, Cmd.none )

        StartPhone ->
            ( { model | sensor = Asking }, Cmd.none )

        CheckData ->
            if model.sensor == On && model.samplesSeen == 0 then
                ( { model | sensor = NoData }, Cmd.none )

            else
                ( model, Cmd.none )

        ClearHistory ->
            ( { model | history = [] }, Cmd.none )

        Ignore ->
            ( model, Cmd.none )


shortName : String -> String
shortName label =
    if String.startsWith "example: " label then
        "example " ++ String.dropLeft 9 label

    else
        label


feed : List Sample -> Tempo.Detector -> Maybe (Result String Swing) -> ( Tempo.Detector, Maybe (Result String Swing) )
feed samples det found =
    case samples of
        [] ->
            ( det, found )

        s :: rest ->
            let
                ( d2, f ) =
                    Tempo.step s det
            in
            feed rest d2
                (case f of
                    Just _ ->
                        f

                    Nothing ->
                        found
                )


record : String -> Result String Swing -> Model -> Model
record label r model =
    case r of
        Ok swing ->
            { model
                | last = Just ( label, r )
                , history = History.add { ratio = swing.ratio, name = shortName label } model.history
            }

        Err _ ->
            { model | last = Just ( label, r ) }


phaseAt : Float -> Playback -> String
phaseAt clock pb =
    let
        v =
            rateAt clock pb.path
    in
    if clock > pb.hit + 30 then
        "follow-through"

    else if clock >= pb.hit - 30 then
        "HIT"

    else if v < -15 then
        "backswing"

    else if v > 15 then
        "downswing"

    else if clock < pb.hit - 600 && Tempo.angleAt clock pb.path - Tempo.angleAt pb.zero pb.path > -20 then
        "address"

    else
        "top"


rateAt : Float -> List ( Float, Float ) -> Float
rateAt t path =
    List.foldl
        (\( st, v ) acc ->
            if st <= t then
                v

            else
                acc
        )
        0
        path



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ motion Motion
        , sensor SensorStatus
        , Browser.Events.onKeyDown (D.map keyMsg (D.field "key" D.string))
        , case model.playback of
            Just _ ->
                Browser.Events.onAnimationFrameDelta (min 50)
                    |> Sub.map Frame

            Nothing ->
                Sub.none
        ]


keyMsg : String -> Msg
keyMsg key =
    case key of
        " " ->
            Play "1"

        "1" ->
            Play "1"

        "2" ->
            Play "2"

        "3" ->
            Play "3"

        _ ->
            Ignore



-- VIEW


view : Model -> Html Msg
view model =
    div [ class "page" ]
        ([ pre [ class "head" ]
            [ text "SWING TEMPO\n===========\n" ]
        , div [ class "prose" ]
            [ text "How long your backswing takes compared with your downswing. Good golfers swing close to 3:1: the club goes back three times as long as it comes down." ]
        , pre [ class "figure" ] [ text (String.join "\n" (figure model.angle)) ]
        , pre [ class "phase" ] [ text ("  " ++ phaseLine model) ]
        , viewResult model
        , viewHistory model
        ]
            ++ (if model.touch then
                    [ viewPhone model, viewExamples model ]

                else
                    [ viewExamples model, viewPhone model ]
               )
        )


viewExamples : Model -> Html Msg
viewExamples model =
    div []
        [ pre [ class "label" ] [ text "EXAMPLE SWINGS" ]
        , div [ class "row" ]
            (List.map
                (\ex -> button [ onClick (Play ex.key) ] [ text ("[ " ++ ex.key ++ " " ++ ex.name ++ " ]") ])
                Example.all
            )
        , if model.touch then
            text ""

          else
            div [ class "hint" ] [ text "keys 1 2 3 play them, space plays the first" ]
        ]


phaseLine : Model -> String
phaseLine model =
    case model.playback of
        Just pb ->
            "> " ++ model.phase ++ "   (" ++ pb.label ++ ")"

        Nothing ->
            if model.sensor == On then
                "> listening   turn speed " ++ meter model.liveSpeed

            else
                "> " ++ model.phase


meter : Float -> String
meter v =
    let
        n =
            clamp 0 16 (round (v / 60))
    in
    "[" ++ String.repeat n "#" ++ String.repeat (16 - n) "." ++ "]"


viewResult : Model -> Html Msg
viewResult model =
    case model.last of
        Nothing ->
            pre [ class "result" ] [ text "  LAST SWING\n  (none yet)" ]

        Just ( label, Err why ) ->
            pre [ class "result" ] [ text ("  LAST SWING  (" ++ label ++ ")\n  " ++ why) ]

        Just ( label, Ok swing ) ->
            pre [ class "result" ]
                [ text
                    (String.join "\n"
                        ([ "  LAST SWING  (" ++ label ++ ")"
                         , ""
                         ]
                            ++ List.map (\l -> "  " ++ l) (Tempo.timingMarks swing)
                            ++ [ "", "  TEMPO  " ++ fmt1 swing.ratio ++ " : 1", "" ]
                            ++ List.map (\l -> "  " ++ l) (Tempo.ratioBar swing.ratio)
                            ++ [ "  (==== is on tempo: 2.6 to 3.4)" ]
                        )
                    )
                , div [ class "verdict" ] [ text (Tempo.verdict swing.ratio) ]
                ]


viewHistory : Model -> Html Msg
viewHistory model =
    div [ class "history", id "history" ]
        [ pre [ class "label" ] [ text "SESSION HISTORY" ]
        , pre [ class "history-body" ] [ text (String.join "\n" (History.lines model.history)) ]
        , if List.isEmpty model.history then
            text ""

          else
            div [ class "row" ] [ button [ id "clear-history", onClick ClearHistory ] [ text "[ clear ]" ] ]
        ]


viewPhone : Model -> Html Msg
viewPhone model =
    if not model.touch then
        div [ class "phone" ]
            [ pre [ class "label" ] [ text "ON A PHONE" ]
            , div [ class "prose" ] [ text "Open this page on your phone to time your own swing. A laptop cannot feel a swing, so here you see the examples." ]
            ]

    else
        div [ class "phone" ]
            [ pre [ class "label" ] [ text "YOUR SWING" ]
            , case model.sensor of
                On ->
                    div [ class "prose" ]
                        [ text "Listening. Swing slowly back and through. The tempo shows after each swing."
                        ]

                Denied ->
                    div [ class "prose" ] [ text "Motion access was refused. Allow motion for this site in your browser settings, then reload." ]

                Unsupported ->
                    div [ class "prose" ] [ text "This browser gives no motion data. Try the examples above." ]

                NoData ->
                    div [ class "prose" ] [ text "No motion data is arriving. This device may have no motion sensor. Try the examples above." ]

                _ ->
                    div []
                        [ button [ id "start", attribute "data-motion" "1", class "big", onClick StartPhone ]
                            [ text
                                (if model.sensor == Asking then
                                    "[ asking for motion... ]"

                                 else
                                    "[ TAP TO START SWINGING ]"
                                )
                            ]
                        , div [ class "prose" ] [ text "Hold the phone firmly in both hands like a club grip, screen facing you. Clear the space around you and hold on tight." ]
                        ]
            ]


fmt1 : Float -> String
fmt1 x =
    let
        n =
            round (x * 10)
    in
    String.fromInt (n // 10) ++ "." ++ String.fromInt (modBy 10 n)



-- FIGURE


figW : Int
figW =
    31


figH : Int
figH =
    16


{-| Club drawn from the hands. 0 degrees points straight down at the ball.
-}
figure : Float -> List String
figure angle =
    let
        rad =
            degrees -angle

        cx =
            15

        cy =
            8

        len =
            6.5

        dx =
            sin rad * 2

        dy =
            cos rad

        shaftChar =
            let
                ax =
                    abs (sin rad)

                ay =
                    abs (cos rad)
            in
            if ay > 2.2 * ax then
                '|'

            else if ax > 2.2 * ay then
                '-'

            else if dx * dy > 0 then
                '\\'

            else
                '/'

        shaft =
            List.range 1 12
                |> List.map (\i -> toFloat i * len / 12)
                |> List.map (\r -> ( round (cx + dx * r), round (cy + dy * r), shaftChar ))

        headPt =
            ( round (cx + dx * (len + 0.6)), round (cy + dy * (len + 0.6)), '@' )

        body =
            [ ( 15, 5, 'O' ), ( 14, 6, '/' ), ( 15, 6, '|' ), ( 16, 6, '\\' ), ( 15, 7, '|' ), ( 15, 8, '+' ) ]

        ball =
            [ ( 17, figH - 1, 'o' ) ]

        marks =
            ball ++ shaft ++ body ++ [ headPt ]

        charAt x y =
            List.foldl
                (\( mx, my, c ) acc ->
                    if mx == x && my == y then
                        c

                    else
                        acc
                )
                (if y == figH - 1 then
                    '_'

                 else
                    ' '
                )
                marks
    in
    List.range 0 (figH - 1)
        |> List.map (\y -> String.fromList (List.map (\x -> charAt x y) (List.range 0 (figW - 1))))
