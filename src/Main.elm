port module Main exposing (main)

import Browser
import Browser.Events
import Example exposing (Example)
import History
import Html exposing (Html, button, canvas, div, pre, text, textarea, video)
import Html.Attributes exposing (attribute, class, height, hidden, id, placeholder, readonly, rows, value, width)
import Html.Events exposing (onClick, onInput)
import Json.Decode as D
import Json.Encode as E
import Process
import Task
import Tempo exposing (Sample, Swing)


port motion : (Sample -> msg) -> Sub msg


port sensor : (String -> msg) -> Sub msg


{-| Commands for the phone link, which the page script carries out.
-}
port pairOut : { cmd : String, text : String } -> Cmd msg


{-| News from the phone link: ready, linking, linked, lost, failed, ...
-}
port pairIn : ({ kind : String, text : String } -> msg) -> Sub msg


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
    { touch : Bool
    , sensorRole : Bool
    }


{-| The same page plays two parts: the screen that shows the result, or the
phone that only senses the swing and streams it.
-}
type Role
    = Screen
    | PhoneSensor


{-| How far the phone link has got.
-}
type Link
    = LinkIdle
    | LinkPreparing
    | LinkReady
    | LinkLinking
    | LinkLinked
    | LinkLost
    | LinkFailed String


{-| What the phone says about its motion sensor.
-}
type PhoneState
    = PhoneWaiting
    | PhoneListening
    | PhoneDenied
    | PhoneUnsupported
    | PhoneNoData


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
    , role : Role
    , link : Link
    , phone : PhoneState
    , scanning : Bool
    , pasted : String
    , note : String
    , replyCode : String
    , sensor : Sensor
    , detector : Tempo.Detector
    , live : Tempo.Detector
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
      , role =
            if flags.sensorRole then
                PhoneSensor

            else
                Screen
      , link =
            if flags.sensorRole then
                LinkPreparing

            else
                LinkIdle
      , phone = PhoneWaiting
      , scanning = False
      , pasted = ""
      , note = ""
      , replyCode = ""
      , sensor = Off
      , detector = Tempo.idle
      , live = Tempo.idle
      , samplesSeen = 0
      , liveSpeed = 0
      , playback = Nothing
      , last = Nothing
      , history = []
      , angle = 0
      , phase = "address"
      }
    , if flags.touch || flags.sensorRole then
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
    | StartLink
    | StopLink
    | ScanCode
    | StopScan
    | Pasted String
    | Connect
    | CopyInvite
    | CopyReply
    | Pair { kind : String, text : String }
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
            if model.role == PhoneSensor then
                ( { model
                    | samplesSeen = model.samplesSeen + 1
                    , liveSpeed = sqrt (s.x * s.x + s.y * s.y + s.z * s.z)
                    , sensor = On
                  }
                , Cmd.none
                )

            else if model.sensor /= On && model.sensor /= NoData && model.link /= LinkLinked then
                ( model, Cmd.none )

            else
                let
                    ( det, found ) =
                        Tempo.step s model.live

                    speedNow =
                        sqrt (s.x * s.x + s.y * s.y + s.z * s.z)

                    base =
                        { model
                            | live = det
                            , samplesSeen = model.samplesSeen + 1
                            , liveSpeed = speedNow
                            , sensor =
                                if model.link == LinkLinked then
                                    model.sensor

                                else
                                    On
                        }

                    who =
                        if model.link == LinkLinked then
                            "phone swing"

                        else
                            "your swing"
                in
                case found of
                    Just ((Ok swing) as r) ->
                        let
                            withResult =
                                record who r base
                        in
                        ( { withResult
                            | playback =
                                Just
                                    { label = "replay of " ++ who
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
                        ( record who r base, Cmd.none )

                    Nothing ->
                        ( base, Cmd.none )

        SensorStatus status ->
            case status of
                "on" ->
                    ( { model | sensor = On, samplesSeen = 0, live = Tempo.idle }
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
                ( { model | sensor = NoData }
                , if model.role == PhoneSensor then
                    pairOut { cmd = "status", text = "nodata" }

                  else
                    Cmd.none
                )

            else
                ( model, Cmd.none )

        StartLink ->
            ( { model | link = LinkPreparing, phone = PhoneWaiting, scanning = False, pasted = "", note = "", live = Tempo.idle }
            , pairOut { cmd = "invite", text = "" }
            )

        StopLink ->
            ( { model | link = LinkIdle, phone = PhoneWaiting, scanning = False, note = "", live = Tempo.idle }
            , pairOut { cmd = "close", text = "" }
            )

        ScanCode ->
            ( { model | note = "" }, pairOut { cmd = "scan", text = "" } )

        StopScan ->
            ( model, pairOut { cmd = "stop-scan", text = "" } )

        Pasted text ->
            ( { model | pasted = text }, Cmd.none )

        Connect ->
            ( { model | note = "" }, pairOut { cmd = "accept", text = model.pasted } )

        CopyInvite ->
            ( { model | note = "Link copied. Open it on the phone." }, pairOut { cmd = "copy-invite", text = "" } )

        CopyReply ->
            ( { model | note = "Reply code copied. Paste it on the computer." }, pairOut { cmd = "copy-reply", text = "" } )

        Pair ev ->
            ( pairEvent ev model, Cmd.none )

        ClearHistory ->
            ( { model | history = [] }, Cmd.none )

        Ignore ->
            ( model, Cmd.none )


pairEvent : { kind : String, text : String } -> Model -> Model
pairEvent ev model =
    case ev.kind of
        "ready" ->
            if model.link == LinkPreparing then
                { model | link = LinkReady, replyCode = ev.text, note = "" }

            else
                model

        "linking" ->
            { model | link = LinkLinking, note = "" }

        "linked" ->
            { model | link = LinkLinked, scanning = False, note = "", phone = PhoneWaiting, live = Tempo.idle, samplesSeen = 0 }

        "lost" ->
            if model.link == LinkIdle then
                model

            else
                { model | link = LinkLost, scanning = False, phone = PhoneWaiting }

        "failed" ->
            if model.link == LinkLinked then
                { model | link = LinkLost, scanning = False, phone = PhoneWaiting }

            else
                { model | link = LinkFailed ev.text, scanning = False }

        "bad-code" ->
            { model | note = ev.text, link = LinkReady }

        "scan-on" ->
            { model | scanning = True }

        "scan-off" ->
            { model | scanning = False }

        "scan-failed" ->
            { model | scanning = False, note = "No camera available. Copy the reply code on the phone and paste it below instead." }

        "phone" ->
            case ev.text of
                "on" ->
                    { model | phone = PhoneListening, live = Tempo.idle, samplesSeen = 0 }

                "denied" ->
                    { model | phone = PhoneDenied }

                "unsupported" ->
                    { model | phone = PhoneUnsupported }

                "nodata" ->
                    { model | phone = PhoneNoData }

                _ ->
                    model

        _ ->
            model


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
        , pairIn Pair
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
    case model.role of
        PhoneSensor ->
            viewSensor model

        Screen ->
            viewScreen model


viewScreen : Model -> Html Msg
viewScreen model =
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
            if model.link == LinkLinked && model.phone == PhoneListening then
                "> listening to your phone   turn speed " ++ meter model.liveSpeed

            else if model.sensor == On then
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
            , viewLink model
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


privacyLine : String
privacyLine =
    "Motion data only goes directly between your two devices."


viewLink : Model -> Html Msg
viewLink model =
    div [ class "link", id "link" ]
        [ pre [ class "label" ] [ text "SWING WITH YOUR PHONE" ]
        , case model.link of
            LinkIdle ->
                div []
                    [ div [ class "prose" ] [ text "Hold your phone like a club and swing. This screen shows the tempo, just like above. Both devices need to be on the same Wi-Fi." ]
                    , button [ id "swing-with-phone", class "big", onClick StartLink ] [ text "[ SWING WITH YOUR PHONE ]" ]
                    ]

            LinkPreparing ->
                div [ class "prose" ] [ text "Making a code..." ]

            LinkReady ->
                div []
                    [ div [ class "prose" ] [ text "Step 1. Point the phone's normal camera at this code and open the link it shows." ]
                    , canvas [ id "invite-qr", class "qr", width 300, height 300, attribute "aria-label" "Code for the phone" ] []
                    , div [ class "row" ] [ button [ id "copy-invite", onClick CopyInvite ] [ text "[ copy link instead ]" ] ]
                    , div [ class "prose" ] [ text "Step 2. The phone then shows a reply code. Hold the phone up to this computer's camera." ]
                    , div [ class "row" ]
                        [ if model.scanning then
                            button [ id "stop-scan", onClick StopScan ] [ text "[ STOP THE CAMERA ]" ]

                          else
                            button [ id "scan", onClick ScanCode ] [ text "[ SCAN THE PHONE'S CODE ]" ]
                        ]
                    , video [ id "scan-video", class "scan", hidden (not model.scanning), attribute "playsinline" "", attribute "muted" "" ] []
                    , div [ class "hint" ] [ text "No camera? Copy the reply code on the phone and paste it here:" ]
                    , textarea [ id "reply-in", class "paste", rows 3, placeholder "reply code", value model.pasted, onInput Pasted ] []
                    , div [ class "row" ] [ button [ id "connect", onClick Connect ] [ text "[ connect ]" ] ]
                    , viewNote model
                    , div [ class "row" ] [ button [ id "unlink", onClick StopLink ] [ text "[ cancel ]" ] ]
                    ]

            LinkLinking ->
                div [ class "prose" ] [ text "Linking the devices..." ]

            LinkLinked ->
                div []
                    [ div [ class "prose" ]
                        [ text
                            (case model.phone of
                                PhoneWaiting ->
                                    "Phone linked. On the phone, tap the big button to allow motion."

                                PhoneListening ->
                                    "Phone is sending. Hold it firmly like a club grip and swing slowly back and through. Each swing shows up above and in the history."

                                PhoneDenied ->
                                    "The phone refused motion access. Allow motion for this site in the phone's browser settings, then open the link again."

                                PhoneUnsupported ->
                                    "The phone's browser gives no motion data. Try another phone or browser."

                                PhoneNoData ->
                                    "No motion data is arriving from the phone. It may have no motion sensor."
                            )
                        ]
                    , div [ class "row" ] [ button [ id "unlink", onClick StopLink ] [ text "[ unlink the phone ]" ] ]
                    ]

            LinkLost ->
                div []
                    [ div [ class "prose" ] [ text "The link to the phone was lost." ]
                    , button [ id "swing-with-phone", class "big", onClick StartLink ] [ text "[ TRY AGAIN ]" ]
                    ]

            LinkFailed why ->
                div []
                    [ div [ class "prose" ] [ text why ]
                    , button [ id "swing-with-phone", class "big", onClick StartLink ] [ text "[ TRY AGAIN ]" ]
                    ]
        , div [ class "hint" ] [ text privacyLine ]
        ]


viewNote : Model -> Html Msg
viewNote model =
    if String.isEmpty model.note then
        text ""

    else
        div [ class "prose note", id "note" ] [ text model.note ]


{-| The page as the phone sees it after scanning the code: only a sensor.
-}
viewSensor : Model -> Html Msg
viewSensor model =
    div [ class "page", id "sensor" ]
        [ pre [ class "head" ] [ text "SWING TEMPO\n===========\n" ]
        , pre [ class "label" ] [ text "PHONE SENSOR" ]
        , case model.link of
            LinkPreparing ->
                div [ class "prose" ] [ text "Making a reply code..." ]

            LinkReady ->
                div []
                    [ div [ class "prose" ] [ text "Almost there. Hold this screen up to the computer's camera so it can read the code." ]
                    , canvas [ id "reply-qr", class "qr", width 300, height 300, attribute "aria-label" "Reply code for the computer" ] []
                    , div [ class "hint" ] [ text "No camera on the computer? Copy the code and paste it there:" ]
                    , textarea [ id "reply-out", class "paste", rows 3, readonly True, value model.replyCode ] []
                    , div [ class "row" ] [ button [ id "copy-reply", onClick CopyReply ] [ text "[ copy reply code ]" ] ]
                    , viewNote model
                    ]

            LinkLinking ->
                div [ class "prose" ] [ text "Linking the devices..." ]

            LinkLinked ->
                viewSensorLinked model

            LinkLost ->
                div [ class "prose" ] [ text "The link to the computer was lost. Press the phone button on the computer again and scan the new code." ]

            LinkFailed why ->
                div [ class "prose" ] [ text why ]

            LinkIdle ->
                text ""
        , div [ class "hint" ] [ text privacyLine ]
        ]


viewSensorLinked : Model -> Html Msg
viewSensorLinked model =
    case model.sensor of
        On ->
            div []
                [ div [ class "prose" ] [ text "Sending. Hold the phone firmly in both hands like a club grip, screen facing you, and swing slowly back and through. Watch the computer." ]
                , pre [ class "phase", id "sending" ] [ text ("  > sending   turn speed " ++ meter model.liveSpeed) ]
                ]

        Denied ->
            div [ class "prose" ] [ text "Motion access was refused. Allow motion for this site in your browser settings, then scan a new code." ]

        Unsupported ->
            div [ class "prose" ] [ text "This browser gives no motion data. Try another browser." ]

        NoData ->
            div [ class "prose" ] [ text "No motion data is arriving. This phone may have no motion sensor." ]

        _ ->
            div []
                [ div [ class "prose" ] [ text "Linked to the computer. Clear the space around you." ]
                , button [ id "start", attribute "data-motion" "1", class "big", onClick StartPhone ]
                    [ text
                        (if model.sensor == Asking then
                            "[ asking for motion... ]"

                         else
                            "[ TAP TO ALLOW MOTION AND START ]"
                        )
                    ]
                ]
