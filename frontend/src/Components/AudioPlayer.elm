module Components.AudioPlayer exposing
    ( Model
    , Msg(..)
    , StateEvent
    , Track
    , barHeight
    , currentSrc
    , init
    , isActive
    , isCurrent
    , isPlaying
    , start
    , stateDecoder
    , update
    , viewBar
    , viewElement
    )

import Components.Icon as Icon exposing (Icon(..))
import FeatherIcons
import Html.Styled as Html exposing (Html, button, div, img, input, span, text)
import Html.Styled.Attributes as Attr exposing (css)
import Html.Styled.Events as Events
import I18Next
import Json.Decode as Decode
import Json.Encode as Encode
import Tailwind.Breakpoints as Bp
import Tailwind.Utilities as Tw
import Translations.AudioPlayer as Translations
import Ui.Shared exposing (emptyHtml)
import Ui.Styles exposing (Theme, print, stylesForTheme)


barHeight : String
barHeight =
    "4.5rem"


type alias Track =
    { src : String
    , mimeType : String
    , title : String
    , author : String
    , image : String
    , origin : String
    }


type alias StateEvent =
    { src : String
    , currentTime : Float
    , duration : Float
    , paused : Bool
    , ended : Bool
    , playbackRate : Float
    , volume : Float
    , failed : Bool
    }


type alias Model =
    { track : Maybe Track
    , playing : Bool
    , currentTime : Float
    , duration : Float
    , playbackRate : Float
    , volume : Float
    , failed : Bool
    , seeking : Bool
    , seekId : Int
    , seekTime : Float
    }


type Msg
    = TogglePlay
    | Skip Float
    | SeekStart
    | SeekInput Float
    | SeekEnd Float
    | NextRate
    | SetVolume Float
    | Close
    | StateChanged StateEvent


rates : List Float
rates =
    [ 1, 1.25, 1.5, 2, 0.75 ]


init : Model
init =
    { track = Nothing
    , playing = False
    , currentTime = 0
    , duration = 0
    , playbackRate = 1
    , volume = 1
    , failed = False
    , seeking = False
    , seekId = 0
    , seekTime = 0
    }


isActive : Model -> Bool
isActive model =
    model.track /= Nothing


currentSrc : Model -> Maybe String
currentSrc model =
    Maybe.map .src model.track


isPlaying : Model -> Bool
isPlaying model =
    isActive model && model.playing


isCurrent : String -> Model -> Bool
isCurrent src model =
    currentSrc model == Just src


start : Track -> Model -> Model
start track model =
    if isCurrent track.src model && not model.failed then
        { model | playing = not model.playing, track = Just track }

    else
        { init
            | track = Just track
            , playing = True
            , volume = model.volume
            , playbackRate = model.playbackRate
        }


update : Msg -> Model -> Model
update msg model =
    case msg of
        TogglePlay ->
            if isActive model then
                { model | playing = not model.playing }

            else
                model

        Skip seconds ->
            seekTo (model.currentTime + seconds) model

        SeekStart ->
            { model | seeking = True }

        SeekInput time ->
            { model | seeking = True, currentTime = time }

        SeekEnd time ->
            seekTo time { model | seeking = False }

        NextRate ->
            { model | playbackRate = nextRate model.playbackRate }

        SetVolume volume ->
            { model | volume = clamp 0 1 volume }

        Close ->
            { init | volume = model.volume }

        StateChanged state ->
            if not (isCurrent state.src model) then
                model

            else
                { model
                    | currentTime =
                        if model.seeking then
                            model.currentTime

                        else
                            state.currentTime
                    , duration = state.duration
                    , playing = not state.paused && not state.ended
                    , playbackRate = state.playbackRate
                    , volume = state.volume
                    , failed = state.failed
                }


seekTo : Float -> Model -> Model
seekTo time model =
    let
        bounded =
            if model.duration > 0 then
                clamp 0 model.duration time

            else
                max 0 time
    in
    { model
        | currentTime = bounded
        , seekId = model.seekId + 1
        , seekTime = bounded
        , seeking = False
    }


nextRate : Float -> Float
nextRate current =
    case rates |> dropThrough current |> List.drop 1 |> List.head of
        Just rate ->
            rate

        Nothing ->
            1


dropThrough : Float -> List Float -> List Float
dropThrough current remaining =
    case remaining of
        [] ->
            []

        rate :: rest ->
            if abs (rate - current) < 0.001 then
                remaining

            else
                dropThrough current rest


stateDecoder : Decode.Decoder StateEvent
stateDecoder =
    Decode.field "detail"
        (Decode.map8 StateEvent
            (Decode.field "src" Decode.string)
            (Decode.field "currentTime" Decode.float)
            (Decode.field "duration" Decode.float)
            (Decode.field "paused" Decode.bool)
            (Decode.field "ended" Decode.bool)
            (Decode.field "playbackRate" Decode.float)
            (Decode.field "volume" Decode.float)
            (Decode.field "failed" Decode.bool)
        )


viewElement : Model -> (Msg -> msg) -> Html msg
viewElement model toMsg =
    let
        metadata =
            case model.track of
                Just track ->
                    Encode.object
                        [ ( "title", Encode.string track.title )
                        , ( "artist", Encode.string track.author )
                        , ( "artwork", Encode.string track.image )
                        ]

                Nothing ->
                    Encode.null
    in
    Html.node "pareto-audio"
        [ Attr.property "src" (Encode.string (currentSrc model |> Maybe.withDefault ""))
        , Attr.property "playing" (Encode.bool model.playing)
        , Attr.property "playbackRate" (Encode.float model.playbackRate)
        , Attr.property "volume" (Encode.float model.volume)
        , Attr.property "seek"
            (Encode.object
                [ ( "id", Encode.int model.seekId )
                , ( "time", Encode.float model.seekTime )
                ]
            )
        , Attr.property "trackMetadata" metadata
        , Events.on "audiostate" (Decode.map (StateChanged >> toMsg) stateDecoder)
        ]
        []


viewBar :
    { theme : Theme
    , translations : I18Next.Translations
    , model : Model
    , toMsg : Msg -> msg
    }
    -> Html msg
viewBar props =
    case props.model.track of
        Nothing ->
            emptyHtml

        Just track ->
            let
                styles =
                    stylesForTheme props.theme

                translations =
                    props.translations

                playLabel =
                    if props.model.playing then
                        Translations.pause [ translations ]

                    else
                        Translations.play [ translations ]
            in
            div
                (styles.colorStyleBackground
                    ++ styles.colorStyleBorders
                    ++ styles.colorStyleGrayscaleTitle
                    ++ [ Attr.attribute "role" "region"
                       , Attr.attribute "aria-label" (Translations.player [ translations ])
                       , css
                            [ Tw.fixed
                            , Tw.left_0
                            , Tw.right_0
                            , Tw.z_10
                            , Tw.border_t
                            , Tw.flex
                            , Tw.flex_col
                            , Tw.justify_center
                            , Tw.px_3
                            , Tw.gap_1
                            , Tw.bottom_14
                            , Bp.sm [ Tw.left_20, Tw.bottom_0 ]
                            , Bp.xl [ Tw.left_52 ]
                            , print [ Tw.hidden ]
                            ]
                       , Attr.style "height" barHeight
                       ]
                )
                [ div
                    [ css [ Tw.flex, Tw.items_center, Tw.gap_2, Tw.min_w_0 ] ]
                    [ viewCover track
                    , viewMeta
                        { track
                            | title =
                                if String.isEmpty track.title then
                                    Translations.untitled [ translations ]

                                else
                                    track.title
                        }
                        (Translations.origin [ translations ])
                    , if props.model.failed then
                        span
                            [ Attr.attribute "role" "alert"
                            , css [ Tw.text_sm ]
                            , Attr.style "color" "#b91c1c"
                            ]
                            [ text (Translations.error [ translations ]) ]

                      else
                        emptyHtml
                    , input
                        [ Attr.type_ "range"
                        , Attr.attribute "min" "0"
                        , Attr.attribute "max" "1"
                        , Attr.attribute "step" "0.05"
                        , Attr.attribute "aria-label" (Translations.volume [ translations ])
                        , Attr.value (String.fromFloat props.model.volume)
                        , Events.onInput (String.toFloat >> Maybe.withDefault props.model.volume >> SetVolume >> props.toMsg)
                        , css [ Bp.sm [ Tw.block ], Tw.hidden ]
                        , Attr.style "width" "5rem"
                        ]
                        []
                    , controlButton (Translations.back [ translations ]) (Skip -15) FeatherIcons.rotateCcw props.toMsg
                    , controlButton playLabel TogglePlay
                        (if props.model.playing then
                            FeatherIcons.pause

                         else
                            FeatherIcons.play
                        )
                        props.toMsg
                    , controlButton (Translations.forward [ translations ]) (Skip 15) FeatherIcons.rotateCw props.toMsg
                    , button
                        [ Attr.type_ "button"
                        , Attr.attribute "aria-label" (Translations.speed [ translations ] ++ ": " ++ formatRate props.model.playbackRate)
                        , Attr.title (Translations.speed [ translations ])
                        , Events.onClick (props.toMsg NextRate)
                        , css [ Tw.h_8, Tw.px_1, Tw.text_sm, Tw.border_0 ]
                        , Attr.style "background" "transparent"
                        , Attr.style "color" "inherit"
                        , Attr.style "cursor" "pointer"
                        ]
                        [ text (formatRate props.model.playbackRate) ]
                    , controlButton (Translations.close [ translations ]) Close FeatherIcons.x props.toMsg
                    ]
                , div
                    [ css [ Tw.flex, Tw.items_center, Tw.gap_2, Tw.min_w_0 ] ]
                    [ span [ css [ Tw.text_xs ], Attr.style "font-variant-numeric" "tabular-nums" ]
                        [ text (formatTime props.model.currentTime) ]
                    , input
                        [ Attr.type_ "range"
                        , Attr.attribute "min" "0"
                        , Attr.attribute "max" (String.fromInt (floor props.model.duration))
                        , Attr.attribute "step" "1"
                        , Attr.attribute "aria-label" (Translations.position [ translations ])
                        , Attr.value (String.fromInt (floor props.model.currentTime))
                        , Attr.disabled (props.model.duration <= 0)
                        , Events.on "pointerdown" (Decode.succeed (props.toMsg SeekStart))
                        , Events.onInput (String.toFloat >> Maybe.withDefault 0 >> SeekInput >> props.toMsg)
                        , Events.on "change" (Decode.map (SeekEnd >> props.toMsg) (Decode.at [ "target", "value" ] Decode.string |> Decode.andThen floatFromString))
                        , css [ Tw.flex_1, Tw.min_w_0 ]
                        ]
                        []
                    , span [ css [ Tw.text_xs ], Attr.style "font-variant-numeric" "tabular-nums" ]
                        [ text (formatTime props.model.duration) ]
                    ]
                ]


viewCover : Track -> Html msg
viewCover track =
    if String.isEmpty track.image then
        emptyHtml

    else
        img
            [ Attr.src track.image
            , Attr.alt ""
            , css [ Tw.w_8, Tw.h_8, Tw.rounded, Tw.object_cover, Tw.flex_shrink_0 ]
            ]
            []


viewMeta : Track -> String -> Html msg
viewMeta track originLabel =
    let
        content =
            [ text track.title
            , if String.isEmpty track.author then
                text ""

              else
                span [ css [ Tw.ml_2 ], Attr.style "opacity" "0.7" ] [ text track.author ]
            ]
    in
    if String.isEmpty track.origin then
        span [ css [ Tw.flex_1, Tw.min_w_0, Tw.truncate ] ] content

    else
        Html.a
            [ Attr.href track.origin
            , Attr.title originLabel
            , css [ Tw.flex_1, Tw.min_w_0, Tw.truncate, Tw.no_underline ]
            ]
            content


controlButton : String -> Msg -> FeatherIcons.Icon -> (Msg -> msg) -> Html msg
controlButton label msg icon toMsg =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-label" label
        , Attr.title label
        , Events.onClick (toMsg msg)
        , css
            [ Tw.inline_flex
            , Tw.items_center
            , Tw.justify_center
            , Tw.w_8
            , Tw.h_8
            , Tw.border_0
            , Tw.rounded_full
            ]
        , Attr.style "background" "transparent"
        , Attr.style "color" "inherit"
        , Attr.style "cursor" "pointer"
        ]
        [ Icon.viewWithSize 20 (FeatherIcon icon) ]


formatTime : Float -> String
formatTime seconds =
    if isNaN seconds || isInfinite seconds || seconds < 0 then
        "–:––"

    else
        let
            total =
                floor seconds

            hours =
                total // 3600

            minutes =
                modBy 60 (total // 60)

            rest =
                modBy 60 total |> String.fromInt |> String.padLeft 2 '0'
        in
        if hours > 0 then
            String.fromInt hours ++ ":" ++ String.padLeft 2 '0' (String.fromInt minutes) ++ ":" ++ rest

        else
            String.fromInt (total // 60) ++ ":" ++ rest


formatRate : Float -> String
formatRate rate =
    String.fromFloat rate ++ "×"


floatFromString : String -> Decode.Decoder Float
floatFromString value =
    case String.toFloat value of
        Just number ->
            Decode.succeed number

        Nothing ->
            Decode.fail "Expected a number"
