module Draw exposing (Fx, Pip, Scene, colors, scene)

{-| Drawing the world in SVG. One unit is one tile. Row y covers svg y
from -y to -y + 1, so the world runs up the screen. Things with height
(trees, cars, hoppers) draw a lit top and a darker front face, and stand
in their row's drawing order, so nearer things cover farther ones.
-}

import Svg exposing (Svg, circle, ellipse, g, rect)
import Svg.Attributes as A
import Svg.Keyed
import Svg.Lazy exposing (lazy, lazy2)
import World exposing (Kind(..), Row, World)


type alias Scene =
    { world : World
    , t : Float
    , cam : Float
    , left : Float
    , width : Float
    , height : Float
    , pips : List Pip
    , fog : Maybe Float
    , fx : List Fx
    }


{-| A hopper to draw. `y` is a float so hops and other players glide.
-}
type alias Pip =
    { x : Float
    , y : Float
    , lift : Float
    , facing : Int
    , color : Int
    , name : Maybe String
    , dead : Maybe ( String, Float )
    }


{-| Splashes, squashes and puffs: where, what, how long ago.
-}
type alias Fx =
    { x : Float, y : Float, kind : String, age : Float }


{-| Hopper colours: sunny, coral, mint, sky.
-}
colors : List ( String, String )
colors =
    [ ( "#ffc93c", "#e8a21f" ), ( "#ff7b6b", "#de5546" ), ( "#46d3a4", "#25ae82" ), ( "#6fa8ff", "#4a83e0" ) ]


colorOf : Int -> ( String, String )
colorOf i =
    List.drop (modBy 4 i) colors |> List.head |> Maybe.withDefault ( "#ffc93c", "#e8a21f" )


f : Float -> String
f =
    String.fromFloat


scene : Scene -> Svg msg
scene s =
    let
        top =
            -(s.cam + s.height * 0.62)

        hi =
            ceiling (s.cam + s.height * 0.62) + 1

        lo =
            floor (s.cam - s.height * 0.38) - 2

        ys =
            List.range lo hi |> List.reverse

        rowOf y =
            World.row y s.world

        pipsIn y =
            List.filter (\p -> round p.y == y) s.pips

        fxIn y =
            List.filter (\e -> round e.y == y) s.fx
    in
    Svg.svg
        [ A.viewBox (String.join " " [ f s.left, f top, f s.width, f s.height ])
        , A.class "world"
        , A.preserveAspectRatio "xMidYMid slice"
        ]
        [ Svg.Keyed.node "g" [] (List.map (\y -> ( String.fromInt y, lazy ground (rowOf y) )) ys)
        , g [] (List.map (\y -> water s.t (rowOf y)) ys)
        , g [] (List.concatMap (\y -> layer s.t (rowOf y) (pipsIn y) (fxIn y)) ys)
        , edges top s.height
        , case s.fog of
            Just fy ->
                fog s.t fy s.left s.width (top + s.height)

            Nothing ->
                g [] []
        ]



-- GROUND


ground : Row -> Svg msg
ground r =
    let
        y =
            toFloat -r.y

        band color =
            rect [ A.x "-30", A.y (f y), A.width "71", A.height "1.02", A.fill color ] []

        even =
            modBy 2 r.y == 0
    in
    case r.kind of
        Grass ->
            g []
                (band
                    (if even then
                        "#a3d96e"

                     else
                        "#99d064"
                    )
                    :: List.filterMap (tuft r) (List.range -8 18)
                )

        Road ->
            g []
                [ band "#565b6b"
                , rect [ A.x "-30", A.y (f (y + 0.96)), A.width "71", A.height "0.06", A.fill "#4a4e5c" ] []
                , g [] (List.map (\i -> rect [ A.x (f (toFloat i * 2 + 0.3)), A.y (f (y - 0.03)), A.width "1", A.height "0.06", A.fill "#7c8193", A.rx "0.03" ] []) (List.range -10 10))
                ]

        River ->
            g []
                [ band "#5ec4ea"
                , rect [ A.x "-30", A.y (f y), A.width "71", A.height "0.12", A.fill "#4daed6" ] []
                , g [] (List.map (pad y) r.pads)
                ]

        Rail ->
            g []
                [ band "#b9ab9b"
                , g [] (List.map (\i -> rect [ A.x (f (toFloat i * 0.62)), A.y (f (y + 0.12)), A.width "0.26", A.height "0.78", A.fill "#7a5a43", A.rx "0.04" ] []) (List.range -30 40))
                , rect [ A.x "-30", A.y (f (y + 0.24)), A.width "71", A.height "0.08", A.fill "#e4e7ec" ] []
                , rect [ A.x "-30", A.y (f (y + 0.68)), A.width "71", A.height "0.08", A.fill "#e4e7ec" ] []
                ]


{-| A grass tuft or a flower, now and then.
-}
tuft : Row -> Int -> Maybe (Svg msg)
tuft r c =
    let
        h =
            World.hash (r.look + 101) c

        x =
            toFloat c + 0.2 + toFloat (modBy 60 h) / 100

        y =
            toFloat -r.y + 0.25 + toFloat (modBy 50 (h // 64)) / 100
    in
    case modBy 9 h of
        0 ->
            Just (g [] [ circle [ A.cx (f x), A.cy (f y), A.r "0.07", A.fill "#fff7e6" ] [], circle [ A.cx (f x), A.cy (f y), A.r "0.03", A.fill "#ffb84d" ] [] ])

        1 ->
            Just (g [] [ circle [ A.cx (f x), A.cy (f y), A.r "0.07", A.fill "#ff9fb2" ] [], circle [ A.cx (f x), A.cy (f y), A.r "0.03", A.fill "#fff2a8" ] [] ])

        2 ->
            Just (Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y + 0.1) ++ " l0.05 -0.16 l0.05 0.16 l0.05 -0.12 l0.04 0.12"), A.stroke "#7dbb4e", A.strokeWidth "0.035", A.fill "none", A.strokeLinecap "round" ] [])

        _ ->
            Nothing


pad : Float -> Int -> Svg msg
pad y c =
    let
        cx =
            toFloat c + 0.5
    in
    g []
        [ ellipse [ A.cx (f cx), A.cy (f (y + 0.56)), A.rx "0.42", A.ry "0.34", A.fill "#3a9a55" ] []
        , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.42", A.ry "0.34", A.fill "#5cc26f" ] []
        , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (y + 0.5) ++ " l0.4 -0.12 l0 0.14 z"), A.fill "#5ec4ea" ] []
        ]


{-| Streaks on the water that flow with the current.
-}
water : Float -> Row -> Svg msg
water t r =
    if r.kind /= River || r.speed == 0 then
        g [] []

    else
        let
            y =
                toFloat -r.y
        in
        g []
            (List.map
                (\i ->
                    let
                        m =
                            { at = toFloat i * 2.7 + toFloat (modBy 7 r.look), len = 0.6, look = 0 }

                        x =
                            World.moverX { r | speed = r.speed * 0.6 } t m
                    in
                    rect [ A.x (f x), A.y (f (y + 0.3 + toFloat (modBy 3 (i + r.look)) * 0.18)), A.width "0.55", A.height "0.05", A.rx "0.025", A.fill "#a9e3f7", A.opacity "0.8" ] []
                )
                (List.range 0 7)
            )



-- THINGS WITH HEIGHT


layer : Float -> Row -> List Pip -> List Fx -> List (Svg msg)
layer t r pips fx =
    let
        y =
            toFloat -r.y

        movers =
            case r.kind of
                Road ->
                    List.map (\m -> vehicle r (World.moverX r t m) y m) r.movers

                River ->
                    List.map (\m -> log (World.moverX r t m) y m) r.movers

                Rail ->
                    [ signal y (World.trainWarning r t) t
                    , case World.trainX r t of
                        Just x ->
                            train x y r.dir

                        Nothing ->
                            g [] []
                    ]

                Grass ->
                    [ lazy2 trees r.look r ]
    in
    movers ++ List.map (effect y) fx ++ List.map pip pips


trees : Int -> Row -> Svg msg
trees _ r =
    let
        y =
            toFloat -r.y

        playable =
            List.map (\c -> ( c, World.hash r.look c )) r.trees

        border =
            List.range -7 -1
                ++ List.range World.cols (World.cols + 6)
                |> List.filter (\c -> c == -1 || c == World.cols || modBy 3 (World.hash r.look (c + 50)) /= 0)
                |> List.map (\c -> ( c, World.hash r.look (c + 50) ))
    in
    g [] (List.map (\( c, h ) -> tree (toFloat c) y h) (border ++ playable))


tree : Float -> Float -> Int -> Svg msg
tree x y h =
    let
        tiers =
            1 + modBy 3 h

        greens =
            [ ( "#4fae5a", "#3c8f47" ), ( "#5dbb63", "#46994d" ), ( "#3f9e6a", "#2f7f53" ) ]

        ( top, side ) =
            List.drop (modBy 3 (h // 8)) greens |> List.head |> Maybe.withDefault ( "#4fae5a", "#3c8f47" )

        th =
            0.32 + toFloat tiers * 0.2

        base =
            y + 0.82
    in
    g []
        [ ellipse [ A.cx (f (x + 0.55)), A.cy (f (y + 0.8)), A.rx "0.42", A.ry "0.16", A.fill "rgba(30,60,20,0.22)" ] []
        , rect [ A.x (f (x + 0.4)), A.y (f (base - 0.3)), A.width "0.2", A.height "0.3", A.fill "#8a5a3b" ] []
        , rect [ A.x (f (x + 0.1)), A.y (f (base - 0.3 - th)), A.width "0.8", A.height (f (th + 0.05)), A.rx "0.16", A.fill side ] []
        , rect [ A.x (f (x + 0.1)), A.y (f (base - 0.3 - th)), A.width "0.8", A.height (f (th - 0.14)), A.rx "0.16", A.fill top ] []
        , rect [ A.x (f (x + 0.22)), A.y (f (base - 0.24 - th)), A.width "0.22", A.height "0.08", A.rx "0.04", A.fill "rgba(255,255,255,0.25)" ] []
        ]


carColors : List ( String, String )
carColors =
    [ ( "#ff6b6b", "#d94848" ), ( "#ffd166", "#e0ab3a" ), ( "#4ecdc4", "#2fa79f" ), ( "#a78bfa", "#8265dd" ), ( "#f78fb3", "#d86a92" ), ( "#5aa9e6", "#3d86c2" ) ]


vehicle : Row -> Float -> Float -> World.Mover -> Svg msg
vehicle r x y m =
    let
        ( body, dark ) =
            List.drop m.look carColors |> List.head |> Maybe.withDefault ( "#ff6b6b", "#d94848" )

        len =
            m.len

        right =
            r.dir > 0

        frontX =
            if right then
                x + len

            else
                x

        towards d =
            -- A point `d` in from the front.
            if right then
                frontX - d

            else
                frontX + d

        wheels =
            [ 0.25, len - 0.45 ]
                |> List.map (\wx -> rect [ A.x (f (x + wx)), A.y (f (y + 0.68)), A.width "0.22", A.height "0.18", A.rx "0.05", A.fill "#2c2f3a" ] [])

        lights =
            [ rect [ A.x (f (if right then frontX - 0.07 else frontX - 0.02)), A.y (f (y + 0.2)), A.width "0.09", A.height "0.1", A.rx "0.03", A.fill "#fff3b0" ] []
            , rect [ A.x (f (if right then frontX - 0.07 else frontX - 0.02)), A.y (f (y + 0.48)), A.width "0.09", A.height "0.1", A.rx "0.03", A.fill "#fff3b0" ] []
            ]
    in
    g []
        ([ rect [ A.x (f (x + 0.08)), A.y (f (y + 0.3)), A.width (f len), A.height "0.66", A.rx "0.18", A.fill "rgba(0,0,0,0.18)" ] [] ]
            ++ wheels
            ++ (if m.look == World.hotDog then
                    hotDog x y len

                else if m.look == World.burger then
                    burger x y len

                else if len > 2 then
                    let
                        cabX =
                            if right then
                                frontX - 0.72

                            else
                                frontX

                        boxX =
                            if right then
                                x

                            else
                                x + 0.78
                    in
                    [ rect [ A.x (f boxX), A.y (f (y - 0.08)), A.width (f (len - 0.78)), A.height "0.84", A.rx "0.1", A.fill "#d9dde6" ] []
                    , rect [ A.x (f boxX), A.y (f (y - 0.08)), A.width (f (len - 0.78)), A.height "0.66", A.rx "0.1", A.fill "#f4f5f8" ] []
                    , rect [ A.x (f boxX), A.y (f (y + 0.22)), A.width (f (len - 0.78)), A.height "0.1", A.fill body ] []
                    , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.72", A.rx "0.16", A.fill dark ] []
                    , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.56", A.rx "0.16", A.fill body ] []
                    , rect [ A.x (f (if right then towards 0.3 else towards 0.1)), A.y (f (y + 0.13)), A.width "0.2", A.height "0.4", A.rx "0.06", A.fill "#cfe8ff" ] []
                    ]

                else
                    [ rect [ A.x (f x), A.y (f (y + 0.12)), A.width (f len), A.height "0.7", A.rx "0.2", A.fill dark ] []
                    , rect [ A.x (f x), A.y (f (y + 0.12)), A.width (f len), A.height "0.54", A.rx "0.2", A.fill body ] []
                    , rect [ A.x (f (x + 0.3)), A.y (f (y + 0.0)), A.width (f (len - 0.6)), A.height "0.56", A.rx "0.14", A.fill dark ] []
                    , rect [ A.x (f (x + 0.3)), A.y (f (y + 0.0)), A.width (f (len - 0.6)), A.height "0.44", A.rx "0.14", A.fill body ] []
                    , rect [ A.x (f (if right then towards 0.48 else towards 0.3)), A.y (f (y + 0.06)), A.width "0.18", A.height "0.34", A.rx "0.05", A.fill "#cfe8ff" ] []
                    ]
               )
            ++ lights
        )


{-| A hot dog on wheels: a long bun, a sausage poking out both ends, and
a squiggle of mustard.
-}
hotDog : Float -> Float -> Float -> List (Svg msg)
hotDog x y len =
    let
        zigs =
            floor ((len - 0.3) / 0.3)

        mustard =
            "M"
                ++ f (x + 0.15)
                ++ " "
                ++ f (y + 0.33)
                ++ String.concat (List.map (\i -> if modBy 2 i == 0 then " l0.15 -0.07" else " l0.15 0.07") (List.range 0 (zigs * 2 - 1)))
    in
    [ rect [ A.x (f x), A.y (f (y + 0.1)), A.width (f len), A.height "0.74", A.rx "0.3", A.fill "#c98a45" ] []
    , rect [ A.x (f x), A.y (f (y + 0.1)), A.width (f len), A.height "0.56", A.rx "0.28", A.fill "#eab36c" ] []
    , rect [ A.x (f (x + 0.3)), A.y (f (y + 0.14)), A.width (f (len - 0.6)), A.height "0.05", A.rx "0.025", A.fill "#f6d29c" ] []
    , rect [ A.x (f (x - 0.14)), A.y (f (y + 0.2)), A.width (f (len + 0.28)), A.height "0.38", A.rx "0.19", A.fill "#a8432f" ] []
    , rect [ A.x (f (x - 0.14)), A.y (f (y + 0.2)), A.width (f (len + 0.28)), A.height "0.29", A.rx "0.145", A.fill "#d65a3f" ] []
    , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.23)), A.width (f (len - 0.4)), A.height "0.04", A.rx "0.02", A.fill "rgba(255,255,255,0.35)" ] []
    , Svg.path [ A.d mustard, A.stroke "#ffd23f", A.strokeWidth "0.06", A.fill "none", A.strokeLinecap "round", A.strokeLinejoin "round" ] []
    ]


{-| A burger on wheels: bun, lettuce, cheese, patty, bun, and sesame seeds
on top.
-}
burger : Float -> Float -> Float -> List (Svg msg)
burger x y len =
    let
        waves =
            floor (len / 0.2)

        lettuce =
            "M"
                ++ f (x + 0.02)
                ++ " "
                ++ f (y + 0.4)
                ++ String.concat (List.map (\_ -> " q0.05 0.08 0.1 0 q0.05 -0.08 0.1 0") (List.range 1 waves))

        drip dx =
            Svg.path [ A.d ("M" ++ f (x + dx) ++ " " ++ f (y + 0.46) ++ " l0.08 0 l-0.04 0.12 z"), A.fill "#ffc21a" ] []

        seed ( dx, dy ) =
            ellipse [ A.cx (f (x + dx)), A.cy (f (y + dy)), A.rx "0.045", A.ry "0.025", A.fill "#fff4dc" ] []
    in
    [ rect [ A.x (f x), A.y (f (y + 0.5)), A.width (f len), A.height "0.34", A.rx "0.14", A.fill "#c98a45" ] []
    , rect [ A.x (f (x - 0.05)), A.y (f (y + 0.43)), A.width (f (len + 0.1)), A.height "0.22", A.rx "0.1", A.fill "#6b3b2a" ] []
    , rect [ A.x (f (x + 0.02)), A.y (f (y + 0.4)), A.width (f (len - 0.04)), A.height "0.08", A.fill "#ffc21a" ] []
    , drip 0.22
    , drip (len * 0.55)
    , drip (len - 0.32)
    , Svg.path [ A.d lettuce, A.stroke "#6cc04a", A.strokeWidth "0.07", A.fill "none", A.strokeLinecap "round" ] []
    , rect [ A.x (f x), A.y (f (y - 0.04)), A.width (f len), A.height "0.46", A.rx "0.22", A.fill "#d9943f" ] []
    , rect [ A.x (f x), A.y (f (y - 0.04)), A.width (f len), A.height "0.36", A.rx "0.2", A.fill "#f2bd6f" ] []
    , rect [ A.x (f (x + 0.2)), A.y (f (y + 0.0)), A.width (f (len * 0.35)), A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.35)" ] []
    ]
        ++ List.map seed [ ( 0.3, 0.1 ), ( 0.55, 0.06 ), ( 0.8, 0.12 ), ( 1.0, 0.07 ), ( 0.45, 0.2 ), ( 0.75, 0.22 ), ( 1.05, 0.2 ) ]


log : Float -> Float -> World.Mover -> Svg msg
log x y m =
    g []
        [ rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f m.len), A.height "0.68", A.rx "0.3", A.fill "#7a4a2a" ] []
        , rect [ A.x (f x), A.y (f (y + 0.14)), A.width (f m.len), A.height "0.62", A.rx "0.3", A.fill "#b07443" ] []
        , rect [ A.x (f (x + 0.25)), A.y (f (y + 0.26)), A.width (f (m.len - 0.7)), A.height "0.06", A.rx "0.03", A.fill "#c98d58" ] []
        , rect [ A.x (f (x + 0.45)), A.y (f (y + 0.52)), A.width (f (m.len - 1.1)), A.height "0.05", A.rx "0.03", A.fill "#94603a" ] []
        , ellipse [ A.cx (f (x + m.len - 0.2)), A.cy (f (y + 0.45)), A.rx "0.16", A.ry "0.27", A.fill "#e0b07c" ] []
        , ellipse [ A.cx (f (x + m.len - 0.2)), A.cy (f (y + 0.45)), A.rx "0.07", A.ry "0.12", A.fill "none", A.stroke "#b07443", A.strokeWidth "0.03" ] []
        ]


signal : Float -> Bool -> Float -> Svg msg
signal y warn t =
    let
        on =
            warn && modBy 2 (floor (t * 5)) == 0
    in
    g []
        [ rect [ A.x "-0.62", A.y (f (y - 0.55)), A.width "0.1", A.height "1.2", A.fill "#596070" ] []
        , rect [ A.x "-0.8", A.y (f (y - 0.7)), A.width "0.46", A.height "0.3", A.rx "0.1", A.fill "#2f3440" ] []
        , circle [ A.cx "-0.68", A.cy (f (y - 0.55)), A.r "0.09", A.fill (if on then "#ff4d4d" else "#6b3a3a") ] []
        , circle [ A.cx "-0.46", A.cy (f (y - 0.55)), A.r "0.09", A.fill (if warn && not on then "#ff4d4d" else "#6b3a3a") ] []
        ]


train : Float -> Float -> Float -> Svg msg
train x y dir =
    let
        cars =
            List.range 0 3

        carLen =
            3.9

        one i =
            let
                cx =
                    x + toFloat i * 4

                engine =
                    (dir > 0 && i == 3) || (dir < 0 && i == 0)
            in
            g []
                ([ rect [ A.x (f (cx + 0.05)), A.y (f (y + 0.28)), A.width (f carLen), A.height "0.7", A.rx "0.12", A.fill "rgba(0,0,0,0.2)" ] []
                 , rect [ A.x (f cx), A.y (f (y - 0.2)), A.width (f carLen), A.height "1.05", A.rx "0.14", A.fill "#c23b3b" ] []
                 , rect [ A.x (f cx), A.y (f (y - 0.2)), A.width (f carLen), A.height "0.82", A.rx "0.14", A.fill "#f1ece1" ] []
                 , rect [ A.x (f cx), A.y (f (y + 0.3)), A.width (f carLen), A.height "0.14", A.fill "#e04848" ] []
                 ]
                    ++ List.map (\w -> rect [ A.x (f (cx + 0.3 + toFloat w * 0.9)), A.y (f (y - 0.08)), A.width "0.55", A.height "0.3", A.rx "0.06", A.fill (if engine then "#f1ece1" else "#5b6b80") ] []) (List.range 0 3)
                    ++ (if engine then
                            [ rect [ A.x (f (if dir > 0 then cx + carLen - 1.0 else cx + 0.15)), A.y (f (y - 0.12)), A.width "0.85", A.height "0.4", A.rx "0.08", A.fill "#cfe8ff" ] [] ]

                        else
                            []
                       )
                )
    in
    g [] (List.map one cars)


effect : Float -> Fx -> Svg msg
effect y e =
    let
        cx =
            e.x + 0.5

        cy =
            y + 0.5

        k =
            clamp 0 1 (e.age / 0.8)
    in
    case e.kind of
        "splash" ->
            g [ A.opacity (f (1 - k)) ]
                [ ellipse [ A.cx (f cx), A.cy (f cy), A.rx (f (0.2 + k * 0.6)), A.ry (f (0.1 + k * 0.3)), A.fill "none", A.stroke "#ffffff", A.strokeWidth "0.06" ] []
                , ellipse [ A.cx (f cx), A.cy (f cy), A.rx (f (0.1 + k * 0.35)), A.ry (f (0.05 + k * 0.18)), A.fill "none", A.stroke "#dff6ff", A.strokeWidth "0.05" ] []
                , circle [ A.cx (f (cx - 0.2)), A.cy (f (cy - 0.3 - k * 0.3 + k * k * 0.5)), A.r "0.06", A.fill "#e6f8ff" ] []
                , circle [ A.cx (f (cx + 0.22)), A.cy (f (cy - 0.4 - k * 0.4 + k * k * 0.6)), A.r "0.05", A.fill "#e6f8ff" ] []
                ]

        _ ->
            -- A puff of stars.
            g [ A.opacity (f (1 - k)) ]
                (List.map
                    (\i ->
                        let
                            a =
                                toFloat i * 1.2566

                            d =
                                0.2 + k * 0.6
                        in
                        circle [ A.cx (f (cx + cos a * d)), A.cy (f (cy - 0.3 + sin a * d * 0.6)), A.r (f (0.08 * (1 - k) + 0.02)), A.fill (if modBy 2 i == 0 then "#fff1a8" else "#ffffff") ] []
                    )
                    (List.range 0 4)
                )



-- THE HOPPER


pip : Pip -> Svg msg
pip p =
    let
        ( body, shade ) =
            colorOf p.color

        cx =
            p.x + 0.5

        gy =
            -p.y + 0.62

        z =
            p.lift

        squash =
            case p.dead of
                Just ( "squashed", _ ) ->
                    0.3

                Just ( "train", _ ) ->
                    0.3

                _ ->
                    1 - z * 0.25 + (if z == 0 then 0 else 0)

        stretchX =
            if squash < 0.5 then
                1.45

            else
                1 + (1 - squash) * 0.4

        hidden =
            case p.dead of
                Just ( "splash", age ) ->
                    age > 0.12

                Just ( "swept", age ) ->
                    age > 0.12

                _ ->
                    False

        fade =
            case p.dead of
                Just ( "fog", age ) ->
                    clamp 0 1 (1 - age)

                _ ->
                    1

        by =
            gy - 0.28 * squash - z

        ry =
            0.3 * squash

        rx =
            0.33 * stretchX

        ( ex, ey ) =
            case p.facing of
                1 ->
                    ( 0.1, 0 )

                3 ->
                    ( -0.1, 0 )

                2 ->
                    ( 0, 0.06 )

                _ ->
                    ( 0, -0.04 )

        back =
            p.facing == 0 && p.dead == Nothing

        eye dx =
            g []
                [ ellipse [ A.cx (f (cx + dx + ex)), A.cy (f (by - 0.04 * squash + ey)), A.rx "0.085", A.ry (f (0.1 * squash)), A.fill "#ffffff" ] []
                , circle [ A.cx (f (cx + dx + ex * 1.3)), A.cy (f (by - 0.03 * squash + ey * 1.3)), A.r (f (0.045 * squash)), A.fill "#2b2433" ] []
                ]

        deadEyes dx =
            Svg.path [ A.d ("M" ++ f (cx + dx - 0.05) ++ " " ++ f (by - 0.07) ++ " l0.1 0.08 m0 -0.08 l-0.1 0.08"), A.stroke "#2b2433", A.strokeWidth "0.035", A.strokeLinecap "round" ] []

        face =
            case p.dead of
                Just _ ->
                    [ deadEyes -0.12, deadEyes 0.12 ]

                Nothing ->
                    if back then
                        [ circle [ A.cx (f cx), A.cy (f (by + 0.12)), A.r "0.06", A.fill "#fff7e8" ] [] ]

                    else
                        [ eye -0.12
                        , eye 0.12
                        , ellipse [ A.cx (f (cx - 0.21 + ex)), A.cy (f (by + 0.07 + ey)), A.rx "0.05", A.ry "0.03", A.fill "#ff9aa2", A.opacity "0.8" ] []
                        , ellipse [ A.cx (f (cx + 0.21 + ex)), A.cy (f (by + 0.07 + ey)), A.rx "0.05", A.ry "0.03", A.fill "#ff9aa2", A.opacity "0.8" ] []
                        , Svg.path [ A.d ("M" ++ f (cx - 0.04 + ex) ++ " " ++ f (by + 0.08 + ey) ++ " q0.04 0.04 0.08 0"), A.stroke "#2b2433", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round" ] []
                        ]

        tag =
            case p.name of
                Just n ->
                    [ Svg.text_ [ A.x (f cx), A.y (f (by - 0.55)), A.textAnchor "middle", A.class "tag", A.fill body ] [ Svg.text n ] ]

                Nothing ->
                    []
    in
    if hidden then
        g [] tag

    else
        g [ A.opacity (f fade), A.transform ("translate(" ++ f cx ++ " " ++ f gy ++ ") scale(1.25) translate(" ++ f -cx ++ " " ++ f -gy ++ ")") ]
            ([ ellipse [ A.cx (f cx), A.cy (f (gy + 0.02)), A.rx (f (0.3 - z * 0.15)), A.ry (f (0.11 - z * 0.05)), A.fill "rgba(0,0,0,0.22)" ] []
             , ellipse [ A.cx (f (cx - 0.15)), A.cy (f (gy - z * 0.6)), A.rx "0.1", A.ry "0.06", A.fill shade ] []
             , ellipse [ A.cx (f (cx + 0.15)), A.cy (f (gy - z * 0.6)), A.rx "0.1", A.ry "0.06", A.fill shade ] []
             , ellipse [ A.cx (f (cx - 0.13)), A.cy (f (by - ry * 0.95)), A.rx "0.07", A.ry (f (0.12 * squash)), A.fill shade, A.transform ("rotate(-18 " ++ f (cx - 0.13) ++ " " ++ f (by - ry * 0.95) ++ ")") ] []
             , ellipse [ A.cx (f (cx + 0.13)), A.cy (f (by - ry * 0.95)), A.rx "0.07", A.ry (f (0.12 * squash)), A.fill shade, A.transform ("rotate(18 " ++ f (cx + 0.13) ++ " " ++ f (by - ry * 0.95) ++ ")") ] []
             , ellipse [ A.cx (f cx), A.cy (f (by + 0.03)), A.rx (f rx), A.ry (f ry), A.fill shade ] []
             , ellipse [ A.cx (f cx), A.cy (f by), A.rx (f rx), A.ry (f (ry * 0.94)), A.fill body ] []
             , ellipse [ A.cx (f (cx - 0.1)), A.cy (f (by - ry * 0.55)), A.rx "0.09", A.ry (f (0.05 * squash)), A.fill "rgba(255,255,255,0.45)" ] []
             ]
                ++ face
                ++ tag
            )



-- FRAME


edges : Float -> Float -> Svg msg
edges top h =
    g []
        [ rect [ A.x "-40", A.y (f top), A.width "40", A.height (f h), A.fill "rgba(20,30,50,0.28)" ] []
        , rect [ A.x (f (toFloat World.cols)), A.y (f top), A.width "40", A.height (f h), A.fill "rgba(20,30,50,0.28)" ] []
        ]


{-| The fog rolling up from behind: a soft white wall with a wavy top.
-}
fog : Float -> Float -> Float -> Float -> Float -> Svg msg
fog t fy left width bottom =
    let
        y0 =
            -fy + 0.6
    in
    if y0 > bottom then
        g [] []

    else
        g [ A.class "fog", A.opacity "0.9" ]
            (rect [ A.x (f (left - 1)), A.y (f (y0 + 0.3)), A.width (f (width + 2)), A.height (f (bottom - y0 + 1)), A.fill "#f2f5fa" ] []
                :: List.map
                    (\i ->
                        let
                            x =
                                left - 1 + toFloat i * 0.9

                            wob =
                                sin (t * 1.7 + toFloat i * 1.3) * 0.12
                        in
                        circle [ A.cx (f x), A.cy (f (y0 + 0.4 + wob)), A.r (f (0.55 + 0.15 * sin (toFloat i * 2.1))), A.fill "#f2f5fa" ] []
                    )
                    (List.range 0 (ceiling (width / 0.9) + 2))
            )
