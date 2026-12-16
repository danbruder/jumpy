module Draw exposing (Fx, Pip, Scene, colors, scene, skinPreview)

{-| Drawing the world in SVG. One unit is one tile. Row y covers svg y
from -y to -y + 1, so the world runs up the screen. Things with height
(trees, cars, hoppers) draw a lit top and a darker front face, and stand
in their row's drawing order, so nearer things cover farther ones.
-}

import Set exposing (Set)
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
    , taken : Set ( Int, Int )
    , goal : Maybe Int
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
    , skin : String
    , collar : Bool
    , emote : Maybe ( String, Float )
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
        , case s.goal of
            Just gy ->
                if gy >= lo && gy <= hi then
                    finish gy

                else
                    g [] []

            Nothing ->
                g [] []
        , g [] (List.concatMap (\y -> layer s.t s.taken (rowOf y) (pipsIn y) (fxIn y)) ys)
        , edges top s.height
        , g [] (List.map (\y -> crossings s (rowOf y)) ys)
        , case s.fog of
            Just fy ->
                fog s.t fy s.left s.width (top + s.height)

            Nothing ->
                g [] []
        ]



-- ZONES


type alias Palette =
    { grassA : String
    , grassB : String
    , road : String
    , roadEdge : String
    , dash : String
    , water : String
    , waterEdge : String
    , streak : String
    , rail : String
    }


{-| Meadow, snow, desert, night, volcano.
-}
palette : Int -> Palette
palette z =
    case z of
        1 ->
            { grassA = "#f3f7fc", grassB = "#e7eef8", road = "#68707f", roadEdge = "#596170", dash = "#c3cad8", water = "#8fd3f0", waterEdge = "#79c2e3", streak = "#dcf4ff", rail = "#c9cdd6" }

        2 ->
            { grassA = "#f2d690", grassB = "#ebcd80", road = "#7a6a5c", roadEdge = "#6a5b4e", dash = "#d9c49a", water = "#3fc1c0", waterEdge = "#33a9a8", streak = "#a6ece8", rail = "#d8c3a0" }

        7 ->
            { grassA = "#f8fbff", grassB = "#eef4fb", road = "#6b6f82", roadEdge = "#5b5f72", dash = "#ff6b6b", water = "#a9e2f7", waterEdge = "#8fd0ea", streak = "#ffffff", rail = "#d6d9e2" }

        8 ->
            { grassA = "#5d4c72", grassB = "#56466b", road = "#2f2a38", roadEdge = "#26222e", dash = "#ff9b3d", water = "#7bd65a", waterEdge = "#5fbd44", streak = "#c8f59d", rail = "#4a4152" }

        6 ->
            { grassA = "#bfe39a", grassB = "#b5da8e", road = "#5b5866", roadEdge = "#4c4957", dash = "#f4efe6", water = "#5fc3cf", waterEdge = "#4aaebb", streak = "#c9f1f4", rail = "#cdbca6" }

        12 ->
            { grassA = "#b9bdc9", grassB = "#b0b4c1", road = "#3e4157", roadEdge = "#33364a", dash = "#8fe3ff", water = "#171a3a", waterEdge = "#10132e", streak = "#c9b8ff", rail = "#8d92a6" }

        11 ->
            { grassA = "#7d3438", grassB = "#743034", road = "#3d3438", roadEdge = "#332b2f", dash = "#e8a06b", water = "#2f6f7a", waterEdge = "#265c66", streak = "#7fb8bf", rail = "#5e4440" }

        10 ->
            { grassA = "#dfe2e8", grassB = "#d6dae1", road = "#4f5462", roadEdge = "#434755", dash = "#f2f2f2", water = "#3f86b8", waterEdge = "#336f9a", streak = "#8cc3e6", rail = "#b4b0aa" }

        9 ->
            { grassA = "#f7e2a8", grassB = "#f2da98", road = "#6b6f7a", roadEdge = "#5c606b", dash = "#fff3cf", water = "#2fc7d6", waterEdge = "#7fe3e8", streak = "#e6fbfb", rail = "#e2cfa4" }

        5 ->
            { grassA = "#cdbdfb", grassB = "#c3b1f7", road = "#6b5b93", roadEdge = "#5a4b80", dash = "#ffd1f0", water = "#9fe6ff", waterEdge = "#86d6f5", streak = "#ffffff", rail = "#bba8dc" }

        4 ->
            { grassA = "#6e5a54", grassB = "#66524c", road = "#3a3336", roadEdge = "#2d272a", dash = "#a0705a", water = "#ff6b2c", waterEdge = "#e2481b", streak = "#ffc94d", rail = "#5c4b45" }

        13 ->
            { grassA = "#ffdcea", grassB = "#ffd1e3", road = "#7a5c8a", roadEdge = "#664a75", dash = "#fff3a8", water = "#8fd8ff", waterEdge = "#74c6f0", streak = "#ffffff", rail = "#e6c8d8" }

        19 ->
            { grassA = "#ecd49a", grassB = "#e6cc8c", road = "#6e635b", roadEdge = "#5c524b", dash = "#e8c25a", water = "#1f86a8", waterEdge = "#186f8e", streak = "#bfeaf5", rail = "#9c8a74" }

        18 ->
            { grassA = "#8fca5c", grassB = "#86c254", road = "#a47b4f", roadEdge = "#8a6440", dash = "#e6c86a", water = "#5fb3d6", waterEdge = "#4c9fc2", streak = "#b9e4f5", rail = "#bfa888" }

        17 ->
            { grassA = "#86b86a", grassB = "#7fb063", road = "#9a8262", roadEdge = "#846d50", dash = "#c9b48c", water = "#4fa3c7", waterEdge = "#3f8fb3", streak = "#a8dcef", rail = "#b8a98d" }

        16 ->
            { grassA = "#93a57c", grassB = "#8b9d74", road = "#6f6b66", roadEdge = "#5c5854", dash = "#c2bcae", water = "#56706a", waterEdge = "#46605a", streak = "#9db5ae", rail = "#aaa497" }

        15 ->
            { grassA = "#cdf3df", grassB = "#c2ecd5", road = "#5b3423", roadEdge = "#48291b", dash = "#ffb3d1", water = "#a0643a", waterEdge = "#7e4a2a", streak = "#d6a477", rail = "#f3d9a4" }

        14 ->
            { grassA = "#9fd46a", grassB = "#95cb60", road = "#3d4a6b", roadEdge = "#2f3a56", dash = "#ffffff", water = "#3f7fd0", waterEdge = "#3168b3", streak = "#a9cdf7", rail = "#c9bca8" }

        3 ->
            { grassA = "#3f6e55", grassB = "#39664e", road = "#2d313d", roadEdge = "#242833", dash = "#5a6070", water = "#24557d", waterEdge = "#1d4a6e", streak = "#4b84b0", rail = "#5e5a55" }

        _ ->
            { grassA = "#a3d96e", grassB = "#99d064", road = "#565b6b", roadEdge = "#4a4e5c", dash = "#7c8193", water = "#5ec4ea", waterEdge = "#4daed6", streak = "#a9e3f7", rail = "#b9ab9b" }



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

        pal =
            palette (r.zone)
    in
    case r.kind of
        Grass ->
            if r.entry then
                g []
                    [ if (r.zone == 10) then
                        pavement r y

                      else
                        band (if even then pal.grassA else pal.grassB)
                    , bunting r.zone y
                    ]

            else if (r.zone == 10) then
                pavement r y

            else if r.zone == World.pirate then
                dock r y

            else
            g []
                (band
                    (if even then
                        pal.grassA

                     else
                        pal.grassB
                    )
                    :: List.filterMap (tuft r) (List.range -8 18)
                )

        Road ->
            if World.raceLane r then
                -- A race track: red and white kerbs on both edges.
                g []
                    ([ band pal.road ]
                        ++ List.concatMap
                            (\i ->
                                let
                                    fill =
                                        if modBy 2 i == 0 then
                                            "#e8413a"

                                        else
                                            "#ffffff"
                                in
                                [ rect [ A.x (f (toFloat i * 0.5)), A.y (f (y - 0.02)), A.width "0.5", A.height "0.12", A.fill fill ] []
                                , rect [ A.x (f (toFloat i * 0.5)), A.y (f (y + 0.9)), A.width "0.5", A.height "0.12", A.fill fill ] []
                                ]
                            )
                            (List.range -60 82)
                    )

            else if r.zone == World.farm then
                -- A dirt farm lane: tractor tyre ruts with a grassy
                -- strip down the middle and wisps of dropped hay.
                g []
                    [ band pal.road
                    , rect [ A.x "-30", A.y (f (y + 0.2)), A.width "71", A.height "0.14", A.fill pal.roadEdge, A.opacity "0.55" ] []
                    , rect [ A.x "-30", A.y (f (y + 0.66)), A.width "71", A.height "0.14", A.fill pal.roadEdge, A.opacity "0.55" ] []
                    , rect [ A.x "-30", A.y (f (y + 0.44)), A.width "71", A.height "0.1", A.fill "#7fae4f", A.opacity "0.7" ] []
                    , g [] (List.map (\i -> Svg.path [ A.d ("M" ++ f (toFloat i * 0.71 + toFloat (modBy 3 i) * 0.13) ++ " " ++ f (y + 0.1 + toFloat (modBy 4 (i * 5)) * 0.22) ++ " l0.16 0.04"), A.stroke pal.dash, A.strokeWidth "0.035", A.strokeLinecap "round" ] []) (List.range -42 58))
                    , rect [ A.x "-30", A.y (f (y + 0.96)), A.width "71", A.height "0.06", A.fill pal.roadEdge ] []
                    ]

            else if r.zone == World.campground then
                -- A dirt camp road: tyre ruts and gravel.
                g []
                    [ band pal.road
                    , rect [ A.x "-30", A.y (f (y + 0.22)), A.width "71", A.height "0.1", A.fill pal.roadEdge, A.opacity "0.6" ] []
                    , rect [ A.x "-30", A.y (f (y + 0.68)), A.width "71", A.height "0.1", A.fill pal.roadEdge, A.opacity "0.6" ] []
                    , g [] (List.map (\i -> circle [ A.cx (f (toFloat i * 0.53 + toFloat (modBy 3 i) * 0.11)), A.cy (f (y + 0.12 + toFloat (modBy 5 (i * 7)) * 0.17)), A.r "0.035", A.fill pal.dash ] []) (List.range -57 78))
                    , rect [ A.x "-30", A.y (f (y + 0.96)), A.width "71", A.height "0.06", A.fill pal.roadEdge ] []
                    ]

            else if r.zone == World.graveyard then
                -- Old cobbles, worn smooth.
                g []
                    [ band pal.road
                    , g []
                        (List.concatMap
                            (\i ->
                                [ rect [ A.x (f (toFloat i * 0.7 + 0.05)), A.y (f (y + 0.1)), A.width "0.6", A.height "0.36", A.rx "0.14", A.fill "#77736d" ] []
                                , rect [ A.x (f (toFloat i * 0.7 + 0.4)), A.y (f (y + 0.54)), A.width "0.6", A.height "0.36", A.rx "0.14", A.fill "#77736d" ] []
                                ]
                            )
                            (List.range -43 58)
                        )
                    , rect [ A.x "-30", A.y (f (y + 0.96)), A.width "71", A.height "0.06", A.fill pal.roadEdge ] []
                    ]

            else if r.zone == World.candy then
                -- A chocolate bar: scored squares and a pink icing line.
                g []
                    [ band pal.road
                    , g [] (List.map (\i -> rect [ A.x (f (toFloat i * 1.5 + 0.06)), A.y (f (y + 0.08)), A.width "1.38", A.height "0.84", A.rx "0.08", A.fill "#6a3d29" ] []) (List.range -20 27))
                    , rect [ A.x "-30", A.y (f (y + 0.96)), A.width "71", A.height "0.06", A.fill pal.roadEdge ] []
                    , g [] (List.map (\i -> rect [ A.x (f (toFloat i * 2 + 0.3)), A.y (f (y - 0.03)), A.width "1", A.height "0.06", A.fill pal.dash, A.rx "0.03" ] []) (List.range -10 10))
                    ]

            else
                g []
                    [ band pal.road
                    , rect [ A.x "-30", A.y (f (y + 0.96)), A.width "71", A.height "0.06", A.fill pal.roadEdge ] []
                    , g [] (List.map (\i -> rect [ A.x (f (toFloat i * 2 + 0.3)), A.y (f (y - 0.03)), A.width "1", A.height "0.06", A.fill pal.dash, A.rx "0.03" ] []) (List.range -10 10))
                    ]

        River ->
            g []
                [ band pal.water
                , rect [ A.x "-30", A.y (f y), A.width "71", A.height "0.12", A.fill pal.waterEdge ] []
                , g [] (List.map (pad (r.zone) y) r.pads)
                ]

        Rail ->
            g []
                [ band pal.rail
                , g [] (List.map (\i -> rect [ A.x (f (toFloat i * 0.62)), A.y (f (y + 0.12)), A.width "0.26", A.height "0.78", A.fill "#7a5a43", A.rx "0.04" ] []) (List.range -30 40))
                , rect [ A.x "-30", A.y (f (y + 0.24)), A.width "71", A.height "0.08", A.fill "#e4e7ec" ] []
                , rect [ A.x "-30", A.y (f (y + 0.68)), A.width "71", A.height "0.08", A.fill "#e4e7ec" ] []
                ]


{-| A city block's pavement: tiles, a kerb and the odd hydrant.
-}
pavement : Row -> Float -> Svg msg
pavement r y =
    let
        zone =
            r.zone

        ( slab, seam, kerb ) =
            case zone of
                1 ->
                    ( "#e9eef5", "#d4dce8", "#c3ccda" )

                2 ->
                    ( "#ead3a4", "#d8bd88", "#c7a974" )

                3 ->
                    ( "#4c5468", "#424a5c", "#3a4152" )

                4 ->
                    ( "#6a5c58", "#5c4f4b", "#4c403d" )

                5 ->
                    ( "#f4ecff", "#e3d6fb", "#d4c2f5" )

                6 ->
                    ( "#ece5d8", "#d8cebd", "#c4b8a3" )

                7 ->
                    ( "#f1f4f9", "#dde4ee", "#cfd8e5" )

                8 ->
                    ( "#4a4458", "#3f3a4c", "#36313f" )

                9 ->
                    ( "#d9b98a", "#c29f6e", "#a9875a" )

                _ ->
                    ( "#dfe2e8", "#cdd1da", "#bcc1cc" )

        hydrant c =
            let
                h =
                    World.hash (r.look + 303) c

                x =
                    toFloat c + 0.2 + toFloat (modBy 50 h) / 100
            in
            if modBy 70 h == 0 && not (List.member c r.trees) then
                Just
                    (g []
                        [ rect [ A.x (f x), A.y (f (y + 0.46)), A.width "0.14", A.height "0.24", A.rx "0.04", A.fill "#e0533f" ] []
                        , rect [ A.x (f (x - 0.03)), A.y (f (y + 0.52)), A.width "0.2", A.height "0.05", A.rx "0.02", A.fill "#b83c2d" ] []
                        , rect [ A.x (f (x + 0.02)), A.y (f (y + 0.42)), A.width "0.1", A.height "0.06", A.rx "0.03", A.fill "#ff7a62" ] []
                        ]
                    )

            else
                Nothing

        -- Manhole covers, and pigeons pecking about.
        street c =
            let
                h =
                    World.hash (r.look + 404) c

                x =
                    toFloat c + 0.25 + toFloat (modBy 50 h) / 100
            in
            if List.member c r.trees then
                Nothing

            else if modBy 23 h == 0 then
                Just
                    (g []
                        [ ellipse [ A.cx (f x), A.cy (f (y + 0.3)), A.rx "0.18", A.ry "0.1", A.fill "#8a8f9c" ] []
                        , ellipse [ A.cx (f x), A.cy (f (y + 0.3)), A.rx "0.13", A.ry "0.07", A.fill "none", A.stroke "#a3a7b0", A.strokeWidth "0.02" ] []
                        ]
                    )

            else if modBy 29 h == 1 then
                Just
                    (g []
                        [ ellipse [ A.cx (f x), A.cy (f (y + 0.72)), A.rx "0.09", A.ry "0.06", A.fill "#8d93a3" ] []
                        , circle [ A.cx (f (x + 0.08)), A.cy (f (y + 0.66)), A.r "0.04", A.fill "#6b7385" ] []
                        , circle [ A.cx (f (x + 0.1)), A.cy (f (y + 0.65)), A.r "0.01", A.fill "#ff9b3d" ] []
                        ]
                    )

            else
                Nothing
    in
    g []
        (rect [ A.x "-30", A.y (f y), A.width "71", A.height "1.02", A.fill slab ] []
            :: rect [ A.x "-30", A.y (f (y + 0.5)), A.width "71", A.height "0.03", A.fill seam ] []
            :: rect [ A.x "-30", A.y (f (y + 0.94)), A.width "71", A.height "0.08", A.fill kerb ] []
            :: List.map (\c -> rect [ A.x (f (toFloat c)), A.y (f y), A.width "0.03", A.height "0.94", A.fill seam ] []) (List.range -8 18)
            ++ List.filterMap hydrant (List.range -2 (World.cols + 1))
            ++ List.filterMap street (List.range -2 (World.cols + 1))
        )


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
        zone =
            r.zone
    in
    if zone == 1 then
        -- Snow: little drifts and sparkles.
        case modBy 7 h of
            0 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.16", A.ry "0.06", A.fill "#d5e2f2" ] [])

            1 ->
                Just (circle [ A.cx (f x), A.cy (f y), A.r "0.035", A.fill "#ffffff" ] [])

            _ ->
                Nothing

    else if zone == 2 then
        -- Desert: pebbles and dry tufts.
        case modBy 8 h of
            0 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.08", A.ry "0.05", A.fill "#c9a86a" ] [])

            1 ->
                Just (Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y + 0.1) ++ " l0.05 -0.14 l0.05 0.14 l0.05 -0.1"), A.stroke "#b99a52", A.strokeWidth "0.035", A.fill "none", A.strokeLinecap "round" ] [])

            _ ->
                Nothing

    else if zone == 13 then
        -- Birthday: sprinkles everywhere.
        if modBy 3 h == 0 then
            Just
                (rect
                    [ A.x (f x), A.y (f y), A.width "0.1", A.height "0.035", A.rx "0.017"
                    , A.fill (List.drop (modBy 5 (h // 3)) [ "#ff6fa8", "#ffd23f", "#4fc3f7", "#7ed957", "#b28bff" ] |> List.head |> Maybe.withDefault "#ff6fa8")
                    , A.transform ("rotate(" ++ String.fromInt (modBy 180 (h // 7)) ++ " " ++ f x ++ " " ++ f y ++ ")")
                    ]
                    []
                )

        else
            Nothing

    else if zone == World.pirate then
        -- Pirate Cove's docks: coils of rope, knotholes and a seagull.
        case modBy 13 h of
            0 ->
                Just
                    (g []
                        [ circle [ A.cx (f x), A.cy (f y), A.r "0.1", A.fill "none", A.stroke "#d9b36c", A.strokeWidth "0.03" ] []
                        , circle [ A.cx (f x), A.cy (f y), A.r "0.06", A.fill "none", A.stroke "#c9a05a", A.strokeWidth "0.03" ] []
                        , circle [ A.cx (f x), A.cy (f y), A.r "0.022", A.fill "#c9a05a" ] []
                        ]
                    )

            1 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.05", A.ry "0.03", A.fill "#7d5532" ] [])

            2 ->
                Just
                    (g []
                        [ ellipse [ A.cx (f x), A.cy (f y), A.rx "0.09", A.ry "0.055", A.fill "#ffffff" ] []
                        , ellipse [ A.cx (f (x - 0.02)), A.cy (f (y - 0.01)), A.rx "0.06", A.ry "0.03", A.fill "#aab3bf" ] []
                        , circle [ A.cx (f (x + 0.08)), A.cy (f (y - 0.04)), A.r "0.04", A.fill "#ffffff" ] []
                        , circle [ A.cx (f (x + 0.09)), A.cy (f (y - 0.05)), A.r "0.01", A.fill "#2b2433" ] []
                        , Svg.path [ A.d ("M" ++ f (x + 0.115) ++ " " ++ f (y - 0.045) ++ " l0.05 0.01 l-0.05 0.015 z"), A.fill "#ffa53a" ] []
                        ]
                    )

            _ ->
                Nothing

    else if zone == World.farm then
        -- The Farm: clover, dandelions, wisps of hay and the odd egg.
        case modBy 10 h of
            0 ->
                Just (Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y + 0.06) ++ " l0.03 -0.12 l0.03 0.12 l0.04 -0.09 l0.02 0.09"), A.stroke "#5e9e3a", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round" ] [])

            1 ->
                Just
                    (g []
                        [ circle [ A.cx (f (x - 0.03)), A.cy (f y), A.r "0.03", A.fill "#4f9a35" ] []
                        , circle [ A.cx (f (x + 0.03)), A.cy (f y), A.r "0.03", A.fill "#4f9a35" ] []
                        , circle [ A.cx (f x), A.cy (f (y - 0.04)), A.r "0.03", A.fill "#4f9a35" ] []
                        ]
                    )

            2 ->
                Just
                    (g []
                        [ circle [ A.cx (f x), A.cy (f y), A.r "0.04", A.fill "#ffd23f" ] []
                        , circle [ A.cx (f x), A.cy (f y), A.r "0.016", A.fill "#f2a516" ] []
                        ]
                    )

            3 ->
                Just (Svg.path [ A.d ("M" ++ f (x - 0.08) ++ " " ++ f y ++ " l0.16 -0.03 M" ++ f (x - 0.05) ++ " " ++ f (y + 0.04) ++ " l0.14 0.02"), A.stroke "#e6c86a", A.strokeWidth "0.025", A.strokeLinecap "round" ] [])

            4 ->
                if modBy 3 (h // 10) == 0 then
                    Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.045", A.ry "0.06", A.fill "#fbf3e4", A.stroke "#e2d3b8", A.strokeWidth "0.01" ] [])

                else
                    Nothing

            _ ->
                Nothing

    else if zone == World.campground then
        -- The Campground: grass tufts, pinecones, wildflowers and pebbles.
        case modBy 9 h of
            0 ->
                Just (Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y + 0.06) ++ " l0.03 -0.12 l0.03 0.12 l0.04 -0.09 l0.02 0.09"), A.stroke "#5e9447", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round" ] [])

            1 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.05", A.ry "0.07", A.fill "#8a5a33" ] [])

            2 ->
                Just
                    (g []
                        [ circle [ A.cx (f x), A.cy (f y), A.r "0.035", A.fill (if modBy 2 (h // 9) == 0 then "#ffd23f" else "#f4f1e8") ] []
                        , circle [ A.cx (f x), A.cy (f y), A.r "0.014", A.fill "#e07a2c" ] []
                        ]
                    )

            3 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.07", A.ry "0.045", A.fill "#a8a397" ] [])

            _ ->
                Nothing

    else if zone == World.graveyard then
        -- The Ancient Graveyard: moss, pebbles, little white flowers and
        -- low wisps of mist.
        case modBy 10 h of
            0 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.16", A.ry "0.06", A.fill "#7f9466" ] [])

            1 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.07", A.ry "0.045", A.fill "#8c887f" ] [])

            2 ->
                Just
                    (g []
                        [ circle [ A.cx (f x), A.cy (f y), A.r "0.03", A.fill "#f4f1e8" ] []
                        , circle [ A.cx (f (x + 0.08)), A.cy (f (y + 0.03)), A.r "0.025", A.fill "#f4f1e8" ] []
                        , circle [ A.cx (f x), A.cy (f y), A.r "0.01", A.fill "#e8c95a" ] []
                        ]
                    )

            3 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.45", A.ry "0.07", A.fill "rgba(255,255,255,0.28)" ] [])

            _ ->
                Nothing

    else if zone == World.candy then
        -- Candy World: sprinkles in the frosting, gumdrops, peppermints and
        -- the odd little lollipop.
        case modBy 11 h of
            0 ->
                Just (gumdrop x y (List.drop (modBy 4 (h // 11)) [ "#ff6fa8", "#ffd23f", "#7ed957", "#b28bff" ] |> List.head |> Maybe.withDefault "#ff6fa8"))

            1 ->
                Just (peppermint x y 0.09)

            2 ->
                Just
                    (g []
                        [ rect [ A.x (f (x - 0.012)), A.y (f (y - 0.12)), A.width "0.024", A.height "0.2", A.fill "#ffffff" ] []
                        , circle [ A.cx (f x), A.cy (f (y - 0.15)), A.r "0.08", A.fill (if modBy 2 (h // 11) == 0 then "#ff8fc8" else "#8fd8ff") ] []
                        , Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y - 0.15) ++ " m-0.045 0 a0.045 0.045 0 1 1 0.045 0.045"), A.stroke "#ffffff", A.strokeWidth "0.02", A.fill "none" ] []
                        ]
                    )

            k ->
                if k < 7 then
                    Just
                        (rect
                            [ A.x (f x), A.y (f y), A.width "0.09", A.height "0.03", A.rx "0.015"
                            , A.fill (List.drop (modBy 5 (h // 13)) [ "#ff6fa8", "#ffd23f", "#4fc3f7", "#ff9b5a", "#b28bff" ] |> List.head |> Maybe.withDefault "#ff6fa8")
                            , A.transform ("rotate(" ++ String.fromInt (modBy 180 (h // 7)) ++ " " ++ f x ++ " " ++ f y ++ ")")
                            ]
                            []
                        )

                else
                    Nothing

    else if zone == 14 then
        -- Fourth of July: little stars in the grass, and the odd sparkler.
        case modBy 9 h of
            0 ->
                Just (star x y 0.07 (if modBy 2 (h // 9) == 0 then "#ffffff" else "#e8413a"))

            1 ->
                Just
                    (g []
                        [ rect [ A.x (f x), A.y (f (y - 0.12)), A.width "0.02", A.height "0.2", A.fill "#8a8f9c" ] []
                        , star (x + 0.01) (y - 0.14) 0.08 "#fff3a8"
                        ]
                    )

            _ ->
                Nothing

    else if zone == 7 then
        -- North Pole: snow sparkles and the odd dropped present.
        case modBy 8 h of
            0 ->
                Just (circle [ A.cx (f x), A.cy (f y), A.r "0.035", A.fill "#ffffff" ] [])

            1 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.16", A.ry "0.06", A.fill "#dfe8f4" ] [])

            2 ->
                Just
                    (g []
                        [ rect [ A.x (f (x - 0.08)), A.y (f (y - 0.08)), A.width "0.16", A.height "0.14", A.rx "0.02", A.fill (if modBy 2 (h // 8) == 0 then "#e8413a" else "#3fa65e") ] []
                        , rect [ A.x (f (x - 0.015)), A.y (f (y - 0.08)), A.width "0.03", A.height "0.14", A.fill "#ffd23f" ] []
                        , rect [ A.x (f (x - 0.08)), A.y (f (y - 0.025)), A.width "0.16", A.height "0.03", A.fill "#ffd23f" ] []
                        ]
                    )

            _ ->
                Nothing

    else if zone == 8 then
        -- Halloween: candy corn, little bones and wisps of mist.
        case modBy 8 h of
            0 ->
                Just
                    (g []
                        [ Svg.polygon [ A.points (f (x - 0.06) ++ "," ++ f (y + 0.06) ++ " " ++ f (x + 0.06) ++ "," ++ f (y + 0.06) ++ " " ++ f x ++ "," ++ f (y - 0.1)), A.fill "#ff9b3d" ] []
                        , Svg.polygon [ A.points (f (x - 0.06) ++ "," ++ f (y + 0.06) ++ " " ++ f (x + 0.06) ++ "," ++ f (y + 0.06) ++ " " ++ f (x + 0.04) ++ "," ++ f (y + 0.01) ++ " " ++ f (x - 0.04) ++ "," ++ f (y + 0.01)), A.fill "#ffd23f" ] []
                        , Svg.polygon [ A.points (f (x - 0.02) ++ "," ++ f (y - 0.05) ++ " " ++ f (x + 0.02) ++ "," ++ f (y - 0.05) ++ " " ++ f x ++ "," ++ f (y - 0.1)), A.fill "#ffffff" ] []
                        ]
                    )

            1 ->
                Just (Svg.path [ A.d ("M" ++ f (x - 0.1) ++ " " ++ f y ++ " l0.2 0"), A.stroke "#e9e3d6", A.strokeWidth "0.04", A.strokeLinecap "round" ] [])

            2 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.22", A.ry "0.05", A.fill "rgba(220,210,240,0.25)" ] [])

            _ ->
                Nothing


    else if zone == 12 then
        -- The Moon: little craters, pebbles and footprints.
        case modBy 6 h of
            0 ->
                Just
                    (g []
                        [ ellipse [ A.cx (f x), A.cy (f y), A.rx "0.12", A.ry "0.06", A.fill "#9a9eac" ] []
                        , ellipse [ A.cx (f x), A.cy (f (y + 0.012)), A.rx "0.09", A.ry "0.04", A.fill "#a6aab7" ] []
                        ]
                    )

            1 ->
                Just (circle [ A.cx (f x), A.cy (f y), A.r "0.035", A.fill "#8e92a1" ] [])

            2 ->
                Just
                    (g []
                        [ ellipse [ A.cx (f (x - 0.06)), A.cy (f y), A.rx "0.03", A.ry "0.05", A.fill "#a2a6b4" ] []
                        , ellipse [ A.cx (f (x + 0.06)), A.cy (f (y - 0.08)), A.rx "0.03", A.ry "0.05", A.fill "#a2a6b4" ] []
                        ]
                    )

            _ ->
                Nothing

    else if zone == 11 then
        -- Crimson Forest: fallen leaves and tiny toadstools.
        case modBy 6 h of
            0 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.07", A.ry "0.04", A.fill "#e8573a", A.transform ("rotate(" ++ String.fromInt (modBy 180 h) ++ " " ++ f x ++ " " ++ f y ++ ")") ] [])

            1 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.06", A.ry "0.035", A.fill "#f2a03d", A.transform ("rotate(" ++ String.fromInt (modBy 180 (h // 3)) ++ " " ++ f x ++ " " ++ f y ++ ")") ] [])

            2 ->
                Just (g [] [ rect [ A.x (f (x - 0.015)), A.y (f y), A.width "0.03", A.height "0.06", A.fill "#f4ead8" ] [], ellipse [ A.cx (f x), A.cy (f y), A.rx "0.05", A.ry "0.03", A.fill "#d8323f" ] [] ])

            _ ->
                Nothing

    else if zone == 9 then
        -- Beach: shells, starfish and footprints.
        case modBy 8 h of
            0 ->
                Just (Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y - 0.09) ++ " l0.03 0.06 l0.07 0 l-0.05 0.04 l0.02 0.07 l-0.07 -0.04 l-0.07 0.04 l0.02 -0.07 l-0.05 -0.04 l0.07 0 z"), A.fill "#ff8a5b", A.strokeLinejoin "round" ] [])

            1 ->
                Just (g [] [ ellipse [ A.cx (f x), A.cy (f y), A.rx "0.07", A.ry "0.055", A.fill "#fff1e6" ] [], Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y + 0.05) ++ " l-0.04 -0.08 m0.04 0.08 l0 -0.09 m0 0.09 l0.04 -0.08"), A.stroke "#e8c8b0", A.strokeWidth "0.015" ] [] ])

            2 ->
                Just (g [] [ ellipse [ A.cx (f x), A.cy (f y), A.rx "0.035", A.ry "0.05", A.fill "#e6c98a" ] [], ellipse [ A.cx (f (x + 0.09)), A.cy (f (y - 0.08)), A.rx "0.035", A.ry "0.05", A.fill "#e6c98a" ] [] ])

            _ ->
                Nothing

    else if zone == 6 then
        -- Sakura: fallen petals and the odd pebble.
        case modBy 5 h of
            0 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.05", A.ry "0.03", A.fill "#ffc2d6", A.transform ("rotate(" ++ String.fromInt (modBy 180 h) ++ " " ++ f x ++ " " ++ f y ++ ")") ] [])

            1 ->
                Just (g [] [ ellipse [ A.cx (f x), A.cy (f y), A.rx "0.05", A.ry "0.03", A.fill "#ffd6e4" ] [], ellipse [ A.cx (f (x + 0.12)), A.cy (f (y + 0.05)), A.rx "0.04", A.ry "0.025", A.fill "#ffb3cb" ] [] ])

            2 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.07", A.ry "0.045", A.fill "#b9b2a6" ] [])

            _ ->
                Nothing

    else if zone == 5 then
        -- Rainbow: twinkling stars and tiny toadstools.
        case modBy 6 h of
            0 ->
                Just (Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y - 0.09) ++ " q0.02 0.07 0.09 0.09 q-0.07 0.02 -0.09 0.09 q-0.02 -0.07 -0.09 -0.09 q0.07 -0.02 0.09 -0.09 Z"), A.fill (rainbowAt h) ] [])

            1 ->
                Just
                    (g []
                        [ rect [ A.x (f (x - 0.025)), A.y (f y), A.width "0.05", A.height "0.1", A.rx "0.02", A.fill "#fff8ee" ] []
                        , ellipse [ A.cx (f x), A.cy (f y), A.rx "0.08", A.ry "0.05", A.fill "#ff7eb6" ] []
                        , circle [ A.cx (f (x - 0.03)), A.cy (f (y - 0.01)), A.r "0.012", A.fill "#ffffff" ] []
                        , circle [ A.cx (f (x + 0.03)), A.cy (f (y - 0.015)), A.r "0.012", A.fill "#ffffff" ] []
                        ]
                    )

            _ ->
                Nothing

    else if zone == 4 then
        -- Volcano: glowing cracks and the odd puff of steam.
        case modBy 7 h of
            0 ->
                Just (Svg.path [ A.d ("M" ++ f x ++ " " ++ f y ++ " l0.12 0.06 l0.06 0.12 l0.14 0.02"), A.stroke "#ff8a3d", A.strokeWidth "0.04", A.fill "none", A.strokeLinecap "round" ] [])

            1 ->
                Just (g [] [ ellipse [ A.cx (f x), A.cy (f (y + 0.08)), A.rx "0.1", A.ry "0.05", A.fill "#2e2628" ] [], circle [ A.cx (f x), A.cy (f (y - 0.06)), A.r "0.06", A.fill "rgba(255,255,255,0.3)" ] [], circle [ A.cx (f (x + 0.05)), A.cy (f (y - 0.16)), A.r "0.045", A.fill "rgba(255,255,255,0.18)" ] [] ])

            2 ->
                Just (ellipse [ A.cx (f x), A.cy (f y), A.rx "0.09", A.ry "0.055", A.fill "#4a3c38" ] [])

            _ ->
                Nothing

    else if zone == 3 then
        -- Night: fireflies.
        case modBy 10 h of
            0 ->
                Just (g [] [ circle [ A.cx (f x), A.cy (f y), A.r "0.1", A.fill "rgba(255,240,140,0.25)" ] [], circle [ A.cx (f x), A.cy (f y), A.r "0.035", A.fill "#fff6b0" ] [] ])

            _ ->
                Nothing

    else
    case modBy 9 h of
        0 ->
            Just (g [] [ circle [ A.cx (f x), A.cy (f y), A.r "0.07", A.fill "#fff7e6" ] [], circle [ A.cx (f x), A.cy (f y), A.r "0.03", A.fill "#ffb84d" ] [] ])

        1 ->
            Just (g [] [ circle [ A.cx (f x), A.cy (f y), A.r "0.07", A.fill "#ff9fb2" ] [], circle [ A.cx (f x), A.cy (f y), A.r "0.03", A.fill "#fff2a8" ] [] ])

        2 ->
            Just (Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y + 0.1) ++ " l0.05 -0.16 l0.05 0.16 l0.05 -0.12 l0.04 0.12"), A.stroke "#7dbb4e", A.strokeWidth "0.035", A.fill "none", A.strokeLinecap "round" ] [])

        _ ->
            Nothing


pad : Int -> Float -> Int -> Svg msg
pad zone y c =
    let
        cx =
            toFloat c + 0.5
    in
    if zone == 7 then
        -- A round slab of ice.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.56)), A.rx "0.42", A.ry "0.34", A.fill "#a9d4ec" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.42", A.ry "0.34", A.fill "#eef8ff" ] []
            , ellipse [ A.cx (f (cx - 0.12)), A.cy (f (y + 0.42)), A.rx "0.14", A.ry "0.06", A.fill "#ffffff" ] []
            ]

    else if zone == 8 then
        -- A floating pumpkin to hop on.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.6)), A.rx "0.4", A.ry "0.3", A.fill "#c45f1c" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.52)), A.rx "0.4", A.ry "0.3", A.fill "#ff8a2b" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.52)), A.rx "0.14", A.ry "0.3", A.fill "none", A.stroke "#d96a1e", A.strokeWidth "0.04" ] []
            , rect [ A.x (f (cx - 0.04)), A.y (f (y + 0.16)), A.width "0.08", A.height "0.12", A.rx "0.02", A.fill "#5a7a2e" ] []
            ]


    else if zone == 13 then
        -- A floating frosted cookie with sprinkles.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.58)), A.rx "0.42", A.ry "0.32", A.fill "#c98a4a" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.42", A.ry "0.32", A.fill "#e8b273" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.48)), A.rx "0.32", A.ry "0.23", A.fill "#ff9cc8" ] []
            , rect [ A.x (f (cx - 0.15)), A.y (f (y + 0.4)), A.width "0.08", A.height "0.03", A.fill "#ffd23f" ] []
            , rect [ A.x (f (cx + 0.06)), A.y (f (y + 0.46)), A.width "0.08", A.height "0.03", A.fill "#4fc3f7" ] []
            , rect [ A.x (f (cx - 0.04)), A.y (f (y + 0.56)), A.width "0.08", A.height "0.03", A.fill "#7ed957" ] []
            ]

    else if zone == World.campground then
        backpack cx y c

    else if zone == World.farm then
        duck cx y c

    else if zone == World.pirate then
        floatingBarrel cx y

    else if zone == World.graveyard then
        -- An old mossy stepping stone.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.58)), A.rx "0.4", A.ry "0.3", A.fill "#6f6b63" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.4", A.ry "0.3", A.fill "#9c978c" ] []
            , ellipse [ A.cx (f (cx + 0.12)), A.cy (f (y + 0.42)), A.rx "0.16", A.ry "0.09", A.fill "#7f9466" ] []
            , ellipse [ A.cx (f (cx - 0.14)), A.cy (f (y + 0.56)), A.rx "0.08", A.ry "0.04", A.fill "#86827a" ] []
            ]

    else if zone == World.candy then
        -- A floating round of strawberry shortcake.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.6)), A.rx "0.42", A.ry "0.3", A.fill "#d9a35f" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.56)), A.rx "0.42", A.ry "0.3", A.fill "#f2cf94" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.4", A.ry "0.27", A.fill "#fffaf2" ] []
            , ellipse [ A.cx (f (cx + 0.02)), A.cy (f (y + 0.5)), A.rx "0.13", A.ry "0.1", A.fill "#e8384f" ] []
            , ellipse [ A.cx (f (cx - 0.02)), A.cy (f (y + 0.47)), A.rx "0.04", A.ry "0.025", A.fill "rgba(255,255,255,0.6)" ] []
            , Svg.path [ A.d ("M" ++ f (cx - 0.04) ++ " " ++ f (y + 0.41) ++ " l0.06 0.02 l0.05 -0.03"), A.stroke "#4f9e3a", A.strokeWidth "0.035", A.fill "none", A.strokeLinecap "round" ] []
            ]

    else if zone == 14 then
        -- A big floating star.
        g []
            [ star cx (y + 0.56) 0.42 "#c4302a"
            , star cx (y + 0.5) 0.42 "#e8413a"
            , star cx (y + 0.5) 0.2 "#ffffff"
            ]

    else if zone == 12 then
        -- A little ringed planet to hop on.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.44", A.ry "0.1", A.fill "#f2c46b", A.transform ("rotate(-12 " ++ f cx ++ " " ++ f (y + 0.5) ++ ")") ] []
            , circle [ A.cx (f cx), A.cy (f (y + 0.5)), A.r "0.28", A.fill "#e07a5f" ] []
            , Svg.path [ A.d ("M" ++ f (cx - 0.26) ++ " " ++ f (y + 0.44) ++ " q0.26 0.08 0.52 0"), A.stroke "#c4614a", A.strokeWidth "0.05", A.fill "none" ] []
            , circle [ A.cx (f (cx - 0.09)), A.cy (f (y + 0.38)), A.r "0.06", A.fill "rgba(255,255,255,0.35)" ] []
            , Svg.path [ A.d ("M" ++ f (cx - 0.43) ++ " " ++ f (y + 0.6) ++ " Q" ++ f cx ++ " " ++ f (y + 0.72) ++ " " ++ f (cx + 0.43) ++ " " ++ f (y + 0.42)), A.stroke "#f2c46b", A.strokeWidth "0.07", A.fill "none", A.strokeLinecap "round" ] []
            ]

    else if zone == 11 then
        -- A giant fallen maple leaf, floating.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.58)), A.rx "0.42", A.ry "0.32", A.fill "rgba(0,0,0,0.15)" ] []
            , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (y + 0.18) ++ " l0.12 0.18 l0.26 -0.06 l-0.06 0.22 l0.12 0.12 l-0.2 0.06 l0.02 0.18 l-0.26 -0.1 l-0.26 0.1 l0.02 -0.18 l-0.2 -0.06 l0.12 -0.12 l-0.06 -0.22 l0.26 0.06 z"), A.fill "#d8323f", A.strokeLinejoin "round" ] []
            , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (y + 0.3) ++ " l0 0.46 m0 -0.2 l-0.16 -0.12 m0.16 0.12 l0.16 -0.12"), A.stroke "#a3222d", A.strokeWidth "0.025", A.fill "none" ] []
            ]

    else if zone == 9 then
        -- A big floating swim ring to stand on.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.58)), A.rx "0.42", A.ry "0.33", A.fill "rgba(0,0,0,0.14)" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.42", A.ry "0.33", A.fill "#ff8fc8" ] []
            , Svg.path [ A.d ("M" ++ f (cx - 0.36) ++ " " ++ f (y + 0.42) ++ " q0.15 -0.22 0.36 -0.24 M" ++ f (cx + 0.36) ++ " " ++ f (y + 0.58) ++ " q-0.15 0.22 -0.36 0.24"), A.stroke "#ffffff", A.strokeWidth "0.1", A.fill "none", A.strokeLinecap "round" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.18", A.ry "0.12", A.fill "#2fb5c9" ] []
            ]

    else if zone == 6 then
        -- A lotus pad with a pink bloom.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.56)), A.rx "0.42", A.ry "0.34", A.fill "#3f9a5c" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.42", A.ry "0.34", A.fill "#62bf74" ] []
            , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (y + 0.5) ++ " l0.4 -0.12 l0 0.14 z"), A.fill "#5fc3cf" ] []
            , ellipse [ A.cx (f (cx - 0.08)), A.cy (f (y + 0.42)), A.rx "0.07", A.ry "0.12", A.fill "#ff9cc0", A.transform ("rotate(-25 " ++ f (cx - 0.08) ++ " " ++ f (y + 0.42) ++ ")") ] []
            , ellipse [ A.cx (f (cx + 0.08)), A.cy (f (y + 0.42)), A.rx "0.07", A.ry "0.12", A.fill "#ff9cc0", A.transform ("rotate(25 " ++ f (cx + 0.08) ++ " " ++ f (y + 0.42) ++ ")") ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.38)), A.rx "0.07", A.ry "0.14", A.fill "#ffc2d8" ] []
            , circle [ A.cx (f cx), A.cy (f (y + 0.46)), A.r "0.05", A.fill "#ffe27a" ] []
            ]

    else if zone == 5 then
        -- A pink water-lily.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.56)), A.rx "0.42", A.ry "0.34", A.fill "#e58fcf" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.42", A.ry "0.34", A.fill "#ffb8e6" ] []
            , circle [ A.cx (f cx), A.cy (f (y + 0.47)), A.r "0.1", A.fill "#fff6a8" ] []
            ]

    else if zone == 4 then
        -- A cool basalt stepping stone with a warm rim.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (y + 0.58)), A.rx "0.43", A.ry "0.34", A.fill "#ffb347", A.opacity "0.6" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.55)), A.rx "0.4", A.ry "0.32", A.fill "#2f2729" ] []
            , ellipse [ A.cx (f cx), A.cy (f (y + 0.49)), A.rx "0.38", A.ry "0.28", A.fill "#4a3f40" ] []
            , ellipse [ A.cx (f (cx - 0.12)), A.cy (f (y + 0.42)), A.rx "0.12", A.ry "0.06", A.fill "rgba(255,255,255,0.12)" ] []
            ]

    else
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
                            { at = toFloat i * 2.7 + toFloat (modBy 7 r.look), len = 0.6, look = 0, sinks = False }

                        x =
                            World.moverX { r | speed = r.speed * 0.6 } t m
                    in
                    rect [ A.x (f x), A.y (f (y + 0.3 + toFloat (modBy 3 (i + r.look)) * 0.18)), A.width "0.55", A.height "0.05", A.rx "0.025", A.fill (palette (r.zone)).streak, A.opacity "0.8" ] []
                )
                (List.range 0 7)
                ++ (if r.zone == 12 then
                        List.map
                            (\i ->
                                let
                                    h =
                                        World.hash (r.look + 505 + i) r.y

                                    sx =
                                        toFloat (modBy 1300 h) / 100 - 1

                                    sy =
                                        y + 0.12 + toFloat (modBy 76 (h // 1300)) / 100

                                    tw =
                                        0.45 + 0.55 * abs (sin (t * 2 + toFloat i))
                                in
                                circle [ A.cx (f sx), A.cy (f sy), A.r (if modBy 3 i == 0 then "0.035" else "0.022"), A.fill "#ffffff", A.opacity (f tw) ] []
                            )
                            (List.range 0 9)

                    else
                        []
                   )
                ++ (if r.zone == 4 then
                        List.map (lavaBubble t r y) (List.range 0 3)

                    else
                        []
                   )
                ++ (if r.zone == 6 then
                        List.map (koi t r y) (List.range 0 2)

                    else
                        []
                   )
            )


{-| Koi drifting under the surface (sakura rivers): orange and white, with
a lazy wiggle.
-}
koi : Float -> Row -> Float -> Int -> Svg msg
koi t r y i =
    let
        m =
            { at = toFloat i * 7.3 + toFloat (modBy 11 r.look), len = 0.5, look = 0, sinks = False }

        x =
            World.moverX { r | speed = r.speed * 0.4 } t m

        right =
            r.dir > 0

        cy =
            y + 0.62 + toFloat (modBy 2 (i + r.look)) * -0.3

        wiggle =
            sin (t * 6 + toFloat i) * 12

        ( body, spot ) =
            if modBy 2 (i + r.look) == 0 then
                ( "#ff8a3d", "#ffffff" )

            else
                ( "#ffffff", "#ff6b3d" )

        tailX =
            if right then
                x

            else
                x + 0.5
    in
    g [ A.opacity "0.75", A.transform ("rotate(" ++ String.fromFloat wiggle ++ " " ++ f (x + 0.25) ++ " " ++ f cy ++ ")") ]
        [ Svg.path [ A.d ("M" ++ f tailX ++ " " ++ f cy ++ " l" ++ f (if right then -0.12 else 0.12) ++ " -0.08 l0 0.16 z"), A.fill body ] []
        , ellipse [ A.cx (f (x + 0.25)), A.cy (f cy), A.rx "0.22", A.ry "0.08", A.fill body ] []
        , ellipse [ A.cx (f (x + 0.28)), A.cy (f (cy - 0.02)), A.rx "0.07", A.ry "0.04", A.fill spot ] []
        ]



-- THINGS WITH HEIGHT


layer : Float -> Set ( Int, Int ) -> Row -> List Pip -> List Fx -> List (Svg msg)
layer t taken r pips fx =
    let
        y =
            toFloat -r.y

        zone =
            r.zone

        -- Birthday cars stop short of any hopper in their lane.
        carX m =
            let
                x0 =
                    World.moverX r t m
            in
            if zone == World.birthday then
                List.foldl
                    (\p x ->
                        if r.dir > 0 && x < p.x + 0.4 && x + m.len > p.x - 0.1 then
                            p.x - 0.1 - m.len

                        else if r.dir < 0 && x + m.len > p.x + 0.6 && x < p.x + 1.1 then
                            p.x + 1.1

                        else
                            x
                    )
                    x0
                    pips

            else
                x0

        movers =
            case r.kind of
                Road ->
                    List.map (\m -> vehicle r (carX m) y m) r.movers
                        ++ (if zone == 3 || zone == 8 then
                                List.map (\m -> headlight r (World.moverX r t m) y m) (List.filter (\m -> not (unlit m.look)) r.movers)

                            else
                                []
                           )

                River ->
                    List.map (\m -> floater zone ((r.zone == 10)) (r.dir > 0) t (World.moverX r t m) y m) r.movers

                Rail ->
                    [ case World.trainX r t of
                        Just x ->
                            if zone == 6 then
                                bulletTrain x y r.dir

                            else if zone == World.candy then
                                popsicleTrain x y r.dir

                            else
                                train x y r.dir

                        Nothing ->
                            g [] []
                    ]

                Grass ->
                    [ lazy2 trees r.look r ]
                        ++ (if World.birthdaySign r then
                                [ birthdaySign t y ]

                            else
                                []
                           )
                        ++ (if zone == 14 && modBy 4 r.y == 2 then
                                [ firework t r y ]

                            else
                                []
                           )

        coins =
            r.coins
                |> List.filter (\c -> not (Set.member ( c, r.y ) taken))
                |> List.map
                    (if World.rainbowCoin r then
                        rainbowCoin t y

                     else if World.purpleCoin r then
                        purpleCoin t y

                     else
                        coin t y
                    )
    in
    coins ++ movers ++ List.map (effect y) fx ++ List.map pip pips


coin : Float -> Float -> Int -> Svg msg
coin t y c =
    let
        cx =
            toFloat c + 0.5

        bob =
            sin (t * 3 + toFloat c) * 0.06

        cy =
            y + 0.32 + bob

        squish =
            0.55 + 0.45 * abs (cos (t * 2 + toFloat c))
    in
    g []
        [ ellipse [ A.cx (f cx), A.cy (f (y + 0.72)), A.rx "0.18", A.ry "0.07", A.fill "rgba(0,0,0,0.18)" ] []
        , ellipse [ A.cx (f cx), A.cy (f (cy + 0.03)), A.rx (f (0.22 * squish)), A.ry "0.22", A.fill "#e6a817" ] []
        , ellipse [ A.cx (f cx), A.cy (f cy), A.rx (f (0.22 * squish)), A.ry "0.22", A.fill "#ffd23f" ] []
        , ellipse [ A.cx (f cx), A.cy (f cy), A.rx (f (0.12 * squish)), A.ry "0.12", A.fill "none", A.stroke "#f0b81f", A.strokeWidth "0.04" ] []
        , ellipse [ A.cx (f (cx - 0.07 * squish)), A.cy (f (cy - 0.08)), A.rx (f (0.04 * squish)), A.ry "0.06", A.fill "rgba(255,255,255,0.7)" ] []
        ]


{-| The rare metallic purple coin (worth 5): bigger, shinier, with a
twinkle that catches the light now and then.
-}
purpleCoin : Float -> Float -> Int -> Svg msg
purpleCoin t y c =
    let
        cx =
            toFloat c + 0.5

        bob =
            sin (t * 3 + toFloat c) * 0.07

        cy =
            y + 0.3 + bob

        squish =
            0.55 + 0.45 * abs (cos (t * 2 + toFloat c))

        tw =
            max 0 (sin (t * 2.6 + toFloat c * 1.7)) ^ 6

        twinkle sx sy s =
            Svg.path [ A.d ("M" ++ f sx ++ " " ++ f (sy - s) ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f (sx + s) ++ " " ++ f sy ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f sx ++ " " ++ f (sy + s) ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f (sx - s) ++ " " ++ f sy ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f sx ++ " " ++ f (sy - s) ++ "Z"), A.fill "#ffffff" ] []
    in
    g [ A.class "purple-coin" ]
        [ ellipse [ A.cx (f cx), A.cy (f (y + 0.74)), A.rx "0.21", A.ry "0.08", A.fill "rgba(0,0,0,0.2)" ] []
        , ellipse [ A.cx (f cx), A.cy (f (cy + 0.035)), A.rx (f (0.26 * squish)), A.ry "0.26", A.fill "#5b2a99" ] []
        , ellipse [ A.cx (f cx), A.cy (f cy), A.rx (f (0.26 * squish)), A.ry "0.26", A.fill "#9b5cf0" ] []
        , ellipse [ A.cx (f cx), A.cy (f (cy + 0.06)), A.rx (f (0.24 * squish)), A.ry "0.17", A.fill "#7a3fd1", A.opacity "0.55" ] []
        , ellipse [ A.cx (f cx), A.cy (f cy), A.rx (f (0.15 * squish)), A.ry "0.15", A.fill "none", A.stroke "#d9c2ff", A.strokeWidth "0.04" ] []
        , Svg.text_ [ A.x (f cx), A.y (f (cy + 0.075)), A.textAnchor "middle", A.class "coin-five", A.transform ("translate(" ++ f cx ++ " 0) scale(" ++ f squish ++ " 1) translate(" ++ f -cx ++ " 0)") ] [ Svg.text "5" ]
        , ellipse [ A.cx (f (cx - 0.09 * squish)), A.cy (f (cy - 0.1)), A.rx (f (0.05 * squish)), A.ry "0.075", A.fill "rgba(255,255,255,0.8)" ] []
        , g [ A.opacity (f tw) ] [ twinkle (cx + 0.17 * squish) (cy - 0.18) (0.07 + tw * 0.05) ]
        ]


{-| The super-rare rainbow diamond coin (worth 20): a shimmering
rainbow rim around a sparkling diamond, floating a bit higher with a glow.
-}
rainbowCoin : Float -> Float -> Int -> Svg msg
rainbowCoin t y c =
    let
        cx =
            toFloat c + 0.5

        bob =
            sin (t * 3.4 + toFloat c) * 0.08

        cy =
            y + 0.26 + bob

        squish =
            0.6 + 0.4 * abs (cos (t * 1.6 + toFloat c))

        spin =
            t * 120

        glow =
            0.35 + 0.2 * sin (t * 5)

        tw k =
            max 0 (sin (t * 3.1 + k)) ^ 6

        sparkle sx sy s =
            Svg.path [ A.d ("M" ++ f sx ++ " " ++ f (sy - s) ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f (sx + s) ++ " " ++ f sy ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f sx ++ " " ++ f (sy + s) ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f (sx - s) ++ " " ++ f sy ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f sx ++ " " ++ f (sy - s) ++ "Z"), A.fill "#ffffff" ] []

        w =
            0.13 * squish

        gem =
            -- A cut diamond: table on top, point below.
            [ Svg.path [ A.d ("M" ++ f (cx - w) ++ " " ++ f (cy - 0.03) ++ " L" ++ f (cx - w * 0.55) ++ " " ++ f (cy - 0.11) ++ " L" ++ f (cx + w * 0.55) ++ " " ++ f (cy - 0.11) ++ " L" ++ f (cx + w) ++ " " ++ f (cy - 0.03) ++ " L" ++ f cx ++ " " ++ f (cy + 0.13) ++ "Z"), A.fill "#bff4ff", A.stroke "#ffffff", A.strokeWidth "0.015" ] []
            , Svg.path [ A.d ("M" ++ f (cx - w) ++ " " ++ f (cy - 0.03) ++ " L" ++ f (cx + w) ++ " " ++ f (cy - 0.03) ++ " L" ++ f cx ++ " " ++ f (cy + 0.13) ++ "Z"), A.fill "#7fd8f5" ] []
            , Svg.path [ A.d ("M" ++ f (cx - w * 0.3) ++ " " ++ f (cy - 0.03) ++ " L" ++ f cx ++ " " ++ f (cy + 0.13) ++ " L" ++ f (cx + w * 0.3) ++ " " ++ f (cy - 0.03) ++ "Z"), A.fill "#e6fbff" ] []
            ]
    in
    g [ A.class "rainbow-coin" ]
        ([ Svg.defs []
            [ Svg.linearGradient [ A.id "rainbow-coin-rim", A.gradientTransform ("rotate(" ++ f spin ++ " 0.5 0.5)") ]
                [ Svg.stop [ A.offset "0", A.stopColor "#ff5e7e" ] []
                , Svg.stop [ A.offset "0.2", A.stopColor "#ffb648" ] []
                , Svg.stop [ A.offset "0.4", A.stopColor "#ffe95c" ] []
                , Svg.stop [ A.offset "0.6", A.stopColor "#5fe08f" ] []
                , Svg.stop [ A.offset "0.8", A.stopColor "#4fb6ff" ] []
                , Svg.stop [ A.offset "1", A.stopColor "#b77bff" ] []
                ]
            ]
         , ellipse [ A.cx (f cx), A.cy (f (y + 0.76)), A.rx "0.22", A.ry "0.08", A.fill "rgba(0,0,0,0.2)" ] []
         , circle [ A.cx (f cx), A.cy (f cy), A.r "0.42", A.fill "#fff6c2", A.opacity (f glow) ] []
         , ellipse [ A.cx (f cx), A.cy (f (cy + 0.035)), A.rx (f (0.28 * squish)), A.ry "0.28", A.fill "#6a4bb0" ] []
         , ellipse [ A.cx (f cx), A.cy (f cy), A.rx (f (0.28 * squish)), A.ry "0.28", A.fill "url(#rainbow-coin-rim)" ] []
         , ellipse [ A.cx (f cx), A.cy (f cy), A.rx (f (0.19 * squish)), A.ry "0.19", A.fill "#ffffff" ] []
         ]
            ++ gem
            ++ [ ellipse [ A.cx (f (cx - 0.12 * squish)), A.cy (f (cy - 0.14)), A.rx (f (0.04 * squish)), A.ry "0.06", A.fill "rgba(255,255,255,0.85)" ] []
               , g [ A.opacity (f (tw 0)) ] [ sparkle (cx + 0.24 * squish) (cy - 0.22) 0.09 ]
               , g [ A.opacity (f (tw 2.1)) ] [ sparkle (cx - 0.3 * squish) (cy + 0.05) 0.07 ]
               , g [ A.opacity (f (tw 4.2)) ] [ sparkle (cx + 0.05) (cy - 0.38) 0.06 ]
               ]
        )


{-| At night, cars light the road ahead of them.
-}
headlight : Row -> Float -> Float -> World.Mover -> Svg msg
headlight r x y m =
    let
        front =
            if r.dir > 0 then
                x + m.len

            else
                x

        reach =
            r.dir * 1.6
    in
    Svg.path
        [ A.d ("M" ++ f front ++ " " ++ f (y + 0.22) ++ " L" ++ f (front + reach) ++ " " ++ f (y + 0.02) ++ " L" ++ f (front + reach) ++ " " ++ f (y + 0.86) ++ " L" ++ f front ++ " " ++ f (y + 0.6) ++ " Z")
        , A.fill "rgba(255,236,160,0.22)"
        ]
        []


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
    if (r.zone == 10) then
        g []
            (List.map (\( c, h ) -> tower (r.zone) (c < 0 || c >= World.cols) (toFloat c) y h) border
                ++ List.map (\( c, h ) -> tower (r.zone) False (toFloat c) y h) playable
            )

    else
        g [] (List.map (\( c, h ) -> tree (r.zone) (toFloat c) y h) (border ++ playable))


{-| A little skyscraper, the city's answer to a tree. Ones beside the
road (tall) can soar; ones you hop around stay short enough that a hopper
behind them still shows.
-}
tower : Int -> Bool -> Float -> Float -> Int -> Svg msg
tower zone tall x y h =
    if zone == 10 then
        cityProp tall x y h

    else if zone == 6 then
        pagoda tall x y h

    else
        building zone tall x y h


{-| A little pagoda: stacked red-and-white storeys under dark swept roofs,
with a spire. The ones beside the road get more storeys.
-}
pagoda : Bool -> Float -> Float -> Int -> Svg msg
pagoda tall x y h =
    let
        storeys =
            if tall then
                3 + modBy 3 (h // 16)

            else
                2

        cx =
            x + 0.5

        base =
            y + 0.84

        storey k =
            let
                w =
                    0.62 - toFloat k * 0.1

                top =
                    base - 0.3 - toFloat k * 0.3

                roofW =
                    w + 0.36
            in
            g []
                [ rect [ A.x (f (cx - w / 2)), A.y (f top), A.width (f w), A.height "0.3", A.fill "#f6efe2" ] []
                , rect [ A.x (f (cx - w / 2 + 0.05)), A.y (f top), A.width "0.06", A.height "0.3", A.fill "#d9483b" ] []
                , rect [ A.x (f (cx + w / 2 - 0.11)), A.y (f top), A.width "0.06", A.height "0.3", A.fill "#d9483b" ] []
                , rect [ A.x (f (cx - 0.06)), A.y (f (top + 0.08)), A.width "0.12", A.height "0.16", A.rx "0.02", A.fill "#4a3a3a" ] []
                , Svg.path
                    [ A.d
                        ("M" ++ f (cx - roofW / 2) ++ " " ++ f (top + 0.02)
                            ++ " Q" ++ f (cx - w / 2) ++ " " ++ f (top - 0.02) ++ " " ++ f (cx - w / 2 + 0.04) ++ " " ++ f (top - 0.12)
                            ++ " L" ++ f (cx + w / 2 - 0.04) ++ " " ++ f (top - 0.12)
                            ++ " Q" ++ f (cx + w / 2) ++ " " ++ f (top - 0.02) ++ " " ++ f (cx + roofW / 2) ++ " " ++ f (top + 0.02)
                            ++ " Z"
                        )
                    , A.fill "#3d3a48"
                    ]
                    []
                ]

        spireTop =
            base - 0.3 - toFloat storeys * 0.3 - 0.1
    in
    g []
        ([ ellipse [ A.cx (f (x + 0.56)), A.cy (f (y + 0.84)), A.rx "0.46", A.ry "0.14", A.fill "rgba(30,40,60,0.22)" ] []
         , rect [ A.x (f (cx - 0.38)), A.y (f (base - 0.06)), A.width "0.76", A.height "0.08", A.rx "0.02", A.fill "#b9ab95" ] []
         ]
            ++ List.map storey (List.range 0 (storeys - 1))
            ++ [ rect [ A.x (f (cx - 0.02)), A.y (f (spireTop - 0.22)), A.width "0.04", A.height "0.3", A.fill "#c9a043" ] []
               , circle [ A.cx (f cx), A.cy (f (spireTop - 0.24)), A.r "0.04", A.fill "#ffd23f" ] []
               ]
        )


building : Int -> Bool -> Float -> Float -> Int -> Svg msg
building zone tall x y h =
    let
        looks =
            case zone of
                1 ->
                    [ ( "#9ec3e6", "#7aa3cc" ), ( "#c9b6e4", "#a993cc" ), ( "#e6e1d6", "#c8c1b2" ), ( "#f2b8a2", "#d9967e" ) ]

                2 ->
                    [ ( "#ecc993", "#cfa56b" ), ( "#e19a72", "#c27954" ), ( "#f1dcb4", "#d7bd8d" ), ( "#9cc7c4", "#79a7a3" ) ]

                5 ->
                    [ ( "#ffb8d9", "#f08fbd" ), ( "#b8e6ff", "#8fcff2" ), ( "#fff1a8", "#f2d675" ), ( "#c9f2c7", "#9ed99b" ) ]

                7 ->
                    [ ( "#e8584a", "#c4402f" ), ( "#3fa65e", "#2e8048" ), ( "#c98a55", "#a86c3c" ), ( "#f4ede2", "#d9cfbf" ) ]

                8 ->
                    [ ( "#5b4a72", "#463858" ), ( "#3f3a4c", "#2f2b3a" ), ( "#6b4f3f", "#523c30" ), ( "#4f5b4a", "#3c4638" ) ]

                4 ->
                    [ ( "#5c4f52", "#463b3e" ), ( "#7a4b3e", "#5e392f" ), ( "#4f4a4f", "#3c373c" ), ( "#8a5a45", "#6b4535" ) ]

                3 ->
                    [ ( "#56607c", "#434b63" ), ( "#5d5378", "#484062" ), ( "#3f5a6e", "#314757" ), ( "#66606a", "#4f4a54" ) ]

                _ ->
                    [ ( "#8fbde6", "#6b9ccb" ), ( "#f4c3a1", "#dba17c" ), ( "#c8b5e6", "#a891cc" ), ( "#e8e4da", "#c9c2b3" ) ]

        ( top, side ) =
            List.drop (modBy 4 (h // 8)) looks |> List.head |> Maybe.withDefault ( "#8fbde6", "#6b9ccb" )

        floors =
            if tall then
                4 + modBy 6 (h // 32)

            else
                4 + modBy 2 (h // 32)

        hgt =
            0.16 + toFloat floors * 0.2

        base =
            y + 0.84

        left =
            x + 0.08

        roofY =
            base - hgt

        night =
            zone == 3 || zone == 4 || zone == 8

        window fl col =
            let
                lit =
                    modBy 3 (World.hash h (fl * 7 + col)) == 0

                fill =
                    if night && lit then
                        "#ffd86b"

                    else if night then
                        "#2a3142"

                    else if lit then
                        "#eaf6ff"

                    else
                        "#4d6a8a"
            in
            rect [ A.x (f (left + 0.1 + toFloat col * 0.24)), A.y (f (roofY + 0.22 + toFloat fl * 0.2)), A.width "0.16", A.height "0.11", A.rx "0.02", A.fill fill ] []

        windows =
            List.concatMap (\fl -> List.map (window fl) [ 0, 1, 2 ]) (List.range 0 (floors - 2))

        extra =
            if tall && modBy 3 h == 0 then
                [ rect [ A.x (f (left + 0.4)), A.y (f (roofY - 0.5)), A.width "0.04", A.height "0.42", A.fill "#8a8f9c" ] []
                , circle [ A.cx (f (left + 0.42)), A.cy (f (roofY - 0.52)), A.r "0.05", A.fill "#ff5a5a" ] []
                ]

            else if modBy 3 h == 1 then
                [ rect [ A.x (f (left + 0.5)), A.y (f (roofY - 0.14)), A.width "0.2", A.height "0.14", A.rx "0.02", A.fill side ] []
                , rect [ A.x (f (left + 0.5)), A.y (f (roofY - 0.18)), A.width "0.2", A.height "0.08", A.rx "0.02", A.fill top ] []
                ]

            else
                []

        snowCap =
            if zone == 1 || zone == 7 then
                [ rect [ A.x (f (left - 0.02)), A.y (f (roofY - 0.06)), A.width "0.88", A.height "0.12", A.rx "0.06", A.fill "#ffffff" ] [] ]

            else
                []
    in
    g []
        ([ ellipse [ A.cx (f (x + 0.56)), A.cy (f (y + 0.84)), A.rx "0.46", A.ry "0.14", A.fill "rgba(30,40,60,0.22)" ] []
         , rect [ A.x (f left), A.y (f roofY), A.width "0.84", A.height (f hgt), A.rx "0.04", A.fill side ] []
         , rect [ A.x (f left), A.y (f (roofY - 0.04)), A.width "0.84", A.height "0.22", A.rx "0.04", A.fill top ] []
         , rect [ A.x (f (left + 0.06)), A.y (f roofY), A.width "0.72", A.height "0.04", A.fill "rgba(255,255,255,0.28)" ] []
         ]
            ++ windows
            ++ [ rect [ A.x (f (left + 0.32)), A.y (f (base - 0.2)), A.width "0.2", A.height "0.2", A.rx "0.03", A.fill (if night then "#ffd86b" else "#3b4a5e") ] [] ]
            ++ extra
            ++ snowCap
        )


tree : Int -> Float -> Float -> Int -> Svg msg
tree zone x y h =
    case zone of
        1 ->
            pine x y h

        2 ->
            cactus x y h

        4 ->
            if modBy 3 (h // 7) == 0 then
                volcanoProp x y h

            else
                rock x y h

        5 ->
            whimsy x y h

        6 ->
            sakura x y h

        7 ->
            northPole x y h

        8 ->
            spooky x y h

        9 ->
            beach x y h

        11 ->
            crimson x y h

        12 ->
            moon x y h

        13 ->
            cake x y h

        15 ->
            candyCane x y h

        16 ->
            graveyard x y h

        17 ->
            camp x y h

        18 ->
            farmProp x y h

        19 ->
            pirateProp x y h

        14 ->
            if modBy 3 (h // 5) == 0 then
                flagpole x y h

            else
                leafy [ ( "#4fae5a", "#3c8f47" ), ( "#5dbb63", "#46994d" ), ( "#3f9e6a", "#2f7f53" ) ] x y h

        3 ->
            leafy [ ( "#2f6b48", "#245638" ), ( "#357553", "#285f43" ), ( "#2a6150", "#1f4c3e" ) ] x y h

        _ ->
            leafy [ ( "#4fae5a", "#3c8f47" ), ( "#5dbb63", "#46994d" ), ( "#3f9e6a", "#2f7f53" ) ] x y h


{-| The beach's scenery: striped umbrellas, palms, sandcastles and the odd
beach ball on a towel.
-}
beach : Float -> Float -> Int -> Svg msg
beach x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82

        shadow =
            ellipse [ A.cx (f (cx + 0.06)), A.cy (f (y + 0.8)), A.rx "0.42", A.ry "0.14", A.fill "rgba(150,110,40,0.2)" ] []

        ( stripeA, stripeB ) =
            case modBy 3 (h // 7) of
                0 ->
                    ( "#ff6b6b", "#fff8ee" )

                1 ->
                    ( "#3fb5e8", "#fff8ee" )

                _ ->
                    ( "#ffcf3f", "#ff8a5b" )
    in
    case modBy 6 h of
        0 ->
            -- A palm tree.
            let
                frond a c =
                    Svg.path [ A.d ("M" ++ f (cx + 0.06) ++ " " ++ f (base - 1.02) ++ " q" ++ f (cos a * 0.3) ++ " " ++ f (sin a * 0.3 - 0.2) ++ " " ++ f (cos a * 0.52) ++ " " ++ f (sin a * 0.4 + 0.12)), A.stroke c, A.strokeWidth "0.13", A.fill "none", A.strokeLinecap "round" ] []
            in
            g []
                [ shadow
                , Svg.path [ A.d ("M" ++ f (cx - 0.06) ++ " " ++ f base ++ " Q" ++ f (cx - 0.12) ++ " " ++ f (base - 0.5) ++ " " ++ f (cx + 0.06) ++ " " ++ f (base - 1.0)), A.stroke "#b98a55", A.strokeWidth "0.12", A.fill "none", A.strokeLinecap "round" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.13) ++ " " ++ f (base - 0.25) ++ " l0.12 0 M" ++ f (cx - 0.12) ++ " " ++ f (base - 0.5) ++ " l0.12 0 M" ++ f (cx - 0.07) ++ " " ++ f (base - 0.75) ++ " l0.12 0"), A.stroke "#96693c", A.strokeWidth "0.03" ] []
                , frond 3.4 "#3f9e5a"
                , frond 5.9 "#3f9e5a"
                , frond 0.4 "#4fb86a"
                , frond 2.6 "#4fb86a"
                , circle [ A.cx (f (cx + 0.02)), A.cy (f (base - 0.94)), A.r "0.06", A.fill "#7a4f2a" ] []
                , circle [ A.cx (f (cx + 0.12)), A.cy (f (base - 0.92)), A.r "0.06", A.fill "#8a5a30" ] []
                ]

        1 ->
            -- A sandcastle with a little flag.
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.32)), A.y (f (base - 0.34)), A.width "0.64", A.height "0.34", A.rx "0.04", A.fill "#e3bf72" ] []
                , rect [ A.x (f (cx - 0.32)), A.y (f (base - 0.34)), A.width "0.64", A.height "0.08", A.fill "#efd08e" ] []
                , rect [ A.x (f (cx - 0.14)), A.y (f (base - 0.62)), A.width "0.28", A.height "0.3", A.fill "#e3bf72" ] []
                , rect [ A.x (f (cx - 0.14)), A.y (f (base - 0.62)), A.width "0.28", A.height "0.07", A.fill "#efd08e" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.32) ++ " " ++ f (base - 0.34) ++ " l0 -0.08 l0.08 0 l0 0.08 m0.16 0 l0 -0.08 l0.08 0 l0 0.08 m0.16 0 l0 -0.08 l0.08 0 l0 0.08"), A.fill "#e3bf72" ] []
                , rect [ A.x (f (cx - 0.05)), A.y (f (base - 0.2)), A.width "0.1", A.height "0.2", A.rx "0.05", A.fill "#b88f4a" ] []
                , rect [ A.x (f (cx - 0.01)), A.y (f (base - 0.86)), A.width "0.02", A.height "0.26", A.fill "#8a6a3a" ] []
                , Svg.polygon [ A.points (f (cx + 0.01) ++ "," ++ f (base - 0.86) ++ " " ++ f (cx + 0.18) ++ "," ++ f (base - 0.8) ++ " " ++ f (cx + 0.01) ++ "," ++ f (base - 0.74)), A.fill stripeA ] []
                ]

        2 ->
            -- A towel with a beach ball.
            g []
                [ rect [ A.x (f (cx - 0.36)), A.y (f (base - 0.42)), A.width "0.72", A.height "0.4", A.rx "0.05", A.fill stripeA ] []
                , rect [ A.x (f (cx - 0.36)), A.y (f (base - 0.3)), A.width "0.72", A.height "0.08", A.fill stripeB ] []
                , ellipse [ A.cx (f (cx + 0.24)), A.cy (f (base - 0.02)), A.rx "0.16", A.ry "0.05", A.fill "rgba(150,110,40,0.2)" ] []
                , circle [ A.cx (f (cx + 0.22)), A.cy (f (base - 0.16)), A.r "0.15", A.fill "#ffffff" ] []
                , Svg.path [ A.d ("M" ++ f (cx + 0.22) ++ " " ++ f (base - 0.31) ++ " a0.15 0.15 0 0 0 -0.15 0.15 l0.15 0 z"), A.fill "#ff5c5c" ] []
                , Svg.path [ A.d ("M" ++ f (cx + 0.22) ++ " " ++ f (base - 0.01) ++ " a0.15 0.15 0 0 0 0.15 -0.15 l-0.15 0 z"), A.fill "#3fb5e8" ] []
                , Svg.path [ A.d ("M" ++ f (cx + 0.37) ++ " " ++ f (base - 0.16) ++ " a0.15 0.15 0 0 0 -0.15 -0.15 l0 0.15 z"), A.fill "#ffcf3f" ] []
                ]

        _ ->
            -- A striped beach umbrella.
            let
                top =
                    base - 1.0

                rim =
                    top + 0.34

                wedge i =
                    Svg.polygon [ A.points (f cx ++ "," ++ f top ++ " " ++ f (cx - 0.5 + toFloat i * 0.2) ++ "," ++ f rim ++ " " ++ f (cx - 0.3 + toFloat i * 0.2) ++ "," ++ f rim), A.fill stripeA ] []

                scallop i =
                    ellipse [ A.cx (f (cx - 0.4 + toFloat i * 0.2)), A.cy (f rim), A.rx "0.1", A.ry "0.05", A.fill (if modBy 2 i == 0 then stripeA else stripeB) ] []
            in
            g []
                ([ shadow
                 , rect [ A.x (f (cx - 0.025)), A.y (f (top + 0.05)), A.width "0.05", A.height (f (base - top - 0.05)), A.fill "#e8e2d6" ] []
                 , Svg.path [ A.d ("M" ++ f (cx - 0.5) ++ " " ++ f rim ++ " Q" ++ f (cx - 0.42) ++ " " ++ f top ++ " " ++ f cx ++ " " ++ f top ++ " Q" ++ f (cx + 0.42) ++ " " ++ f top ++ " " ++ f (cx + 0.5) ++ " " ++ f rim ++ " Z"), A.fill stripeB ] []
                 ]
                    ++ List.map wedge [ 0, 2, 4 ]
                    ++ List.map scallop (List.range 0 4)
                    ++ [ circle [ A.cx (f cx), A.cy (f (top - 0.02)), A.r "0.045", A.fill "#e8e2d6" ] [] ]
                )


{-| A crab scuttling across the road, claws up.
-}
crab : Float -> Float -> Float -> Float -> List (Svg msg)
crab t x y len =
    let
        cx =
            x + len / 2

        wiggle =
            sin (t * 18 + x) * 0.04

        leg side i =
            let
                lx =
                    cx + side * (0.22 + toFloat i * 0.09)
            in
            Svg.path [ A.d ("M" ++ f lx ++ " " ++ f (y + 0.5) ++ " l" ++ f (side * 0.1) ++ " " ++ f (0.14 + (if modBy 2 i == 0 then wiggle else -wiggle)) ++ " l" ++ f (side * 0.04) ++ " 0.12"), A.stroke "#c9302c", A.strokeWidth "0.05", A.fill "none", A.strokeLinecap "round", A.strokeLinejoin "round" ] []

        claw side =
            g []
                [ Svg.path [ A.d ("M" ++ f (cx + side * 0.3) ++ " " ++ f (y + 0.36) ++ " q" ++ f (side * 0.16) ++ " -0.1 " ++ f (side * 0.2) ++ " -0.26"), A.stroke "#c9302c", A.strokeWidth "0.07", A.fill "none", A.strokeLinecap "round" ] []
                , circle [ A.cx (f (cx + side * 0.52)), A.cy (f (y + 0.02 + wiggle)), A.r "0.12", A.fill "#ef4b3c" ] []
                , Svg.path [ A.d ("M" ++ f (cx + side * 0.52) ++ " " ++ f (y + 0.02 + wiggle) ++ " l" ++ f (side * 0.1) ++ " -0.12"), A.stroke "#f6e8d8", A.strokeWidth "0.05", A.strokeLinecap "round" ] []
                ]
    in
    List.concatMap (\i -> [ leg -1 i, leg 1 i ]) [ 0, 1, 2 ]
        ++ [ claw -1
           , claw 1
           , ellipse [ A.cx (f cx), A.cy (f (y + 0.44)), A.rx "0.36", A.ry "0.24", A.fill "#c9302c" ] []
           , ellipse [ A.cx (f cx), A.cy (f (y + 0.4)), A.rx "0.36", A.ry "0.21", A.fill "#ef4b3c" ] []
           , rect [ A.x (f (cx - 0.12)), A.y (f (y + 0.08)), A.width "0.03", A.height "0.18", A.fill "#c9302c" ] []
           , rect [ A.x (f (cx + 0.09)), A.y (f (y + 0.08)), A.width "0.03", A.height "0.18", A.fill "#c9302c" ] []
           , circle [ A.cx (f (cx - 0.105)), A.cy (f (y + 0.08)), A.r "0.06", A.fill "#ffffff" ] []
           , circle [ A.cx (f (cx + 0.105)), A.cy (f (y + 0.08)), A.r "0.06", A.fill "#ffffff" ] []
           , circle [ A.cx (f (cx - 0.1)), A.cy (f (y + 0.09)), A.r "0.03", A.fill "#2b2433" ] []
           , circle [ A.cx (f (cx + 0.11)), A.cy (f (y + 0.09)), A.r "0.03", A.fill "#2b2433" ] []
           , Svg.path [ A.d ("M" ++ f (cx - 0.08) ++ " " ++ f (y + 0.44) ++ " q0.08 0.07 0.16 0"), A.stroke "#7a1f1c", A.strokeWidth "0.03", A.fill "none", A.strokeLinecap "round" ] []
           ]


{-| A surf van: a two-tone camper with boards strapped on the roof.
-}
surfVan : Bool -> Float -> Float -> Float -> List (Svg msg)
surfVan right x y len =
    let
        frontX =
            if right then
                x + len

            else
                x

        win i =
            rect [ A.x (f (x + 0.3 + toFloat i * 0.42)), A.y (f (y + 0.1)), A.width "0.32", A.height "0.24", A.rx "0.06", A.fill "#cfe8ff" ] []
    in
    [ rect [ A.x (f x), A.y (f (y + 0.0)), A.width (f len), A.height "0.82", A.rx "0.26", A.fill "#2f9c94" ] []
    , rect [ A.x (f x), A.y (f (y + 0.0)), A.width (f len), A.height "0.66", A.rx "0.26", A.fill "#45c4b8" ] []
    , rect [ A.x (f x), A.y (f (y + 0.0)), A.width (f len), A.height "0.38", A.rx "0.22", A.fill "#fff6e6" ] []
    ]
        ++ List.map win (List.range 0 (floor ((len - 0.7) / 0.42)))
        ++ [ rect [ A.x (f (if right then frontX - 0.22 else frontX + 0.08)), A.y (f (y + 0.44)), A.width "0.14", A.height "0.14", A.rx "0.07", A.fill "#fff6e6" ] []
           , ellipse [ A.cx (f (x + len / 2)), A.cy (f (y - 0.1)), A.rx (f (len * 0.46)), A.ry "0.08", A.fill "#ffcf3f" ] []
           , ellipse [ A.cx (f (x + len / 2 + 0.1)), A.cy (f (y - 0.2)), A.rx (f (len * 0.4)), A.ry "0.07", A.fill "#ff6b6b" ] []
           , rect [ A.x (f (x + len / 2 - 0.02)), A.y (f (y - 0.26)), A.width "0.04", A.height "0.24", A.fill "#2b2433" ] []
           ]


{-| A line of swim rings drifting on the sea, each one a different colour.
-}
swimRings : Float -> Float -> World.Mover -> Svg msg
swimRings x y m =
    let
        n =
            max 2 (round (m.len / 0.95))

        w =
            m.len / toFloat n

        ringColors =
            [ "#ff6b6b", "#ffcf3f", "#3fb5e8", "#ff8fc8", "#5cd6a0" ]

        ring i =
            let
                rx =
                    x + w * (toFloat i + 0.5)

                c =
                    List.drop (modBy 5 (i + round (m.at * 3))) ringColors |> List.head |> Maybe.withDefault "#ff6b6b"
            in
            g []
                [ ellipse [ A.cx (f rx), A.cy (f (y + 0.56)), A.rx (f (w / 2)), A.ry "0.32", A.fill "rgba(0,0,0,0.14)" ] []
                , ellipse [ A.cx (f rx), A.cy (f (y + 0.48)), A.rx (f (w / 2)), A.ry "0.32", A.fill c ] []
                , Svg.path [ A.d ("M" ++ f (rx - w / 2 + 0.06) ++ " " ++ f (y + 0.4) ++ " q" ++ f (w / 4) ++ " -0.2 " ++ f (w / 2 - 0.06) ++ " -0.22"), A.stroke "#ffffff", A.strokeWidth "0.1", A.fill "none", A.strokeLinecap "round", A.opacity "0.9" ] []
                , Svg.path [ A.d ("M" ++ f (rx + w / 2 - 0.06) ++ " " ++ f (y + 0.56) ++ " q" ++ f (-w / 4) ++ " 0.2 " ++ f (-w / 2 + 0.06) ++ " 0.22"), A.stroke "#ffffff", A.strokeWidth "0.1", A.fill "none", A.strokeLinecap "round", A.opacity "0.9" ] []
                , ellipse [ A.cx (f rx), A.cy (f (y + 0.48)), A.rx (f (w / 2 - 0.22)), A.ry "0.12", A.fill "#2fb5c9" ] []
                ]
    in
    g [] (List.map ring (List.range 0 (n - 1)))


{-| A fuel tanker: a cab pulling a long, shiny silver tank with a hazard
stripe.
-}
tanker : Bool -> Float -> Float -> Float -> List (Svg msg)
tanker right x y len =
    let
        cab =
            if right then
                x + len - 0.66

            else
                x

        tankX =
            if right then
                x

            else
                x + 0.72

        tankW =
            len - 0.72
    in
    [ rect [ A.x (f tankX), A.y (f (y + 0.0)), A.width (f tankW), A.height "0.8", A.rx "0.36", A.fill "#9aa3b2" ] []
    , rect [ A.x (f tankX), A.y (f (y + 0.0)), A.width (f tankW), A.height "0.62", A.rx "0.32", A.fill "#d4dae3" ] []
    , rect [ A.x (f (tankX + 0.2)), A.y (f (y + 0.07)), A.width (f (tankW - 0.4)), A.height "0.08", A.rx "0.04", A.fill "rgba(255,255,255,0.7)" ] []
    , rect [ A.x (f tankX), A.y (f (y + 0.36)), A.width (f tankW), A.height "0.12", A.fill "#ff8a2b" ] []
    , rect [ A.x (f (tankX + tankW / 2 - 0.11)), A.y (f (y + 0.28)), A.width "0.22", A.height "0.22", A.fill "#ffd23f", A.transform ("rotate(45 " ++ f (tankX + tankW / 2) ++ " " ++ f (y + 0.39) ++ ")") ] []
    , rect [ A.x (f (cab)), A.y (f (y + 0.06)), A.width "0.66", A.height "0.76", A.rx "0.16", A.fill "#2f6fb3" ] []
    , rect [ A.x (f (cab)), A.y (f (y + 0.06)), A.width "0.66", A.height "0.58", A.rx "0.16", A.fill "#4a8fd6" ] []
    , rect [ A.x (f (if right then cab + 0.36 else cab + 0.1)), A.y (f (y + 0.14)), A.width "0.2", A.height "0.32", A.rx "0.05", A.fill "#cfe8ff" ] []
    ]


{-| Bunting strung across the first row of a zone, in that zone's colours:
the clear sign that you've crossed into somewhere new.
-}
bunting : Int -> Float -> Svg msg
bunting zone y =
    let
        flags =
            case zone of
                12 ->
                    [ "#8fe3ff", "#fff3b0", "#c9b8ff" ]

                11 ->
                    [ "#d8323f", "#f2a03d", "#efe2c8" ]

                9 ->
                    [ "#ff7f6b", "#3fc1d6", "#ffd65c" ]

                2 ->
                    [ "#e0894a", "#3fb5a8", "#f2d49b" ]

                6 ->
                    [ "#f7b6c8", "#d9534f", "#fbf3ea" ]

                10 ->
                    [ "#5aa9e6", "#ffd23f", "#e94b3c" ]

                5 ->
                    [ "#ff8fb1", "#ffe36b", "#8fc8ff", "#8fe3a8", "#c7a6ff" ]

                1 ->
                    [ "#7fa7c9", "#ffffff", "#c94b4b" ]

                7 ->
                    [ "#d63c3c", "#2f8f5b", "#e8b93a" ]

                8 ->
                    [ "#f08a24", "#7a4fb0", "#8bc34a" ]

                4 ->
                    [ "#ff6b2c", "#ffc94d", "#4a464b" ]

                3 ->
                    [ "#ffe27a", "#7fa7c9", "#a78bfa" ]

                13 ->
                    [ "#ff8fc8", "#ffd65c", "#8fd8ff", "#b8f2a0", "#c9a6ff" ]

                14 ->
                    [ "#e8413a", "#ffffff", "#2f5fb3" ]

                15 ->
                    [ "#ff6fa8", "#ffffff", "#7ed9b0", "#ffd23f", "#b8a6ff" ]

                16 ->
                    [ "#7c8a6a", "#c9c3b4", "#6f7f94" ]

                17 ->
                    [ "#e8743a", "#ffd23f", "#3f8fb3", "#5e9447" ]

                18 ->
                    [ "#d64541", "#ffffff", "#ffd23f", "#6aa84f" ]

                19 ->
                    [ "#2b2433", "#d9413a", "#ffd23f", "#f4efe2" ]

                _ ->
                    [ "#ff6b6b", "#ffd166", "#4ecdc4" ]

        n =
            List.length flags

        top =
            y + 0.12

        sag i =
            -- The string droops a little between posts.
            0.08 * sin (toFloat (modBy 6 i) / 6 * pi)

        flag i =
            let
                fx =
                    toFloat i * 0.5

                c =
                    List.drop (modBy n i) flags |> List.head |> Maybe.withDefault "#ffffff"
            in
            Svg.polygon [ A.points (f fx ++ "," ++ f (top + sag i) ++ " " ++ f (fx + 0.4) ++ "," ++ f (top + sag i) ++ " " ++ f (fx + 0.2) ++ "," ++ f (top + sag i + 0.32)), A.fill c ] []
    in
    g [ A.class "bunting" ]
        (Svg.path [ A.d ("M-30 " ++ f top ++ " L41 " ++ f top), A.stroke "rgba(80,60,40,0.45)", A.strokeWidth "0.03" ] []
            :: List.map flag (List.range -24 46)
        )


{-| The city's props. Beside the road: tall buildings, glass towers and the
odd clock tower. Where you hop: low buildings, little shops with striped
awnings, street trees in planters and food carts.
-}
cityProp : Bool -> Float -> Float -> Int -> Svg msg
cityProp tall x y h =
    if tall then
        case modBy 5 (h // 3) of
            0 ->
                glassTower x y h

            1 ->
                if modBy 4 (h // 17) == 0 then
                    clockTower x y h

                else
                    building 10 True x y h

            _ ->
                building 10 True x y h

    else
        case modBy 6 (h // 5) of
            0 ->
                shop x y h

            1 ->
                streetTree x y h

            2 ->
                foodCart x y h

            3 ->
                shop x y (h + 1)

            _ ->
                building 10 False x y h


citySha : Float -> Float -> Svg msg
citySha x y =
    ellipse [ A.cx (f (x + 0.56)), A.cy (f (y + 0.84)), A.rx "0.46", A.ry "0.14", A.fill "rgba(30,40,60,0.22)" ] []


{-| A glass tower: tall blue panes with a sheen running across them.
-}
glassTower : Float -> Float -> Int -> Svg msg
glassTower x y h =
    let
        base =
            y + 0.84

        hgt =
            2.2 + toFloat (modBy 4 (h // 11)) * 0.3

        left =
            x + 0.1

        roofY =
            base - hgt

        ( glass, frame ) =
            if modBy 2 (h // 13) == 0 then
                ( "#7ec3e8", "#4f8fb8" )

            else
                ( "#8fd6c9", "#53a596" )

        band i =
            rect [ A.x (f left), A.y (f (roofY + 0.2 + toFloat i * 0.25)), A.width "0.8", A.height "0.03", A.fill frame ] []
    in
    g []
        ([ citySha x y
         , rect [ A.x (f left), A.y (f roofY), A.width "0.8", A.height (f hgt), A.rx "0.05", A.fill glass ] []
         , rect [ A.x (f (left + 0.38)), A.y (f roofY), A.width "0.04", A.height (f hgt), A.fill frame ] []
         ]
            ++ List.map band (List.range 0 (floor ((hgt - 0.3) / 0.25)))
            ++ [ Svg.polygon [ A.points (f (left + 0.08) ++ "," ++ f (roofY + 0.5) ++ " " ++ f (left + 0.3) ++ "," ++ f (roofY + 0.2) ++ " " ++ f (left + 0.3) ++ "," ++ f (roofY + 0.5) ++ " " ++ f (left + 0.08) ++ "," ++ f (roofY + 0.8)), A.fill "rgba(255,255,255,0.35)" ] []
               , rect [ A.x (f (left + 0.06)), A.y (f (roofY - 0.08)), A.width "0.68", A.height "0.1", A.rx "0.03", A.fill frame ] []
               , rect [ A.x (f (left + 0.3)), A.y (f (base - 0.22)), A.width "0.2", A.height "0.22", A.rx "0.03", A.fill "#2f4a66" ] []
               ]
        )


{-| A brick clock tower, the city's landmark.
-}
clockTower : Float -> Float -> Int -> Svg msg
clockTower x y _ =
    let
        cx =
            x + 0.5

        base =
            y + 0.84

        top =
            base - 2.4
    in
    g []
        [ citySha x y
        , rect [ A.x (f (cx - 0.3)), A.y (f (top + 0.5)), A.width "0.6", A.height "1.9", A.fill "#b5654a" ] []
        , rect [ A.x (f (cx - 0.3)), A.y (f (top + 0.5)), A.width "0.12", A.height "1.9", A.fill "rgba(0,0,0,0.12)" ] []
        , rect [ A.x (f (cx - 0.36)), A.y (f (top + 0.42)), A.width "0.72", A.height "0.12", A.fill "#d9c9a3" ] []
        , Svg.polygon [ A.points (f (cx - 0.36) ++ "," ++ f (top + 0.42) ++ " " ++ f (cx + 0.36) ++ "," ++ f (top + 0.42) ++ " " ++ f cx ++ "," ++ f top), A.fill "#3f6b5a" ] []
        , circle [ A.cx (f cx), A.cy (f (top + 0.84)), A.r "0.22", A.fill "#fff8e6" ] []
        , circle [ A.cx (f cx), A.cy (f (top + 0.84)), A.r "0.22", A.fill "none", A.stroke "#d9c9a3", A.strokeWidth "0.04" ] []
        , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (top + 0.84) ++ " l0 -0.14 M" ++ f cx ++ " " ++ f (top + 0.84) ++ " l0.1 0.04"), A.stroke "#2b2433", A.strokeWidth "0.035", A.strokeLinecap "round" ] []
        , rect [ A.x (f (cx - 0.1)), A.y (f (top + 1.3)), A.width "0.2", A.height "0.3", A.rx "0.1", A.fill "#6b3a2c" ] []
        , rect [ A.x (f (cx - 0.12)), A.y (f (base - 0.3)), A.width "0.24", A.height "0.3", A.rx "0.12", A.fill "#4a2a20" ] []
        ]


{-| A corner shop with a striped awning and a lit window.
-}
shop : Float -> Float -> Int -> Svg msg
shop x y h =
    let
        left =
            x + 0.08

        base =
            y + 0.84

        ( wall, awn ) =
            case modBy 4 (h // 7) of
                0 ->
                    ( "#f4c3a1", "#e94b3c" )

                1 ->
                    ( "#c8e6d0", "#2f8f5b" )

                2 ->
                    ( "#f2e6c8", "#3f86b8" )

                _ ->
                    ( "#e6d4f0", "#8a5ac8" )

        stripe i =
            rect [ A.x (f (left - 0.04 + toFloat i * 0.18)), A.y (f (base - 0.66)), A.width "0.09", A.height "0.2", A.fill "#ffffff" ] []
    in
    g []
        ([ citySha x y
         , rect [ A.x (f left), A.y (f (base - 0.9)), A.width "0.84", A.height "0.9", A.rx "0.04", A.fill wall ] []
         , rect [ A.x (f left), A.y (f (base - 0.94)), A.width "0.84", A.height "0.1", A.rx "0.03", A.fill "rgba(0,0,0,0.12)" ] []
         , rect [ A.x (f (left + 0.08)), A.y (f (base - 0.44)), A.width "0.42", A.height "0.3", A.rx "0.03", A.fill "#fff3c4" ] []
         , rect [ A.x (f (left + 0.58)), A.y (f (base - 0.44)), A.width "0.18", A.height "0.44", A.rx "0.03", A.fill "#4a3a30" ] []
         , rect [ A.x (f (left - 0.04)), A.y (f (base - 0.66)), A.width "0.92", A.height "0.2", A.rx "0.03", A.fill awn ] []
         ]
            ++ List.map stripe [ 0, 2, 4 ]
            ++ [ Svg.path [ A.d ("M" ++ f (left - 0.04) ++ " " ++ f (base - 0.46) ++ String.concat (List.repeat 5 " q0.092 0.08 0.184 0")), A.fill awn ] [] ]
        )


{-| A street tree growing out of a round stone planter.
-}
streetTree : Float -> Float -> Int -> Svg msg
streetTree x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.84

        leaf =
            if modBy 2 h == 0 then
                ( "#5dbb63", "#46994d" )

            else
                ( "#7fc96b", "#5ea84d" )
    in
    g []
        [ citySha x y
        , rect [ A.x (f (cx - 0.3)), A.y (f (base - 0.26)), A.width "0.6", A.height "0.26", A.rx "0.08", A.fill "#9a9da6" ] []
        , rect [ A.x (f (cx - 0.3)), A.y (f (base - 0.26)), A.width "0.6", A.height "0.08", A.rx "0.04", A.fill "#b8bbc3" ] []
        , rect [ A.x (f (cx - 0.05)), A.y (f (base - 0.6)), A.width "0.1", A.height "0.36", A.fill "#7a5a3a" ] []
        , circle [ A.cx (f cx), A.cy (f (base - 0.78)), A.r "0.34", A.fill (Tuple.second leaf) ] []
        , circle [ A.cx (f (cx - 0.04)), A.cy (f (base - 0.84)), A.r "0.3", A.fill (Tuple.first leaf) ] []
        , circle [ A.cx (f (cx - 0.12)), A.cy (f (base - 0.94)), A.r "0.08", A.fill "rgba(255,255,255,0.25)" ] []
        ]


{-| A street food cart with an umbrella: pretzels, or ice lollies.
-}
foodCart : Float -> Float -> Int -> Svg msg
foodCart x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.84

        ( body, brolly ) =
            if modBy 2 (h // 3) == 0 then
                ( "#e94b3c", "#ffd23f" )

            else
                ( "#3f86b8", "#ff8fb1" )
    in
    g []
        [ citySha x y
        , rect [ A.x (f (cx - 0.02)), A.y (f (base - 1.0)), A.width "0.04", A.height "0.6", A.fill "#8a8f9c" ] []
        , Svg.path [ A.d ("M" ++ f (cx - 0.42) ++ " " ++ f (base - 0.86) ++ " Q" ++ f cx ++ " " ++ f (base - 1.22) ++ " " ++ f (cx + 0.42) ++ " " ++ f (base - 0.86) ++ " Z"), A.fill brolly ] []
        , rect [ A.x (f (cx - 0.34)), A.y (f (base - 0.48)), A.width "0.68", A.height "0.36", A.rx "0.06", A.fill body ] []
        , rect [ A.x (f (cx - 0.34)), A.y (f (base - 0.48)), A.width "0.68", A.height "0.08", A.rx "0.04", A.fill "#f4f5f8" ] []
        , circle [ A.cx (f (cx - 0.2)), A.cy (f (base - 0.08)), A.r "0.09", A.fill "#2c2f3a" ] []
        , circle [ A.cx (f (cx + 0.2)), A.cy (f (base - 0.08)), A.r "0.09", A.fill "#2c2f3a" ] []
        , circle [ A.cx (f (cx - 0.1)), A.cy (f (base - 0.56)), A.r "0.07", A.fill "#c98a45" ] []
        , circle [ A.cx (f (cx + 0.08)), A.cy (f (base - 0.56)), A.r "0.07", A.fill "#c98a45" ] []
        ]


{-| A yellow school bus.
-}
schoolBus : Bool -> Float -> Float -> Float -> List (Svg msg)
schoolBus right x y len =
    let
        hood =
            if right then
                x + len - 0.36

            else
                x

        bodyX =
            if right then
                x

            else
                x + 0.3

        bodyW =
            len - 0.3

        win i =
            rect [ A.x (f (bodyX + 0.14 + toFloat i * 0.34)), A.y (f (y + 0.02)), A.width "0.24", A.height "0.22", A.rx "0.04", A.fill "#cfe8ff" ] []
    in
    [ rect [ A.x (f hood), A.y (f (y + 0.24)), A.width "0.36", A.height "0.58", A.rx "0.1", A.fill "#e0a316" ] []
    , rect [ A.x (f bodyX), A.y (f (y - 0.1)), A.width (f bodyW), A.height "0.92", A.rx "0.1", A.fill "#e0a316" ] []
    , rect [ A.x (f bodyX), A.y (f (y - 0.1)), A.width (f bodyW), A.height "0.74", A.rx "0.1", A.fill "#ffc72c" ] []
    , rect [ A.x (f bodyX), A.y (f (y + 0.36)), A.width (f bodyW), A.height "0.05", A.fill "#2b2433" ] []
    , rect [ A.x (f bodyX), A.y (f (y + 0.48)), A.width (f bodyW), A.height "0.05", A.fill "#2b2433" ] []
    ]
        ++ List.map win (List.range 0 (floor ((bodyW - 0.2) / 0.34) - 1))


{-| A delivery scooter with a box on the back.
-}
scooter : Bool -> Float -> Float -> Float -> List (Svg msg)
scooter right x y len =
    let
        cx =
            x + len / 2

        dir =
            if right then
                1

            else
                -1

        boxX =
            cx - dir * 0.3 - 0.2
    in
    [ circle [ A.cx (f (cx - dir * 0.36)), A.cy (f (y + 0.66)), A.r "0.16", A.fill "#2c2f3a" ] []
    , circle [ A.cx (f (cx + dir * 0.36)), A.cy (f (y + 0.66)), A.r "0.16", A.fill "#2c2f3a" ] []
    , Svg.path [ A.d ("M" ++ f (cx - dir * 0.42) ++ " " ++ f (y + 0.56) ++ " L" ++ f (cx + dir * 0.26) ++ " " ++ f (y + 0.56) ++ " L" ++ f (cx + dir * 0.36) ++ " " ++ f (y + 0.2)), A.stroke "#e94b3c", A.strokeWidth "0.16", A.fill "none", A.strokeLinecap "round", A.strokeLinejoin "round" ] []
    , rect [ A.x (f boxX), A.y (f (y + 0.06)), A.width "0.4", A.height "0.36", A.rx "0.05", A.fill "#ff8a2b" ] []
    , rect [ A.x (f (boxX + 0.06)), A.y (f (y + 0.18)), A.width "0.28", A.height "0.06", A.fill "#ffffff" ] []
    , circle [ A.cx (f (cx + dir * 0.04)), A.cy (f (y + 0.02)), A.r "0.14", A.fill "#3f86b8" ] []
    , rect [ A.x (f (cx + dir * 0.04 - 0.1)), A.y (f (y + 0.12)), A.width "0.2", A.height "0.34", A.rx "0.08", A.fill "#5a6070" ] []
    ]


{-| A yellow water taxi on a city river.
-}
waterTaxi : Bool -> Float -> Float -> World.Mover -> Svg msg
waterTaxi right x y m =
    let
        len =
            m.len

        cabX =
            if right then
                x + len * 0.45

            else
                x + len * 0.15

        hull =
            if right then
                "M" ++ f x ++ " " ++ f (y + 0.4) ++ " L" ++ f (x + len - 0.3) ++ " " ++ f (y + 0.4) ++ " L" ++ f (x + len) ++ " " ++ f (y + 0.3) ++ " L" ++ f (x + len - 0.2) ++ " " ++ f (y + 0.84) ++ " L" ++ f (x + 0.08) ++ " " ++ f (y + 0.84) ++ " Z"

            else
                "M" ++ f (x + len) ++ " " ++ f (y + 0.4) ++ " L" ++ f (x + 0.3) ++ " " ++ f (y + 0.4) ++ " L" ++ f x ++ " " ++ f (y + 0.3) ++ " L" ++ f (x + 0.2) ++ " " ++ f (y + 0.84) ++ " L" ++ f (x + len - 0.08) ++ " " ++ f (y + 0.84) ++ " Z"
    in
    g []
        [ ellipse [ A.cx (f (x + len / 2)), A.cy (f (y + 0.86)), A.rx (f (len * 0.5)), A.ry "0.07", A.fill "rgba(255,255,255,0.35)" ] []
        , Svg.path [ A.d hull, A.fill "#ffc72c" ] []
        , rect [ A.x (f x), A.y (f (y + 0.58)), A.width (f len), A.height "0.06", A.fill "#2b2433" ] []
        , rect [ A.x (f cabX), A.y (f (y + 0.06)), A.width (f (len * 0.4)), A.height "0.38", A.rx "0.08", A.fill "#ffffff" ] []
        , rect [ A.x (f (cabX + 0.08)), A.y (f (y + 0.12)), A.width (f (len * 0.4 - 0.16)), A.height "0.16", A.rx "0.04", A.fill "#5a9bd5" ] []
        , rect [ A.x (f (x + 0.25)), A.y (f (y + 0.45)), A.width (f (len - 0.5)), A.height "0.06", A.fill "rgba(43,36,51,0.6)", A.strokeDasharray "0.1 0.1" ] []
        ]


{-| A little stegosaurus plodding across a volcano road.
-}
dinoCar : Bool -> Float -> Float -> Float -> Float -> List (Svg msg)
dinoCar right t x y len =
    let
        dir =
            if right then
                1

            else
                -1

        cx =
            x + len / 2

        step =
            sin (t * 10 + x * 3) * 0.05

        plate i =
            let
                px =
                    cx - dir * 0.3 + dir * toFloat i * 0.2
            in
            Svg.polygon [ A.points (f (px - 0.09) ++ "," ++ f (y + 0.24) ++ " " ++ f (px + 0.09) ++ "," ++ f (y + 0.24) ++ " " ++ f px ++ "," ++ f (y + 0.0 - (if i == 1 || i == 2 then 0.06 else 0))), A.fill "#f28c38" ] []

        leg lx d =
            rect [ A.x (f (lx - 0.06)), A.y (f (y + 0.5 + d)), A.width "0.12", A.height "0.26", A.rx "0.05", A.fill "#4f9a48" ] []

        headX =
            cx + dir * 0.52
    in
    List.map plate [ 0, 1, 2, 3 ]
        ++ [ leg (cx - 0.25) step
           , leg (cx + 0.2) -step
           , Svg.path [ A.d ("M" ++ f (cx - dir * 0.4) ++ " " ++ f (y + 0.4) ++ " q" ++ f (-dir * 0.3) ++ " 0.05 " ++ f (-dir * 0.42) ++ " 0.24"), A.stroke "#5fb356", A.strokeWidth "0.14", A.fill "none", A.strokeLinecap "round" ] []
           , ellipse [ A.cx (f cx), A.cy (f (y + 0.42)), A.rx "0.46", A.ry "0.26", A.fill "#4f9a48" ] []
           , ellipse [ A.cx (f cx), A.cy (f (y + 0.38)), A.rx "0.44", A.ry "0.22", A.fill "#6cc35f" ] []
           , ellipse [ A.cx (f cx), A.cy (f (y + 0.5)), A.rx "0.3", A.ry "0.08", A.fill "#c9eab0" ] []
           , leg (cx - 0.12) -step
           , leg (cx + 0.32) step
           , ellipse [ A.cx (f headX), A.cy (f (y + 0.34)), A.rx "0.18", A.ry "0.14", A.fill "#6cc35f" ] []
           , circle [ A.cx (f (headX + dir * 0.06)), A.cy (f (y + 0.3)), A.r "0.035", A.fill "#2b2433" ] []
           , Svg.path [ A.d ("M" ++ f (headX + dir * 0.02) ++ " " ++ f (y + 0.4) ++ " q" ++ f (dir * 0.06) ++ " 0.04 " ++ f (dir * 0.12) ++ " 0"), A.stroke "#2b2433", A.strokeWidth "0.02", A.fill "none", A.strokeLinecap "round" ] []
           ]


{-| More of the volcano's ground: obsidian shards and bubbling lava vents.
-}
volcanoProp : Float -> Float -> Int -> Svg msg
volcanoProp x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82
    in
    if modBy 2 (h // 5) == 0 then
        -- A cluster of glossy obsidian shards.
        g []
            [ ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.8)), A.rx "0.38", A.ry "0.12", A.fill "rgba(20,10,10,0.3)" ] []
            , Svg.polygon [ A.points (f (cx - 0.3) ++ "," ++ f base ++ " " ++ f (cx - 0.18) ++ "," ++ f (base - 0.5) ++ " " ++ f (cx - 0.06) ++ "," ++ f base), A.fill "#2a2235" ] []
            , Svg.polygon [ A.points (f (cx - 0.12) ++ "," ++ f base ++ " " ++ f (cx + 0.02) ++ "," ++ f (base - 0.78) ++ " " ++ f (cx + 0.16) ++ "," ++ f base), A.fill "#3b2f4f" ] []
            , Svg.polygon [ A.points (f (cx + 0.08) ++ "," ++ f base ++ " " ++ f (cx + 0.22) ++ "," ++ f (base - 0.42) ++ " " ++ f (cx + 0.32) ++ "," ++ f base), A.fill "#2a2235" ] []
            , Svg.polygon [ A.points (f (cx - 0.02) ++ "," ++ f (base - 0.6) ++ " " ++ f (cx + 0.02) ++ "," ++ f (base - 0.78) ++ " " ++ f (cx + 0.05) ++ "," ++ f (base - 0.5)), A.fill "rgba(200,170,255,0.45)" ] []
            , ellipse [ A.cx (f cx), A.cy (f (base - 0.02)), A.rx "0.36", A.ry "0.06", A.fill "rgba(255,120,40,0.35)" ] []
            ]

    else
        -- A vent of bubbling lava, ringed with dark rock.
        g []
            [ ellipse [ A.cx (f cx), A.cy (f (base - 0.16)), A.rx "0.46", A.ry "0.26", A.fill "rgba(255,140,50,0.22)" ] []
            , ellipse [ A.cx (f cx), A.cy (f (base - 0.16)), A.rx "0.38", A.ry "0.2", A.fill "#2d2424" ] []
            , ellipse [ A.cx (f cx), A.cy (f (base - 0.18)), A.rx "0.28", A.ry "0.13", A.fill "#ff6b2c" ] []
            , ellipse [ A.cx (f (cx - 0.04)), A.cy (f (base - 0.2)), A.rx "0.16", A.ry "0.07", A.fill "#ffc94d" ] []
            , circle [ A.cx (f (cx + 0.12)), A.cy (f (base - 0.24)), A.r "0.04", A.fill "#ffe08a" ] []
            , circle [ A.cx (f (cx - 0.02)), A.cy (f (base - 0.5)), A.r "0.08", A.fill "rgba(140,120,120,0.45)" ] []
            , circle [ A.cx (f (cx + 0.08)), A.cy (f (base - 0.68)), A.r "0.06", A.fill "rgba(140,120,120,0.3)" ] []
            ]


{-| A bubble swelling and popping on a lava river.
-}
lavaBubble : Float -> Row -> Float -> Int -> Svg msg
lavaBubble t r y i =
    let
        h =
            World.hash (r.look + 77) i

        period =
            1.6 + toFloat (modBy 10 h) / 10

        phase =
            (t + toFloat (modBy 100 h) / 37) / period

        k =
            phase - toFloat (floor phase)

        slot =
            floor phase

        x =
            toFloat (modBy 13 (World.hash h slot)) - 1 + 0.5

        by =
            y + 0.3 + toFloat (modBy 5 (World.hash (h + 1) slot)) * 0.1
    in
    if k < 0.8 then
        circle [ A.cx (f x), A.cy (f by), A.r (f (0.04 + k * 0.12)), A.fill "#ffc94d", A.stroke "#ff8a2b", A.strokeWidth "0.025" ] []

    else
        g [ A.opacity (f ((1 - k) * 5)) ]
            [ circle [ A.cx (f x), A.cy (f by), A.r "0.2", A.fill "none", A.stroke "#ffe08a", A.strokeWidth "0.03" ] []
            , circle [ A.cx (f (x - 0.12)), A.cy (f (by - 0.14)), A.r "0.03", A.fill "#ffc94d" ] []
            , circle [ A.cx (f (x + 0.14)), A.cy (f (by - 0.1)), A.r "0.025", A.fill "#ffc94d" ] []
            ]


{-| The Crimson Forest: maples in deep reds, giant spotted toadstools and
mossy stumps.
-}
crimson : Float -> Float -> Int -> Svg msg
crimson x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82

        shadow =
            ellipse [ A.cx (f (cx + 0.05)), A.cy (f (y + 0.8)), A.rx "0.42", A.ry "0.15", A.fill "rgba(40,10,15,0.3)" ] []
    in
    case modBy 7 h of
        0 ->
            -- A giant toadstool.
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.1)), A.y (f (base - 0.5)), A.width "0.2", A.height "0.5", A.rx "0.08", A.fill "#f4ead8" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.42) ++ " " ++ f (base - 0.46) ++ " Q" ++ f (cx - 0.4) ++ " " ++ f (base - 0.96) ++ " " ++ f cx ++ " " ++ f (base - 0.96) ++ " Q" ++ f (cx + 0.4) ++ " " ++ f (base - 0.96) ++ " " ++ f (cx + 0.42) ++ " " ++ f (base - 0.46) ++ " Z"), A.fill "#d8323f" ] []
                , rect [ A.x (f (cx - 0.42)), A.y (f (base - 0.5)), A.width "0.84", A.height "0.06", A.rx "0.03", A.fill "#a3222d" ] []
                , circle [ A.cx (f (cx - 0.18)), A.cy (f (base - 0.7)), A.r "0.07", A.fill "#fff6ea" ] []
                , circle [ A.cx (f (cx + 0.12)), A.cy (f (base - 0.82)), A.r "0.06", A.fill "#fff6ea" ] []
                , circle [ A.cx (f (cx + 0.24)), A.cy (f (base - 0.6)), A.r "0.05", A.fill "#fff6ea" ] []
                , circle [ A.cx (f (cx - 0.02)), A.cy (f (base - 0.6)), A.r "0.04", A.fill "#fff6ea" ] []
                ]

        1 ->
            -- A mossy stump.
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.3)), A.y (f (base - 0.42)), A.width "0.6", A.height "0.42", A.rx "0.06", A.fill "#6b3f2c" ] []
                , ellipse [ A.cx (f cx), A.cy (f (base - 0.42)), A.rx "0.3", A.ry "0.1", A.fill "#c9915c" ] []
                , ellipse [ A.cx (f cx), A.cy (f (base - 0.42)), A.rx "0.16", A.ry "0.05", A.fill "none", A.stroke "#a5703f", A.strokeWidth "0.025" ] []
                , ellipse [ A.cx (f (cx - 0.18)), A.cy (f (base - 0.06)), A.rx "0.2", A.ry "0.08", A.fill "#5f8a3e" ] []
                , circle [ A.cx (f (cx + 0.22)), A.cy (f (base - 0.24)), A.r "0.06", A.fill "#ff9b3d" ] []
                ]

        _ ->
            -- A maple in full crimson.
            let
                ( leafA, leafB ) =
                    case modBy 3 (h // 7) of
                        0 ->
                            ( "#d8323f", "#a3222d" )

                        1 ->
                            ( "#e8573a", "#b83e26" )

                        _ ->
                            ( "#b8243f", "#86182c" )

                tall =
                    modBy 2 (h // 11) == 0

                lift =
                    if tall then
                        0.25

                    else
                        0
            in
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.07)), A.y (f (base - 0.45 - lift)), A.width "0.14", A.height (f (0.45 + lift)), A.fill "#4a2a24" ] []
                , circle [ A.cx (f (cx - 0.2)), A.cy (f (base - 0.62 - lift)), A.r "0.26", A.fill leafB ] []
                , circle [ A.cx (f (cx + 0.2)), A.cy (f (base - 0.62 - lift)), A.r "0.26", A.fill leafB ] []
                , circle [ A.cx (f cx), A.cy (f (base - 0.86 - lift)), A.r "0.3", A.fill leafB ] []
                , circle [ A.cx (f (cx - 0.16)), A.cy (f (base - 0.68 - lift)), A.r "0.22", A.fill leafA ] []
                , circle [ A.cx (f (cx + 0.16)), A.cy (f (base - 0.68 - lift)), A.r "0.22", A.fill leafA ] []
                , circle [ A.cx (f cx), A.cy (f (base - 0.9 - lift)), A.r "0.25", A.fill leafA ] []
                , circle [ A.cx (f (cx - 0.1)), A.cy (f (base - 1.0 - lift)), A.r "0.07", A.fill "rgba(255,255,255,0.22)" ] []
                ]


{-| The Moon: craters, flags, satellite dishes, moon rocks and a little
lander.
-}
moon : Float -> Float -> Int -> Svg msg
moon x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82

        shadow =
            ellipse [ A.cx (f (cx + 0.05)), A.cy (f (y + 0.8)), A.rx "0.4", A.ry "0.14", A.fill "rgba(30,32,60,0.28)" ] []
    in
    case modBy 6 h of
        0 ->
            -- A flag planted in the dust.
            g []
                [ ellipse [ A.cx (f cx), A.cy (f base), A.rx "0.12", A.ry "0.04", A.fill "rgba(30,32,60,0.28)" ] []
                , rect [ A.x (f (cx - 0.025)), A.y (f (base - 0.9)), A.width "0.05", A.height "0.9", A.fill "#e6e9ef" ] []
                , rect [ A.x (f (cx + 0.025)), A.y (f (base - 0.88)), A.width "0.46", A.height "0.3", A.rx "0.03", A.fill (if modBy 2 (h // 6) == 0 then "#ff7a59" else "#5b8dee") ] []
                , circle [ A.cx (f (cx + 0.25)), A.cy (f (base - 0.73)), A.r "0.07", A.fill "#fff3b0" ] []
                ]

        1 ->
            -- A satellite dish on a stand.
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.05)), A.y (f (base - 0.5)), A.width "0.1", A.height "0.5", A.fill "#8d92a6" ] []
                , rect [ A.x (f (cx - 0.2)), A.y (f (base - 0.08)), A.width "0.4", A.height "0.08", A.rx "0.03", A.fill "#6b7086" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.38) ++ " " ++ f (base - 0.86) ++ " Q" ++ f cx ++ " " ++ f (base - 0.2) ++ " " ++ f (cx + 0.38) ++ " " ++ f (base - 0.86) ++ " Z"), A.fill "#eef1f6" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.38) ++ " " ++ f (base - 0.86) ++ " L" ++ f (cx + 0.38) ++ " " ++ f (base - 0.86)), A.stroke "#c3c8d4", A.strokeWidth "0.04" ] []
                , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (base - 0.58) ++ " l0 -0.32"), A.stroke "#6b7086", A.strokeWidth "0.03" ] []
                , circle [ A.cx (f cx), A.cy (f (base - 0.92)), A.r "0.045", A.fill "#ff5c5c" ] []
                ]

        2 ->
            -- A little lander on four legs.
            g []
                [ shadow
                , Svg.path [ A.d ("M" ++ f (cx - 0.16) ++ " " ++ f (base - 0.36) ++ " l-0.2 0.36 M" ++ f (cx + 0.16) ++ " " ++ f (base - 0.36) ++ " l0.2 0.36"), A.stroke "#8d92a6", A.strokeWidth "0.05", A.strokeLinecap "round" ] []
                , rect [ A.x (f (cx - 0.24)), A.y (f (base - 0.52)), A.width "0.48", A.height "0.26", A.rx "0.04", A.fill "#e8b93a" ] []
                , rect [ A.x (f (cx - 0.24)), A.y (f (base - 0.52)), A.width "0.48", A.height "0.08", A.fill "#f5d36b" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.18) ++ " " ++ f (base - 0.52) ++ " l0.06 -0.26 l0.24 0 l0.06 0.26 z"), A.fill "#e6e9ef" ] []
                , circle [ A.cx (f cx), A.cy (f (base - 0.66)), A.r "0.07", A.fill "#2c3a6b" ] []
                , circle [ A.cx (f (cx - 0.02)), A.cy (f (base - 0.68)), A.r "0.02", A.fill "#ffffff" ] []
                ]

        _ ->
            -- A crater or a moon rock.
            if modBy 2 (h // 6) == 0 then
                g []
                    [ ellipse [ A.cx (f cx), A.cy (f (base - 0.22)), A.rx "0.44", A.ry "0.22", A.fill "#9a9eac" ] []
                    , ellipse [ A.cx (f cx), A.cy (f (base - 0.2)), A.rx "0.34", A.ry "0.15", A.fill "#7f8394" ] []
                    , ellipse [ A.cx (f (cx + 0.04)), A.cy (f (base - 0.17)), A.rx "0.28", A.ry "0.1", A.fill "#a3a7b5" ] []
                    ]

            else
                g []
                    [ shadow
                    , Svg.path [ A.d ("M" ++ f (cx - 0.36) ++ " " ++ f base ++ " Q" ++ f (cx - 0.4) ++ " " ++ f (base - 0.42) ++ " " ++ f (cx - 0.05) ++ " " ++ f (base - 0.48) ++ " Q" ++ f (cx + 0.38) ++ " " ++ f (base - 0.46) ++ " " ++ f (cx + 0.36) ++ " " ++ f base ++ " Z"), A.fill "#8a8e9d" ] []
                    , circle [ A.cx (f (cx - 0.1)), A.cy (f (base - 0.26)), A.r "0.07", A.fill "#7a7e8d" ] []
                    , circle [ A.cx (f (cx + 0.16)), A.cy (f (base - 0.14)), A.r "0.05", A.fill "#7a7e8d" ] []
                    , ellipse [ A.cx (f (cx - 0.06)), A.cy (f (base - 0.4)), A.rx "0.14", A.ry "0.04", A.fill "rgba(255,255,255,0.25)" ] []
                    ]


{-| A drifting asteroid to ride across space.
-}
asteroid : Float -> Float -> World.Mover -> Svg msg
asteroid x y m =
    let
        crater dx r =
            g []
                [ circle [ A.cx (f (x + dx)), A.cy (f (y + 0.46)), A.r (f r), A.fill "#6f6a78" ] []
                , circle [ A.cx (f (x + dx + r * 0.2)), A.cy (f (y + 0.46 + r * 0.2)), A.r (f (r * 0.7)), A.fill "#8a8595" ] []
                ]
    in
    g []
        [ rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f m.len), A.height "0.68", A.rx "0.32", A.fill "#4f4a5a" ] []
        , rect [ A.x (f x), A.y (f (y + 0.14)), A.width (f m.len), A.height "0.62", A.rx "0.31", A.fill "#9c97a8" ] []
        , rect [ A.x (f (x + 0.25)), A.y (f (y + 0.2)), A.width (f (m.len - 0.6)), A.height "0.08", A.rx "0.04", A.fill "rgba(255,255,255,0.25)" ] []
        , crater (m.len * 0.22) 0.11
        , crater (m.len * 0.55) 0.08
        , crater (m.len * 0.8) 0.12
        ]


{-| A six-wheeled moon rover with a solar panel and a dish.
-}
moonRover : Bool -> Float -> Float -> Float -> List (Svg msg)
moonRover right x y len =
    let
        cab =
            if right then
                x + len - 0.7

            else
                x + 0.05

        wheel wx =
            g []
                [ circle [ A.cx (f wx), A.cy (f (y + 0.74)), A.r "0.15", A.fill "#2b2e40" ] []
                , circle [ A.cx (f wx), A.cy (f (y + 0.74)), A.r "0.06", A.fill "#c3c8d4" ] []
                ]
    in
    [ rect [ A.x (f (x + 0.05)), A.y (f (y + 0.4)), A.width (f (len - 0.1)), A.height "0.3", A.rx "0.08", A.fill "#c3c8d4" ] []
    , rect [ A.x (f (x + 0.05)), A.y (f (y + 0.4)), A.width (f (len - 0.1)), A.height "0.18", A.rx "0.08", A.fill "#eef1f6" ] []
    , rect [ A.x (f (x + len * 0.3)), A.y (f (y + 0.12)), A.width (f (len * 0.45)), A.height "0.22", A.rx "0.03", A.fill "#3b5bdb" ] []
    , Svg.path [ A.d ("M" ++ f (x + len * 0.3) ++ " " ++ f (y + 0.23) ++ " l" ++ f (len * 0.45) ++ " 0 M" ++ f (x + len * 0.45) ++ " " ++ f (y + 0.12) ++ " l0 0.22 M" ++ f (x + len * 0.6) ++ " " ++ f (y + 0.12) ++ " l0 0.22"), A.stroke "#8fb0ff", A.strokeWidth "0.02" ] []
    , rect [ A.x (f (x + len * 0.52)), A.y (f (y + 0.33)), A.width "0.04", A.height "0.08", A.fill "#8d92a6" ] []
    , rect [ A.x (f cab), A.y (f (y + 0.14)), A.width "0.65", A.height "0.42", A.rx "0.14", A.fill "#e8b93a" ] []
    , rect [ A.x (f (if right then cab + 0.33 else cab + 0.08)), A.y (f (y + 0.2)), A.width "0.24", A.height "0.18", A.rx "0.06", A.fill "#2c3a6b" ] []
    , Svg.path [ A.d ("M" ++ f (if right then x + 0.25 else x + len - 0.25) ++ " " ++ f (y + 0.4) ++ " l0 -0.3"), A.stroke "#8d92a6", A.strokeWidth "0.03" ] []
    , circle [ A.cx (f (if right then x + 0.25 else x + len - 0.25)), A.cy (f (y + 0.08)), A.r "0.06", A.fill "#ff5c5c" ] []
    , wheel (x + 0.3)
    , wheel (x + len / 2)
    , wheel (x + len - 0.3)
    ]


{-| A little flying saucer, bobbing along with blinking lights.
-}
ufo : Float -> Float -> Float -> List (Svg msg)
ufo x y len =
    let
        cx =
            x + len / 2

        bob =
            sin (x * 3) * 0.05

        yy =
            y + bob

        light i =
            circle
                [ A.cx (f (x + 0.25 + toFloat i * (len - 0.5) / 3))
                , A.cy (f (yy + 0.5))
                , A.r "0.045"
                , A.fill (if modBy 4 (floor (x * 4) + i) == 0 then "#fff3b0" else "#ff9b5a")
                ]
                []
    in
    [ ellipse [ A.cx (f cx), A.cy (f (yy + 0.3)), A.rx "0.3", A.ry "0.28", A.fill "rgba(160,235,255,0.85)" ] []
    , ellipse [ A.cx (f (cx - 0.1)), A.cy (f (yy + 0.2)), A.rx "0.08", A.ry "0.05", A.fill "rgba(255,255,255,0.8)" ] []
    , ellipse [ A.cx (f cx), A.cy (f (yy + 0.52)), A.rx (f (len / 2)), A.ry "0.16", A.fill "#8d92a6" ] []
    , ellipse [ A.cx (f cx), A.cy (f (yy + 0.48)), A.rx (f (len / 2)), A.ry "0.13", A.fill "#d4d8e2" ] []
    ]
        ++ List.map light (List.range 0 3)


{-| A mushroom car: a spotted red cap on a little cream body.
-}
shroomCar : Float -> Float -> Float -> List (Svg msg)
shroomCar x y len =
    let
        cx =
            x + len / 2
    in
    [ rect [ A.x (f (x + 0.12)), A.y (f (y + 0.34)), A.width (f (len - 0.24)), A.height "0.46", A.rx "0.14", A.fill "#e6d8bf" ] []
    , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.34)), A.width (f (len - 0.24)), A.height "0.34", A.rx "0.14", A.fill "#f6ecda" ] []
    , rect [ A.x (f (cx - 0.12)), A.y (f (y + 0.42)), A.width "0.24", A.height "0.2", A.rx "0.05", A.fill "#4a2a24" ] []
    , Svg.path [ A.d ("M" ++ f x ++ " " ++ f (y + 0.38) ++ " Q" ++ f x ++ " " ++ f (y - 0.2) ++ " " ++ f cx ++ " " ++ f (y - 0.2) ++ " Q" ++ f (x + len) ++ " " ++ f (y - 0.2) ++ " " ++ f (x + len) ++ " " ++ f (y + 0.38) ++ " Z"), A.fill "#d8323f" ] []
    , circle [ A.cx (f (cx - 0.3)), A.cy (f (y + 0.12)), A.r "0.07", A.fill "#fff6ea" ] []
    , circle [ A.cx (f (cx + 0.05)), A.cy (f (y - 0.04)), A.r "0.08", A.fill "#fff6ea" ] []
    , circle [ A.cx (f (cx + 0.36)), A.cy (f (y + 0.14)), A.r "0.06", A.fill "#fff6ea" ] []
    ]


{-| A log truck hauling red-barked timber.
-}
logTruck : Bool -> Float -> Float -> Float -> List (Svg msg)
logTruck right x y len =
    let
        cab =
            if right then
                x + len - 0.66

            else
                x

        bedX =
            if right then
                x

            else
                x + 0.72

        bedW =
            len - 0.72

        logRow dy =
            [ rect [ A.x (f bedX), A.y (f (y + dy)), A.width (f bedW), A.height "0.24", A.rx "0.12", A.fill "#8a3a2c" ] []
            , ellipse [ A.cx (f (if right then bedX + 0.08 else bedX + bedW - 0.08)), A.cy (f (y + dy + 0.12)), A.rx "0.08", A.ry "0.11", A.fill "#e0b07c" ] []
            ]
    in
    [ rect [ A.x (f bedX), A.y (f (y + 0.56)), A.width (f bedW), A.height "0.2", A.rx "0.04", A.fill "#3b3b44" ] [] ]
        ++ logRow 0.36
        ++ logRow 0.12
        ++ logRow -0.12
        ++ [ rect [ A.x (f (bedX + 0.3)), A.y (f (y - 0.14)), A.width "0.05", A.height "0.9", A.fill "#3b3b44" ] []
           , rect [ A.x (f (bedX + bedW - 0.35)), A.y (f (y - 0.14)), A.width "0.05", A.height "0.9", A.fill "#3b3b44" ] []
           , rect [ A.x (f cab), A.y (f (y + 0.06)), A.width "0.66", A.height "0.76", A.rx "0.16", A.fill "#2f6b48" ] []
           , rect [ A.x (f cab), A.y (f (y + 0.06)), A.width "0.66", A.height "0.58", A.rx "0.16", A.fill "#3f8a5e" ] []
           , rect [ A.x (f (if right then cab + 0.36 else cab + 0.1)), A.y (f (y + 0.14)), A.width "0.2", A.height "0.32", A.rx "0.05", A.fill "#cfe8ff" ] []
           ]


{-| A mossy log with toadstools sprouting from it, for crimson rivers.
-}
shroomLog : Float -> Float -> World.Mover -> Svg msg
shroomLog x y m =
    let
        cap dx s =
            g []
                [ rect [ A.x (f (x + dx - 0.025)), A.y (f (y + 0.12)), A.width "0.05", A.height "0.12", A.fill "#f4ead8" ] []
                , ellipse [ A.cx (f (x + dx)), A.cy (f (y + 0.12)), A.rx (f s), A.ry (f (s * 0.6)), A.fill "#d8323f" ] []
                , circle [ A.cx (f (x + dx - s * 0.3)), A.cy (f (y + 0.1)), A.r "0.02", A.fill "#fff6ea" ] []
                ]
    in
    g []
        [ rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f m.len), A.height "0.68", A.rx "0.3", A.fill "#4a2a24" ] []
        , rect [ A.x (f x), A.y (f (y + 0.14)), A.width (f m.len), A.height "0.62", A.rx "0.3", A.fill "#7a3f2e" ] []
        , rect [ A.x (f (x + 0.2)), A.y (f (y + 0.14)), A.width (f (m.len - 0.5)), A.height "0.14", A.rx "0.07", A.fill "#5f8a3e" ] []
        , ellipse [ A.cx (f (x + m.len - 0.2)), A.cy (f (y + 0.45)), A.rx "0.16", A.ry "0.27", A.fill "#c9915c" ] []
        , cap (m.len * 0.3) 0.11
        , cap (m.len * 0.38) 0.07
        , cap (m.len * 0.7) 0.09
        ]


{-| The North Pole's scenery: decorated fir trees, candy canes, stacks of
presents and the odd snowman.
-}
northPole : Float -> Float -> Int -> Svg msg
northPole x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82

        shadow =
            ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.8)), A.rx "0.4", A.ry "0.14", A.fill "rgba(60,80,120,0.18)" ] []

        tri w top bottom color =
            Svg.polygon [ A.points (f (cx - w) ++ "," ++ f bottom ++ " " ++ f (cx + w) ++ "," ++ f bottom ++ " " ++ f cx ++ "," ++ f top), A.fill color ] []
    in
    case modBy 6 h of
        0 ->
            -- A candy cane.
            g []
                [ shadow
                , Svg.path [ A.d ("M" ++ f (cx + 0.05) ++ " " ++ f base ++ " L" ++ f (cx + 0.05) ++ " " ++ f (base - 0.75) ++ " Q" ++ f (cx + 0.05) ++ " " ++ f (base - 1.0) ++ " " ++ f (cx - 0.15) ++ " " ++ f (base - 0.95) ++ " Q" ++ f (cx - 0.3) ++ " " ++ f (base - 0.9) ++ " " ++ f (cx - 0.28) ++ " " ++ f (base - 0.75)), A.stroke "#ffffff", A.strokeWidth "0.14", A.fill "none", A.strokeLinecap "round" ] []
                , Svg.path [ A.d ("M" ++ f (cx + 0.05) ++ " " ++ f base ++ " L" ++ f (cx + 0.05) ++ " " ++ f (base - 0.75) ++ " Q" ++ f (cx + 0.05) ++ " " ++ f (base - 1.0) ++ " " ++ f (cx - 0.15) ++ " " ++ f (base - 0.95) ++ " Q" ++ f (cx - 0.3) ++ " " ++ f (base - 0.9) ++ " " ++ f (cx - 0.28) ++ " " ++ f (base - 0.75)), A.stroke "#e8413a", A.strokeWidth "0.14", A.strokeDasharray "0.1 0.1", A.fill "none" ] []
                ]

        1 ->
            -- A stack of presents.
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.34)), A.y (f (base - 0.4)), A.width "0.44", A.height "0.4", A.rx "0.04", A.fill "#3fa65e" ] []
                , rect [ A.x (f (cx - 0.15)), A.y (f (base - 0.4)), A.width "0.06", A.height "0.4", A.fill "#ffd23f" ] []
                , rect [ A.x (f (cx + 0.06)), A.y (f (base - 0.3)), A.width "0.3", A.height "0.3", A.rx "0.04", A.fill "#e8413a" ] []
                , rect [ A.x (f (cx + 0.18)), A.y (f (base - 0.3)), A.width "0.05", A.height "0.3", A.fill "#ffffff" ] []
                , rect [ A.x (f (cx - 0.24)), A.y (f (base - 0.68)), A.width "0.3", A.height "0.28", A.rx "0.04", A.fill "#6fa8ff" ] []
                , rect [ A.x (f (cx - 0.12)), A.y (f (base - 0.68)), A.width "0.05", A.height "0.28", A.fill "#ffffff" ] []
                , circle [ A.cx (f (cx - 0.12)), A.cy (f (base - 0.7)), A.r "0.06", A.fill "#ffffff" ] []
                ]

        2 ->
            -- A snowman with a carrot nose and a scarf.
            g []
                [ shadow
                , circle [ A.cx (f cx), A.cy (f (base - 0.2)), A.r "0.24", A.fill "#ffffff" ] []
                , circle [ A.cx (f cx), A.cy (f (base - 0.56)), A.r "0.17", A.fill "#ffffff" ] []
                , rect [ A.x (f (cx - 0.16)), A.y (f (base - 0.44)), A.width "0.32", A.height "0.06", A.rx "0.03", A.fill "#e8413a" ] []
                , circle [ A.cx (f (cx - 0.06)), A.cy (f (base - 0.6)), A.r "0.022", A.fill "#2b2433" ] []
                , circle [ A.cx (f (cx + 0.06)), A.cy (f (base - 0.6)), A.r "0.022", A.fill "#2b2433" ] []
                , Svg.polygon [ A.points (f cx ++ "," ++ f (base - 0.56) ++ " " ++ f (cx + 0.16) ++ "," ++ f (base - 0.53) ++ " " ++ f cx ++ "," ++ f (base - 0.52)), A.fill "#ff8a3d" ] []
                , rect [ A.x (f (cx - 0.12)), A.y (f (base - 0.8)), A.width "0.24", A.height "0.06", A.fill "#2b2433" ] []
                , rect [ A.x (f (cx - 0.08)), A.y (f (base - 0.96)), A.width "0.16", A.height "0.18", A.fill "#2b2433" ] []
                ]

        _ ->
            -- A fir tree hung with baubles, a star on top.
            let
                bauble dx dy c =
                    circle [ A.cx (f (cx + dx)), A.cy (f (base + dy)), A.r "0.045", A.fill c ] []
            in
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.06)), A.y (f (base - 0.16)), A.width "0.12", A.height "0.16", A.fill "#7a5236" ] []
                , tri 0.42 (base - 0.62) (base - 0.12) "#2e8048"
                , tri 0.34 (base - 0.9) (base - 0.42) "#38955a"
                , tri 0.25 (base - 1.12) (base - 0.7) "#43a866"
                , Svg.path [ A.d ("M" ++ f (cx - 0.3) ++ " " ++ f (base - 0.3) ++ " Q" ++ f cx ++ " " ++ f (base - 0.18) ++ " " ++ f (cx + 0.3) ++ " " ++ f (base - 0.36)), A.stroke "#ffd23f", A.strokeWidth "0.03", A.fill "none" ] []
                , bauble -0.2 -0.24 "#e8413a"
                , bauble 0.16 -0.3 "#6fa8ff"
                , bauble -0.06 -0.56 "#ffd23f"
                , bauble 0.14 -0.62 "#e8413a"
                , bauble -0.08 -0.84 "#ff7eb6"
                , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (base - 1.24) ++ " l0.04 0.08 l0.09 0.01 l-0.07 0.06 l0.02 0.09 l-0.08 -0.05 l-0.08 0.05 l0.02 -0.09 l-0.07 -0.06 l0.09 -0.01 Z"), A.fill "#ffd23f" ] []
                ]


{-| Spooky Hollow's scenery: jack-o'-lanterns, crooked bare trees and
tombstones.
-}
spooky : Float -> Float -> Int -> Svg msg
spooky x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82

        shadow =
            ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.8)), A.rx "0.4", A.ry "0.14", A.fill "rgba(10,0,20,0.3)" ] []
    in
    case modBy 5 h of
        0 ->
            -- A crooked bare tree.
            g []
                [ shadow
                , Svg.path [ A.d ("M" ++ f (cx - 0.08) ++ " " ++ f base ++ " L" ++ f (cx - 0.04) ++ " " ++ f (base - 0.7) ++ " L" ++ f (cx - 0.3) ++ " " ++ f (base - 1.0) ++ " M" ++ f (cx - 0.04) ++ " " ++ f (base - 0.55) ++ " L" ++ f (cx + 0.28) ++ " " ++ f (base - 0.9) ++ " L" ++ f (cx + 0.36) ++ " " ++ f (base - 1.05) ++ " M" ++ f (cx + 0.14) ++ " " ++ f (base - 0.72) ++ " L" ++ f (cx + 0.06) ++ " " ++ f (base - 1.1)), A.stroke "#2e2433", A.strokeWidth "0.1", A.fill "none", A.strokeLinecap "round", A.strokeLinejoin "round" ] []
                , rect [ A.x (f (cx - 0.12)), A.y (f (base - 0.4)), A.width "0.16", A.height "0.4", A.rx "0.04", A.fill "#2e2433" ] []
                ]

        1 ->
            -- A tombstone.
            g []
                [ shadow
                , Svg.path [ A.d ("M" ++ f (cx - 0.24) ++ " " ++ f base ++ " L" ++ f (cx - 0.24) ++ " " ++ f (base - 0.5) ++ " Q" ++ f (cx - 0.24) ++ " " ++ f (base - 0.78) ++ " " ++ f cx ++ " " ++ f (base - 0.78) ++ " Q" ++ f (cx + 0.24) ++ " " ++ f (base - 0.78) ++ " " ++ f (cx + 0.24) ++ " " ++ f (base - 0.5) ++ " L" ++ f (cx + 0.24) ++ " " ++ f base ++ " Z"), A.fill "#8d8a9c" ] []
                , rect [ A.x (f (cx - 0.02)), A.y (f (base - 0.62)), A.width "0.04", A.height "0.24", A.fill "#6c6979" ] []
                , rect [ A.x (f (cx - 0.1)), A.y (f (base - 0.54)), A.width "0.2", A.height "0.04", A.fill "#6c6979" ] []
                , ellipse [ A.cx (f cx), A.cy (f base), A.rx "0.3", A.ry "0.06", A.fill "#3f5a35" ] []
                ]

        _ ->
            -- A jack-o'-lantern with a glowing face.
            g []
                [ shadow
                , circle [ A.cx (f cx), A.cy (f (base - 0.3)), A.r "0.5", A.fill "rgba(255,170,60,0.12)" ] []
                , ellipse [ A.cx (f cx), A.cy (f (base - 0.26)), A.rx "0.36", A.ry "0.28", A.fill "#d96a1e" ] []
                , ellipse [ A.cx (f cx), A.cy (f (base - 0.3)), A.rx "0.36", A.ry "0.28", A.fill "#ff8a2b" ] []
                , ellipse [ A.cx (f cx), A.cy (f (base - 0.3)), A.rx "0.13", A.ry "0.28", A.fill "none", A.stroke "#e2741f", A.strokeWidth "0.035" ] []
                , rect [ A.x (f (cx - 0.04)), A.y (f (base - 0.66)), A.width "0.08", A.height "0.12", A.rx "0.02", A.fill "#5a7a2e" ] []
                , Svg.polygon [ A.points (f (cx - 0.2) ++ "," ++ f (base - 0.34) ++ " " ++ f (cx - 0.08) ++ "," ++ f (base - 0.34) ++ " " ++ f (cx - 0.14) ++ "," ++ f (base - 0.44)), A.fill "#ffe066" ] []
                , Svg.polygon [ A.points (f (cx + 0.08) ++ "," ++ f (base - 0.34) ++ " " ++ f (cx + 0.2) ++ "," ++ f (base - 0.34) ++ " " ++ f (cx + 0.14) ++ "," ++ f (base - 0.44)), A.fill "#ffe066" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.2) ++ " " ++ f (base - 0.24) ++ " Q" ++ f cx ++ " " ++ f (base - 0.08) ++ " " ++ f (cx + 0.2) ++ " " ++ f (base - 0.24) ++ " l-0.06 0.03 l-0.04 -0.04 l-0.05 0.05 l-0.05 -0.05 l-0.05 0.05 l-0.05 -0.05 l-0.04 0.04 Z"), A.fill "#ffe066" ] []
                ]


{-| The sakura zone's scenery: mostly cherry trees in bloom, with bamboo,
stone lanterns and the odd little torii gate.
-}
sakura : Float -> Float -> Int -> Svg msg
sakura x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82

        shadow =
            ellipse [ A.cx (f (cx + 0.05)), A.cy (f (y + 0.8)), A.rx "0.42", A.ry "0.15", A.fill "rgba(60,30,40,0.2)" ] []
    in
    case modBy 7 h of
        0 ->
            -- Bamboo: three green canes with joints and a few leaves.
            g []
                (shadow
                    :: List.concatMap
                        (\k ->
                            let
                                bx =
                                    x + 0.2 + toFloat k * 0.22

                                hgt =
                                    0.95 + toFloat (modBy 3 (h // (k + 2))) * 0.15
                            in
                            [ rect [ A.x (f bx), A.y (f (base - hgt)), A.width "0.11", A.height (f hgt), A.rx "0.04", A.fill "#6cb95a" ] []
                            , rect [ A.x (f bx), A.y (f (base - hgt * 0.35)), A.width "0.11", A.height "0.03", A.fill "#4f9a43" ] []
                            , rect [ A.x (f bx), A.y (f (base - hgt * 0.7)), A.width "0.11", A.height "0.03", A.fill "#4f9a43" ] []
                            , ellipse [ A.cx (f (bx + 0.16)), A.cy (f (base - hgt * 0.75)), A.rx "0.12", A.ry "0.035", A.fill "#7fcb6a", A.transform ("rotate(-25 " ++ f (bx + 0.16) ++ " " ++ f (base - hgt * 0.75) ++ ")") ] []
                            ]
                        )
                        [ 0, 1, 2 ]
                )

        1 ->
            -- A stone lantern (toro) with a warm light.
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.22)), A.y (f (base - 0.1)), A.width "0.44", A.height "0.1", A.rx "0.02", A.fill "#9a9488" ] []
                , rect [ A.x (f (cx - 0.07)), A.y (f (base - 0.45)), A.width "0.14", A.height "0.36", A.fill "#b3ad9f" ] []
                , rect [ A.x (f (cx - 0.2)), A.y (f (base - 0.52)), A.width "0.4", A.height "0.08", A.rx "0.02", A.fill "#a39d90" ] []
                , rect [ A.x (f (cx - 0.15)), A.y (f (base - 0.76)), A.width "0.3", A.height "0.24", A.rx "0.03", A.fill "#c2bcae" ] []
                , rect [ A.x (f (cx - 0.08)), A.y (f (base - 0.7)), A.width "0.16", A.height "0.13", A.rx "0.02", A.fill "#ffd36b" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.3) ++ " " ++ f (base - 0.74) ++ " L" ++ f cx ++ " " ++ f (base - 0.98) ++ " L" ++ f (cx + 0.3) ++ " " ++ f (base - 0.74) ++ " Z"), A.fill "#8f897d" ] []
                , circle [ A.cx (f cx), A.cy (f (base - 1.0)), A.r "0.045", A.fill "#8f897d" ] []
                ]

        2 ->
            -- A small vermilion torii gate.
            g []
                [ shadow
                , rect [ A.x (f (x + 0.18)), A.y (f (base - 0.85)), A.width "0.1", A.height "0.85", A.fill "#d9483b" ] []
                , rect [ A.x (f (x + 0.72)), A.y (f (base - 0.85)), A.width "0.1", A.height "0.85", A.fill "#d9483b" ] []
                , rect [ A.x (f (x + 0.1)), A.y (f (base - 0.68)), A.width "0.8", A.height "0.07", A.fill "#d9483b" ] []
                , Svg.path [ A.d ("M" ++ f (x - 0.02) ++ " " ++ f (base - 0.86) ++ " Q" ++ f cx ++ " " ++ f (base - 0.8) ++ " " ++ f (x + 1.02) ++ " " ++ f (base - 0.86) ++ " L" ++ f (x + 0.98) ++ " " ++ f (base - 0.96) ++ " Q" ++ f cx ++ " " ++ f (base - 0.9) ++ " " ++ f (x + 0.02) ++ " " ++ f (base - 0.96) ++ " Z"), A.fill "#2f2a33" ] []
                , rect [ A.x (f (x + 0.06)), A.y (f (base - 0.86)), A.width "0.88", A.height "0.07", A.fill "#d9483b" ] []
                ]

        _ ->
            -- A cherry tree in bloom.
            let
                ( pink, deep ) =
                    if modBy 2 (h // 8) == 0 then
                        ( "#ffc6da", "#f29bbb" )

                    else
                        ( "#ffd9e6", "#f5adc8" )

                puff dx dy r =
                    g []
                        [ circle [ A.cx (f (cx + dx)), A.cy (f (base - 0.62 + dy + 0.04)), A.r (f r), A.fill deep ] []
                        , circle [ A.cx (f (cx + dx)), A.cy (f (base - 0.62 + dy)), A.r (f r), A.fill pink ] []
                        ]
            in
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.07)), A.y (f (base - 0.45)), A.width "0.14", A.height "0.45", A.fill "#6e4a3e" ] []
                , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (base - 0.35) ++ " l-0.2 -0.22 M" ++ f cx ++ " " ++ f (base - 0.4) ++ " l0.18 -0.2"), A.stroke "#6e4a3e", A.strokeWidth "0.07", A.strokeLinecap "round" ] []
                , puff -0.2 0.02 0.24
                , puff 0.2 0.0 0.25
                , puff 0 -0.16 0.28
                , circle [ A.cx (f (cx - 0.12)), A.cy (f (base - 0.86)), A.r "0.04", A.fill "#ffffff", A.opacity "0.7" ] []
                , circle [ A.cx (f (cx + 0.16)), A.cy (f (base - 0.7)), A.r "0.035", A.fill "#ffffff", A.opacity "0.6" ] []
                , circle [ A.cx (f (cx - 0.28)), A.cy (f (base - 0.56)), A.r "0.03", A.fill "#ffffff", A.opacity "0.6" ] []
                ]


rainbow : List String
rainbow =
    [ "#ff8fa3", "#ffb36b", "#ffe36b", "#8fe39a", "#7cc8ff", "#b49bff" ]


rainbowAt : Int -> String
rainbowAt i =
    List.drop (modBy 6 i) rainbow |> List.head |> Maybe.withDefault "#ff8fa3"


{-| The rainbow realm's trees: giant toadstools, swirly lollipops and
pastel crystals.
-}
whimsy : Float -> Float -> Int -> Svg msg
whimsy x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82

        shadow =
            ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.8)), A.rx "0.4", A.ry "0.14", A.fill "rgba(80,40,120,0.2)" ] []
    in
    case modBy 3 h of
        0 ->
            let
                ( cap, rim ) =
                    if modBy 2 (h // 4) == 0 then
                        ( "#ff7eb6", "#e05e98" )

                    else
                        ( "#8fd3ff", "#62b5ea" )
            in
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.11)), A.y (f (base - 0.42)), A.width "0.22", A.height "0.42", A.rx "0.08", A.fill "#fff6ea" ] []
                , ellipse [ A.cx (f cx), A.cy (f (base - 0.44)), A.rx "0.44", A.ry "0.24", A.fill rim ] []
                , ellipse [ A.cx (f cx), A.cy (f (base - 0.5)), A.rx "0.42", A.ry "0.26", A.fill cap ] []
                , circle [ A.cx (f (cx - 0.2)), A.cy (f (base - 0.55)), A.r "0.06", A.fill "#ffffff" ] []
                , circle [ A.cx (f (cx + 0.12)), A.cy (f (base - 0.64)), A.r "0.07", A.fill "#ffffff" ] []
                , circle [ A.cx (f (cx + 0.24)), A.cy (f (base - 0.48)), A.r "0.045", A.fill "#ffffff" ] []
                ]

        1 ->
            let
                r =
                    0.3

                cy =
                    base - 0.78
            in
            g []
                ([ shadow
                 , rect [ A.x (f (cx - 0.035)), A.y (f (cy + 0.1)), A.width "0.07", A.height (f (base - cy - 0.1)), A.rx "0.03", A.fill "#fff6ea" ] []
                 , circle [ A.cx (f cx), A.cy (f cy), A.r (f r), A.fill "#ffffff" ] []
                 ]
                    ++ List.indexedMap
                        (\i c ->
                            circle
                                [ A.cx (f cx)
                                , A.cy (f cy)
                                , A.r (f (r - 0.05 - toFloat i * 0.045))
                                , A.fill "none"
                                , A.stroke c
                                , A.strokeWidth "0.045"
                                ]
                                []
                        )
                        (List.drop (modBy 3 h) rainbow |> List.take 5)
                    ++ [ ellipse [ A.cx (f (cx - 0.1)), A.cy (f (cy - 0.14)), A.rx "0.08", A.ry "0.04", A.fill "rgba(255,255,255,0.7)" ] [] ]
                )

        _ ->
            let
                shard dx tall c =
                    g []
                        [ Svg.path [ A.d ("M" ++ f (cx + dx - 0.1) ++ " " ++ f base ++ " L" ++ f (cx + dx - 0.1) ++ " " ++ f (base - tall + 0.12) ++ " L" ++ f (cx + dx) ++ " " ++ f (base - tall) ++ " L" ++ f (cx + dx + 0.1) ++ " " ++ f (base - tall + 0.12) ++ " L" ++ f (cx + dx + 0.1) ++ " " ++ f base ++ " Z"), A.fill c ] []
                        , Svg.path [ A.d ("M" ++ f (cx + dx) ++ " " ++ f (base - tall) ++ " L" ++ f (cx + dx + 0.1) ++ " " ++ f (base - tall + 0.12) ++ " L" ++ f (cx + dx + 0.1) ++ " " ++ f base ++ " L" ++ f (cx + dx) ++ " " ++ f base ++ " Z"), A.fill "rgba(255,255,255,0.35)" ] []
                        ]
            in
            g []
                [ shadow
                , shard -0.18 0.55 (rainbowAt (h + 4))
                , shard 0.18 0.65 (rainbowAt (h + 2))
                , shard 0 0.95 (rainbowAt h)
                ]


{-| A fluffy cloud you can ride across the rainbow realm's rivers.
-}
cloud : Float -> Float -> World.Mover -> Svg msg
cloud x y m =
    let
        puffs =
            max 2 (round (m.len / 0.55))

        puff i =
            let
                px =
                    x + 0.3 + toFloat i * ((m.len - 0.6) / toFloat (puffs - 1))
            in
            circle [ A.cx (f px), A.cy (f (y + 0.38 - toFloat (modBy 2 i) * 0.06)), A.r "0.28", A.fill "#ffffff" ] []
    in
    g []
        ([ rect [ A.x (f x), A.y (f (y + 0.4)), A.width (f m.len), A.height "0.42", A.rx "0.21", A.fill "#e6dcff" ] []
         , rect [ A.x (f x), A.y (f (y + 0.32)), A.width (f m.len), A.height "0.42", A.rx "0.21", A.fill "#ffffff" ] []
         ]
            ++ List.map puff (List.range 0 (puffs - 1))
            ++ [ rect [ A.x (f (x + 0.2)), A.y (f (y + 0.2)), A.width (f (m.len * 0.3)), A.height "0.05", A.rx "0.025", A.fill "#fff0fa" ] [] ]
        )


{-| Volcano country: a basalt boulder with glowing cracks, a charred
stump, or now and then a little smoking cone.
-}
rock : Float -> Float -> Int -> Svg msg
rock x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82
    in
    case modBy 5 h of
        0 ->
            g []
                [ ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.8)), A.rx "0.44", A.ry "0.14", A.fill "rgba(20,10,10,0.3)" ] []
                , Svg.path [ A.d ("M" ++ f (x + 0.06) ++ " " ++ f base ++ " L" ++ f (cx - 0.14) ++ " " ++ f (base - 0.78) ++ " L" ++ f (cx + 0.14) ++ " " ++ f (base - 0.78) ++ " L" ++ f (x + 0.94) ++ " " ++ f base ++ " Z"), A.fill "#4a3b3a" ] []
                , Svg.path [ A.d ("M" ++ f (cx - 0.14) ++ " " ++ f (base - 0.78) ++ " L" ++ f (cx + 0.14) ++ " " ++ f (base - 0.78) ++ " L" ++ f (cx + 0.2) ++ " " ++ f (base - 0.6) ++ " L" ++ f (cx + 0.05) ++ " " ++ f (base - 0.52) ++ " L" ++ f (cx - 0.04) ++ " " ++ f (base - 0.64) ++ " L" ++ f (cx - 0.2) ++ " " ++ f (base - 0.6) ++ " Z"), A.fill "#ff7a2f" ] []
                , Svg.path [ A.d ("M" ++ f (cx + 0.02) ++ " " ++ f (base - 0.52) ++ " l-0.05 0.2 l0.07 0.16"), A.stroke "#ff9a3d", A.strokeWidth "0.05", A.fill "none", A.strokeLinecap "round" ] []
                , circle [ A.cx (f (cx - 0.04)), A.cy (f (base - 0.92)), A.r "0.1", A.fill "rgba(120,110,110,0.55)" ] []
                , circle [ A.cx (f (cx + 0.08)), A.cy (f (base - 1.06)), A.r "0.08", A.fill "rgba(120,110,110,0.4)" ] []
                ]

        1 ->
            g []
                [ ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.8)), A.rx "0.3", A.ry "0.1", A.fill "rgba(20,10,10,0.3)" ] []
                , rect [ A.x (f (cx - 0.12)), A.y (f (base - 0.62)), A.width "0.24", A.height "0.62", A.rx "0.06", A.fill "#2d2424" ] []
                , rect [ A.x (f (cx + 0.06)), A.y (f (base - 0.5)), A.width "0.24", A.height "0.07", A.rx "0.035", A.fill "#2d2424", A.transform ("rotate(-30 " ++ f (cx + 0.06) ++ " " ++ f (base - 0.46) ++ ")") ] []
                , rect [ A.x (f (cx - 0.1)), A.y (f (base - 0.3)), A.width "0.03", A.height "0.18", A.fill "#ff7a2f" ] []
                ]

        _ ->
            g []
                [ ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.8)), A.rx "0.44", A.ry "0.15", A.fill "rgba(20,10,10,0.3)" ] []
                , rect [ A.x (f (x + 0.08)), A.y (f (base - 0.6)), A.width "0.84", A.height "0.6", A.rx "0.24", A.fill "#352c2d" ] []
                , rect [ A.x (f (x + 0.08)), A.y (f (base - 0.62)), A.width "0.84", A.height "0.42", A.rx "0.22", A.fill "#54474a" ] []
                , Svg.path [ A.d ("M" ++ f (x + 0.22) ++ " " ++ f (base - 0.12) ++ " l0.18 -0.1 l0.14 0.04 l0.2 -0.12"), A.stroke "#ff8a3d", A.strokeWidth "0.045", A.fill "none", A.strokeLinecap "round", A.strokeLinejoin "round" ] []
                , rect [ A.x (f (x + 0.22)), A.y (f (base - 0.54)), A.width "0.24", A.height "0.07", A.rx "0.035", A.fill "rgba(255,255,255,0.14)" ] []
                ]


{-| A snowy pine: stacked tiers with white caps.
-}
pine : Float -> Float -> Int -> Svg msg
pine x y h =
    let
        tiers =
            2 + modBy 2 h

        cx =
            x + 0.5

        base =
            y + 0.62

        tier i =
            let
                w =
                    0.46 - toFloat i * 0.1

                ty =
                    base - toFloat i * 0.26
            in
            g []
                [ Svg.path [ A.d ("M" ++ f (cx - w) ++ " " ++ f ty ++ " L" ++ f cx ++ " " ++ f (ty - 0.42) ++ " L" ++ f (cx + w) ++ " " ++ f ty ++ " Z"), A.fill "#2f7a5a" ] []
                , Svg.path [ A.d ("M" ++ f (cx - w * 0.55) ++ " " ++ f (ty - 0.19) ++ " L" ++ f cx ++ " " ++ f (ty - 0.42) ++ " L" ++ f (cx + w * 0.55) ++ " " ++ f (ty - 0.19) ++ " Q" ++ f cx ++ " " ++ f (ty - 0.12) ++ " " ++ f (cx - w * 0.55) ++ " " ++ f (ty - 0.19) ++ " Z"), A.fill "#ffffff" ] []
                ]
    in
    g []
        (ellipse [ A.cx (f (x + 0.55)), A.cy (f (y + 0.8)), A.rx "0.4", A.ry "0.14", A.fill "rgba(40,70,110,0.18)" ] []
            :: rect [ A.x (f (x + 0.42)), A.y (f (base - 0.05)), A.width "0.16", A.height "0.25", A.fill "#7a5038" ] []
            :: List.map tier (List.range 0 (tiers - 1))
        )


{-| A cactus (or, now and then, a sandy rock).
-}
cactus : Float -> Float -> Int -> Svg msg
cactus x y h =
    let
        cx =
            x + 0.5

        tall =
            0.55 + toFloat (modBy 3 h) * 0.12

        base =
            y + 0.8
    in
    if modBy 4 h == 0 then
        g []
            [ ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.78)), A.rx "0.4", A.ry "0.14", A.fill "rgba(120,80,30,0.2)" ] []
            , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.22)), A.width "0.76", A.height "0.58", A.rx "0.22", A.fill "#b98b5a" ] []
            , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.22)), A.width "0.76", A.height "0.42", A.rx "0.22", A.fill "#d4a874" ] []
            ]

    else
        g []
            [ ellipse [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.8)), A.rx "0.32", A.ry "0.12", A.fill "rgba(120,80,30,0.2)" ] []
            , rect [ A.x (f (cx - 0.38)), A.y (f (base - tall * 0.75)), A.width "0.14", A.height (f (tall * 0.4)), A.rx "0.07", A.fill "#4f9a57" ] []
            , rect [ A.x (f (cx - 0.38)), A.y (f (base - tall * 0.4)), A.width "0.3", A.height "0.12", A.rx "0.06", A.fill "#4f9a57" ] []
            , rect [ A.x (f (cx + 0.24)), A.y (f (base - tall * 0.95)), A.width "0.14", A.height (f (tall * 0.45)), A.rx "0.07", A.fill "#4f9a57" ] []
            , rect [ A.x (f (cx + 0.08)), A.y (f (base - tall * 0.55)), A.width "0.3", A.height "0.12", A.rx "0.06", A.fill "#4f9a57" ] []
            , rect [ A.x (f (cx - 0.15)), A.y (f (base - tall - 0.1)), A.width "0.3", A.height (f (tall + 0.1)), A.rx "0.15", A.fill "#3f8a48" ] []
            , rect [ A.x (f (cx - 0.15)), A.y (f (base - tall - 0.1)), A.width "0.3", A.height (f (tall - 0.02)), A.rx "0.15", A.fill "#5cb065" ] []
            , rect [ A.x (f (cx - 0.07)), A.y (f (base - tall)), A.width "0.04", A.height (f (tall * 0.7)), A.rx "0.02", A.fill "rgba(255,255,255,0.25)" ] []
            , circle [ A.cx (f cx), A.cy (f (base - tall - 0.08)), A.r "0.06", A.fill "#ff8fb1" ] []
            ]


leafy : List ( String, String ) -> Float -> Float -> Int -> Svg msg
leafy greens x y h =
    let
        tiers =
            1 + modBy 3 h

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


{-| Regular cars wear colours that suit the zone they drive through.
-}
zoneCarColors : Int -> Bool -> List ( String, String )
zoneCarColors zone city =
    if city then
        carColors

    else
        case zone of
            1 ->
                [ ( "#e8eef5", "#c3cfdc" ), ( "#7fa7c9", "#5d86aa" ), ( "#c94b4b", "#a33838" ), ( "#5b6b82", "#45536a" ), ( "#a9c9e0", "#86a9c4" ), ( "#f0f0f0", "#cfd5dc" ) ]

            7 ->
                [ ( "#d63c3c", "#b02c2c" ), ( "#2f8f5b", "#21704a" ), ( "#f4f1ea", "#d6d0c4" ), ( "#e8b93a", "#c49529" ), ( "#c94b4b", "#a33838" ), ( "#3aa66b", "#2a8453" ) ]

            2 ->
                [ ( "#e0894a", "#bf6d33" ), ( "#d9b26a", "#b8914b" ), ( "#3fb5a8", "#2d9389" ), ( "#c4573f", "#a2432f" ), ( "#f2d49b", "#d4b578" ), ( "#8aa67a", "#6d885e" ) ]

            4 ->
                [ ( "#4a464b", "#2f2c31" ), ( "#c4372f", "#9e2821" ), ( "#e86a2c", "#c2531e" ), ( "#6b5d58", "#524641" ), ( "#8e2f2a", "#6f211d" ), ( "#f2a03d", "#cf8228" ) ]

            8 ->
                [ ( "#f08a24", "#c96c14" ), ( "#7a4fb0", "#5e3a8c" ), ( "#4a4252", "#332c3b" ), ( "#8bc34a", "#6a9c33" ), ( "#b5485a", "#913646" ), ( "#e8e3d0", "#c6c0a8" ) ]

            5 ->
                [ ( "#ffb3c7", "#e891a8" ), ( "#ffe08a", "#e6c266" ), ( "#a8e6cf", "#86c9b1" ), ( "#c7b8ff", "#a796e6" ), ( "#9fd8ff", "#7bb8e6" ), ( "#ffcfa1", "#e6af80" ) ]

            12 ->
                [ ( "#e8ebf2", "#c3c8d4" ), ( "#5b6bd6", "#4453b3" ), ( "#8fe3ff", "#62bfe0" ), ( "#9b7bea", "#7b5cc9" ), ( "#ff9b5a", "#e07a3a" ), ( "#3e4157", "#2b2e40" ) ]

            11 ->
                [ ( "#8e2f3a", "#6f2230" ), ( "#c4572f", "#a24423" ), ( "#e8a23d", "#c4832a" ), ( "#3f6b4e", "#2f5240" ), ( "#efe2c8", "#d2c3a5" ), ( "#6b4a6b", "#523852" ) ]

            9 ->
                [ ( "#ff7f6b", "#e0604d" ), ( "#3fc1d6", "#2aa0b4" ), ( "#ffd65c", "#e6b83a" ), ( "#7ed9b0", "#5cbb91" ), ( "#ffffff", "#dfe4ea" ), ( "#ff9fc4", "#e57ea4" ) ]

            13 ->
                [ ( "#ff9cc8", "#e67aa8" ), ( "#ffe08a", "#e6c266" ), ( "#9fdcff", "#7bbce6" ), ( "#c9a6ff", "#a886e6" ), ( "#b8f2a0", "#94d47c" ), ( "#ffb38a", "#e6936a" ) ]

            14 ->
                [ ( "#e8413a", "#c22e28" ), ( "#f4f5f8", "#d4d8e0" ), ( "#2f5fb3", "#244a8c" ), ( "#e8413a", "#c22e28" ), ( "#2f5fb3", "#244a8c" ), ( "#f4f5f8", "#d4d8e0" ) ]

            19 ->
                [ ( "#a86c3a", "#7d5532" ), ( "#d9413a", "#a83030" ), ( "#2b2433", "#1b1620" ), ( "#e8c25a", "#c49a2a" ), ( "#f4efe2", "#d6cfbf" ), ( "#1f86a8", "#186f8e" ) ]

            18 ->
                [ ( "#d64541", "#b23431" ), ( "#3f7fbf", "#2f6399" ), ( "#f4f1e8", "#d6d1c4" ), ( "#6aa84f", "#4f8a3a" ), ( "#ffd23f", "#e0b21c" ), ( "#8a5a33", "#6b4426" ) ]

            17 ->
                [ ( "#e8743a", "#c25a26" ), ( "#3f8fb3", "#2f7399" ), ( "#ffd23f", "#e6b81f" ), ( "#5e9447", "#477536" ), ( "#f4f1e8", "#d6d1c4" ), ( "#a0522d", "#7f4023" ) ]

            16 ->
                [ ( "#5f6b5a", "#4a5446" ), ( "#8c8577", "#6f695d" ), ( "#3f4a5c", "#2f3847" ), ( "#7a5a48", "#5f4537" ), ( "#b8b2a4", "#99938a" ), ( "#4f5f45", "#3d4a35" ) ]

            15 ->
                [ ( "#ff9cc8", "#e67aa8" ), ( "#9fe6c8", "#7cc9a8" ), ( "#ffe08a", "#e6c266" ), ( "#c9a6ff", "#a886e6" ), ( "#9fdcff", "#7bbce6" ), ( "#ffb38a", "#e6936a" ) ]

            6 ->
                [ ( "#f7b6c8", "#dd93a8" ), ( "#fbf3ea", "#ddd3c6" ), ( "#d9534f", "#b53e3a" ), ( "#3d4a6b", "#2c3752" ), ( "#e8c9a0", "#c9a87d" ), ( "#9cc5a1", "#7aa680" ) ]

            _ ->
                carColors


{-| Specials that float or roll rather than drive: no wheels, no lights.
-}
wheelless : Int -> Bool
wheelless look =
    List.member look [ World.ghost, World.boulder, World.sleigh, World.crab, World.dino, World.ufo, World.carriage, World.rollingBarrel, World.treasureWagon, World.cow ]


{-| Specials without headlights.
-}
unlit : Int -> Bool
unlit look =
    wheelless look || List.member look [ World.pumpkin, World.ladybug, World.cottonCandy, World.present, World.toothbrush, World.cupcakeCar, World.donutCar, World.macaronCar ]


{-| The everyday car shape: a body with a cabin on top and a windscreen.
-}
sedan : Bool -> Float -> Float -> Float -> String -> String -> List (Svg msg)
sedan right x y len body dark =
    let
        frontX =
            if right then
                x + len

            else
                x

        towards d =
            if right then
                frontX - d

            else
                frontX + d
    in
    [ rect [ A.x (f x), A.y (f (y + 0.12)), A.width (f len), A.height "0.7", A.rx "0.2", A.fill dark ] []
    , rect [ A.x (f x), A.y (f (y + 0.12)), A.width (f len), A.height "0.54", A.rx "0.2", A.fill body ] []
    , rect [ A.x (f (x + 0.3)), A.y (f (y + 0.0)), A.width (f (len - 0.6)), A.height "0.56", A.rx "0.14", A.fill dark ] []
    , rect [ A.x (f (x + 0.3)), A.y (f (y + 0.0)), A.width (f (len - 0.6)), A.height "0.44", A.rx "0.14", A.fill body ] []
    , rect [ A.x (f (if right then towards 0.48 else towards 0.3)), A.y (f (y + 0.06)), A.width "0.18", A.height "0.34", A.rx "0.05", A.fill "#cfe8ff" ] []
    ]


{-| A green tractor towing a little trailer of hay bales.
-}
tractor : Bool -> Float -> Float -> Float -> List (Svg msg)
tractor right x y len =
    let
        tx =
            if right then
                x + len - 1.0

            else
                x

        wx =
            if right then
                x

            else
                x + 1.05

        bigWheel =
            if right then
                tx + 0.3

            else
                tx + 0.7

        bale i =
            rect [ A.x (f (wx + 0.08 + toFloat i * 0.4)), A.y (f (y + 0.06)), A.width "0.36", A.height "0.36", A.rx "0.06", A.fill (if modBy 2 i == 0 then "#f2cf63" else "#e6bd4a") ] []
    in
    [ rect [ A.x (f wx), A.y (f (y + 0.38)), A.width "1.25", A.height "0.34", A.rx "0.06", A.fill "#9b6a3c" ] []
    , rect [ A.x (f wx), A.y (f (y + 0.38)), A.width "1.25", A.height "0.08", A.fill "#b8824f" ] []
    ]
        ++ List.map bale [ 0, 1, 2 ]
        ++ [ rect [ A.x (f (wx + 0.28)), A.y (f (y - 0.22)), A.width "0.36", A.height "0.3", A.rx "0.06", A.fill "#f2cf63" ] []
           , rect [ A.x (f tx), A.y (f (y + 0.24)), A.width "1.0", A.height "0.46", A.rx "0.14", A.fill "#2f8f46" ] []
           , rect [ A.x (f tx), A.y (f (y + 0.24)), A.width "1.0", A.height "0.32", A.rx "0.14", A.fill "#43b35c" ] []
           , rect [ A.x (f (if right then tx + 0.12 else tx + 0.5)), A.y (f (y - 0.2)), A.width "0.38", A.height "0.48", A.rx "0.06", A.fill "#2f8f46" ] []
           , rect [ A.x (f (if right then tx + 0.17 else tx + 0.55)), A.y (f (y - 0.14)), A.width "0.28", A.height "0.24", A.rx "0.04", A.fill "#cfe8ff" ] []
           , rect [ A.x (f (if right then tx + 0.78 else tx + 0.16)), A.y (f (y - 0.08)), A.width "0.07", A.height "0.34", A.fill "#3b3b44" ] []
           , circle [ A.cx (f bigWheel), A.cy (f (y + 0.66)), A.r "0.26", A.fill "#2c2f3a" ] []
           , circle [ A.cx (f bigWheel), A.cy (f (y + 0.66)), A.r "0.11", A.fill "#f2cf63" ] []
           ]


{-| A snowplow: an orange truck pushing a big yellow blade, beacon on top.
-}
snowplow : Bool -> Float -> Float -> Float -> List (Svg msg)
snowplow right x y len =
    let
        bladeX =
            if right then
                x + len - 0.22

            else
                x - 0.06

        cab =
            if right then
                x + len - 0.95

            else
                x + 0.22

        boxX =
            if right then
                x

            else
                x + 0.95
    in
    [ rect [ A.x (f boxX), A.y (f (y + 0.06)), A.width (f (len - 0.95)), A.height "0.72", A.rx "0.1", A.fill "#c75d1d" ] []
    , rect [ A.x (f boxX), A.y (f (y + 0.06)), A.width (f (len - 0.95)), A.height "0.56", A.rx "0.1", A.fill "#ef7d2d" ] []
    , rect [ A.x (f boxX), A.y (f (y + 0.02)), A.width (f (len - 0.95)), A.height "0.12", A.rx "0.06", A.fill "#ffffff" ] []
    , rect [ A.x (f cab), A.y (f (y - 0.02)), A.width "0.73", A.height "0.8", A.rx "0.14", A.fill "#c75d1d" ] []
    , rect [ A.x (f cab), A.y (f (y - 0.02)), A.width "0.73", A.height "0.62", A.rx "0.14", A.fill "#ef7d2d" ] []
    , rect [ A.x (f (if right then cab + 0.38 else cab + 0.1)), A.y (f (y + 0.06)), A.width "0.24", A.height "0.3", A.rx "0.05", A.fill "#cfe8ff" ] []
    , rect [ A.x (f (cab + 0.28)), A.y (f (y - 0.14)), A.width "0.18", A.height "0.12", A.rx "0.05", A.fill "#ffd23f" ] []
    , rect [ A.x (f bladeX), A.y (f (y - 0.04)), A.width "0.28", A.height "0.92", A.rx "0.06", A.fill "#d9a520" ] []
    , rect [ A.x (f bladeX), A.y (f (y - 0.04)), A.width "0.28", A.height "0.74", A.rx "0.06", A.fill "#ffd23f" ] []
    , Svg.path [ A.d ("M" ++ f (bladeX + 0.04) ++ " " ++ f (y + 0.1) ++ " l0.2 0.12 m-0.2 0.14 l0.2 0.12 m-0.2 0.14 l0.2 0.12"), A.stroke "#2b2433", A.strokeWidth "0.05" ] []
    ]


{-| Santa's sleigh, pulled by a reindeer with a red nose.
-}
sleigh : Bool -> Float -> Float -> Float -> List (Svg msg)
sleigh right x y len =
    let
        sx =
            if right then
                x

            else
                x + 0.8

        sw =
            len - 0.8

        deerX =
            if right then
                x + len - 0.62

            else
                x + 0.04

        noseX =
            if right then
                deerX + 0.62

            else
                deerX

        headX =
            if right then
                deerX + 0.48

            else
                deerX + 0.14

        runner =
            if right then
                "M" ++ f sx ++ " " ++ f (y + 0.82) ++ " l" ++ f sw ++ " 0 q0.2 0 0.18 -0.2"

            else
                "M" ++ f (sx + sw) ++ " " ++ f (y + 0.82) ++ " l" ++ f -sw ++ " 0 q-0.2 0 -0.18 -0.2"
    in
    [ Svg.path [ A.d runner, A.stroke "#e0b13a", A.strokeWidth "0.07", A.fill "none", A.strokeLinecap "round" ] []
    , rect [ A.x (f sx), A.y (f (y + 0.24)), A.width (f sw), A.height "0.5", A.rx "0.2", A.fill "#a3202a" ] []
    , rect [ A.x (f sx), A.y (f (y + 0.24)), A.width (f sw), A.height "0.38", A.rx "0.2", A.fill "#d6303b" ] []
    , rect [ A.x (f sx), A.y (f (y + 0.24)), A.width (f sw), A.height "0.07", A.rx "0.035", A.fill "#f2c94c" ] []
    , circle [ A.cx (f (sx + sw * (if right then 0.3 else 0.7))), A.cy (f (y + 0.1)), A.r "0.24", A.fill "#8a5a3a" ] []
    , circle [ A.cx (f (sx + sw * (if right then 0.66 else 0.34))), A.cy (f (y + 0.05)), A.r "0.2", A.fill "#d6303b" ] []
    , rect [ A.x (f (sx + sw * (if right then 0.66 else 0.34) - 0.2)), A.y (f (y + 0.17)), A.width "0.4", A.height "0.08", A.rx "0.04", A.fill "#ffffff" ] []
    , circle [ A.cx (f (sx + sw * (if right then 0.66 else 0.34))), A.cy (f (y - 0.2)), A.r "0.12", A.fill "#f6d2a8" ] []
    , Svg.path [ A.d ("M" ++ f (sx + sw * (if right then 0.66 else 0.34) - 0.13) ++ " " ++ f (y - 0.24) ++ " q0.13 -0.3 0.28 -0.04 z"), A.fill "#d6303b" ] []
    , circle [ A.cx (f (sx + sw * (if right then 0.66 else 0.34))), A.cy (f (y - 0.1)), A.r "0.09", A.fill "#ffffff" ] []
    , rect [ A.x (f (deerX + 0.06)), A.y (f (y + 0.24)), A.width "0.5", A.height "0.3", A.rx "0.14", A.fill "#a8743e" ] []
    , rect [ A.x (f (deerX + 0.1)), A.y (f (y + 0.5)), A.width "0.06", A.height "0.3", A.fill "#7a4f28" ] []
    , rect [ A.x (f (deerX + 0.44)), A.y (f (y + 0.5)), A.width "0.06", A.height "0.3", A.fill "#7a4f28" ] []
    , circle [ A.cx (f headX), A.cy (f (y + 0.12)), A.r "0.15", A.fill "#a8743e" ] []
    , Svg.path [ A.d ("M" ++ f (headX - 0.06) ++ " " ++ f (y - 0.0) ++ " l-0.08 -0.2 m0.04 0.08 l-0.1 -0.02 M" ++ f (headX + 0.06) ++ " " ++ f (y - 0.0) ++ " l0.08 -0.2 m-0.04 0.08 l0.1 -0.02"), A.stroke "#6b4423", A.strokeWidth "0.04", A.strokeLinecap "round", A.fill "none" ] []
    , circle [ A.cx (f noseX), A.cy (f (y + 0.16)), A.r "0.06", A.fill "#ff3b3b" ] []
    ]


{-| A present on wheels: wrapped paper, a ribbon and a bow.
-}
present : Float -> Float -> Float -> List (Svg msg)
present x y len =
    let
        cx =
            x + len / 2
    in
    [ rect [ A.x (f x), A.y (f (y + 0.04)), A.width (f len), A.height "0.78", A.rx "0.1", A.fill "#1f7a4d" ] []
    , rect [ A.x (f x), A.y (f (y + 0.04)), A.width (f len), A.height "0.62", A.rx "0.1", A.fill "#2fa866" ] []
    , rect [ A.x (f (cx - 0.08)), A.y (f (y + 0.04)), A.width "0.16", A.height "0.78", A.fill "#e63946" ] []
    , rect [ A.x (f x), A.y (f (y + 0.34)), A.width (f len), A.height "0.12", A.fill "#e63946" ] []
    , ellipse [ A.cx (f (cx - 0.15)), A.cy (f (y - 0.02)), A.rx "0.16", A.ry "0.1", A.fill "#e63946", A.transform ("rotate(-20 " ++ f (cx - 0.15) ++ " " ++ f y ++ ")") ] []
    , ellipse [ A.cx (f (cx + 0.15)), A.cy (f (y - 0.02)), A.rx "0.16", A.ry "0.1", A.fill "#e63946", A.transform ("rotate(20 " ++ f (cx + 0.15) ++ " " ++ f y ++ ")") ] []
    , circle [ A.cx (f cx), A.cy (f (y + 0.02)), A.r "0.07", A.fill "#b82632" ] []
    , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.1)), A.width "0.2", A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.4)" ] []
    ]


{-| A dune buggy: a sandy tub, a roll cage and chunky tyres.
-}
buggy : Bool -> Float -> Float -> Float -> List (Svg msg)
buggy right x y len =
    let
        tyre wx =
            circle [ A.cx (f (x + wx)), A.cy (f (y + 0.66)), A.r "0.2", A.fill "#2c2f3a" ] []

        cage =
            if right then
                "M" ++ f (x + 0.25) ++ " " ++ f (y + 0.34) ++ " l0.15 -0.42 l0.42 0 l0.22 0.42"

            else
                "M" ++ f (x + len - 0.25) ++ " " ++ f (y + 0.34) ++ " l-0.15 -0.42 l-0.42 0 l-0.22 0.42"
    in
    [ Svg.path [ A.d cage, A.stroke "#3b3b44", A.strokeWidth "0.07", A.fill "none", A.strokeLinejoin "round" ] []
    , circle [ A.cx (f (x + len / 2)), A.cy (f (y + 0.12)), A.r "0.13", A.fill "#ffd23f" ] []
    , rect [ A.x (f x), A.y (f (y + 0.28)), A.width (f len), A.height "0.42", A.rx "0.18", A.fill "#d9762f" ] []
    , rect [ A.x (f x), A.y (f (y + 0.28)), A.width (f len), A.height "0.3", A.rx "0.18", A.fill "#f5974a" ] []
    , tyre 0.28
    , tyre (len - 0.28)
    , circle [ A.cx (f (x + 0.28)), A.cy (f (y + 0.66)), A.r "0.07", A.fill "#d9d9d9" ] []
    , circle [ A.cx (f (x + len - 0.28)), A.cy (f (y + 0.66)), A.r "0.07", A.fill "#d9d9d9" ] []
    ]


{-| A fire truck: red, with a white stripe, a ladder and a beacon.
-}
fireTruck : Bool -> Float -> Float -> Float -> List (Svg msg)
fireTruck right x y len =
    let
        cab =
            if right then
                x + len - 0.72

            else
                x

        rung i =
            rect [ A.x (f (x + 0.25 + toFloat i * 0.22)), A.y (f (y - 0.16)), A.width "0.05", A.height "0.18", A.fill "#c9ced8" ] []
    in
    [ rect [ A.x (f x), A.y (f (y + 0.04)), A.width (f len), A.height "0.78", A.rx "0.14", A.fill "#a8201c" ] []
    , rect [ A.x (f x), A.y (f (y + 0.04)), A.width (f len), A.height "0.62", A.rx "0.14", A.fill "#e0302a" ] []
    , rect [ A.x (f x), A.y (f (y + 0.4)), A.width (f len), A.height "0.08", A.fill "#f4f5f8" ] []
    , rect [ A.x (f (x + 0.2)), A.y (f (y - 0.18)), A.width (f (len - 0.9)), A.height "0.05", A.fill "#c9ced8" ] []
    , rect [ A.x (f (x + 0.2)), A.y (f (y - 0.0)), A.width (f (len - 0.9)), A.height "0.05", A.fill "#c9ced8" ] []
    ]
        ++ List.map rung (List.range 0 (floor ((len - 0.95) / 0.22)))
        ++ [ rect [ A.x (f (if right then cab + 0.3 else cab + 0.1)), A.y (f (y + 0.1)), A.width "0.28", A.height "0.26", A.rx "0.05", A.fill "#cfe8ff" ] []
           , rect [ A.x (f (cab + 0.24)), A.y (f (y - 0.08)), A.width "0.24", A.height "0.12", A.rx "0.05", A.fill "#4fa3ff" ] []
           ]


{-| An ambulance: a white box body with a red stripe, a blue star on the
side and flashing lights on the roof.
-}
ambulance : Bool -> Float -> Float -> Float -> List (Svg msg)
ambulance right x y len =
    let
        cab =
            if right then
                x + len - 0.7

            else
                x

        boxX =
            if right then
                x

            else
                x + 0.6

        boxW =
            len - 0.6

        starX =
            boxX + boxW / 2

        arm deg =
            rect [ A.x (f (starX - 0.035)), A.y (f (y + 0.12)), A.width "0.07", A.height "0.3", A.rx "0.02", A.fill "#2f6fd6", A.transform ("rotate(" ++ String.fromInt deg ++ " " ++ f starX ++ " " ++ f (y + 0.27) ++ ")") ] []
    in
    [ rect [ A.x (f cab), A.y (f (y + 0.2)), A.width "0.7", A.height "0.62", A.rx "0.14", A.fill "#d7dbe3" ] []
    , rect [ A.x (f cab), A.y (f (y + 0.2)), A.width "0.7", A.height "0.48", A.rx "0.14", A.fill "#ffffff" ] []
    , rect [ A.x (f (if right then cab + 0.32 else cab + 0.12)), A.y (f (y + 0.26)), A.width "0.26", A.height "0.22", A.rx "0.05", A.fill "#cfe8ff" ] []
    , rect [ A.x (f boxX), A.y (f (y - 0.04)), A.width (f boxW), A.height "0.86", A.rx "0.12", A.fill "#d7dbe3" ] []
    , rect [ A.x (f boxX), A.y (f (y - 0.04)), A.width (f boxW), A.height "0.7", A.rx "0.12", A.fill "#fbfcfe" ] []
    , rect [ A.x (f boxX), A.y (f (y + 0.5)), A.width (f boxW), A.height "0.08", A.fill "#e0302a" ] []
    , rect [ A.x (f (if right then cab + 0.0 else cab)), A.y (f (y + 0.5)), A.width "0.7", A.height "0.08", A.fill "#e0302a" ] []
    , arm 0
    , arm 60
    , arm -60
    , rect [ A.x (f (boxX + 0.12)), A.y (f (y - 0.14)), A.width "0.16", A.height "0.1", A.rx "0.04", A.fill "#ff4b42" ] []
    , rect [ A.x (f (boxX + boxW - 0.28)), A.y (f (y - 0.14)), A.width "0.16", A.height "0.1", A.rx "0.04", A.fill "#4fa3ff" ] []
    ]


{-| A boulder rolling down from the volcano, with glowing cracks.
-}
boulder : Float -> Float -> Float -> List (Svg msg)
boulder x y len =
    let
        cx =
            x + len / 2
    in
    [ circle [ A.cx (f cx), A.cy (f (y + 0.4)), A.r "0.46", A.fill "#3a3236" ] []
    , circle [ A.cx (f (cx - 0.04)), A.cy (f (y + 0.36)), A.r "0.42", A.fill "#5a4f53" ] []
    , Svg.path [ A.d ("M" ++ f (cx - 0.25) ++ " " ++ f (y + 0.2) ++ " l0.16 0.12 l-0.04 0.18 l0.2 0.1 m0.08 -0.38 l0.1 0.16 l0.16 -0.02"), A.stroke "#ff8a3d", A.strokeWidth "0.045", A.fill "none", A.strokeLinecap "round", A.strokeLinejoin "round" ] []
    , ellipse [ A.cx (f (cx - 0.18)), A.cy (f (y + 0.1)), A.rx "0.1", A.ry "0.05", A.fill "rgba(255,255,255,0.18)" ] []
    ]


{-| A pumpkin coach: ribbed and orange, with a curly vine and a glowing
window.
-}
pumpkin : Float -> Float -> Float -> List (Svg msg)
pumpkin x y len =
    let
        cx =
            x + len / 2
    in
    [ ellipse [ A.cx (f cx), A.cy (f (y + 0.38)), A.rx (f (len / 2)), A.ry "0.42", A.fill "#d9661a" ] []
    , ellipse [ A.cx (f cx), A.cy (f (y + 0.36)), A.rx (f (len / 2 - 0.04)), A.ry "0.38", A.fill "#f5862b" ] []
    , ellipse [ A.cx (f cx), A.cy (f (y + 0.36)), A.rx "0.2", A.ry "0.38", A.fill "none", A.stroke "#d9661a", A.strokeWidth "0.04" ] []
    , ellipse [ A.cx (f cx), A.cy (f (y + 0.36)), A.rx (f (len / 2 - 0.22)), A.ry "0.38", A.fill "none", A.stroke "#d9661a", A.strokeWidth "0.04" ] []
    , rect [ A.x (f (cx - 0.05)), A.y (f (y - 0.14)), A.width "0.1", A.height "0.16", A.rx "0.03", A.fill "#4f7a2a" ] []
    , Svg.path [ A.d ("M" ++ f (cx + 0.04) ++ " " ++ f (y - 0.08) ++ " q0.2 -0.1 0.22 0.06 q0.02 0.1 -0.08 0.08"), A.stroke "#6aa33a", A.strokeWidth "0.03", A.fill "none", A.strokeLinecap "round" ] []
    , rect [ A.x (f (cx - 0.14)), A.y (f (y + 0.2)), A.width "0.28", A.height "0.24", A.rx "0.1", A.fill "#ffd86b" ] []
    , rect [ A.x (f (cx - 0.012)), A.y (f (y + 0.2)), A.width "0.024", A.height "0.24", A.fill "#d9661a" ] []
    ]


{-| A friendly ghost drifting along the road.
-}
ghost : Bool -> Float -> Float -> Float -> List (Svg msg)
ghost right x y len =
    let
        waves =
            max 3 (floor (len / 0.3))

        step =
            len / toFloat waves

        hem =
            String.concat (List.map (\_ -> " q" ++ f (-step / 4) ++ " -0.12 " ++ f (-step / 2) ++ " 0 q" ++ f (-step / 4) ++ " 0.12 " ++ f (-step / 2) ++ " 0") (List.range 1 waves))

        shape =
            "M" ++ f x ++ " " ++ f (y + 0.8) ++ " L" ++ f x ++ " " ++ f (y + 0.25) ++ " Q" ++ f x ++ " " ++ f (y - 0.2) ++ " " ++ f (x + 0.5) ++ " " ++ f (y - 0.2) ++ " L" ++ f (x + len - 0.5) ++ " " ++ f (y - 0.2) ++ " Q" ++ f (x + len) ++ " " ++ f (y - 0.2) ++ " " ++ f (x + len) ++ " " ++ f (y + 0.25) ++ " L" ++ f (x + len) ++ " " ++ f (y + 0.8) ++ hem ++ " Z"

        eyeX =
            if right then
                x + len - 0.55

            else
                x + 0.3
    in
    [ ellipse [ A.cx (f (x + len / 2)), A.cy (f (y + 0.95)), A.rx (f (len * 0.4)), A.ry "0.08", A.fill "rgba(0,0,0,0.18)" ] []
    , Svg.path [ A.d shape, A.fill "#f4f1ff", A.opacity "0.88" ] []
    , ellipse [ A.cx (f eyeX), A.cy (f (y + 0.12)), A.rx "0.06", A.ry "0.1", A.fill "#2b2433" ] []
    , ellipse [ A.cx (f (eyeX + 0.24)), A.cy (f (y + 0.12)), A.rx "0.06", A.ry "0.1", A.fill "#2b2433" ] []
    , ellipse [ A.cx (f (eyeX + 0.12)), A.cy (f (y + 0.36)), A.rx "0.07", A.ry "0.09", A.fill "#2b2433" ] []
    , ellipse [ A.cx (f (eyeX - 0.12)), A.cy (f (y + 0.26)), A.rx "0.05", A.ry "0.03", A.fill "#ffb3c7" ] []
    , ellipse [ A.cx (f (eyeX + 0.36)), A.cy (f (y + 0.26)), A.rx "0.05", A.ry "0.03", A.fill "#ffb3c7" ] []
    ]


{-| A cotton candy cart: a pink cloud of floss on a little cart.
-}
cottonCandy : Float -> Float -> Float -> List (Svg msg)
cottonCandy x y len =
    let
        cx =
            x + len / 2

        puff ( dx, dy, r ) c =
            circle [ A.cx (f (cx + dx)), A.cy (f (y + dy)), A.r (f r), A.fill c ] []
    in
    [ rect [ A.x (f (x + 0.08)), A.y (f (y + 0.4)), A.width (f (len - 0.16)), A.height "0.42", A.rx "0.1", A.fill "#7ec8e3" ] []
    , rect [ A.x (f (x + 0.08)), A.y (f (y + 0.4)), A.width (f (len - 0.16)), A.height "0.12", A.rx "0.06", A.fill "#ffffff" ] []
    , rect [ A.x (f (cx - 0.025)), A.y (f (y + 0.1)), A.width "0.05", A.height "0.36", A.fill "#f4e3c1" ] []
    ]
        ++ List.map (\p -> puff p "#f59ac0") [ ( -0.2, 0.1, 0.2 ), ( 0.2, 0.08, 0.2 ), ( 0, -0.06, 0.22 ), ( 0, 0.16, 0.2 ) ]
        ++ List.map (\p -> puff p "#ffc4dc") [ ( -0.16, 0.04, 0.12 ), ( 0.06, -0.1, 0.13 ), ( 0.2, 0.04, 0.1 ) ]


{-| A truck with a rainbow painted down its box.
-}
rainbowTruck : Bool -> Float -> Float -> Float -> List (Svg msg)
rainbowTruck right x y len =
    let
        cabX =
            if right then
                x + len - 0.72

            else
                x

        boxX =
            if right then
                x

            else
                x + 0.78

        boxW =
            len - 0.78

        band i c =
            rect [ A.x (f boxX), A.y (f (y + 0.0 + toFloat i * 0.1)), A.width (f boxW), A.height "0.1", A.fill c ] []
    in
    [ rect [ A.x (f boxX), A.y (f (y - 0.08)), A.width (f boxW), A.height "0.84", A.rx "0.1", A.fill "#dcd6f0" ] []
    , rect [ A.x (f boxX), A.y (f (y - 0.08)), A.width (f boxW), A.height "0.66", A.rx "0.1", A.fill "#ffffff" ] []
    ]
        ++ List.indexedMap band [ "#ff8fb1", "#ffb86b", "#ffe36b", "#8fe3a8", "#8fc8ff", "#c7a6ff" ]
        ++ [ rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.72", A.rx "0.16", A.fill "#a796e6" ] []
           , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.56", A.rx "0.16", A.fill "#c7b8ff" ] []
           , rect [ A.x (f (if right then cabX + 0.42 else cabX + 0.1)), A.y (f (y + 0.13)), A.width "0.2", A.height "0.4", A.rx "0.06", A.fill "#e8f6ff" ] []
           ]


{-| A long maki roll on wheels: nori outside, rice and filling showing at
the front end.
-}
makiRoll : Bool -> Float -> Float -> Float -> List (Svg msg)
makiRoll right x y len =
    let
        endX =
            if right then
                x + len - 0.3

            else
                x + 0.3
    in
    [ rect [ A.x (f x), A.y (f (y + 0.02)), A.width (f len), A.height "0.8", A.rx "0.3", A.fill "#14261c" ] []
    , rect [ A.x (f x), A.y (f (y + 0.02)), A.width (f len), A.height "0.64", A.rx "0.3", A.fill "#22402f" ] []
    , rect [ A.x (f (x + 0.3)), A.y (f (y + 0.1)), A.width (f (len - 0.9)), A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.18)" ] []
    , ellipse [ A.cx (f endX), A.cy (f (y + 0.4)), A.rx "0.3", A.ry "0.38", A.fill "#22402f" ] []
    , ellipse [ A.cx (f endX), A.cy (f (y + 0.4)), A.rx "0.25", A.ry "0.33", A.fill "#fbf8f1" ] []
    , ellipse [ A.cx (f (endX - 0.04)), A.cy (f (y + 0.36)), A.rx "0.09", A.ry "0.12", A.fill "#f47c48" ] []
    , ellipse [ A.cx (f (endX + 0.07)), A.cy (f (y + 0.48)), A.rx "0.06", A.ry "0.08", A.fill "#7cc46a" ] []
    , ellipse [ A.cx (f (endX + 0.06)), A.cy (f (y + 0.28)), A.rx "0.05", A.ry "0.06", A.fill "#ffd86b" ] []
    ]


{-| A police car: black and white with a light bar that flashes.
-}
police : Bool -> Float -> Float -> Float -> List (Svg msg)
police right x y len =
    sedan right x y len "#f4f5f8" "#1f2330"
        ++ [ rect [ A.x (f (x + 0.04)), A.y (f (y + 0.4)), A.width (f (len - 0.08)), A.height "0.14", A.fill "#1f2330" ] []
           , rect [ A.x (f (x + len / 2 - 0.2)), A.y (f (y - 0.1)), A.width "0.2", A.height "0.1", A.rx "0.03", A.fill "#ff3b4a" ] []
           , rect [ A.x (f (x + len / 2)), A.y (f (y - 0.1)), A.width "0.2", A.height "0.1", A.rx "0.03", A.fill "#3b8bff" ] []
           ]


{-| A taxi: yellow, a checker stripe and a lit sign on the roof.
-}
taxi : Bool -> Float -> Float -> Float -> List (Svg msg)
taxi right x y len =
    let
        check i =
            rect [ A.x (f (x + 0.1 + toFloat i * 0.1)), A.y (f (y + (if modBy 2 i == 0 then 0.42 else 0.48))), A.width "0.1", A.height "0.06", A.fill "#2b2433" ] []
    in
    sedan right x y len "#ffd23f" "#e0ab1a"
        ++ List.map check (List.range 0 (floor ((len - 0.2) / 0.1) - 1))
        ++ [ rect [ A.x (f (x + len / 2 - 0.17)), A.y (f (y - 0.13)), A.width "0.34", A.height "0.13", A.rx "0.04", A.fill "#fff6d0" ] [] ]


{-| A pizza delivery van with a giant slice on the roof.
-}
pizzaVan : Bool -> Float -> Float -> Float -> List (Svg msg)
pizzaVan right x y len =
    let
        cab =
            if right then
                x + len - 0.7

            else
                x

        sliceX =
            x + len / 2 - 0.1

        dot ( dx, dy ) =
            circle [ A.cx (f (sliceX + dx)), A.cy (f (y + dy)), A.r "0.05", A.fill "#c9302c" ] []
    in
    [ rect [ A.x (f x), A.y (f (y + 0.0)), A.width (f len), A.height "0.82", A.rx "0.16", A.fill "#d9dde6" ] []
    , rect [ A.x (f x), A.y (f (y + 0.0)), A.width (f len), A.height "0.66", A.rx "0.16", A.fill "#ffffff" ] []
    , rect [ A.x (f x), A.y (f (y + 0.4)), A.width (f len), A.height "0.12", A.fill "#2f8f46" ] []
    , rect [ A.x (f x), A.y (f (y + 0.52)), A.width (f len), A.height "0.06", A.fill "#e63946" ] []
    , rect [ A.x (f (if right then cab + 0.3 else cab + 0.1)), A.y (f (y + 0.08)), A.width "0.28", A.height "0.26", A.rx "0.05", A.fill "#cfe8ff" ] []
    , Svg.path [ A.d ("M" ++ f (sliceX - 0.4) ++ " " ++ f (y - 0.04) ++ " L" ++ f (sliceX + 0.4) ++ " " ++ f (y - 0.04) ++ " L" ++ f sliceX ++ " " ++ f (y - 0.42) ++ " Z"), A.fill "#ffcf5c" ] []
    , rect [ A.x (f (sliceX - 0.44)), A.y (f (y - 0.1)), A.width "0.88", A.height "0.08", A.rx "0.04", A.fill "#d99a3d" ] []
    ]
        ++ List.map dot [ ( -0.15, -0.16 ), ( 0.12, -0.18 ), ( 0, -0.3 ) ]


{-| A ladybug car: a red shell with black spots, a black head and
antennae.
-}
ladybug : Bool -> Float -> Float -> Float -> List (Svg msg)
ladybug right x y len =
    let
        headX =
            if right then
                x + len - 0.12

            else
                x + 0.12

        shellX =
            if right then
                x

            else
                x + 0.22

        spot ( dx, dy ) =
            circle [ A.cx (f (shellX + dx)), A.cy (f (y + dy)), A.r "0.08", A.fill "#2b2433" ] []

        sw =
            len - 0.22

        tip =
            if right then
                0.14

            else
                -0.14
    in
    [ circle [ A.cx (f headX), A.cy (f (y + 0.38)), A.r "0.2", A.fill "#2b2433" ] []
    , Svg.path [ A.d ("M" ++ f headX ++ " " ++ f (y + 0.22) ++ " q" ++ f tip ++ " -0.2 " ++ f (tip * 1.4) ++ " -0.32 M" ++ f headX ++ " " ++ f (y + 0.24) ++ " q" ++ f (tip * 0.4) ++ " -0.24 " ++ f (tip * 0.6) ++ " -0.36"), A.stroke "#2b2433", A.strokeWidth "0.03", A.fill "none" ] []
    , rect [ A.x (f shellX), A.y (f (y + 0.04)), A.width (f sw), A.height "0.76", A.rx "0.36", A.fill "#b8231f" ] []
    , rect [ A.x (f shellX), A.y (f (y + 0.04)), A.width (f sw), A.height "0.62", A.rx "0.32", A.fill "#e8413a" ] []
    , rect [ A.x (f (shellX + sw / 2 - 0.015)), A.y (f (y + 0.06)), A.width "0.03", A.height "0.6", A.fill "#2b2433" ] []
    ]
        ++ List.map spot [ ( 0.22, 0.24 ), ( sw - 0.22, 0.24 ), ( 0.3, 0.5 ), ( sw - 0.3, 0.5 ) ]
        ++ [ ellipse [ A.cx (f (shellX + 0.3)), A.cy (f (y + 0.12)), A.rx "0.12", A.ry "0.04", A.fill "rgba(255,255,255,0.4)" ] [] ]


{-| The legendary toothbrush car: a golden handle, a head of mint-and-white
bristles at the front, a swirl of toothpaste on top, and sparkles.
-}
toothbrush : Bool -> Float -> Float -> Float -> List (Svg msg)
toothbrush right x y len =
    let
        headW =
            0.8

        headX =
            if right then
                x + len - headW

            else
                x

        handleX =
            if right then
                x

            else
                x + headW - 0.1

        handleW =
            len - headW + 0.1

        bristle i =
            let
                bx =
                    headX + 0.06 + toFloat i * 0.1
            in
            rect [ A.x (f bx), A.y (f (y + 0.0)), A.width "0.08", A.height "0.46", A.rx "0.03", A.fill (if modBy 2 i == 0 then "#ffffff" else "#6fd6d0") ] []

        sparkle ( sx, sy, sr ) =
            Svg.path
                [ A.d ("M" ++ f sx ++ " " ++ f (sy - sr) ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f (sx + sr) ++ " " ++ f sy ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f sx ++ " " ++ f (sy + sr) ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f (sx - sr) ++ " " ++ f sy ++ " Q" ++ f sx ++ " " ++ f sy ++ " " ++ f sx ++ " " ++ f (sy - sr) ++ " Z")
                , A.fill "#fff6b0"
                ]
                []

        pasteX =
            headX + 0.08
    in
    [ ellipse [ A.cx (f (x + len / 2)), A.cy (f (y + 0.45)), A.rx (f (len * 0.6)), A.ry "0.5", A.fill "rgba(255,220,90,0.3)" ] []
    , rect [ A.x (f handleX), A.y (f (y + 0.26)), A.width (f handleW), A.height "0.52", A.rx "0.22", A.fill "#d49a1a" ] []
    , rect [ A.x (f handleX), A.y (f (y + 0.26)), A.width (f handleW), A.height "0.4", A.rx "0.2", A.fill "#f6c53a" ] []
    , rect [ A.x (f (handleX + 0.2)), A.y (f (y + 0.38)), A.width (f (handleW - 0.5)), A.height "0.06", A.rx "0.03", A.fill "rgba(255,255,255,0.55)" ] []
    , rect [ A.x (f (handleX + handleW * 0.35)), A.y (f (y + 0.47)), A.width (f (handleW * 0.3)), A.height "0.12", A.rx "0.06", A.fill "#7a5cff" ] []
    , rect [ A.x (f headX), A.y (f (y + 0.4)), A.width (f headW), A.height "0.38", A.rx "0.12", A.fill "#d49a1a" ] []
    , rect [ A.x (f headX), A.y (f (y + 0.4)), A.width (f headW), A.height "0.3", A.rx "0.1", A.fill "#f6c53a" ] []
    ]
        ++ List.map bristle (List.range 0 6)
        ++ [ Svg.path
                [ A.d ("M" ++ f pasteX ++ " " ++ f (y + 0.02) ++ " q0.1 -0.18 0.2 -0.04 q0.1 -0.18 0.2 -0.04 q0.1 -0.18 0.24 -0.02 q-0.32 0.08 -0.64 0.1 z")
                , A.fill "#ffffff"
                ]
                []
           , Svg.path [ A.d ("M" ++ f (pasteX + 0.08) ++ " " ++ f (y - 0.04) ++ " q0.12 -0.08 0.22 0 q0.1 -0.08 0.22 0"), A.stroke "#4fb3ff", A.strokeWidth "0.035", A.fill "none", A.strokeLinecap "round" ] []
           ]
        ++ List.map sparkle [ ( x + len * 0.3, y + 0.16, 0.09 ), ( x + len * 0.6, y + 0.22, 0.06 ), ( x + len * 0.15, y + 0.82, 0.05 ) ]


-- BIRTHDAY AND THE FOURTH OF JULY


{-| A five-pointed star centred at (cx, cy).
-}
star : Float -> Float -> Float -> String -> Svg msg
star cx cy r color =
    let
        pt k =
            let
                a =
                    -pi / 2 + toFloat k * pi / 5

                d =
                    if modBy 2 k == 0 then
                        r

                    else
                        r * 0.45
            in
            f (cx + cos a * d) ++ " " ++ f (cy + sin a * d)
    in
    Svg.polygon [ A.points (String.join " " (List.map pt (List.range 0 9))), A.fill color ] []


{-| A birthday cake where a tree would be: one or two tiers, dripping
frosting, sprinkles and lit candles.
-}
cake : Float -> Float -> Int -> Svg msg
cake x y h =
    let
        looks =
            [ ( "#ffb3d1", "#e68fb3", "#ffffff" ), ( "#fff1c9", "#e6d2a0", "#ff8fc8" ), ( "#c9e8ff", "#a3cbe8", "#ffffff" ), ( "#8a5a3b", "#6b442c", "#ffd1e6" ) ]

        ( top, side, icing ) =
            List.drop (modBy 4 (h // 8)) looks |> List.head |> Maybe.withDefault ( "#ffb3d1", "#e68fb3", "#ffffff" )

        tall =
            modBy 2 (h // 32) == 0

        cx =
            x + 0.5

        base =
            y + 0.84

        tier w hgt bottom =
            [ rect [ A.x (f (cx - w / 2)), A.y (f (bottom - hgt)), A.width (f w), A.height (f hgt), A.rx "0.06", A.fill side ] []
            , rect [ A.x (f (cx - w / 2)), A.y (f (bottom - hgt - 0.04)), A.width (f w), A.height "0.16", A.rx "0.06", A.fill top ] []
            , Svg.path [ A.d ("M" ++ f (cx - w / 2) ++ " " ++ f (bottom - hgt + 0.04) ++ " q" ++ f (w / 8) ++ " 0.14 " ++ f (w / 4) ++ " 0 q" ++ f (w / 8) ++ " 0.1 " ++ f (w / 4) ++ " 0 q" ++ f (w / 8) ++ " 0.14 " ++ f (w / 4) ++ " 0 q" ++ f (w / 8) ++ " 0.1 " ++ f (w / 4) ++ " 0 v-0.08 h" ++ f -w ++ " z"), A.fill icing ] []
            ]

        lowerTop =
            base - 0.36

        upperTop =
            lowerTop - 0.3

        topY =
            if tall then
                upperTop

            else
                lowerTop

        candleAt dx =
            g []
                [ rect [ A.x (f (cx + dx - 0.025)), A.y (f (topY - 0.22)), A.width "0.05", A.height "0.2", A.rx "0.02", A.fill (if dx < 0 then "#4fc3f7" else "#ffd23f") ] []
                , ellipse [ A.cx (f (cx + dx)), A.cy (f (topY - 0.27)), A.rx "0.035", A.ry "0.06", A.fill "#ff9b2e" ] []
                , ellipse [ A.cx (f (cx + dx)), A.cy (f (topY - 0.26)), A.rx "0.018", A.ry "0.03", A.fill "#fff3a8" ] []
                ]
    in
    g []
        ([ ellipse [ A.cx (f (x + 0.55)), A.cy (f (y + 0.84)), A.rx "0.44", A.ry "0.14", A.fill "rgba(120,40,80,0.18)" ] []
         , ellipse [ A.cx (f cx), A.cy (f (base - 0.02)), A.rx "0.44", A.ry "0.1", A.fill "#ffffff" ] []
         ]
            ++ tier 0.76 0.36 base
            ++ (if tall then
                    tier 0.5 0.3 lowerTop

                else
                    []
               )
            ++ List.map candleAt [ -0.12, 0.12 ]
        )


{-| A candle floating on its side for birthday rivers: striped wax and a
little flame at the front.
-}
candle : Bool -> Float -> Float -> World.Mover -> Svg msg
candle right x y m =
    let
        ( wax, shade, stripe ) =
            case modBy 3 (round (m.at * 7)) of
                0 ->
                    ( "#ffb3d1", "#e68fb3", "#ffffff" )

                1 ->
                    ( "#9fdcff", "#7bbce6", "#ffffff" )

                _ ->
                    ( "#fff1a8", "#e6d47e", "#ff8fc8" )

        wickX =
            if right then
                x + m.len + 0.02

            else
                x - 0.02

        flameX =
            if right then
                wickX + 0.14

            else
                wickX - 0.14

        stripes =
            List.range 0 (floor (m.len / 0.35) - 1)
                |> List.map
                    (\i ->
                        let
                            sx =
                                x + 0.18 + toFloat i * 0.35
                        in
                        Svg.path [ A.d ("M" ++ f sx ++ " " ++ f (y + 0.2) ++ " l0.16 0.5"), A.stroke stripe, A.strokeWidth "0.07", A.strokeLinecap "round" ] []
                    )
    in
    g []
        ([ rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f m.len), A.height "0.62", A.rx "0.14", A.fill shade ] []
         , rect [ A.x (f x), A.y (f (y + 0.16)), A.width (f m.len), A.height "0.56", A.rx "0.14", A.fill wax ] []
         ]
            ++ stripes
            ++ [ rect [ A.x (f (x + 0.1)), A.y (f (y + 0.22)), A.width (f (m.len - 0.2)), A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.5)" ] []
               , rect [ A.x (f (min wickX (wickX + (if right then 0 else -0.08)))), A.y (f (y + 0.42)), A.width "0.08", A.height "0.03", A.fill "#3b2f2a" ] []
               , ellipse [ A.cx (f flameX), A.cy (f (y + 0.43)), A.rx "0.12", A.ry "0.08", A.fill "#ff9b2e" ] []
               , ellipse [ A.cx (f flameX), A.cy (f (y + 0.43)), A.rx "0.06", A.ry "0.04", A.fill "#fff3a8" ] []
               ]
        )


{-| A little car with a cake on its roof and a balloon tied on.
-}
birthdayCar : Float -> Float -> Float -> List (Svg msg)
birthdayCar x y len =
    let
        cx =
            x + len / 2
    in
    [ rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f len), A.height "0.6", A.rx "0.2", A.fill "#e67aa8" ] []
    , rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f len), A.height "0.46", A.rx "0.2", A.fill "#ff9cc8" ] []
    , rect [ A.x (f (cx - 0.3)), A.y (f (y + 0.02)), A.width "0.6", A.height "0.34", A.rx "0.06", A.fill "#ffffff" ] []
    , rect [ A.x (f (cx - 0.3)), A.y (f (y - 0.02)), A.width "0.6", A.height "0.12", A.rx "0.06", A.fill "#fff1c9" ] []
    , Svg.path [ A.d ("M" ++ f (cx - 0.3) ++ " " ++ f (y + 0.08) ++ " q0.075 0.1 0.15 0 q0.075 0.1 0.15 0 q0.075 0.1 0.15 0 q0.075 0.1 0.15 0"), A.stroke "#ff6fa8", A.strokeWidth "0.04", A.fill "none" ] []
    , rect [ A.x (f (cx - 0.02)), A.y (f (y - 0.18)), A.width "0.04", A.height "0.16", A.fill "#4fc3f7" ] []
    , ellipse [ A.cx (f cx), A.cy (f (y - 0.22)), A.rx "0.03", A.ry "0.05", A.fill "#ff9b2e" ] []
    , Svg.path [ A.d ("M" ++ f (x + 0.15) ++ " " ++ f (y + 0.3) ++ " q-0.1 -0.3 0 -0.55"), A.stroke "#ffffff", A.strokeWidth "0.015", A.fill "none" ] []
    , ellipse [ A.cx (f (x + 0.15)), A.cy (f (y - 0.38)), A.rx "0.13", A.ry "0.16", A.fill "#ffd23f" ] []
    , ellipse [ A.cx (f (x + 0.11)), A.cy (f (y - 0.43)), A.rx "0.03", A.ry "0.05", A.fill "rgba(255,255,255,0.6)" ] []
    ]


{-| A truck carrying a giant wrapped present, bow and all.
-}
birthdayTruck : Bool -> Float -> Float -> Float -> List (Svg msg)
birthdayTruck right x y len =
    let
        cabX =
            if right then
                x + len - 0.72

            else
                x

        boxX =
            if right then
                x

            else
                x + 0.78

        boxW =
            len - 0.78

        bx =
            boxX + boxW / 2
    in
    [ rect [ A.x (f boxX), A.y (f (y - 0.1)), A.width (f boxW), A.height "0.86", A.rx "0.06", A.fill "#7f6be0" ] []
    , rect [ A.x (f boxX), A.y (f (y - 0.1)), A.width (f boxW), A.height "0.66", A.rx "0.06", A.fill "#a08cff" ] []
    , rect [ A.x (f (bx - 0.07)), A.y (f (y - 0.1)), A.width "0.14", A.height "0.86", A.fill "#ffd23f" ] []
    , rect [ A.x (f boxX), A.y (f (y + 0.2)), A.width (f boxW), A.height "0.12", A.fill "#ffd23f" ] []
    , ellipse [ A.cx (f (bx - 0.14)), A.cy (f (y - 0.16)), A.rx "0.15", A.ry "0.09", A.fill "#ffc21a", A.transform ("rotate(-20 " ++ f (bx - 0.14) ++ " " ++ f (y - 0.16) ++ ")") ] []
    , ellipse [ A.cx (f (bx + 0.14)), A.cy (f (y - 0.16)), A.rx "0.15", A.ry "0.09", A.fill "#ffc21a", A.transform ("rotate(20 " ++ f (bx + 0.14) ++ " " ++ f (y - 0.16) ++ ")") ] []
    , circle [ A.cx (f bx), A.cy (f (y - 0.13)), A.r "0.06", A.fill "#ffd23f" ] []
    , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.72", A.rx "0.16", A.fill "#e67aa8" ] []
    , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.56", A.rx "0.16", A.fill "#ff9cc8" ] []
    , rect [ A.x (f (if right then cabX + 0.42 else cabX + 0.1)), A.y (f (y + 0.13)), A.width "0.2", A.height "0.4", A.rx "0.06", A.fill "#cfe8ff" ] []
    ]


{-| A blue car with white stars and a red racing stripe.
-}
starCar : Bool -> Float -> Float -> Float -> List (Svg msg)
starCar right x y len =
    [ rect [ A.x (f x), A.y (f (y + 0.12)), A.width (f len), A.height "0.7", A.rx "0.2", A.fill "#244a8c" ] []
    , rect [ A.x (f x), A.y (f (y + 0.12)), A.width (f len), A.height "0.54", A.rx "0.2", A.fill "#2f5fb3" ] []
    , rect [ A.x (f x), A.y (f (y + 0.4)), A.width (f len), A.height "0.1", A.fill "#e8413a" ] []
    , rect [ A.x (f (x + 0.3)), A.y (f y), A.width (f (len - 0.6)), A.height "0.44", A.rx "0.14", A.fill "#f4f5f8" ] []
    , rect [ A.x (f (if right then x + len - 0.55 else x + 0.35)), A.y (f (y + 0.06)), A.width "0.2", A.height "0.3", A.rx "0.05", A.fill "#cfe8ff" ] []
    , star (x + 0.25) (y + 0.26) 0.08 "#ffffff"
    , star (x + len - 0.25) (y + 0.26) 0.08 "#ffffff"
    , star (x + len / 2) (y + 0.66) 0.07 "#ffffff"
    ]


{-| A parade float: a flatbed in a red, white and blue skirt, with a big
star and two little flags waving.
-}
paradeFloat : Bool -> Float -> Float -> Float -> List (Svg msg)
paradeFloat right x y len =
    let
        cabX =
            if right then
                x + len - 0.66

            else
                x

        bedX =
            if right then
                x

            else
                x + 0.7

        bedW =
            len - 0.7

        skirt i =
            rect [ A.x (f (bedX + toFloat i * 0.2)), A.y (f (y + 0.34)), A.width "0.2", A.height "0.44", A.fill (if modBy 2 i == 0 then "#e8413a" else "#ffffff") ] []

        flag fx =
            g []
                [ rect [ A.x (f fx), A.y (f (y - 0.5)), A.width "0.03", A.height "0.6", A.fill "#8a8f9c" ] []
                , rect [ A.x (f (fx + 0.03)), A.y (f (y - 0.5)), A.width "0.26", A.height "0.17", A.fill "#e8413a" ] []
                , rect [ A.x (f (fx + 0.03)), A.y (f (y - 0.45)), A.width "0.26", A.height "0.04", A.fill "#ffffff" ] []
                , rect [ A.x (f (fx + 0.03)), A.y (f (y - 0.5)), A.width "0.11", A.height "0.09", A.fill "#2f5fb3" ] []
                ]
    in
    List.map skirt (List.range 0 (floor (bedW / 0.2) - 1))
        ++ [ rect [ A.x (f bedX), A.y (f (y + 0.1)), A.width (f bedW), A.height "0.26", A.rx "0.05", A.fill "#2f5fb3" ] []
           , star (bedX + bedW / 2) (y - 0.05) 0.34 "#ffffff"
           , star (bedX + bedW / 2) (y - 0.05) 0.2 "#e8413a"
           , flag (bedX + 0.1)
           , flag (bedX + bedW - 0.35)
           , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.66", A.height "0.76", A.rx "0.16", A.fill "#c22e28" ] []
           , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.66", A.height "0.58", A.rx "0.16", A.fill "#e8413a" ] []
           , rect [ A.x (f (if right then cabX + 0.36 else cabX + 0.1)), A.y (f (y + 0.14)), A.width "0.2", A.height "0.32", A.rx "0.05", A.fill "#cfe8ff" ] []
           ]


{-| A flagpole flying a stars-and-stripes flag.
-}
flagpole : Float -> Float -> Int -> Svg msg
flagpole x y h =
    let
        px =
            x + 0.3

        top =
            y - 0.7

        stripe i =
            rect [ A.x (f (px + 0.04)), A.y (f (top + 0.04 + toFloat i * 0.06)), A.width "0.5", A.height "0.06", A.fill (if modBy 2 i == 0 then "#e8413a" else "#ffffff") ] []
    in
    g []
        ([ ellipse [ A.cx (f (x + 0.5)), A.cy (f (y + 0.82)), A.rx "0.32", A.ry "0.1", A.fill "rgba(30,60,20,0.22)" ] []
         , rect [ A.x (f (px - 0.12)), A.y (f (y + 0.66)), A.width "0.28", A.height "0.14", A.rx "0.03", A.fill "#b9b2a6" ] []
         , rect [ A.x (f px), A.y (f top), A.width "0.05", A.height (f (y + 0.72 - top)), A.fill "#c9ccd4" ] []
         , circle [ A.cx (f (px + 0.025)), A.cy (f (top - 0.03)), A.r "0.05", A.fill "#ffd23f" ] []
         ]
            ++ List.map stripe (List.range 0 6)
            ++ [ rect [ A.x (f (px + 0.04)), A.y (f (top + 0.04)), A.width "0.22", A.height "0.24", A.fill "#2f5fb3" ] []
               , circle [ A.cx (f (px + 0.1)), A.cy (f (top + 0.1)), A.r "0.02", A.fill "#ffffff" ] []
               , circle [ A.cx (f (px + 0.2)), A.cy (f (top + 0.1)), A.r "0.02", A.fill "#ffffff" ] []
               , circle [ A.cx (f (px + 0.15)), A.cy (f (top + 0.17)), A.r "0.02", A.fill "#ffffff" ] []
               , circle [ A.cx (f (px + 0.1)), A.cy (f (top + 0.23)), A.r "0.02", A.fill "#ffffff" ] []
               , circle [ A.cx (f (px + 0.2)), A.cy (f (top + 0.23)), A.r "0.02", A.fill "#ffffff" ] []
               ]
        )


{-| A tiny flag stuck in a log on the Fourth of July.
-}
flagOnLog : Float -> Float -> World.Mover -> Svg msg
flagOnLog x y m =
    let
        fx =
            x + m.len / 2
    in
    g []
        [ rect [ A.x (f fx), A.y (f (y - 0.16)), A.width "0.025", A.height "0.44", A.fill "#6b442c" ] []
        , rect [ A.x (f (fx + 0.025)), A.y (f (y - 0.16)), A.width "0.24", A.height "0.15", A.fill "#e8413a" ] []
        , rect [ A.x (f (fx + 0.025)), A.y (f (y - 0.11)), A.width "0.24", A.height "0.04", A.fill "#ffffff" ] []
        , rect [ A.x (f (fx + 0.025)), A.y (f (y - 0.16)), A.width "0.1", A.height "0.08", A.fill "#2f5fb3" ] []
        ]


{-| Fireworks bursting over the Fourth of July, each row's on its own beat.
-}
firework : Float -> Row -> Float -> Svg msg
firework t r y =
    let
        period =
            2.6 + toFloat (modBy 7 r.look) * 0.2

        k =
            (t + toFloat (modBy 13 r.look) * 0.37) / period - toFloat (floor ((t + toFloat (modBy 13 r.look) * 0.37) / period))

        round_ =
            floor ((t + toFloat (modBy 13 r.look) * 0.37) / period)

        cx =
            1 + toFloat (modBy 9 (World.hash r.look round_))

        cy =
            y - 1.6

        color =
            List.drop (modBy 4 (World.hash (r.look + 7) round_)) [ "#ff5a4f", "#ffffff", "#5aa0ff", "#ffd23f" ] |> List.head |> Maybe.withDefault "#ff5a4f"
    in
    if k > 0.45 then
        g [] []

    else
        let
            kk =
                k / 0.45
        in
        g [ A.opacity (f (1 - kk * kk)) ]
            (List.map
                (\i ->
                    let
                        a =
                            toFloat i * pi / 6

                        d =
                            0.2 + kk * 0.9
                    in
                    circle [ A.cx (f (cx + cos a * d)), A.cy (f (cy + sin a * d + kk * kk * 0.3)), A.r "0.05", A.fill color ] []
                )
                (List.range 0 11)
            )


{-| The big Happy Birthday sign: two posts, a banner across the road and
balloons bobbing at both ends.
-}
birthdaySign : Float -> Float -> Svg msg
birthdaySign t y =
    let
        left =
            0.6

        right =
            toFloat World.cols - 0.6

        bannerY =
            y - 0.95

        balloon bx c phase =
            let
                by =
                    bannerY - 0.55 + sin (t * 2 + phase) * 0.06
            in
            g []
                [ Svg.path [ A.d ("M" ++ f bx ++ " " ++ f (by + 0.2) ++ " q0.06 0.2 0 0.4"), A.stroke "#ffffff", A.strokeWidth "0.015", A.fill "none" ] []
                , ellipse [ A.cx (f bx), A.cy (f by), A.rx "0.17", A.ry "0.21", A.fill c ] []
                , ellipse [ A.cx (f (bx - 0.05)), A.cy (f (by - 0.07)), A.rx "0.04", A.ry "0.06", A.fill "rgba(255,255,255,0.55)" ] []
                ]
    in
    g [ A.class "birthday-sign" ]
        [ rect [ A.x (f (left - 0.04)), A.y (f bannerY), A.width "0.08", A.height (f (y + 0.8 - bannerY)), A.fill "#c9a6ff" ] []
        , rect [ A.x (f (right - 0.04)), A.y (f bannerY), A.width "0.08", A.height (f (y + 0.8 - bannerY)), A.fill "#c9a6ff" ] []
        , rect [ A.x (f (left - 0.1)), A.y (f (bannerY - 0.18)), A.width (f (right - left + 0.2)), A.height "0.84", A.rx "0.16", A.fill "#e0559a" ] []
        , rect [ A.x (f (left - 0.1)), A.y (f (bannerY - 0.22)), A.width (f (right - left + 0.2)), A.height "0.78", A.rx "0.16", A.fill "#ff7ab8" ] []
        , rect [ A.x (f (left - 0.1)), A.y (f (bannerY - 0.16)), A.width (f (right - left + 0.2)), A.height "0.06", A.fill "rgba(255,255,255,0.35)" ] []
        , Svg.text_ [ A.x (f ((left + right) / 2)), A.y (f (bannerY + 0.38)), A.textAnchor "middle", A.class "birthday-text" ] [ Svg.text "🎂 HAPPY BIRTHDAY! 🎉" ]
        , balloon 2.4 "#ffd23f" 0
        , balloon 2.85 "#4fc3f7" 1.3
        , balloon 8.15 "#7ed957" 2.1
        , balloon 8.6 "#c9a6ff" 0.7
        ]


{-| A raft of sun-bleached planks lashed with rope, for desert rivers.
-}
plankRaft : Float -> Float -> World.Mover -> Svg msg
plankRaft x y m =
    let
        n =
            max 3 (round (m.len / 0.36))

        w =
            m.len / toFloat n

        plank i =
            rect [ A.x (f (x + toFloat i * w + 0.015)), A.y (f (y + 0.14)), A.width (f (w - 0.03)), A.height "0.64", A.rx "0.05", A.fill (if modBy 2 i == 0 then "#d9b27a" else "#c9a068") ] []

        rope k =
            rect [ A.x (f x), A.y (f (y + k)), A.width (f m.len), A.height "0.05", A.fill "#8a6a3f" ] []
    in
    g []
        ([ rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f m.len), A.height "0.64", A.rx "0.06", A.fill "#8f6c43" ] [] ]
            ++ List.map plank (List.range 0 (n - 1))
            ++ [ rope 0.26, rope 0.6 ]
            ++ [ rect [ A.x (f (x + 0.1)), A.y (f (y + 0.17)), A.width (f (m.len * 0.4)), A.height "0.04", A.rx "0.02", A.fill "rgba(255,255,255,0.3)" ] [] ]
        )


{-| A bamboo raft for Sakura Valley: green stalks lashed together, a few
petals on top.
-}
bambooRaft : Float -> Float -> World.Mover -> Svg msg
bambooRaft x y m =
    let
        stalk i =
            let
                sy =
                    y + 0.16 + toFloat i * 0.17
            in
            g []
                [ rect [ A.x (f x), A.y (f sy), A.width (f m.len), A.height "0.17", A.rx "0.085", A.fill (if modBy 2 i == 0 then "#7fb85a" else "#93c96b") ] []
                , rect [ A.x (f (x + 0.1)), A.y (f (sy + 0.03)), A.width (f (m.len - 0.2)), A.height "0.03", A.rx "0.015", A.fill "rgba(255,255,255,0.3)" ] []
                ]

        knot k =
            rect [ A.x (f (x + k)), A.y (f (y + 0.14)), A.width "0.03", A.height "0.7", A.fill "#5d8c3e" ] []

        tie k =
            rect [ A.x (f (x + k)), A.y (f (y + 0.12)), A.width "0.08", A.height "0.74", A.rx "0.03", A.fill "#c9a46a" ] []

        petal ( dx, dy ) =
            ellipse [ A.cx (f (x + dx)), A.cy (f (y + dy)), A.rx "0.06", A.ry "0.04", A.fill "#ffc9d9" ] []
    in
    g []
        ([ rect [ A.x (f x), A.y (f (y + 0.24)), A.width (f m.len), A.height "0.66", A.rx "0.1", A.fill "#4d7a33" ] [] ]
            ++ List.map stalk [ 0, 1, 2, 3 ]
            ++ List.map knot [ m.len * 0.33, m.len * 0.66 ]
            ++ List.map tie [ 0.25, m.len - 0.33 ]
            ++ List.map petal [ ( m.len * 0.45, 0.3 ), ( m.len * 0.8, 0.55 ) ]
        )


vehicle : Row -> Float -> Float -> World.Mover -> Svg msg
vehicle r x y m =
    let
        ( body, dark ) =
            List.drop m.look (zoneCarColors (r.zone) ((r.zone == 10))) |> List.head |> Maybe.withDefault ( "#ff6b6b", "#d94848" )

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
    if m.look == World.f1 then
        raceCar right x y len

    else
        g [ A.class ("car look-" ++ String.fromInt m.look) ]
            ((if wheelless m.look then
                [ ellipse [ A.cx (f (x + len / 2)), A.cy (f (y + 0.92)), A.rx (f (len * 0.42)), A.ry "0.09", A.fill "rgba(0,0,0,0.16)" ] [] ]

              else
                rect [ A.x (f (x + 0.08)), A.y (f (y + 0.3)), A.width (f len), A.height "0.66", A.rx "0.18", A.fill "rgba(0,0,0,0.18)" ] [] :: wheels
             )
                ++ (if m.look == World.hotDog then
                        hotDog x y len

                    else if m.look == World.burger then
                        burger x y len

                    else if m.look == World.doubleDecker then
                        bus (r.dir > 0) x y len

                    else if m.look == World.iceCream then
                        iceCreamTruck (r.dir > 0) x y len

                    else if m.look == World.bacon then
                        baconStrip x y len

                    else if m.look == World.egg then
                        friedEgg x y len

                    else if m.look == World.sushi then
                        sushiCar x y len

                    else if m.look == World.tractor then
                        tractor right x y len

                    else if m.look == World.snowplow then
                        snowplow right x y len

                    else if m.look == World.sleigh then
                        sleigh right x y len

                    else if m.look == World.present then
                        present x y len

                    else if m.look == World.buggy then
                        buggy right x y len

                    else if m.look == World.fireTruck then
                        fireTruck right x y len

                    else if m.look == World.ambulance then
                        ambulance right x y len

                    else if m.look == World.boulder then
                        boulder x y len

                    else if m.look == World.pumpkin then
                        pumpkin x y len

                    else if m.look == World.ghost then
                        ghost right x y len

                    else if m.look == World.cottonCandy then
                        cottonCandy x y len

                    else if m.look == World.rainbowTruck then
                        rainbowTruck right x y len

                    else if m.look == World.makiRoll then
                        makiRoll right x y len

                    else if m.look == World.police then
                        police right x y len

                    else if m.look == World.taxi then
                        taxi right x y len

                    else if m.look == World.pizzaVan then
                        pizzaVan right x y len

                    else if m.look == World.ladybug then
                        ladybug right x y len

                    else if m.look == World.crab then
                        crab (x * 0.37) x y len

                    else if m.look == World.surfVan then
                        surfVan right x y len

                    else if m.look == World.shroomCar then
                        shroomCar x y len

                    else if m.look == World.moonRover then
                        moonRover right x y len

                    else if m.look == World.ufo then
                        ufo x y len

                    else if m.look == World.logTruck then
                        logTruck right x y len

                    else if m.look == World.tanker then
                        tanker right x y len

                    else if m.look == World.dino then
                        dinoCar right (x * 0.3) x y len

                    else if m.look == World.schoolBus then
                        schoolBus right x y len

                    else if m.look == World.scooter then
                        scooter right x y len

                    else if m.look == World.toothbrush then
                        toothbrush right x y len

                    else if m.look == World.birthdayCar then
                        birthdayCar x y len

                    else if m.look == World.birthdayTruck then
                        birthdayTruck right x y len

                    else if m.look == World.starCar then
                        starCar right x y len

                    else if m.look == World.paradeFloat then
                        paradeFloat right x y len

                    else if m.look == World.cupcakeCar then
                        cupcakeCar m.at x y len

                    else if m.look == World.donutCar then
                        donutCar m.at x y len

                    else if m.look == World.macaronCar then
                        macaronCar m.at x y len

                    else if m.look == World.cakeTruck then
                        cakeTruck right x y len

                    else if m.look == World.pickup then
                        pickupTruck m.at right x y len

                    else if m.look == World.cow then
                        cowWalking right (x * 0.3) x y len

                    else if m.look == World.combine then
                        combineHarvester right (x * 0.3) x y len

                    else if m.look == World.camperVan then
                        camperVan m.at right x y len

                    else if m.look == World.rv then
                        rv right x y len

                    else if m.look == World.carriage then
                        carriage right x y len

                    else if m.look == World.rollingBarrel then
                        rollingBarrel right x y len

                    else if m.look == World.treasureWagon then
                        treasureWagon right x y len

                    else if m.look == World.statueCart then
                        statueCart right x y len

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
                ++ (if unlit m.look then
                        []

                    else
                        lights
                   )
            )


{-| A Formula 1 car from the side: low and long, a pointed nose, a front
wing, a tall rear wing, a driver's helmet and fat tyres, with speed lines
streaming off the back.
-}
raceCar : Bool -> Float -> Float -> Float -> Svg msg
raceCar right x0 y len =
    let
        -- Draw facing right, then mirror for left-going lanes.
        x d =
            if right then
                x0 + d

            else
                x0 + len - d

        box d top w h attrs =
            let
                left =
                    if right then
                        x0 + d

                    else
                        x0 + len - d - w
            in
            rect ([ A.x (f left), A.y (f (y + top)), A.width (f w), A.height (f h) ] ++ attrs) []

        pts list =
            A.points (String.join " " (List.map (\( d, t ) -> f (x d) ++ "," ++ f (y + t)) list))

        tyre d =
            g []
                [ Svg.circle [ A.cx (f (x d)), A.cy (f (y + 0.68)), A.r "0.21", A.fill "#1d1f27" ] []
                , Svg.circle [ A.cx (f (x d)), A.cy (f (y + 0.68)), A.r "0.08", A.fill "#c9ced8" ] []
                ]

        streak d t w =
            box (0 - d - w) t w 0.04 [ A.rx "0.02", A.fill "rgba(255,255,255,0.75)" ]
    in
    g []
        [ box 0.1 0.62 (len - 0.1) 0.3 [ A.rx "0.15", A.fill "rgba(0,0,0,0.18)" ]
        , streak 0.15 0.36 1.2
        , streak 0.35 0.52 1.6
        , streak 0.1 0.7 0.9

        -- rear wing
        , box 0.02 0.12 0.1 0.46 [ A.fill "#2b2d36" ]
        , box -0.02 0.06 0.34 0.12 [ A.rx "0.03", A.fill "#e8413a" ]

        -- body: a long wedge to the nose
        , Svg.polygon [ pts [ ( 0.02, 0.42 ), ( 0.5, 0.32 ), ( 1.2, 0.36 ), ( len, 0.55 ), ( len, 0.66 ), ( 0.02, 0.66 ) ], A.fill "#e8413a" ] []
        , Svg.polygon [ pts [ ( 0.02, 0.56 ), ( len, 0.6 ), ( len, 0.66 ), ( 0.02, 0.66 ) ], A.fill "#b3261f" ] []
        , box 0.45 0.47 1.1 0.05 [ A.fill "#ffffff" ]

        -- front wing
        , box (len - 0.26) 0.6 0.34 0.08 [ A.rx "0.03", A.fill "#2b2d36" ]

        -- driver
        , Svg.circle [ A.cx (f (x 0.86)), A.cy (f (y + 0.25)), A.r "0.13", A.fill "#ffd23f" ] []
        , box 0.86 0.2 0.13 0.07 [ A.rx "0.03", A.fill "#2b2d36" ]
        , tyre 0.36
        , tyre (len - 0.36)
        ]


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


{-| A red double-decker bus: tall, with two rows of windows, a cream
stripe between the decks and a lit destination sign up front.
-}
bus : Bool -> Float -> Float -> Float -> List (Svg msg)
bus right x y len =
    let
        top =
            y - 0.42

        windows row =
            let
                wy =
                    if row == 0 then
                        top + 0.5

                    else
                        top + 0.88

                n =
                    floor ((len - 0.5) / 0.36)

                start =
                    if right then
                        x + 0.12

                    else
                        x + 0.42
            in
            List.map (\i -> rect [ A.x (f (start + toFloat i * 0.36)), A.y (f wy), A.width "0.26", A.height "0.2", A.rx "0.04", A.fill "#2f4a66" ] []) (List.range 0 (n - 1))

        frontX =
            if right then
                x + len - 0.3

            else
                x + 0.04
    in
    [ rect [ A.x (f x), A.y (f top), A.width (f len), A.height (f (y + 0.86 - top)), A.rx "0.14", A.fill "#b52f26" ] []
    , rect [ A.x (f x), A.y (f top), A.width (f len), A.height "0.42", A.rx "0.14", A.fill "#e94b3c" ] []
    , rect [ A.x (f (x + 0.15)), A.y (f (top + 0.07)), A.width (f (len - 0.3)), A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.3)" ] []
    , rect [ A.x (f x), A.y (f (top + 0.76)), A.width (f len), A.height "0.07", A.fill "#f4e3c1" ] []
    , rect [ A.x (f frontX), A.y (f (top + 0.48)), A.width "0.26", A.height "0.12", A.rx "0.03", A.fill "#1d1d24" ] []
    , rect [ A.x (f (frontX + 0.04)), A.y (f (top + 0.51)), A.width "0.18", A.height "0.06", A.fill "#ffd23f" ] []
    ]
        ++ windows 0
        ++ windows 1


{-| An ice cream truck: a pastel van with a striped awning over the
serving window and a giant cone on the roof.
-}
iceCreamTruck : Bool -> Float -> Float -> Float -> List (Svg msg)
iceCreamTruck right x y len =
    let
        cab =
            if right then
                x + len - 0.62

            else
                x

        boxX =
            if right then
                x

            else
                x + 0.5

        boxW =
            len - 0.5

        coneX =
            boxX + boxW / 2

        stripes =
            List.map
                (\i ->
                    rect
                        [ A.x (f (boxX + 0.2 + toFloat i * 0.2))
                        , A.y (f (y + 0.12))
                        , A.width "0.2"
                        , A.height "0.12"
                        , A.fill
                            (if modBy 2 i == 0 then
                                "#ff7eb6"

                             else
                                "#ffffff"
                            )
                        ]
                        []
                )
                (List.range 0 (floor ((boxW - 0.4) / 0.2) - 1))
    in
    [ rect [ A.x (f boxX), A.y (f (y - 0.04)), A.width (f boxW), A.height "0.86", A.rx "0.14", A.fill "#e6c7dc" ] []
    , rect [ A.x (f boxX), A.y (f (y - 0.04)), A.width (f boxW), A.height "0.7", A.rx "0.14", A.fill "#fff0f7" ] []
    , rect [ A.x (f (boxX + 0.2)), A.y (f (y + 0.22)), A.width (f (boxW - 0.4)), A.height "0.24", A.rx "0.04", A.fill "#5c4a6b" ] []
    ]
        ++ stripes
        ++ [ rect [ A.x (f cab), A.y (f (y + 0.1)), A.width "0.62", A.height "0.72", A.rx "0.16", A.fill "#7fc8e8" ] []
           , rect [ A.x (f cab), A.y (f (y + 0.1)), A.width "0.62", A.height "0.56", A.rx "0.16", A.fill "#a8dcf2" ] []
           , rect [ A.x (f (if right then cab + 0.3 else cab + 0.08)), A.y (f (y + 0.17)), A.width "0.22", A.height "0.26", A.rx "0.05", A.fill "#e8f6ff" ] []
           , Svg.polygon [ A.points (f (coneX - 0.17) ++ "," ++ f (y - 0.3) ++ " " ++ f (coneX + 0.17) ++ "," ++ f (y - 0.3) ++ " " ++ f coneX ++ "," ++ f (y + 0.02)), A.fill "#e0a55a" ] []
           , Svg.path [ A.d ("M" ++ f (coneX - 0.1) ++ " " ++ f (y - 0.26) ++ " l0.13 0.16 M" ++ f (coneX + 0.02) ++ " " ++ f (y - 0.28) ++ " l0.08 0.1"), A.stroke "#b97a35", A.strokeWidth "0.025" ] []
           , circle [ A.cx (f (coneX - 0.07)), A.cy (f (y - 0.38)), A.r "0.13", A.fill "#ff9fc4" ] []
           , circle [ A.cx (f (coneX + 0.08)), A.cy (f (y - 0.4)), A.r "0.12", A.fill "#fff3d6" ] []
           , circle [ A.cx (f coneX), A.cy (f (y - 0.52)), A.r "0.11", A.fill "#a6e3c4" ] []
           , circle [ A.cx (f (coneX + 0.02)), A.cy (f (y - 0.66)), A.r "0.05", A.fill "#e8413a" ] []
           ]


{-| A rasher of bacon on wheels: a wavy strip, red with stripes of fat.
-}
baconStrip : Float -> Float -> Float -> List (Svg msg)
baconStrip x y len =
    let
        waves =
            max 2 (floor (len / 0.45))

        step =
            len / toFloat waves

        bump i =
            if modBy 2 i == 0 then
                "-0.1"

            else
                "0.1"

        band top h color =
            let
                over =
                    String.concat (List.map (\i -> " q" ++ f (step / 2) ++ " " ++ bump i ++ " " ++ f step ++ " 0") (List.range 0 (waves - 1)))

                back =
                    String.concat (List.map (\i -> " q" ++ f (-step / 2) ++ " " ++ bump (waves - 1 - i) ++ " " ++ f -step ++ " 0") (List.range 0 (waves - 1)))
            in
            Svg.path [ A.d ("M" ++ f x ++ " " ++ f top ++ over ++ " v" ++ f h ++ back ++ " Z"), A.fill color ] []
    in
    [ band (y + 0.2) 0.62 "#9e3b2c"
    , band (y + 0.12) 0.6 "#c9533e"
    , band (y + 0.26) 0.09 "#f6d1b8"
    , band (y + 0.48) 0.07 "#f6d1b8"
    , band (y + 0.15) 0.04 "rgba(255,255,255,0.35)"
    ]


{-| A fried egg on wheels: a wobbly white and a shiny yolk.
-}
friedEgg : Float -> Float -> Float -> List (Svg msg)
friedEgg x y len =
    let
        cx =
            x + len / 2

        white =
            String.join " "
                [ "M" ++ f (x + 0.05) ++ " " ++ f (y + 0.45)
                , "C" ++ f x ++ " " ++ f (y + 0.1) ++ " " ++ f (cx - 0.2) ++ " " ++ f (y + 0.02) ++ " " ++ f cx ++ " " ++ f (y + 0.12)
                , "C" ++ f (cx + 0.25) ++ " " ++ f (y - 0.02) ++ " " ++ f (x + len + 0.02) ++ " " ++ f (y + 0.2) ++ " " ++ f (x + len - 0.04) ++ " " ++ f (y + 0.5)
                , "C" ++ f (x + len) ++ " " ++ f (y + 0.8) ++ " " ++ f (cx + 0.1) ++ " " ++ f (y + 0.82) ++ " " ++ f cx ++ " " ++ f (y + 0.76)
                , "C" ++ f (cx - 0.3) ++ " " ++ f (y + 0.86) ++ " " ++ f (x + 0.08) ++ " " ++ f (y + 0.75) ++ " " ++ f (x + 0.05) ++ " " ++ f (y + 0.45)
                , "Z"
                ]
    in
    [ Svg.path [ A.d white, A.fill "#e3ddd2", A.transform "translate(0 0.06)" ] []
    , Svg.path [ A.d white, A.fill "#fffdf8" ] []
    , circle [ A.cx (f (cx + 0.04)), A.cy (f (y + 0.46)), A.r "0.25", A.fill "#f2a516" ] []
    , circle [ A.cx (f cx), A.cy (f (y + 0.42)), A.r "0.24", A.fill "#ffc42e" ] []
    , ellipse [ A.cx (f (cx - 0.08)), A.cy (f (y + 0.34)), A.rx "0.07", A.ry "0.045", A.fill "rgba(255,255,255,0.75)" ] []
    ]


{-| A piece of salmon nigiri on wheels: a rice block, a striped slice of
salmon draped over it and a band of nori round the middle.
-}
sushiCar : Float -> Float -> Float -> List (Svg msg)
sushiCar x y len =
    let
        cx =
            x + len / 2

        stripe i =
            let
                sx =
                    x + 0.22 + toFloat i * 0.24
            in
            Svg.path [ A.d ("M" ++ f sx ++ " " ++ f (y + 0.02) ++ " q0.08 0.14 0.02 0.3"), A.stroke "#ffd9c2", A.strokeWidth "0.045", A.fill "none", A.strokeLinecap "round" ] []

        grain ( dx, dy ) =
            ellipse [ A.cx (f (x + dx)), A.cy (f (y + dy)), A.rx "0.05", A.ry "0.03", A.fill "#ffffff" ] []
    in
    [ rect [ A.x (f x), A.y (f (y + 0.28)), A.width (f len), A.height "0.56", A.rx "0.2", A.fill "#e7e1d6" ] []
    , rect [ A.x (f x), A.y (f (y + 0.28)), A.width (f len), A.height "0.44", A.rx "0.2", A.fill "#fbf8f1" ] []
    ]
        ++ List.map grain [ ( 0.25, 0.62 ), ( len - 0.3, 0.58 ), ( 0.5, 0.7 ), ( len - 0.55, 0.68 ) ]
        ++ [ Svg.path
                [ A.d
                    ("M" ++ f (x - 0.04) ++ " " ++ f (y + 0.4)
                        ++ " Q" ++ f (x - 0.02) ++ " " ++ f (y - 0.06) ++ " " ++ f (x + 0.3) ++ " " ++ f (y - 0.04)
                        ++ " L" ++ f (x + len - 0.3) ++ " " ++ f (y - 0.04)
                        ++ " Q" ++ f (x + len + 0.02) ++ " " ++ f (y - 0.06) ++ " " ++ f (x + len + 0.04) ++ " " ++ f (y + 0.4)
                        ++ " Z"
                    )
                , A.fill "#f47c48"
                ]
                []
           ]
        ++ List.map stripe (List.range 0 (max 1 (floor ((len - 0.4) / 0.24)) - 1))
        ++ [ rect [ A.x (f (x + 0.12)), A.y (f (y + 0.02)), A.width (f (len * 0.4)), A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.45)" ] []
           , rect [ A.x (f (cx - 0.16)), A.y (f (y - 0.08)), A.width "0.32", A.height "0.92", A.rx "0.04", A.fill "#1f3a2a" ] []
           , rect [ A.x (f (cx - 0.16)), A.y (f (y - 0.08)), A.width "0.08", A.height "0.92", A.fill "rgba(255,255,255,0.12)" ] []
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


{-| What floats: logs, or ice floes in the snow. Sinking ones shudder,
then slip under for a moment.
-}
floater : Int -> Bool -> Bool -> Float -> Float -> Float -> World.Mover -> Svg msg
floater zone city right t x y m =
    let
        under =
            World.submerged t m

        soon =
            World.sinkingSoon t m

        dx =
            if soon then
                sin (t * 45) * 0.035

            else
                0

        body =
            if zone == 1 || zone == 7 then
                floe (x + dx) y m

            else if zone == 2 && not city then
                g [ A.class "plank-raft" ] [ plankRaft (x + dx) y m ]

            else if zone == 11 && not city then
                shroomLog (x + dx) y m

            else if zone == 12 && not city then
                asteroid (x + dx) y m

            else if zone == 9 && not city then
                g [ A.class "swim-rings" ] [ swimRings (x + dx) y m ]

            else if zone == 6 && not city then
                g [ A.class "bamboo-raft" ] [ bambooRaft (x + dx) y m ]

            else if zone == 4 then
                raft (x + dx) y m

            else if zone == 5 then
                cloud (x + dx) y m

            else if zone == 13 && not city then
                candle right (x + dx) y m

            else if zone == 14 && not city then
                g [] [ log (x + dx) y m, flagOnLog (x + dx) y m ]

            else if zone == World.candy && not city then
                swissRoll right (x + dx) y m

            else if zone == World.campground && not city then
                canoe right (x + dx) y m

            else if zone == World.farm && not city then
                hayRaft (x + dx) y m

            else if zone == World.pirate && not city then
                pirateShip right (x + dx) y m

            else if zone == World.graveyard && not city then
                mossyLog (x + dx) y m

            else if city && m.look == World.cruise then
                cruiseShip right (x + dx) y m

            else if city && m.look == World.waterTaxi then
                waterTaxi right (x + dx) y m

            else if city then
                barge right (x + dx) y m

            else
                log (x + dx) y m
    in
    if under then
        g [ A.opacity "0.35" ]
            [ rect [ A.x (f x), A.y (f (y + 0.26)), A.width (f m.len), A.height "0.5", A.rx "0.25", A.fill "none", A.stroke "#ffffff", A.strokeWidth "0.05" ] [] ]

    else if soon then
        g [ A.opacity "0.8" ] [ body ]

    else
        body


floe : Float -> Float -> World.Mover -> Svg msg
floe x y m =
    g []
        [ rect [ A.x (f x), A.y (f (y + 0.2)), A.width (f m.len), A.height "0.66", A.rx "0.16", A.fill "#a9d4ec" ] []
        , rect [ A.x (f x), A.y (f (y + 0.14)), A.width (f m.len), A.height "0.56", A.rx "0.16", A.fill "#eef8ff" ] []
        , Svg.path [ A.d ("M" ++ f (x + 0.3) ++ " " ++ f (y + 0.3) ++ " l0.25 0.12 l0.2 -0.06 m0.4 0.2 l0.3 -0.1"), A.stroke "#c4e2f3", A.strokeWidth "0.04", A.fill "none", A.strokeLinecap "round" ] []
        , rect [ A.x (f (x + 0.15)), A.y (f (y + 0.19)), A.width (f (m.len * 0.4)), A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.9)" ] []
        ]


{-| A city river barge: a low steel hull stacked with cargo boxes and a
little wheelhouse at the back.
-}
barge : Bool -> Float -> Float -> World.Mover -> Svg msg
barge right x y m =
    let
        len =
            m.len

        house =
            if right then
                x + 0.12

            else
                x + len - 0.52

        cargoStart =
            if right then
                x + 0.7

            else
                x + 0.18

        boxes =
            max 1 (floor ((len - 0.9) / 0.62))

        cargo =
            [ ( "#ff8a5c", "#d9663c" ), ( "#4ecdc4", "#2fa79f" ), ( "#ffd166", "#e0ab3a" ), ( "#a78bfa", "#8265dd" ), ( "#5aa9e6", "#3d86c2" ) ]

        box i =
            let
                ( top, side ) =
                    List.drop (modBy 5 (m.look + i * 2 + round (m.at * 3))) cargo |> List.head |> Maybe.withDefault ( "#ff8a5c", "#d9663c" )

                bx =
                    cargoStart + toFloat i * 0.62
            in
            g []
                [ rect [ A.x (f bx), A.y (f (y + 0.16)), A.width "0.54", A.height "0.4", A.rx "0.04", A.fill side ] []
                , rect [ A.x (f bx), A.y (f (y + 0.12)), A.width "0.54", A.height "0.24", A.rx "0.04", A.fill top ] []
                , rect [ A.x (f (bx + 0.08)), A.y (f (y + 0.4)), A.width "0.03", A.height "0.13", A.fill "rgba(0,0,0,0.15)" ] []
                , rect [ A.x (f (bx + 0.25)), A.y (f (y + 0.4)), A.width "0.03", A.height "0.13", A.fill "rgba(0,0,0,0.15)" ] []
                , rect [ A.x (f (bx + 0.42)), A.y (f (y + 0.4)), A.width "0.03", A.height "0.13", A.fill "rgba(0,0,0,0.15)" ] []
                ]
    in
    g []
        ([ rect [ A.x (f x), A.y (f (y + 0.4)), A.width (f len), A.height "0.5", A.rx "0.14", A.fill "#2f3b4c" ] []
         , rect [ A.x (f x), A.y (f (y + 0.34)), A.width (f len), A.height "0.36", A.rx "0.14", A.fill "#46586f" ] []
         , rect [ A.x (f (x + 0.05)), A.y (f (y + 0.72)), A.width (f (len - 0.1)), A.height "0.06", A.fill "#e85d4a" ] []
         , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.37)), A.width (f (len * 0.4)), A.height "0.04", A.rx "0.02", A.fill "rgba(255,255,255,0.22)" ] []
         ]
            ++ List.map box (List.range 0 (boxes - 1))
            ++ [ rect [ A.x (f house), A.y (f (y - 0.02)), A.width "0.4", A.height "0.5", A.rx "0.05", A.fill "#d8dde6" ] []
               , rect [ A.x (f house), A.y (f (y - 0.06)), A.width "0.4", A.height "0.14", A.rx "0.05", A.fill "#f4f6fa" ] []
               , rect [ A.x (f (house + 0.07)), A.y (f (y + 0.14)), A.width "0.26", A.height "0.12", A.rx "0.03", A.fill "#2f4a66" ] []
               , rect [ A.x (f (house + 0.26)), A.y (f (y - 0.2)), A.width "0.08", A.height "0.16", A.fill "#e85d4a" ] []
               ]
        )


{-| A cruise ship: a long white hull, decks of windows, lifeboats and a
red funnel at the back.
-}
cruiseShip : Bool -> Float -> Float -> World.Mover -> Svg msg
cruiseShip right x y m =
    let
        len =
            m.len

        -- Measured from the stern.
        at d =
            if right then
                x + d

            else
                x + len - d

        box d top w h attrs =
            let
                left =
                    if right then
                        x + d

                    else
                        x + len - d - w
            in
            rect ([ A.x (f left), A.y (f (y + top)), A.width (f w), A.height (f h) ] ++ attrs) []

        bowPoints =
            if right then
                [ ( x + len - 0.5, y + 0.3 ), ( x + len + 0.15, y + 0.3 ), ( x + len - 0.3, y + 0.9 ), ( x + len - 0.5, y + 0.9 ) ]

            else
                [ ( x + 0.5, y + 0.3 ), ( x - 0.15, y + 0.3 ), ( x + 0.3, y + 0.9 ), ( x + 0.5, y + 0.9 ) ]

        pts list =
            A.points (String.join " " (List.map (\( px, py ) -> f px ++ "," ++ f py) list))

        windows top from count color =
            List.map (\i -> box (from + toFloat i * 0.34) top 0.2 0.1 [ A.rx "0.03", A.fill color ]) (List.range 0 (count - 1))
    in
    g []
        ([ box 0 0.3 (len - 0.45) 0.6 [ A.rx "0.16", A.fill "#ffffff" ]
         , Svg.polygon [ pts bowPoints, A.fill "#ffffff" ] []
         , box 0 0.7 (len - 0.4) 0.2 [ A.rx "0.1", A.fill "#20345a" ]
         , box 0.05 0.64 (len - 0.5) 0.05 [ A.fill "#e85d4a" ]
         , box 0.3 0.02 (len - 1.3) 0.34 [ A.rx "0.08", A.fill "#f4f6fa" ]
         , box 0.55 -0.2 (len - 2.2) 0.26 [ A.rx "0.08", A.fill "#e9edf3" ]
         , box (len - 1.25) -0.08 0.5 0.18 [ A.rx "0.05", A.fill "#2c3e57" ]
         , box 0.6 -0.5 0.3 0.36 [ A.rx "0.04", A.fill "#e85d4a" ]
         , box 0.6 -0.56 0.3 0.1 [ A.rx "0.03", A.fill "#2b2433" ]
         , circle [ A.cx (f (at 0.8)), A.cy (f (y - 0.7)), A.r "0.08", A.fill "rgba(255,255,255,0.6)" ] []
         , circle [ A.cx (f (at 0.95)), A.cy (f (y - 0.85)), A.r "0.06", A.fill "rgba(255,255,255,0.4)" ] []
         ]
            ++ windows 0.46 0.25 (floor ((len - 0.9) / 0.34)) "#4d7fb8"
            ++ windows 0.14 0.45 (floor ((len - 1.8) / 0.34)) "#4d7fb8"
            ++ windows -0.12 0.7 (floor ((len - 3.0) / 0.34)) "#4d7fb8"
            ++ List.map (\i -> box (1.2 + toFloat i * 0.9) 0.31 0.5 0.12 [ A.rx "0.06", A.fill "#ff9f43" ]) (List.range 0 (floor ((len - 2.4) / 0.9)))
        )


{-| A cooled slab of basalt riding the lava.
-}
raft : Float -> Float -> World.Mover -> Svg msg
raft x y m =
    g []
        [ rect [ A.x (f (x - 0.04)), A.y (f (y + 0.2)), A.width (f (m.len + 0.08)), A.height "0.74", A.rx "0.2", A.fill "#ffb347", A.opacity "0.55" ] []
        , rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f m.len), A.height "0.66", A.rx "0.18", A.fill "#2b2325" ] []
        , rect [ A.x (f x), A.y (f (y + 0.14)), A.width (f m.len), A.height "0.58", A.rx "0.18", A.fill "#4d4244" ] []
        , Svg.path [ A.d ("M" ++ f (x + 0.35) ++ " " ++ f (y + 0.3) ++ " l0.2 0.14 l0.25 -0.05 m0.5 0.18 l0.3 -0.12"), A.stroke "#ff8a3d", A.strokeWidth "0.04", A.fill "none", A.strokeLinecap "round" ] []
        , rect [ A.x (f (x + 0.15)), A.y (f (y + 0.19)), A.width (f (m.len * 0.35)), A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.14)" ] []
        ]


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


{-| Railway crossing signals at both sides of the play area beside every
track: a crossbuck over two red lamps that flash in turn while a train is
on its way.
-}
crossings : Scene -> Row -> Svg msg
crossings s r =
    if r.kind /= Rail then
        g [] []

    else
        let
            y =
                toFloat -r.y

            warn =
                World.trainWarning r s.t

            -- Planted in the ground just outside the play area, so they stay
            -- put as the camera slides; on narrow screens they can be out
            -- of view.
            leftX =
                -0.9

            rightX =
                toFloat World.cols + 0.25
        in
        g [] [ crossing leftX y warn s.t, crossing rightX y warn s.t ]


crossing : Float -> Float -> Bool -> Float -> Svg msg
crossing x y warn t =
    let
        cx =
            x + 0.32

        foot =
            y + 0.92

        top =
            foot - 1.55

        flip =
            modBy 2 (floor (t * 3)) == 0

        lamp lx on =
            g []
                ((if on then
                    [ circle [ A.cx (f lx), A.cy (f (top + 0.74)), A.r "0.24", A.fill "rgba(255,70,50,0.35)" ] [] ]

                  else
                    []
                 )
                    ++ [ circle [ A.cx (f lx), A.cy (f (top + 0.74)), A.r "0.12", A.fill "#1d1f26" ] []
                       , circle
                            [ A.cx (f lx)
                            , A.cy (f (top + 0.74))
                            , A.r "0.085"
                            , A.fill
                                (if on then
                                    "#ff3b30"

                                 else
                                    "#5a2a2a"
                                )
                            ]
                            []
                       , Svg.path [ A.d ("M" ++ f (lx - 0.13) ++ " " ++ f (top + 0.68) ++ " q0.13 -0.16 0.26 0"), A.stroke "#1d1f26", A.strokeWidth "0.05", A.fill "none", A.strokeLinecap "round" ] []
                       ]
                )

        arm deg =
            g [ A.transform ("rotate(" ++ String.fromInt deg ++ " " ++ f cx ++ " " ++ f (top + 0.22) ++ ")") ]
                [ rect [ A.x (f (cx - 0.38)), A.y (f (top + 0.15)), A.width "0.76", A.height "0.14", A.rx "0.03", A.fill "#d63a2f" ] []
                , rect [ A.x (f (cx - 0.35)), A.y (f (top + 0.175)), A.width "0.7", A.height "0.09", A.rx "0.02", A.fill "#ffffff" ] []
                ]
    in
    g [ A.class "crossing" ]
        [ ellipse [ A.cx (f (cx + 0.08)), A.cy (f (foot + 0.02)), A.rx "0.34", A.ry "0.09", A.fill "rgba(20,25,40,0.28)" ] []
        , rect [ A.x (f (cx - 0.22)), A.y (f (foot - 0.08)), A.width "0.44", A.height "0.14", A.rx "0.04", A.fill "#a3a7b0" ] []
        , rect [ A.x (f (cx - 0.22)), A.y (f (foot - 0.08)), A.width "0.44", A.height "0.06", A.rx "0.03", A.fill "#c4c7ce" ] []
        , rect [ A.x (f (cx - 0.045)), A.y (f (top + 0.1)), A.width "0.09", A.height (f (foot - top - 0.1)), A.rx "0.03", A.fill "#e6e9ef" ] []
        , rect [ A.x (f (cx - 0.045)), A.y (f (foot - 0.45)), A.width "0.09", A.height "0.12", A.fill "#2b2f3a" ] []
        , rect [ A.x (f (cx - 0.045)), A.y (f (foot - 0.25)), A.width "0.09", A.height "0.12", A.fill "#2b2f3a" ] []
        , rect [ A.x (f (cx - 0.12)), A.y (f (foot - 0.06)), A.width "0.24", A.height "0.08", A.rx "0.03", A.fill "#8a8f9c" ] []
        , arm 32
        , arm -32
        , rect [ A.x (f (cx - 0.33)), A.y (f (top + 0.7)), A.width "0.66", A.height "0.08", A.rx "0.03", A.fill "#2b2f3a" ] []
        , lamp (cx - 0.22) (warn && flip)
        , lamp (cx + 0.22) (warn && not flip)
        , circle [ A.cx (f cx), A.cy (f (top + 0.22)), A.r "0.05", A.fill "#2b2f3a" ] []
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


{-| A bullet train (sakura zone): long and white with a blue stripe, a
pointed nose on the lead car and a row of small windows.
-}
bulletTrain : Float -> Float -> Float -> Svg msg
bulletTrain x y dir =
    let
        carLen =
            3.9

        one i =
            let
                cx =
                    x + toFloat i * 4

                nose =
                    (dir > 0 && i == 3) || (dir < 0 && i == 0)

                bodyPath =
                    if nose && dir > 0 then
                        "M" ++ f cx ++ " " ++ f (y - 0.1) ++ " L" ++ f (cx + carLen - 1.4) ++ " " ++ f (y - 0.1) ++ " Q" ++ f (cx + carLen) ++ " " ++ f (y - 0.05) ++ " " ++ f (cx + carLen) ++ " " ++ f (y + 0.78) ++ " L" ++ f cx ++ " " ++ f (y + 0.78) ++ " Z"

                    else if nose then
                        "M" ++ f (cx + carLen) ++ " " ++ f (y - 0.1) ++ " L" ++ f (cx + 1.4) ++ " " ++ f (y - 0.1) ++ " Q" ++ f cx ++ " " ++ f (y - 0.05) ++ " " ++ f cx ++ " " ++ f (y + 0.78) ++ " L" ++ f (cx + carLen) ++ " " ++ f (y + 0.78) ++ " Z"

                    else
                        "M" ++ f cx ++ " " ++ f (y - 0.1) ++ " h" ++ f carLen ++ " v0.88 h" ++ f -carLen ++ " Z"

                windowsFrom =
                    if nose && dir > 0 then
                        cx + 0.25

                    else if nose then
                        cx + 1.5

                    else
                        cx + 0.25

                windowCount =
                    if nose then
                        5

                    else
                        8
            in
            g []
                ([ rect [ A.x (f (cx + 0.05)), A.y (f (y + 0.32)), A.width (f carLen), A.height "0.62", A.rx "0.12", A.fill "rgba(0,0,0,0.2)" ] []
                 , Svg.path [ A.d bodyPath, A.fill "#f7f8fb" ] []
                 , rect [ A.x (f (if nose && dir < 0 then cx + 0.7 else cx)), A.y (f (y + 0.46)), A.width (f (carLen - 0.7)), A.height "0.12", A.fill "#2f6fd6" ] []
                 , rect [ A.x (f (if nose && dir < 0 then cx + 0.4 else cx)), A.y (f (y + 0.6)), A.width (f (carLen - 0.4)), A.height "0.05", A.fill "#2f6fd6" ] []
                 , rect [ A.x (f cx), A.y (f (y + 0.7)), A.width (f carLen), A.height "0.08", A.fill "#c9ced8" ] []
                 ]
                    ++ List.map (\w -> rect [ A.x (f (windowsFrom + toFloat w * 0.44)), A.y (f (y + 0.06)), A.width "0.3", A.height "0.2", A.rx "0.06", A.fill "#2c3e57" ] []) (List.range 0 (windowCount - 1))
                    ++ (if nose then
                            [ Svg.path
                                [ A.d
                                    (if dir > 0 then
                                        "M" ++ f (cx + carLen - 1.25) ++ " " ++ f (y + 0.0) ++ " Q" ++ f (cx + carLen - 0.5) ++ " " ++ f (y + 0.02) ++ " " ++ f (cx + carLen - 0.25) ++ " " ++ f (y + 0.3) ++ " L" ++ f (cx + carLen - 1.25) ++ " " ++ f (y + 0.3) ++ " Z"

                                     else
                                        "M" ++ f (cx + 1.25) ++ " " ++ f (y + 0.0) ++ " Q" ++ f (cx + 0.5) ++ " " ++ f (y + 0.02) ++ " " ++ f (cx + 0.25) ++ " " ++ f (y + 0.3) ++ " L" ++ f (cx + 1.25) ++ " " ++ f (y + 0.3) ++ " Z"
                                    )
                                , A.fill "#2c3e57"
                                ]
                                []
                            ]

                        else
                            []
                       )
                )
    in
    g [] (List.map one (List.range 0 3))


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

        "coin" ->
            -- A sparkle and a +1 drifting up.
            g [ A.opacity (f (1 - k)) ]
                [ Svg.text_ [ A.x (f cx), A.y (f (cy - 0.6 - k * 0.7)), A.textAnchor "middle", A.class "plus" ] [ Svg.text "+1" ]
                , circle [ A.cx (f cx), A.cy (f (cy - 0.2)), A.r (f (0.1 + k * 0.5)), A.fill "none", A.stroke "#ffe27a", A.strokeWidth "0.05" ] []
                ]

        "coin20" ->
            -- A huge rainbow +20, two rings and a shower of sparkles.
            let
                k2 =
                    clamp 0 1 (e.age / 1.4)
            in
            g [ A.opacity (f (1 - k2 * k2)) ]
                ([ circle [ A.cx (f cx), A.cy (f (cy - 0.2)), A.r (f (0.15 + k2 * 1.3)), A.fill "none", A.stroke "#ffe95c", A.strokeWidth "0.08" ] []
                 , circle [ A.cx (f cx), A.cy (f (cy - 0.2)), A.r (f (0.1 + k2 * 0.85)), A.fill "none", A.stroke "#4fb6ff", A.strokeWidth "0.06" ] []
                 , Svg.text_ [ A.x (f cx), A.y (f (cy - 0.9 - k2 * 1.1)), A.textAnchor "middle", A.class "plus twenty" ] [ Svg.text "+20" ]
                 ]
                    ++ List.map
                        (\i ->
                            let
                                a =
                                    toFloat i * pi / 4

                                d =
                                    0.3 + k2 * 1.4
                            in
                            circle [ A.cx (f (cx + cos a * d)), A.cy (f (cy - 0.2 + sin a * d)), A.r (f (0.07 * (1 - k2) + 0.02)), A.fill (List.drop (modBy 6 i) [ "#ff5e7e", "#ffb648", "#ffe95c", "#5fe08f", "#4fb6ff", "#b77bff" ] |> List.head |> Maybe.withDefault "#ffffff") ] []
                        )
                        (List.range 0 7)
                )

        "coin5" ->
            -- A big purple +5 and a ring of light.
            g [ A.opacity (f (1 - k)) ]
                [ Svg.text_ [ A.x (f cx), A.y (f (cy - 0.6 - k * 0.8)), A.textAnchor "middle", A.class "plus five" ] [ Svg.text "+5" ]
                , circle [ A.cx (f cx), A.cy (f (cy - 0.2)), A.r (f (0.12 + k * 0.7)), A.fill "none", A.stroke "#c9a6ff", A.strokeWidth "0.06" ] []
                ]

        "confetti" ->
            let
                kk =
                    clamp 0 1 (e.age / 1.4)

                bits =
                    [ "#ffc93c", "#ff7b6b", "#46d3a4", "#6fa8ff", "#c08bff", "#ffffff" ]
            in
            g [ A.opacity (f (1 - kk * kk)) ]
                (List.map
                    (\i ->
                        let
                            a =
                                toFloat i * 0.45

                            speed =
                                1.2 + toFloat (modBy 5 (i * 7)) * 0.35

                            px =
                                cx + cos a * speed * kk * 1.6

                            py =
                                cy - 0.5 - sin (abs a + 0.6) * speed * kk * 2.2 + kk * kk * 3.2

                            color =
                                List.drop (modBy 6 i) bits |> List.head |> Maybe.withDefault "#ffc93c"
                        in
                        rect
                            [ A.x (f px)
                            , A.y (f py)
                            , A.width "0.14"
                            , A.height "0.07"
                            , A.fill color
                            , A.transform ("rotate(" ++ f (kk * 720 + toFloat i * 40) ++ " " ++ f (px + 0.07) ++ " " ++ f (py + 0.035) ++ ")")
                            ]
                            []
                    )
                    (List.range 0 23)
                )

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
            skinColors p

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
                    1 - z * 0.25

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

        -- Frogs' eyes sit up on top.
        eyeY =
            if p.skin == "frog" then
                by - ry * 0.8

            else if p.skin == "ev" then
                by - ry * 0.5

            else
                by - 0.04 * squash

        eye dx =
            if p.skin == "robot" then
                rect [ A.x (f (cx + dx + ex - 0.05)), A.y (f (eyeY + ey - 0.04)), A.width "0.1", A.height (f (0.08 * squash)), A.rx "0.03", A.fill "#7df2ff" ] []

            else
                g []
                    [ ellipse [ A.cx (f (cx + dx + ex)), A.cy (f (eyeY + ey)), A.rx "0.085", A.ry (f (0.1 * squash)), A.fill "#ffffff" ] []
                    , circle [ A.cx (f (cx + dx + ex * 1.3)), A.cy (f (eyeY + 0.01 + ey * 1.3)), A.r (f (0.045 * squash)), A.fill "#2b2433" ] []
                    ]

        deadEyes dx =
            Svg.path [ A.d ("M" ++ f (cx + dx - 0.05) ++ " " ++ f (eyeY - 0.03) ++ " l0.1 0.08 m0 -0.08 l-0.1 0.08"), A.stroke "#2b2433", A.strokeWidth "0.035", A.strokeLinecap "round" ] []

        cheeks =
            [ ellipse [ A.cx (f (cx - 0.21 + ex)), A.cy (f (by + 0.07 + ey)), A.rx "0.05", A.ry "0.03", A.fill "#ff9aa2", A.opacity "0.8" ] []
            , ellipse [ A.cx (f (cx + 0.21 + ex)), A.cy (f (by + 0.07 + ey)), A.rx "0.05", A.ry "0.03", A.fill "#ff9aa2", A.opacity "0.8" ] []
            ]

        smile w =
            Svg.path [ A.d ("M" ++ f (cx - w + ex) ++ " " ++ f (by + 0.08 + ey) ++ " q" ++ f w ++ " " ++ f (w * 0.9) ++ " " ++ f (w * 2) ++ " 0"), A.stroke "#2b2433", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round" ] []

        mouth =
            case p.skin of
                "frog" ->
                    [ smile 0.14 ]

                "fish" ->
                    -- A little "o" mouth, blowing a bubble.
                    [ ellipse [ A.cx (f (cx + ex * 1.3)), A.cy (f (by + 0.1 + ey)), A.rx "0.035", A.ry (f (0.04 * squash)), A.fill "#c2452a" ] []
                    , circle [ A.cx (f (cx + 0.1 + ex)), A.cy (f (by - 0.48)), A.r "0.04", A.fill "none", A.stroke "rgba(255,255,255,0.85)", A.strokeWidth "0.015" ] []
                    , circle [ A.cx (f (cx + 0.16 + ex)), A.cy (f (by - 0.58)), A.r "0.025", A.fill "none", A.stroke "rgba(255,255,255,0.85)", A.strokeWidth "0.012" ] []
                    ]

                "tropical" ->
                    [ ellipse [ A.cx (f (cx + ex * 1.3)), A.cy (f (by + 0.1 + ey)), A.rx "0.035", A.ry (f (0.04 * squash)), A.fill "#c2452a" ] [] ]

                "whale" ->
                    -- A wide, happy whale grin.
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.2 + ex) ++ " " ++ f (by + 0.06 + ey) ++ " q0.2 0.13 0.4 0"), A.stroke "#1f3a6b", A.strokeWidth "0.028", A.fill "none", A.strokeLinecap "round" ] [] ]

                "dolphin" ->
                    [ ellipse [ A.cx (f (cx + ex * 1.4)), A.cy (f (by + 0.1 + ey)), A.rx "0.12", A.ry (f (0.065 * squash)), A.fill "#9fd3ee" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.08 + ex * 1.4) ++ " " ++ f (by + 0.1 + ey) ++ " q0.08 0.05 0.16 0"), A.stroke "#2b2433", A.strokeWidth "0.022", A.fill "none", A.strokeLinecap "round" ] []
                    , circle [ A.cx (f (cx + 0.02)), A.cy (f (top + 0.05)), A.r "0.025", A.fill "#4f8fb8" ] []
                    ]

                "astronaut" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.045 + ex) ++ " " ++ f (by + 0.075 + ey) ++ " q0.045 0.04 0.09 0"), A.stroke "#ffffff", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round" ] [] ]

                "duck" ->
                    [ ellipse [ A.cx (f (cx + ex * 1.5)), A.cy (f (by + 0.1 + ey)), A.rx "0.11", A.ry "0.06", A.fill "#f39a2b" ] []
                    , ellipse [ A.cx (f (cx + ex * 1.5)), A.cy (f (by + 0.08 + ey)), A.rx "0.1", A.ry "0.04", A.fill "#ffb347" ] []
                    ]

                "robot" ->
                    [ rect [ A.x (f (cx - 0.07 + ex)), A.y (f (by + 0.09 + ey)), A.width "0.14", A.height "0.03", A.rx "0.015", A.fill "#4a5568" ] [] ]

                "bunny" ->
                    [ ellipse [ A.cx (f (cx + ex)), A.cy (f (by + 0.06 + ey)), A.rx "0.035", A.ry "0.025", A.fill "#ff8fa3" ] []
                    , smile 0.035
                    ]

                "pig" ->
                    [ ellipse [ A.cx (f (cx + ex * 1.4)), A.cy (f (by + 0.09 + ey)), A.rx "0.1", A.ry "0.07", A.fill "#f48aa0" ] []
                    , ellipse [ A.cx (f (cx - 0.035 + ex * 1.4)), A.cy (f (by + 0.09 + ey)), A.rx "0.018", A.ry "0.028", A.fill "#b8566c" ] []
                    , ellipse [ A.cx (f (cx + 0.035 + ex * 1.4)), A.cy (f (by + 0.09 + ey)), A.rx "0.018", A.ry "0.028", A.fill "#b8566c" ] []
                    ]

                "panda" ->
                    [ ellipse [ A.cx (f (cx + ex)), A.cy (f (by + 0.07 + ey)), A.rx "0.04", A.ry "0.025", A.fill "#2b2433" ] [], smile 0.035 ]

                "penguin" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.06 + ex * 1.5) ++ " " ++ f (by + 0.05 + ey) ++ " l0.12 0 l-0.06 0.08 z"), A.fill "#ffa53a" ] [] ]

                "fox" ->
                    [ ellipse [ A.cx (f (cx + ex * 1.3)), A.cy (f (by + 0.08 + ey)), A.rx "0.035", A.ry "0.025", A.fill "#2b2433" ] [], smile 0.03 ]

                "giraffe" ->
                    [ ellipse [ A.cx (f (cx + ex * 1.3)), A.cy (f (by + 0.1 + ey)), A.rx "0.12", A.ry "0.065", A.fill "#f5dfa8" ] []
                    , circle [ A.cx (f (cx - 0.04 + ex * 1.3)), A.cy (f (by + 0.09 + ey)), A.r "0.014", A.fill "#8a5a2b" ] []
                    , circle [ A.cx (f (cx + 0.04 + ex * 1.3)), A.cy (f (by + 0.09 + ey)), A.r "0.014", A.fill "#8a5a2b" ] []
                    ]

                "dragon" ->
                    [ circle [ A.cx (f (cx - 0.04 + ex)), A.cy (f (by + 0.05 + ey)), A.r "0.012", A.fill "#2b6b55" ] []
                    , circle [ A.cx (f (cx + 0.04 + ex)), A.cy (f (by + 0.05 + ey)), A.r "0.012", A.fill "#2b6b55" ] []
                    , smile 0.08
                    , Svg.path [ A.d ("M" ++ f (cx + 0.03 + ex) ++ " " ++ f (by + 0.1 + ey) ++ " l0.02 0.04 l0.02 -0.035 z"), A.fill "#ffffff" ] []
                    ]

                "ninja" ->
                    []

                "pirate" ->
                    -- An eye patch on its strap, a curly moustache and a grin.
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.24 + ex) ++ " " ++ f (eyeY + ey - 0.15) ++ " L" ++ f (cx + 0.3 + ex) ++ " " ++ f (eyeY + ey + 0.05)), A.stroke "#2b2433", A.strokeWidth "0.025", A.strokeLinecap "round" ] []
                    , ellipse [ A.cx (f (cx + 0.12 + ex)), A.cy (f (eyeY + ey)), A.rx "0.1", A.ry (f (0.105 * squash)), A.fill "#2b2433" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.06 + ex) ++ " " ++ f (by + 0.125 + ey) ++ " q0.06 0.06 0.12 0"), A.stroke "#2b2433", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + ex) ++ " " ++ f (by + 0.07 + ey) ++ " q-0.06 -0.05 -0.13 0 q-0.04 0.03 -0.06 -0.02 q0.02 0.08 0.09 0.06 q0.06 -0.01 0.1 -0.02 z M" ++ f (cx + ex) ++ " " ++ f (by + 0.07 + ey) ++ " q0.06 -0.05 0.13 0 q0.04 0.03 0.06 -0.02 q-0.02 0.08 -0.09 0.06 q-0.06 -0.01 -0.1 -0.02 z"), A.fill "#5a3a22" ] []
                    ]

                "dog" ->
                    [ ellipse [ A.cx (f (cx + ex * 1.3)), A.cy (f (by + 0.055 + ey)), A.rx "0.045", A.ry "0.032", A.fill "#2b2433" ] []
                    , ellipse [ A.cx (f (cx + 0.02 + ex * 1.3)), A.cy (f (by + 0.135 + ey)), A.rx "0.028", A.ry "0.035", A.fill "#ff7f93" ] []
                    , smile 0.045
                    ]

                "unicorn" ->
                    [ circle [ A.cx (f (cx - 0.035 + ex * 1.3)), A.cy (f (by + 0.08 + ey)), A.r "0.012", A.fill "#c58fbf" ] []
                    , circle [ A.cx (f (cx + 0.035 + ex * 1.3)), A.cy (f (by + 0.08 + ey)), A.r "0.012", A.fill "#c58fbf" ] []
                    , smile 0.04
                    ]

                "parrot" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.07 + ex * 1.5) ++ " " ++ f (by + 0.03 + ey) ++ " q0.07 -0.05 0.14 0 q0.01 0.1 -0.06 0.15 q0.02 -0.07 -0.08 -0.15 z"), A.fill "#3b3540" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.065 + ex * 1.5) ++ " " ++ f (by + 0.035 + ey) ++ " q0.065 -0.04 0.13 0 q-0.06 0.03 -0.13 0 z"), A.fill "#f2efe9" ] []
                    ]

                "lion" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.04 + ex) ++ " " ++ f (by + 0.05 + ey) ++ " l0.08 0 l-0.04 0.045 z"), A.fill "#7a4a2a" ] []
                    , smile 0.05
                    ]

                "cat" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.03 + ex) ++ " " ++ f (by + 0.05 + ey) ++ " l0.06 0 l-0.03 0.035 z"), A.fill "#e86b7a" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + ex) ++ " " ++ f (by + 0.085 + ey) ++ " q-0.03 0.04 -0.07 0.01 m0.07 -0.01 q0.03 0.04 0.07 0.01"), A.stroke "#2b2433", A.strokeWidth "0.02", A.fill "none", A.strokeLinecap "round" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.16 + ex) ++ " " ++ f (by + 0.06 + ey) ++ " l-0.16 -0.02 m0.16 0.05 l-0.16 0.03 M" ++ f (cx + 0.16 + ex) ++ " " ++ f (by + 0.06 + ey) ++ " l0.16 -0.02 m-0.16 0.05 l0.16 0.03"), A.stroke "#6b4a3a", A.strokeWidth "0.015", A.strokeLinecap "round" ] []
                    ]

                _ ->
                    [ smile 0.04 ]

        face =
            case p.dead of
                Just _ ->
                    [ deadEyes -0.12, deadEyes 0.12 ]

                Nothing ->
                    if back then
                        if p.skin == "hotsauce" || p.skin == "pirate" then
                            []

                        else if p.skin == "ev" then
                            -- A full-width red light bar across the back.
                            [ rect [ A.x (f (cx - 0.28)), A.y (f (by + 0.02)), A.width "0.56", A.height "0.06", A.rx "0.03", A.fill "#e8413a" ] [] ]

                        else if p.skin == "astronaut" then
                            -- The life-support pack on its back.
                            [ rect [ A.x (f (cx - 0.2)), A.y (f (by - 0.14)), A.width "0.4", A.height "0.34", A.rx "0.06", A.fill "#cfd5df" ] []
                            , rect [ A.x (f (cx - 0.14)), A.y (f (by - 0.08)), A.width "0.28", A.height "0.06", A.rx "0.03", A.fill "#9aa1ae" ] []
                            ]

                        else if p.skin == "robot" then
                            [ rect [ A.x (f (cx - 0.1)), A.y (f (by - 0.02)), A.width "0.2", A.height "0.12", A.rx "0.03", A.fill shade ] [] ]

                        else
                            [ circle [ A.cx (f cx), A.cy (f (by + 0.12)), A.r "0.06", A.fill (if List.member p.skin [ "cat", "dragon", "lion", "giraffe", "pig", "dog", "parrot", "ninja" ] then shade else "#fff7e8") ] [] ]

                    else
                        underEyes
                            ++ [ eye -0.12, eye 0.12 ]
                            ++ (if List.member p.skin [ "pip", "cat", "bunny", "pig", "lion", "giraffe", "fox", "dog", "unicorn", "peppermint", "hotsauce", "dolphin", "fish", "lava", "squid", "tropical", "whale", "turtle", "pirate" ] then
                                    cheeks

                                else
                                    []
                               )
                            ++ mouth

        top =
            by - ry * 0.95

        -- Patches, faces and muzzles that sit under the eyes.
        underEyes =
            case p.skin of
                "astronaut" ->
                    -- The helmet's rim and its dark glass visor.
                    [ rect [ A.x (f (cx - 0.3 + ex)), A.y (f (eyeY + ey - 0.16 * squash)), A.width "0.6", A.height (f (0.36 * squash)), A.rx "0.16", A.fill "#cfd5df" ] []
                    , rect [ A.x (f (cx - 0.26 + ex)), A.y (f (eyeY + ey - 0.125 * squash)), A.width "0.52", A.height (f (0.29 * squash)), A.rx "0.13", A.fill "#2c3a6b" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.12 + ex) ++ " " ++ f (eyeY + ey - 0.09) ++ " q0.08 0.02 0.1 0.08"), A.stroke "rgba(255,255,255,0.6)", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round" ] []
                    ]

                "panda" ->
                    [ ellipse [ A.cx (f (cx - 0.12 + ex)), A.cy (f (eyeY + ey + 0.01)), A.rx "0.11", A.ry (f (0.13 * squash)), A.fill "#2b2433", A.transform ("rotate(20 " ++ f (cx - 0.12 + ex) ++ " " ++ f (eyeY + ey) ++ ")") ] []
                    , ellipse [ A.cx (f (cx + 0.12 + ex)), A.cy (f (eyeY + ey + 0.01)), A.rx "0.11", A.ry (f (0.13 * squash)), A.fill "#2b2433", A.transform ("rotate(-20 " ++ f (cx + 0.12 + ex) ++ " " ++ f (eyeY + ey) ++ ")") ] []
                    ]

                "penguin" ->
                    [ ellipse [ A.cx (f (cx + ex)), A.cy (f (by + 0.02 + ey)), A.rx "0.25", A.ry (f (0.2 * squash)), A.fill "#fbfbf8" ] [] ]

                "fox" ->
                    [ ellipse [ A.cx (f (cx + ex)), A.cy (f (by + 0.1 + ey)), A.rx "0.2", A.ry (f (0.12 * squash)), A.fill "#fff3e6" ] [] ]

                "ninja" ->
                    -- The slit in the mask.
                    [ rect [ A.x (f (cx - 0.25 + ex)), A.y (f (eyeY + ey - 0.09 * squash)), A.width "0.5", A.height (f (0.18 * squash)), A.rx (f (0.09 * squash)), A.fill "#f6d2a8" ] [] ]

                "dog" ->
                    [ ellipse [ A.cx (f (cx + ex)), A.cy (f (by + 0.1 + ey)), A.rx "0.15", A.ry (f (0.1 * squash)), A.fill "#fbe9d0" ] []
                    , ellipse [ A.cx (f (cx + 0.12 + ex)), A.cy (f (eyeY + ey)), A.rx "0.1", A.ry (f (0.1 * squash)), A.fill "#9a6a42" ] []
                    ]

                "parrot" ->
                    [ ellipse [ A.cx (f (cx - 0.12 + ex)), A.cy (f (eyeY + ey)), A.rx "0.12", A.ry (f (0.12 * squash)), A.fill "#fff6ee" ] []
                    , ellipse [ A.cx (f (cx + 0.12 + ex)), A.cy (f (eyeY + ey)), A.rx "0.12", A.ry (f (0.12 * squash)), A.fill "#fff6ee" ] []
                    ]

                _ ->
                    []

        -- Body markings, over the body and under the face.
        markings =
            case p.skin of
                "giraffe" ->
                    [ ellipse [ A.cx (f (cx - 0.22)), A.cy (f (by - 0.02)), A.rx "0.06", A.ry (f (0.05 * squash)), A.fill "#c98a3a" ] []
                    , ellipse [ A.cx (f (cx + 0.24)), A.cy (f (by + 0.06)), A.rx "0.05", A.ry (f (0.045 * squash)), A.fill "#c98a3a" ] []
                    , ellipse [ A.cx (f (cx + 0.1)), A.cy (f (by - ry * 0.7)), A.rx "0.05", A.ry (f (0.035 * squash)), A.fill "#c98a3a" ] []
                    , ellipse [ A.cx (f (cx - 0.15)), A.cy (f (by + ry * 0.6)), A.rx "0.05", A.ry (f (0.04 * squash)), A.fill "#c98a3a" ] []
                    ]

                "lava" ->
                    -- Dark cooled crust, with glowing cracks between.
                    [ ellipse [ A.cx (f (cx - 0.2)), A.cy (f (by - ry * 0.45)), A.rx "0.1", A.ry (f (0.06 * squash)), A.fill "#5a2a1c" ] []
                    , ellipse [ A.cx (f (cx + 0.19)), A.cy (f (by + ry * 0.5)), A.rx "0.09", A.ry (f (0.055 * squash)), A.fill "#5a2a1c" ] []
                    , ellipse [ A.cx (f (cx - 0.16)), A.cy (f (by + ry * 0.55)), A.rx "0.07", A.ry (f (0.045 * squash)), A.fill "#5a2a1c" ] []
                    , ellipse [ A.cx (f (cx + 0.22)), A.cy (f (by - ry * 0.35)), A.rx "0.06", A.ry (f (0.04 * squash)), A.fill "#5a2a1c" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.3) ++ " " ++ f (by + 0.02) ++ " l0.08 0.03 l0.05 -0.04 M" ++ f (cx + 0.3) ++ " " ++ f (by + 0.05) ++ " l-0.07 -0.02 l-0.04 0.05"), A.stroke "#ffd23f", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round", A.strokeLinejoin "round" ] []
                    ]

                "squid" ->
                    -- Freckles, and curly tentacles below.
                    List.map (\( dx, dy ) -> circle [ A.cx (f (cx + dx)), A.cy (f (by + dy)), A.r "0.03", A.fill "#d9619a" ] []) [ ( -0.22, -0.12 ), ( 0.2, -0.16 ), ( -0.05, -0.2 ), ( 0.24, 0.02 ) ]
                        ++ List.map
                            (\k ->
                                let
                                    tx =
                                        cx - 0.21 + toFloat k * 0.14
                                in
                                Svg.path [ A.d ("M" ++ f tx ++ " " ++ f (by + ry * 0.75) ++ " q-0.05 0.12 0.02 0.2 q0.04 0.05 -0.03 0.08"), A.stroke shade, A.strokeWidth "0.055", A.fill "none", A.strokeLinecap "round" ] []
                            )
                            (List.range 0 3)

                "tropical" ->
                    -- Bold blue stripes edged in black.
                    [ rect [ A.x (f (cx - rx * 0.62)), A.y (f (by - ry * 0.8)), A.width "0.1", A.height (f (ry * 1.6)), A.rx "0.05", A.fill "#2b2433" ] []
                    , rect [ A.x (f (cx - rx * 0.62 + 0.02)), A.y (f (by - ry * 0.78)), A.width "0.06", A.height (f (ry * 1.56)), A.rx "0.03", A.fill "#2f7fe0" ] []
                    , rect [ A.x (f (cx + rx * 0.62 - 0.1)), A.y (f (by - ry * 0.8)), A.width "0.1", A.height (f (ry * 1.6)), A.rx "0.05", A.fill "#2b2433" ] []
                    , rect [ A.x (f (cx + rx * 0.62 - 0.08)), A.y (f (by - ry * 0.78)), A.width "0.06", A.height (f (ry * 1.56)), A.rx "0.03", A.fill "#2f7fe0" ] []
                    ]

                "whale" ->
                    -- A pale, grooved belly.
                    [ ellipse [ A.cx (f cx), A.cy (f (by + ry * 0.52)), A.rx (f (rx * 0.7)), A.ry (f (ry * 0.42)), A.fill "#dbe8f7" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.12) ++ " " ++ f (by + ry * 0.45) ++ " h0.24 M" ++ f (cx - 0.14) ++ " " ++ f (by + ry * 0.62) ++ " h0.28"), A.stroke "#b4c8e2", A.strokeWidth "0.02", A.strokeLinecap "round" ] []
                    ]

                "turtle" ->
                    -- A domed shell with plates, worn on top.
                    [ ellipse [ A.cx (f cx), A.cy (f (by - ry * 0.62)), A.rx (f (rx * 0.95)), A.ry (f (ry * 0.5)), A.fill "#3f7a3a" ] []
                    , ellipse [ A.cx (f cx), A.cy (f (by - ry * 0.68)), A.rx (f (rx * 0.85)), A.ry (f (ry * 0.42)), A.fill "#5c9a46" ] []
                    , circle [ A.cx (f cx), A.cy (f (by - ry * 0.72)), A.r "0.06", A.fill "#a3c96a" ] []
                    , circle [ A.cx (f (cx - 0.15)), A.cy (f (by - ry * 0.64)), A.r "0.045", A.fill "#a3c96a" ] []
                    , circle [ A.cx (f (cx + 0.15)), A.cy (f (by - ry * 0.64)), A.r "0.045", A.fill "#a3c96a" ] []
                    ]

                "dragon" ->
                    [ ellipse [ A.cx (f cx), A.cy (f (by + ry * 0.55)), A.rx (f (rx * 0.6)), A.ry (f (ry * 0.4)), A.fill "#bff0c9" ] [] ]

                "penguin" ->
                    [ ellipse [ A.cx (f cx), A.cy (f (by + ry * 0.55)), A.rx (f (rx * 0.62)), A.ry (f (ry * 0.42)), A.fill "#fbfbf8" ] [] ]

                "pirate" ->
                    -- A red and white striped shirt, a gold earring, and a
                    -- black tricorn hat with a little skull and crossbones.
                    let
                        hb =
                            by - ry * 0.5

                        ct =
                            top - 0.2

                        sx =
                            cx

                        sy =
                            hb - 0.17
                    in
                    [ Svg.path [ A.d ("M" ++ f (cx - rx * 0.98) ++ " " ++ f (by + ry * 0.15) ++ " A" ++ f rx ++ " " ++ f (ry * 0.94) ++ " 0 0 0 " ++ f (cx + rx * 0.98) ++ " " ++ f (by + ry * 0.15) ++ " Z"), A.fill "#fbf7ef" ] []
                    , rect [ A.x (f (cx - rx * 0.89)), A.y (f (by + ry * 0.38)), A.width (f (rx * 1.78)), A.height (f (0.055 * squash)), A.fill "#d9413a" ] []
                    , rect [ A.x (f (cx - rx * 0.64)), A.y (f (by + ry * 0.68)), A.width (f (rx * 1.28)), A.height (f (0.055 * squash)), A.fill "#d9413a" ] []
                    , circle [ A.cx (f (cx - rx * 0.99)), A.cy (f (by + 0.02)), A.r "0.04", A.fill "none", A.stroke "#e8b923", A.strokeWidth "0.022" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - rx * 0.72) ++ " " ++ f hb ++ " Q" ++ f (cx - rx * 0.66) ++ " " ++ f ct ++ " " ++ f cx ++ " " ++ f ct ++ " Q" ++ f (cx + rx * 0.66) ++ " " ++ f ct ++ " " ++ f (cx + rx * 0.72) ++ " " ++ f hb ++ " Z"), A.fill "#2b2433" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - rx * 1.18) ++ " " ++ f (hb - 0.2) ++ " Q" ++ f (cx - rx * 0.5) ++ " " ++ f (hb + 0.06) ++ " " ++ f cx ++ " " ++ f (hb + 0.04) ++ " Q" ++ f (cx + rx * 0.5) ++ " " ++ f (hb + 0.06) ++ " " ++ f (cx + rx * 1.18) ++ " " ++ f (hb - 0.2) ++ " Q" ++ f (cx + rx * 0.5) ++ " " ++ f (hb - 0.06) ++ " " ++ f cx ++ " " ++ f (hb - 0.08) ++ " Q" ++ f (cx - rx * 0.5) ++ " " ++ f (hb - 0.06) ++ " " ++ f (cx - rx * 1.18) ++ " " ++ f (hb - 0.2) ++ " Z"), A.fill "#2b2433" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - rx * 1.18) ++ " " ++ f (hb - 0.2) ++ " Q" ++ f (cx - rx * 0.5) ++ " " ++ f (hb + 0.06) ++ " " ++ f cx ++ " " ++ f (hb + 0.04) ++ " Q" ++ f (cx + rx * 0.5) ++ " " ++ f (hb + 0.06) ++ " " ++ f (cx + rx * 1.18) ++ " " ++ f (hb - 0.2)), A.stroke "#e8b923", A.strokeWidth "0.025", A.fill "none" ] []
                    , Svg.path [ A.d ("M" ++ f (sx - 0.065) ++ " " ++ f (sy + 0.02) ++ " l0.13 0.07 M" ++ f (sx + 0.065) ++ " " ++ f (sy + 0.02) ++ " l-0.13 0.07"), A.stroke "#f4efe2", A.strokeWidth "0.022", A.strokeLinecap "round" ] []
                    , circle [ A.cx (f sx), A.cy (f sy), A.r "0.05", A.fill "#f4efe2" ] []
                    , circle [ A.cx (f (sx - 0.017)), A.cy (f (sy - 0.005)), A.r "0.012", A.fill "#2b2433" ] []
                    , circle [ A.cx (f (sx + 0.017)), A.cy (f (sy - 0.005)), A.r "0.012", A.fill "#2b2433" ] []
                    ]

                "ninja" ->
                    -- A red headband with its tails flying out the side.
                    [ rect [ A.x (f (cx - rx * 0.97)), A.y (f (by - ry * 0.62)), A.width (f (rx * 1.94)), A.height (f (0.07 * squash)), A.rx "0.02", A.fill "#e8413a" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + rx * 0.9) ++ " " ++ f (by - ry * 0.58) ++ " q0.12 -0.02 0.2 -0.1 m-0.2 0.1 q0.14 0.03 0.2 0.04"), A.stroke "#e8413a", A.strokeWidth "0.05", A.fill "none", A.strokeLinecap "round" ] []
                    ]

                "fish" ->
                    -- Shiny scales on the sides.
                    List.map
                        (\( dx, dy ) -> Svg.path [ A.d ("M" ++ f (cx + dx - 0.04) ++ " " ++ f (by + dy) ++ " q0.04 0.05 0.08 0"), A.stroke "#e8742a", A.strokeWidth "0.02", A.fill "none", A.strokeLinecap "round" ] [])
                        [ ( -0.24, 0.12 ), ( -0.2, 0.2 ), ( 0.24, 0.12 ), ( 0.2, 0.2 ) ]

                "dolphin" ->
                    -- A pale belly.
                    [ ellipse [ A.cx (f cx), A.cy (f (by + ry * 0.5)), A.rx (f (rx * 0.66)), A.ry (f (ry * 0.45)), A.fill "#e6f4fb" ] [] ]

                "astronaut" ->
                    -- A chest panel with three buttons, and a mission patch.
                    if back then
                        []

                    else
                    [ rect [ A.x (f (cx - 0.1)), A.y (f (by + ry * 0.45)), A.width "0.2", A.height "0.1", A.rx "0.025", A.fill "#c3c9d3" ] []
                    , circle [ A.cx (f (cx - 0.055)), A.cy (f (by + ry * 0.45 + 0.05)), A.r "0.022", A.fill "#ff5c5c" ] []
                    , circle [ A.cx (f cx), A.cy (f (by + ry * 0.45 + 0.05)), A.r "0.022", A.fill "#ffd23f" ] []
                    , circle [ A.cx (f (cx + 0.055)), A.cy (f (by + ry * 0.45 + 0.05)), A.r "0.022", A.fill "#4fc277" ] []
                    , circle [ A.cx (f (cx - rx * 0.72)), A.cy (f (by + ry * 0.2)), A.r "0.05", A.fill "#3b5bdb" ] []
                    ]

                "hotsauce" ->
                    -- A cream label for the face, and a little chili under it.
                    [ rect [ A.x (f (cx - rx * 0.86)), A.y (f (by - 0.17 * squash)), A.width (f (rx * 1.72)), A.height (f (0.34 * squash)), A.fill "#fff1d6" ] []
                    , rect [ A.x (f (cx - rx * 0.86)), A.y (f (by - 0.17 * squash)), A.width (f (rx * 1.72)), A.height "0.025", A.fill "#ffb63b" ] []
                    , rect [ A.x (f (cx - rx * 0.86)), A.y (f (by + 0.17 * squash - 0.025)), A.width (f (rx * 1.72)), A.height "0.025", A.fill "#ffb63b" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.08) ++ " " ++ f (by + ry * 0.72) ++ " q0.08 0.1 0.17 -0.04 q-0.08 0.02 -0.17 0.04 z"), A.fill "#ffd23f" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.085) ++ " " ++ f (by + ry * 0.68) ++ " q0.01 -0.04 0.04 -0.05"), A.stroke "#4fc277", A.strokeWidth "0.025", A.fill "none", A.strokeLinecap "round" ] []
                    ]

                "peppermint" ->
                    -- A round red and white swirl, like the candy, with a
                    -- glossy shine on top.
                    List.map
                        (\k ->
                            let
                                a0 =
                                    toFloat k * pi / 3 + 0.4

                                a1 =
                                    a0 + pi / 6

                                px a d =
                                    f (cx + cos a * rx * d)

                                py a d =
                                    f (by + sin a * ry * d)
                            in
                            Svg.path
                                [ A.d ("M" ++ f cx ++ " " ++ f by ++ " Q" ++ px (a0 - 0.5) (0.55) ++ " " ++ py (a0 - 0.5) (0.55) ++ " " ++ px a0 0.94 ++ " " ++ py a0 0.94 ++ " L" ++ px a1 0.94 ++ " " ++ py a1 0.94 ++ " Q" ++ px (a1 - 0.5) 0.55 ++ " " ++ py (a1 - 0.5) 0.55 ++ " " ++ f cx ++ " " ++ f by ++ " Z")
                                , A.fill "#ef4b5a"
                                ]
                                []
                        )
                        (List.range 0 5)
                        ++ [ ellipse [ A.cx (f cx), A.cy (f by), A.rx (f (rx * 0.22)), A.ry (f (ry * 0.22)), A.fill "#fffafa" ] []
                           , ellipse [ A.cx (f (cx - rx * 0.4)), A.cy (f (by - ry * 0.55)), A.rx (f (rx * 0.22)), A.ry (f (ry * 0.12)), A.fill "rgba(255,255,255,0.75)", A.transform ("rotate(-25 " ++ f (cx - rx * 0.4) ++ " " ++ f (by - ry * 0.55) ++ ")") ] []
                           ]

                "parrot" ->
                    [ ellipse [ A.cx (f (cx - rx * 0.88)), A.cy (f (by + ry * 0.2)), A.rx "0.08", A.ry (f (0.17 * squash)), A.fill "#2f7fd6" ] []
                    , ellipse [ A.cx (f (cx - rx * 0.88)), A.cy (f (by + ry * 0.0)), A.rx "0.07", A.ry (f (0.07 * squash)), A.fill "#ffd23f" ] []
                    , ellipse [ A.cx (f (cx + rx * 0.88)), A.cy (f (by + ry * 0.2)), A.rx "0.08", A.ry (f (0.17 * squash)), A.fill "#2f7fd6" ] []
                    , ellipse [ A.cx (f (cx + rx * 0.88)), A.cy (f (by + ry * 0.0)), A.rx "0.07", A.ry (f (0.07 * squash)), A.fill "#ffd23f" ] []
                    ]

                _ ->
                    []

        ears =
            case p.skin of
                "pip" ->
                    [ ellipse [ A.cx (f (cx - 0.13)), A.cy (f top), A.rx "0.07", A.ry (f (0.12 * squash)), A.fill shade, A.transform ("rotate(-18 " ++ f (cx - 0.13) ++ " " ++ f top ++ ")") ] []
                    , ellipse [ A.cx (f (cx + 0.13)), A.cy (f top), A.rx "0.07", A.ry (f (0.12 * squash)), A.fill shade, A.transform ("rotate(18 " ++ f (cx + 0.13) ++ " " ++ f top ++ ")") ] []
                    ]

                "cat" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.25) ++ " " ++ f (top + 0.1) ++ " l0.05 -0.2 l0.14 0.12 z"), A.fill shade ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.25) ++ " " ++ f (top + 0.1) ++ " l-0.05 -0.2 l-0.14 0.12 z"), A.fill shade ] []
                    ]

                "duck" ->
                    [ Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (top + 0.05) ++ " q-0.02 -0.12 0.06 -0.14 m-0.06 0.14 q0.04 -0.1 0.12 -0.08"), A.stroke shade, A.strokeWidth "0.04", A.fill "none", A.strokeLinecap "round" ] [] ]

                "bunny" ->
                    [ ellipse [ A.cx (f (cx - 0.1)), A.cy (f (top - 0.12)), A.rx "0.065", A.ry (f (0.2 * squash)), A.fill shade, A.transform ("rotate(-8 " ++ f (cx - 0.1) ++ " " ++ f top ++ ")") ] []
                    , ellipse [ A.cx (f (cx - 0.1)), A.cy (f (top - 0.12)), A.rx "0.03", A.ry (f (0.14 * squash)), A.fill "#ffc2cc", A.transform ("rotate(-8 " ++ f (cx - 0.1) ++ " " ++ f top ++ ")") ] []
                    , ellipse [ A.cx (f (cx + 0.1)), A.cy (f (top - 0.12)), A.rx "0.065", A.ry (f (0.2 * squash)), A.fill shade, A.transform ("rotate(8 " ++ f (cx + 0.1) ++ " " ++ f top ++ ")") ] []
                    , ellipse [ A.cx (f (cx + 0.1)), A.cy (f (top - 0.12)), A.rx "0.03", A.ry (f (0.14 * squash)), A.fill "#ffc2cc", A.transform ("rotate(8 " ++ f (cx + 0.1) ++ " " ++ f top ++ ")") ] []
                    ]

                "pig" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.24) ++ " " ++ f (top + 0.08) ++ " l0.02 -0.15 l0.13 0.08 z"), A.fill shade ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.24) ++ " " ++ f (top + 0.08) ++ " l-0.02 -0.15 l-0.13 0.08 z"), A.fill shade ] []
                    ]

                "panda" ->
                    [ circle [ A.cx (f (cx - 0.2)), A.cy (f (top + 0.04)), A.r "0.085", A.fill "#2b2433" ] []
                    , circle [ A.cx (f (cx + 0.2)), A.cy (f (top + 0.04)), A.r "0.085", A.fill "#2b2433" ] []
                    ]

                "fox" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.26) ++ " " ++ f (top + 0.12) ++ " l0.03 -0.27 l0.18 0.16 z"), A.fill shade ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.235) ++ " " ++ f (top + 0.07) ++ " l0.015 -0.14 l0.09 0.08 z"), A.fill "#fff3e6" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.26) ++ " " ++ f (top + 0.12) ++ " l-0.03 -0.27 l-0.18 0.16 z"), A.fill shade ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.235) ++ " " ++ f (top + 0.07) ++ " l-0.015 -0.14 l-0.09 0.08 z"), A.fill "#fff3e6" ] []
                    ]

                "lava" ->
                    -- A little flame flickering on top.
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.1) ++ " " ++ f (top + 0.06) ++ " Q" ++ f (cx - 0.13) ++ " " ++ f (top - 0.1) ++ " " ++ f (cx - 0.02) ++ " " ++ f (top - 0.24) ++ " Q" ++ f (cx + 0.01) ++ " " ++ f (top - 0.12) ++ " " ++ f (cx + 0.06) ++ " " ++ f (top - 0.16) ++ " Q" ++ f (cx + 0.14) ++ " " ++ f (top - 0.04) ++ " " ++ f (cx + 0.1) ++ " " ++ f (top + 0.06) ++ " Z"), A.fill "#ffb22e" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.05) ++ " " ++ f (top + 0.06) ++ " Q" ++ f (cx - 0.06) ++ " " ++ f (top - 0.04) ++ " " ++ f (cx) ++ " " ++ f (top - 0.12) ++ " Q" ++ f (cx + 0.07) ++ " " ++ f (top - 0.02) ++ " " ++ f (cx + 0.05) ++ " " ++ f (top + 0.06) ++ " Z"), A.fill "#fff1a8" ] []
                    ]

                "squid" ->
                    -- A pointy hood with two fins.
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.2) ++ " " ++ f (top + 0.12) ++ " L" ++ f cx ++ " " ++ f (top - 0.24) ++ " L" ++ f (cx + 0.2) ++ " " ++ f (top + 0.12) ++ " Z"), A.fill body, A.strokeLinejoin "round" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.12) ++ " " ++ f (top - 0.04) ++ " l-0.16 0.02 l0.12 0.1 z M" ++ f (cx + 0.12) ++ " " ++ f (top - 0.04) ++ " l0.16 0.02 l-0.12 0.1 z"), A.fill shade ] []
                    ]

                "tropical" ->
                    -- A tall fin on top and side fins, tipped in blue.
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.14) ++ " " ++ f (top + 0.08) ++ " Q" ++ f (cx - 0.04) ++ " " ++ f (top - 0.26) ++ " " ++ f (cx + 0.16) ++ " " ++ f (top - 0.12) ++ " Q" ++ f (cx + 0.1) ++ " " ++ f (top) ++ " " ++ f (cx + 0.14) ++ " " ++ f (top + 0.08) ++ " Z"), A.fill "#2f7fe0" ] []
                    , ellipse [ A.cx (f (cx - rx * 1.02)), A.cy (f (by + ry * 0.2)), A.rx "0.09", A.ry (f (0.05 * squash)), A.fill "#2f7fe0", A.transform ("rotate(30 " ++ f (cx - rx * 1.02) ++ " " ++ f (by + ry * 0.2) ++ ")") ] []
                    , ellipse [ A.cx (f (cx + rx * 1.02)), A.cy (f (by + ry * 0.2)), A.rx "0.09", A.ry (f (0.05 * squash)), A.fill "#2f7fe0", A.transform ("rotate(-30 " ++ f (cx + rx * 1.02) ++ " " ++ f (by + ry * 0.2) ++ ")") ] []
                    ]

                "whale" ->
                    -- A spout of water, and two flippers.
                    [ Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (top + 0.02) ++ " v-0.16 M" ++ f cx ++ " " ++ f (top - 0.12) ++ " q-0.08 -0.08 -0.16 -0.02 M" ++ f cx ++ " " ++ f (top - 0.12) ++ " q0.08 -0.08 0.16 -0.02"), A.stroke "#9fd8ff", A.strokeWidth "0.045", A.fill "none", A.strokeLinecap "round" ] []
                    , circle [ A.cx (f (cx - 0.17)), A.cy (f (top - 0.1)), A.r "0.03", A.fill "#c9ecff" ] []
                    , circle [ A.cx (f (cx + 0.17)), A.cy (f (top - 0.1)), A.r "0.03", A.fill "#c9ecff" ] []
                    , ellipse [ A.cx (f (cx - rx * 0.98)), A.cy (f (by + ry * 0.35)), A.rx "0.11", A.ry (f (0.05 * squash)), A.fill shade, A.transform ("rotate(30 " ++ f (cx - rx * 0.98) ++ " " ++ f (by + ry * 0.35) ++ ")") ] []
                    , ellipse [ A.cx (f (cx + rx * 0.98)), A.cy (f (by + ry * 0.35)), A.rx "0.11", A.ry (f (0.05 * squash)), A.fill shade, A.transform ("rotate(-30 " ++ f (cx + rx * 0.98) ++ " " ++ f (by + ry * 0.35) ++ ")") ] []
                    ]

                "turtle" ->
                    -- Flippers out the sides.
                    [ ellipse [ A.cx (f (cx - rx * 1.0)), A.cy (f (by + ry * 0.3)), A.rx "0.1", A.ry (f (0.05 * squash)), A.fill shade, A.transform ("rotate(30 " ++ f (cx - rx) ++ " " ++ f (by + ry * 0.3) ++ ")") ] []
                    , ellipse [ A.cx (f (cx + rx * 1.0)), A.cy (f (by + ry * 0.3)), A.rx "0.1", A.ry (f (0.05 * squash)), A.fill shade, A.transform ("rotate(-30 " ++ f (cx + rx) ++ " " ++ f (by + ry * 0.3) ++ ")") ] []
                    ]

                "giraffe" ->
                    [ rect [ A.x (f (cx - 0.11)), A.y (f (top - 0.14)), A.width "0.04", A.height "0.2", A.rx "0.02", A.fill shade ] []
                    , circle [ A.cx (f (cx - 0.09)), A.cy (f (top - 0.15)), A.r "0.04", A.fill "#8a5a2b" ] []
                    , rect [ A.x (f (cx + 0.07)), A.y (f (top - 0.14)), A.width "0.04", A.height "0.2", A.rx "0.02", A.fill shade ] []
                    , circle [ A.cx (f (cx + 0.09)), A.cy (f (top - 0.15)), A.r "0.04", A.fill "#8a5a2b" ] []
                    , ellipse [ A.cx (f (cx - 0.27)), A.cy (f (top + 0.06)), A.rx "0.08", A.ry "0.04", A.fill shade, A.transform ("rotate(-25 " ++ f (cx - 0.27) ++ " " ++ f (top + 0.06) ++ ")") ] []
                    , ellipse [ A.cx (f (cx + 0.27)), A.cy (f (top + 0.06)), A.rx "0.08", A.ry "0.04", A.fill shade, A.transform ("rotate(25 " ++ f (cx + 0.27) ++ " " ++ f (top + 0.06) ++ ")") ] []
                    ]

                "dragon" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.16) ++ " " ++ f (top + 0.06) ++ " l-0.06 -0.2 l0.14 0.13 z"), A.fill "#fff1c1" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.16) ++ " " ++ f (top + 0.06) ++ " l0.06 -0.2 l-0.14 0.13 z"), A.fill "#fff1c1" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.07) ++ " " ++ f (top + 0.02) ++ " l0.07 -0.13 l0.07 0.13 z"), A.fill "#ff8f6b" ] []
                    , Svg.path [ A.d ("M" ++ f (cx - 0.3) ++ " " ++ f (by - 0.02) ++ " l-0.14 -0.12 l0.02 0.2 z"), A.fill "#3fa583" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.3) ++ " " ++ f (by - 0.02) ++ " l0.14 -0.12 l-0.02 0.2 z"), A.fill "#3fa583" ] []
                    ]

                "lion" ->
                    List.map
                        (\k ->
                            let
                                a =
                                    toFloat k * pi / 5
                            in
                            circle [ A.cx (f (cx + cos a * rx * 0.95)), A.cy (f (by + sin a * ry * 0.95)), A.r (f (0.12 * squash + 0.02)), A.fill "#c77a2e" ] []
                        )
                        (List.range 0 9)
                        ++ [ circle [ A.cx (f (cx - 0.2)), A.cy (f (top + 0.05)), A.r "0.06", A.fill shade ] []
                           , circle [ A.cx (f (cx + 0.2)), A.cy (f (top + 0.05)), A.r "0.06", A.fill shade ] []
                           ]

                "dog" ->
                    [ ellipse [ A.cx (f (cx - 0.29)), A.cy (f (top + 0.14)), A.rx "0.08", A.ry (f (0.16 * squash)), A.fill "#8a5a3a", A.transform ("rotate(20 " ++ f (cx - 0.29) ++ " " ++ f (top + 0.14) ++ ")") ] []
                    , ellipse [ A.cx (f (cx + 0.29)), A.cy (f (top + 0.14)), A.rx "0.08", A.ry (f (0.16 * squash)), A.fill "#8a5a3a", A.transform ("rotate(-20 " ++ f (cx + 0.29) ++ " " ++ f (top + 0.14) ++ ")") ] []
                    ]

                "unicorn" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.22) ++ " " ++ f (top + 0.1) ++ " l0.04 -0.16 l0.1 0.12 z"), A.fill shade ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.22) ++ " " ++ f (top + 0.1) ++ " l-0.04 -0.16 l-0.1 0.12 z"), A.fill shade ] []
                    ]
                        ++ List.indexedMap
                            (\k c -> circle [ A.cx (f (cx - 0.2 + toFloat k * 0.1)), A.cy (f (top + 0.02 - 0.03 * sin (toFloat k))), A.r "0.07", A.fill c ] [])
                            [ "#ff8fb1", "#ffb86b", "#ffe36b", "#8fe3a8", "#8fc8ff" ]
                        ++ [ Svg.path [ A.d ("M" ++ f (cx - 0.05) ++ " " ++ f (top + 0.02) ++ " l0.05 -0.3 l0.05 0.3 z"), A.fill "#ffd23f" ] []
                           , Svg.path [ A.d ("M" ++ f (cx - 0.035) ++ " " ++ f (top - 0.06) ++ " l0.07 -0.03 m-0.06 -0.06 l0.05 -0.025"), A.stroke "#e0a72a", A.strokeWidth "0.02", A.strokeLinecap "round" ] []
                           ]

                "parrot" ->
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.02) ++ " " ++ f (top + 0.06) ++ " q-0.1 -0.14 -0.04 -0.24 q0.03 0.1 0.08 0.2 z"), A.fill "#ffd23f" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + 0.03) ++ " " ++ f (top + 0.06) ++ " q0.02 -0.16 0.1 -0.22 q-0.01 0.12 -0.04 0.22 z"), A.fill "#ff9a3c" ] []
                    ]

                "ev" ->
                    -- Wheels peeking out at the bottom corners, and mirrors.
                    [ rect [ A.x (f (cx - rx * 1.0)), A.y (f (by + ry * 0.6)), A.width "0.15", A.height "0.24", A.rx "0.05", A.fill "#232836" ] []
                    , rect [ A.x (f (cx + rx * 1.0 - 0.15)), A.y (f (by + ry * 0.6)), A.width "0.15", A.height "0.24", A.rx "0.05", A.fill "#232836" ] []
                    , ellipse [ A.cx (f (cx - rx * 0.98)), A.cy (f (by - ry * 0.2)), A.rx "0.08", A.ry "0.045", A.fill body ] []
                    , ellipse [ A.cx (f (cx + rx * 0.98)), A.cy (f (by - ry * 0.2)), A.rx "0.08", A.ry "0.045", A.fill body ] []
                    ]

                "fish" ->
                    -- A frilly fin on top, a tail fanning out behind and
                    -- two little side fins.
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.16) ++ " " ++ f (top + 0.1) ++ " q0.04 -0.2 0.16 -0.18 q0.1 -0.04 0.16 0.18 z"), A.fill "#ffb347" ] []
                    , Svg.path [ A.d ("M" ++ f (cx + rx * 0.6) ++ " " ++ f (by - 0.02) ++ " l0.26 -0.2 q-0.06 0.22 0 0.42 z"), A.fill "#ffb347" ] []
                    , ellipse [ A.cx (f (cx - rx * 0.95)), A.cy (f (by + ry * 0.3)), A.rx "0.09", A.ry (f (0.05 * squash)), A.fill "#ffb347", A.transform ("rotate(25 " ++ f (cx - rx * 0.95) ++ " " ++ f (by + ry * 0.3) ++ ")") ] []
                    , ellipse [ A.cx (f (cx + rx * 0.95)), A.cy (f (by + ry * 0.3)), A.rx "0.09", A.ry (f (0.05 * squash)), A.fill "#ffb347", A.transform ("rotate(-25 " ++ f (cx + rx * 0.95) ++ " " ++ f (by + ry * 0.3) ++ ")") ] []
                    ]

                "dolphin" ->
                    -- A curved dorsal fin on top and two little flippers.
                    [ Svg.path [ A.d ("M" ++ f (cx - 0.12) ++ " " ++ f (top + 0.08) ++ " Q" ++ f (cx - 0.02) ++ " " ++ f (top - 0.08) ++ " " ++ f (cx + 0.12) ++ " " ++ f (top - 0.2) ++ " Q" ++ f (cx + 0.08) ++ " " ++ f (top - 0.02) ++ " " ++ f (cx + 0.14) ++ " " ++ f (top + 0.08) ++ " Z"), A.fill shade ] []
                    , ellipse [ A.cx (f (cx - rx * 0.95)), A.cy (f (by + ry * 0.35)), A.rx "0.1", A.ry (f (0.05 * squash)), A.fill shade, A.transform ("rotate(30 " ++ f (cx - rx * 0.95) ++ " " ++ f (by + ry * 0.35) ++ ")") ] []
                    , ellipse [ A.cx (f (cx + rx * 0.95)), A.cy (f (by + ry * 0.35)), A.rx "0.1", A.ry (f (0.05 * squash)), A.fill shade, A.transform ("rotate(-30 " ++ f (cx + rx * 0.95) ++ " " ++ f (by + ry * 0.35) ++ ")") ] []
                    ]

                "astronaut" ->
                    -- A little antenna on the helmet.
                    [ rect [ A.x (f (cx + 0.2)), A.y (f (top - 0.08)), A.width "0.03", A.height "0.16", A.fill "#9aa1ae" ] []
                    , circle [ A.cx (f (cx + 0.215)), A.cy (f (top - 0.1)), A.r "0.04", A.fill "#ff7a59" ] []
                    ]

                "hotsauce" ->
                    -- The neck and a green screw cap.
                    [ rect [ A.x (f (cx - 0.1)), A.y (f (top - 0.1)), A.width "0.2", A.height "0.18", A.rx "0.04", A.fill body ] []
                    , rect [ A.x (f (cx - 0.13)), A.y (f (top - 0.21)), A.width "0.26", A.height "0.13", A.rx "0.04", A.fill "#2f9e57" ] []
                    , rect [ A.x (f (cx - 0.13)), A.y (f (top - 0.21)), A.width "0.26", A.height "0.045", A.rx "0.03", A.fill "#4fc277" ] []
                    ]

                "robot" ->
                    [ rect [ A.x (f (cx - 0.012)), A.y (f (top - 0.12)), A.width "0.024", A.height "0.16", A.fill "#7b8799" ] []
                    , circle [ A.cx (f cx), A.cy (f (top - 0.13)), A.r "0.045", A.fill "#ff5c5c" ] []
                    ]

                _ ->
                    []

        feetColor =
            case p.skin of
                "duck" ->
                    "#f39a2b"

                "penguin" ->
                    "#ffa53a"

                "panda" ->
                    "#2b2433"

                "parrot" ->
                    "#8d8a94"

                "ninja" ->
                    "#1b1e28"

                "pirate" ->
                    "#3b2a20"

                "ev" ->
                    "#232836"

                _ ->
                    shade

        torso =
            if p.skin == "ev" then
                -- Sizzle Sue, a sleek white electric crossover, nose on: a glass-topped
                -- cabin over a low, smooth body with slim headlights and
                -- no grille.
                let
                    cabin inset c =
                        Svg.path
                            [ A.d
                                ("M" ++ f (cx - rx * 0.88 + inset) ++ " " ++ f (by + 0.02)
                                    ++ " L" ++ f (cx - rx * 0.62 + inset) ++ " " ++ f (by - ry * 1.02 + inset)
                                    ++ " Q" ++ f cx ++ " " ++ f (by - ry * 1.18 + inset) ++ " " ++ f (cx + rx * 0.62 - inset) ++ " " ++ f (by - ry * 1.02 + inset)
                                    ++ " L" ++ f (cx + rx * 0.88 - inset) ++ " " ++ f (by + 0.02)
                                    ++ " Z"
                                )
                            , A.fill c
                            , A.strokeLinejoin "round"
                            ]
                            []
                in
                [ cabin 0 body
                , cabin 0.045 "#232836"
                , Svg.path [ A.d ("M" ++ f (cx - rx * 0.4) ++ " " ++ f (by - ry * 0.9) ++ " q0.08 -0.05 0.2 -0.05"), A.stroke "rgba(255,255,255,0.4)", A.strokeWidth "0.03", A.fill "none", A.strokeLinecap "round" ] []
                , rect [ A.x (f (cx - rx * 1.06)), A.y (f (by - 0.02 + 0.03)), A.width (f (rx * 2.12)), A.height (f (ry * 1.0)), A.rx "0.15", A.fill shade ] []
                , rect [ A.x (f (cx - rx * 1.06)), A.y (f (by - 0.02)), A.width (f (rx * 2.12)), A.height (f (ry * 0.96)), A.rx "0.15", A.fill body ] []
                , rect [ A.x (f (cx - rx * 0.95)), A.y (f (by + 0.03)), A.width "0.2", A.height "0.045", A.rx "0.022", A.fill "#fff6e0" ] []
                , rect [ A.x (f (cx + rx * 0.95 - 0.2)), A.y (f (by + 0.03)), A.width "0.2", A.height "0.045", A.rx "0.022", A.fill "#fff6e0" ] []
                , rect [ A.x (f (cx - 0.15)), A.y (f (by + ry * 0.66)), A.width "0.3", A.height "0.05", A.rx "0.025", A.fill "#4a505c" ] []
                ]

            else if p.skin == "hotsauce" then
                -- A chunky bottle: rounded body, a shine down one side.
                [ rect [ A.x (f (cx - rx * 0.86)), A.y (f (by - ry * 1.02 + 0.03)), A.width (f (rx * 1.72)), A.height (f (ry * 2.02)), A.rx "0.13", A.fill shade ] []
                , rect [ A.x (f (cx - rx * 0.86)), A.y (f (by - ry * 1.02)), A.width (f (rx * 1.72)), A.height (f (ry * 1.98)), A.rx "0.13", A.fill body ] []
                , rect [ A.x (f (cx - rx * 0.7)), A.y (f (by - ry * 0.85)), A.width "0.05", A.height (f (ry * 1.5)), A.rx "0.025", A.fill "rgba(255,255,255,0.35)" ] []
                ]

            else if p.skin == "robot" then
                [ rect [ A.x (f (cx - rx)), A.y (f (by - ry + 0.03)), A.width (f (rx * 2)), A.height (f (ry * 2)), A.rx "0.1", A.fill shade ] []
                , rect [ A.x (f (cx - rx)), A.y (f (by - ry)), A.width (f (rx * 2)), A.height (f (ry * 1.9)), A.rx "0.1", A.fill body ] []
                , rect [ A.x (f (cx - rx + 0.06)), A.y (f (by - ry + 0.04)), A.width "0.14", A.height "0.04", A.rx "0.02", A.fill "rgba(255,255,255,0.5)" ] []
                ]

            else
                [ ellipse [ A.cx (f cx), A.cy (f (by + 0.03)), A.rx (f rx), A.ry (f ry), A.fill shade ] []
                , ellipse [ A.cx (f cx), A.cy (f by), A.rx (f rx), A.ry (f (ry * 0.94)), A.fill body ] []
                , ellipse [ A.cx (f (cx - 0.1)), A.cy (f (by - ry * 0.55)), A.rx "0.09", A.ry (f (0.05 * squash)), A.fill "rgba(255,255,255,0.45)" ] []
                ]

        -- In a party, every hopper wears its player's colour.
        collar =
            if p.collar && p.skin /= "pip" then
                let
                    ( c, _ ) =
                        colorOf p.color
                in
                [ Svg.path [ A.d ("M" ++ f (cx - rx * 0.92) ++ " " ++ f (by + ry * 0.35) ++ " Q" ++ f cx ++ " " ++ f (by + ry * 0.95) ++ " " ++ f (cx + rx * 0.92) ++ " " ++ f (by + ry * 0.35)), A.stroke c, A.strokeWidth "0.07", A.fill "none", A.strokeLinecap "round" ] [] ]

            else
                []

        ( tagColor, _ ) =
            colorOf p.color

        tag =
            case p.name of
                Just n ->
                    [ Svg.text_ [ A.x (f cx), A.y (f (by - 0.55)), A.textAnchor "middle", A.class "tag", A.fill tagColor ] [ Svg.text n ] ]

                Nothing ->
                    []

        bubble =
            case p.emote of
                Just ( e, age ) ->
                    [ Svg.text_ [ A.x (f cx), A.y (f (by - 1.15 - age * 0.35)), A.textAnchor "middle", A.class "emote", A.opacity (f (clamp 0 1 (2 - age))) ] [ Svg.text e ] ]

                Nothing ->
                    []
    in
    if hidden then
        g [] (tag ++ bubble)

    else
        g []
            [ g [ A.opacity (f fade), A.transform ("translate(" ++ f cx ++ " " ++ f gy ++ ") scale(1.25) translate(" ++ f -cx ++ " " ++ f -gy ++ ")") ]
                ([ ellipse [ A.cx (f cx), A.cy (f (gy + 0.02)), A.rx (f (0.3 - z * 0.15)), A.ry (f (0.11 - z * 0.05)), A.fill "rgba(0,0,0,0.22)" ] []
                 , ellipse [ A.cx (f (cx - 0.15)), A.cy (f (gy - z * 0.6)), A.rx "0.1", A.ry "0.06", A.fill feetColor ] []
                 , ellipse [ A.cx (f (cx + 0.15)), A.cy (f (gy - z * 0.6)), A.rx "0.1", A.ry "0.06", A.fill feetColor ] []
                 ]
                    ++ ears
                    ++ torso
                    ++ markings
                    ++ collar
                    ++ face
                    ++ tag
                )
            , g [] bubble
            ]


skinColors : Pip -> ( String, String )
skinColors p =
    case p.skin of
        "frog" ->
            ( "#7ccf52", "#5aa83a" )

        "duck" ->
            ( "#fdfdfb", "#d9dde5" )

        "robot" ->
            ( "#c3cedd", "#95a3b8" )

        "cat" ->
            ( "#f5a35a", "#d9823a" )

        "bunny" ->
            ( "#f6f2ec", "#dcd3c7" )

        "pig" ->
            ( "#ffb8c6", "#f08ca0" )

        "panda" ->
            ( "#fbfbf8", "#d9d9d2" )

        "penguin" ->
            ( "#3d4458", "#2a2f3f" )

        "fox" ->
            ( "#f2843a", "#cf6526" )

        "giraffe" ->
            ( "#ffd36b", "#e6b04a" )

        "dragon" ->
            ( "#5cc8a0", "#3fa583" )

        "lion" ->
            ( "#f6c25b", "#d99f3e" )

        "ninja" ->
            ( "#353b4f", "#23283a" )

        "dog" ->
            ( "#e6b27c", "#c48f58" )

        "unicorn" ->
            ( "#fff7fc", "#ead7ee" )

        "parrot" ->
            ( "#ef4b3c", "#c83a2e" )

        "peppermint" ->
            ( "#fffafa", "#e6dcdc" )

        "hotsauce" ->
            ( "#e23b2e", "#b52a20" )

        "dolphin" ->
            ( "#7cc3e8", "#5aa6d0" )

        "ev" ->
            ( "#f7f8fa", "#cfd4dc" )

        "fish" ->
            ( "#ff8c3a", "#e06d22" )

        "lava" ->
            ( "#ff6a1f", "#d94a12" )

        "squid" ->
            ( "#f6a0c8", "#dc7fab" )

        "pirate" ->
            ( "#f7cfa6", "#e3ad7e" )

        "tropical" ->
            ( "#ffd23f", "#e8b21f" )

        "whale" ->
            ( "#4f86d6", "#3a69b5" )

        "turtle" ->
            ( "#8fd17a", "#6cb25a" )

        "astronaut" ->
            ( "#f6f7fb", "#cfd5df" )

        _ ->
            colorOf p.color


{-| A hopper on its own, for the shop.
-}
skinPreview : String -> Int -> Svg msg
skinPreview skin color =
    Svg.svg [ A.viewBox "-0.1 -0.3 1.2 1.1", A.class "preview" ]
        [ pip { x = 0, y = 0, lift = 0, facing = 2, color = color, name = Nothing, dead = Nothing, skin = skin, collar = False, emote = Nothing } ]



-- FRAME


edges : Float -> Float -> Svg msg
edges top h =
    g []
        [ rect [ A.x "-40", A.y (f top), A.width "40", A.height (f h), A.fill "rgba(20,30,50,0.28)" ] []
        , rect [ A.x (f (toFloat World.cols)), A.y (f top), A.width "40", A.height (f h), A.fill "rgba(20,30,50,0.28)" ] []
        ]


{-| The race's finish line: a checkered strip across the far edge of the
goal row, with a flag at each side of the road.
-}
finish : Int -> Svg msg
finish gy =
    let
        y =
            toFloat -gy

        square i r =
            rect
                [ A.x (f (toFloat i * 0.25 - 1))
                , A.y (f (y + toFloat r * 0.12))
                , A.width "0.25"
                , A.height "0.12"
                , A.fill
                    (if modBy 2 (i + r) == 0 then
                        "#ffffff"

                     else
                        "#2b2433"
                    )
                ]
                []

        flag x =
            g []
                [ rect [ A.x (f x), A.y (f (y - 1.1)), A.width "0.07", A.height "1.3", A.fill "#e6e9ef" ] []
                , Svg.path [ A.d ("M" ++ f (x + 0.07) ++ " " ++ f (y - 1.1) ++ " l0.62 0.2 l-0.62 0.22 Z"), A.fill "#ff5a5a" ] []
                ]
    in
    g []
        (List.concatMap (\i -> [ square i 0, square i 1 ]) (List.range 0 ((World.cols + 2) * 4))
            ++ [ flag -0.6, flag (toFloat World.cols + 0.3) ]
        )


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



-- CANDY WORLD


{-| Pick from a list by a number, wrapping around.
-}
pickOf : Int -> List a -> a -> a
pickOf i xs d =
    List.drop (modBy (max 1 (List.length xs)) i) xs |> List.head |> Maybe.withDefault d


{-| A gumdrop sitting in the frosting.
-}
gumdrop : Float -> Float -> String -> Svg msg
gumdrop x y color =
    g []
        [ Svg.path [ A.d ("M" ++ f (x - 0.08) ++ " " ++ f (y + 0.04) ++ " q0 -0.15 0.08 -0.15 q0.08 0 0.08 0.15 z"), A.fill color ] []
        , circle [ A.cx (f (x - 0.025)), A.cy (f (y - 0.06)), A.r "0.012", A.fill "rgba(255,255,255,0.8)" ] []
        , circle [ A.cx (f (x + 0.02)), A.cy (f (y - 0.02)), A.r "0.01", A.fill "rgba(255,255,255,0.7)" ] []
        ]


{-| A round peppermint: white with red swirls.
-}
peppermint : Float -> Float -> Float -> Svg msg
peppermint x y r =
    g []
        (circle [ A.cx (f x), A.cy (f y), A.r (f r), A.fill "#ffffff", A.stroke "#f0c8cf", A.strokeWidth "0.01" ] []
            :: List.map
                (\k ->
                    Svg.path
                        [ A.d ("M" ++ f x ++ " " ++ f y ++ " l" ++ f (r * 0.95) ++ " " ++ f (r * -0.3) ++ " a" ++ f r ++ " " ++ f r ++ " 0 0 1 " ++ f (r * -0.25) ++ " " ++ f (r * 0.85) ++ " z")
                        , A.fill "#e8384f"
                        , A.transform ("rotate(" ++ String.fromInt (k * 90) ++ " " ++ f x ++ " " ++ f y ++ ")")
                        ]
                        []
                )
                (List.range 0 3)
        )


{-| A candy cane standing where a tree would be: striped, hooked one way
or the other, red, green or pink.
-}
candyCane : Float -> Float -> Int -> Svg msg
candyCane x y h =
    let
        stripe =
            pickOf (h // 5) [ "#e8384f", "#e8384f", "#3fae6a", "#ff6fa8" ] "#e8384f"

        hookRight =
            modBy 2 (h // 3) == 0

        tall =
            0.62 + toFloat (modBy 20 (h // 17)) / 100

        cx =
            x + 0.5 + (if hookRight then -0.1 else 0.1)

        base =
            y + 0.82

        top =
            base - tall

        s =
            if hookRight then
                1

            else
                -1

        path =
            "M" ++ f cx ++ " " ++ f base ++ " L" ++ f cx ++ " " ++ f top ++ " a0.16 0.16 0 0 " ++ (if hookRight then "1" else "0") ++ " " ++ f (s * 0.32) ++ " 0 l0 0.1"

        cane w color extra =
            Svg.path ([ A.d path, A.stroke color, A.strokeWidth w, A.fill "none", A.strokeLinecap "round" ] ++ extra) []
    in
    g [ A.class "candy-cane" ]
        [ ellipse [ A.cx (f (cx + s * 0.08)), A.cy (f (base + 0.02)), A.rx "0.26", A.ry "0.08", A.fill "rgba(60,120,90,0.2)" ] []
        , cane "0.2" "#d9dbe3" []
        , cane "0.16" "#ffffff" []
        , cane "0.16" stripe [ A.strokeDasharray "0.08 0.08" ]
        , Svg.path [ A.d ("M" ++ f (cx - 0.035) ++ " " ++ f (base - 0.06) ++ " L" ++ f (cx - 0.035) ++ " " ++ f (top + 0.02)), A.stroke "rgba(255,255,255,0.45)", A.strokeWidth "0.03", A.strokeLinecap "round" ] []
        , ellipse [ A.cx (f cx), A.cy (f base), A.rx "0.16", A.ry "0.05", A.fill "#ffffff" ] []
        ]


{-| A Swiss roll floating down a river of cake batter: chocolate outside,
a cream spiral on the cut end, and dollops of cream with cherries.
-}
swissRoll : Bool -> Float -> Float -> World.Mover -> Svg msg
swissRoll right x y m =
    let
        endX =
            if right then
                x + m.len - 0.2

            else
                x + 0.2

        dollops =
            List.range 0 (floor (m.len / 0.9) - 1)
                |> List.map
                    (\i ->
                        let
                            dx =
                                x + 0.55 + toFloat i * 0.9
                        in
                        g []
                            [ ellipse [ A.cx (f dx), A.cy (f (y + 0.18)), A.rx "0.13", A.ry "0.08", A.fill "#fffaf2" ] []
                            , ellipse [ A.cx (f dx), A.cy (f (y + 0.12)), A.rx "0.08", A.ry "0.06", A.fill "#fffaf2" ] []
                            , circle [ A.cx (f dx), A.cy (f (y + 0.05)), A.r "0.06", A.fill "#d91f3c" ] []
                            , circle [ A.cx (f (dx - 0.02)), A.cy (f (y + 0.035)), A.r "0.016", A.fill "rgba(255,255,255,0.7)" ] []
                            ]
                    )

        bark =
            List.range 0 (floor (m.len / 0.5) - 1)
                |> List.map (\i -> Svg.path [ A.d ("M" ++ f (x + 0.3 + toFloat i * 0.5) ++ " " ++ f (y + 0.3) ++ " q0.1 0.2 0 0.42"), A.stroke "#7a4a30", A.strokeWidth "0.035", A.fill "none", A.strokeLinecap "round" ] [])
    in
    g [ A.class "swiss-roll" ]
        ([ rect [ A.x (f x), A.y (f (y + 0.22)), A.width (f m.len), A.height "0.68", A.rx "0.3", A.fill "#4a2a1a" ] []
         , rect [ A.x (f x), A.y (f (y + 0.14)), A.width (f m.len), A.height "0.62", A.rx "0.3", A.fill "#6b3e26" ] []
         ]
            ++ bark
            ++ [ rect [ A.x (f (x + 0.25)), A.y (f (y + 0.2)), A.width (f (m.len - 0.5)), A.height "0.05", A.rx "0.025", A.fill "rgba(255,255,255,0.18)" ] []
               , ellipse [ A.cx (f endX), A.cy (f (y + 0.45)), A.rx "0.19", A.ry "0.3", A.fill "#f2cf94" ] []
               , Svg.path [ A.d ("M" ++ f endX ++ " " ++ f (y + 0.45) ++ " m0 -0.05 a0.05 0.07 0 1 1 -0.05 0.08 a0.1 0.14 0 1 1 0.12 -0.15 a0.14 0.22 0 1 1 -0.16 0.26"), A.stroke "#fffaf2", A.strokeWidth "0.045", A.fill "none", A.strokeLinecap "round" ] []
               ]
            ++ dollops
        )


{-| A popsicle train: every car a popsicle on its stick, lying on its side
in a different flavor, led by one dipped in chocolate with sprinkles.
-}
popsicleTrain : Float -> Float -> Float -> Svg msg
popsicleTrain x y dir =
    let
        carLen =
            3.9

        flavors =
            [ ( "#ff4d6d", "#d93655" ), ( "#ffa53d", "#e0862a" ), ( "#8fdc5a", "#6fbb3f" ), ( "#a77bf0", "#8659d1" ) ]

        one i =
            let
                cx =
                    x + toFloat i * 4

                lead =
                    (dir > 0 && i == 3) || (dir < 0 && i == 0)

                ( top, side ) =
                    if lead then
                        ( "#ffb3d1", "#e68fb3" )

                    else
                        pickOf i flavors ( "#ff4d6d", "#d93655" )

                bodyW =
                    3.3

                ( bodyX, stickX ) =
                    if dir > 0 then
                        ( cx + carLen - bodyW, cx - 0.05 )

                    else
                        ( cx, cx + bodyW - 0.1 )

                -- The chocolate dip on the lead car's front end.
                dipW =
                    1.1

                dipX =
                    if dir > 0 then
                        bodyX + bodyW - dipW

                    else
                        bodyX

                drips =
                    List.map
                        (\k ->
                            let
                                dx =
                                    bodyX + 0.5 + toFloat k * 0.95 + toFloat (modBy 3 (i + k)) * 0.12
                            in
                            Svg.path [ A.d ("M" ++ f (dx - 0.07) ++ " " ++ f (y + 0.78) ++ " q0.08 0.32 0.16 0 z"), A.fill side ] []
                        )
                        (List.range 0 2)
            in
            g []
                ([ rect [ A.x (f (cx + 0.05)), A.y (f (y + 0.3)), A.width (f carLen), A.height "0.68", A.rx "0.3", A.fill "rgba(0,0,0,0.18)" ] []
                 , rect [ A.x (f stickX), A.y (f (y + 0.24)), A.width "0.95", A.height "0.3", A.rx "0.15", A.fill "#c9a06a" ] []
                 , rect [ A.x (f stickX), A.y (f (y + 0.24)), A.width "0.95", A.height "0.22", A.rx "0.11", A.fill "#ecc98f" ] []
                 , rect [ A.x (f bodyX), A.y (f (y - 0.18)), A.width (f bodyW), A.height "1.02", A.rx "0.48", A.fill side ] []
                 , rect [ A.x (f bodyX), A.y (f (y - 0.18)), A.width (f bodyW), A.height "0.86", A.rx "0.43", A.fill top ] []
                 ]
                    ++ drips
                    ++ [ rect [ A.x (f (bodyX + 0.35)), A.y (f (y - 0.06)), A.width (f (bodyW - 0.7)), A.height "0.1", A.rx "0.05", A.fill "rgba(255,255,255,0.45)" ] [] ]
                    ++ (if lead then
                            [ rect [ A.x (f dipX), A.y (f (y - 0.18)), A.width (f dipW), A.height "1.02", A.rx "0.48", A.fill "#4a2a1a" ] []
                            , rect [ A.x (f dipX), A.y (f (y - 0.18)), A.width (f dipW), A.height "0.86", A.rx "0.43", A.fill "#6b3e26" ] []
                            , Svg.path
                                [ A.d
                                    (if dir > 0 then
                                        "M" ++ f (dipX + 0.12) ++ " " ++ f (y - 0.04) ++ " q-0.12 0.2 0 0.36 q-0.14 0.2 0 0.38"

                                     else
                                        "M" ++ f (dipX + dipW - 0.12) ++ " " ++ f (y - 0.04) ++ " q0.12 0.2 0 0.36 q0.14 0.2 0 0.38"
                                    )
                                , A.stroke "#6b3e26"
                                , A.strokeWidth "0.16"
                                , A.fill "none"
                                , A.strokeLinecap "round"
                                ]
                                []
                            ]
                                ++ List.map
                                    (\k ->
                                        rect
                                            [ A.x (f (dipX + 0.25 + toFloat (modBy 5 k) * 0.16)), A.y (f (y - 0.02 + toFloat (k // 5) * 0.22 + toFloat (modBy 2 k) * 0.08)), A.width "0.09", A.height "0.03", A.rx "0.015"
                                            , A.fill (pickOf k [ "#ff6fa8", "#ffd23f", "#4fc3f7", "#7ed957", "#ffffff" ] "#ffffff")
                                            , A.transform ("rotate(" ++ String.fromInt (modBy 180 (k * 47)) ++ " " ++ f (dipX + 0.3 + toFloat (modBy 5 k) * 0.16) ++ " " ++ f (y + toFloat (k // 5) * 0.22) ++ ")")
                                            ]
                                            []
                                    )
                                    (List.range 0 11)

                        else
                            []
                       )
                )
    in
    g [ A.class "popsicle-train" ] (List.map one (List.range 0 3))


{-| A cupcake on wheels: a pleated wrapper, a swirl of frosting and a
cherry on top.
-}
cupcakeCar : Float -> Float -> Float -> Float -> List (Svg msg)
cupcakeCar at x y len =
    let
        k =
            round (at * 7)

        ( wrap, wrapDark ) =
            pickOf k [ ( "#4fc3f7", "#3aa5d8" ), ( "#ffd23f", "#e6b81f" ), ( "#b28bff", "#9370e6" ) ] ( "#4fc3f7", "#3aa5d8" )

        ( icing, icingDark ) =
            pickOf (k // 3) [ ( "#ff9cc8", "#e67aa8" ), ( "#fffaf2", "#e6ddd0" ), ( "#8a5a3b", "#6b442c" ) ] ( "#ff9cc8", "#e67aa8" )

        cx =
            x + len / 2
    in
    [ Svg.path [ A.d ("M" ++ f (x + 0.08) ++ " " ++ f (y + 0.36) ++ " h" ++ f (len - 0.16) ++ " l-0.12 0.46 h" ++ f (-(len - 0.4)) ++ " z"), A.fill wrap ] []
    , g [] (List.map (\i -> rect [ A.x (f (x + 0.22 + toFloat i * 0.2)), A.y (f (y + 0.38)), A.width "0.05", A.height "0.42", A.fill wrapDark ] []) (List.range 0 (floor ((len - 0.4) / 0.2))))
    , ellipse [ A.cx (f cx), A.cy (f (y + 0.34)), A.rx (f (len / 2)), A.ry "0.16", A.fill icingDark ] []
    , ellipse [ A.cx (f cx), A.cy (f (y + 0.3)), A.rx (f (len / 2 - 0.02)), A.ry "0.15", A.fill icing ] []
    , ellipse [ A.cx (f cx), A.cy (f (y + 0.16)), A.rx (f (len / 2 - 0.16)), A.ry "0.14", A.fill icing ] []
    , ellipse [ A.cx (f cx), A.cy (f (y + 0.03)), A.rx "0.22", A.ry "0.12", A.fill icing ] []
    , ellipse [ A.cx (f (cx - 0.12)), A.cy (f (y + 0.14)), A.rx "0.1", A.ry "0.035", A.fill "rgba(255,255,255,0.5)" ] []
    , circle [ A.cx (f cx), A.cy (f (y - 0.1)), A.r "0.09", A.fill "#d91f3c" ] []
    , circle [ A.cx (f (cx - 0.03)), A.cy (f (y - 0.13)), A.r "0.025", A.fill "rgba(255,255,255,0.7)" ] []
    , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f (y - 0.18) ++ " q0.04 -0.1 0.12 -0.12"), A.stroke "#4f9e3a", A.strokeWidth "0.025", A.fill "none" ] []
    ]


{-| A donut standing up on wheels: glazed, sprinkled, and the hole is the
window.
-}
donutCar : Float -> Float -> Float -> Float -> List (Svg msg)
donutCar at x y len =
    let
        k =
            round (at * 7)

        glaze =
            pickOf k [ "#ff9cc8", "#8a5a3b", "#fffaf2", "#b8a6ff" ] "#ff9cc8"

        cx =
            x + len / 2

        cy =
            y + 0.4

        sprinkle i =
            let
                a =
                    toFloat i * 0.9 + 0.3

                sx =
                    cx + cos a * 0.28

                sy =
                    cy - abs (sin a) * 0.28
            in
            rect
                [ A.x (f sx), A.y (f sy), A.width "0.08", A.height "0.025", A.rx "0.012"
                , A.fill (pickOf i [ "#ffd23f", "#4fc3f7", "#7ed957", "#ff6fa8", "#ffffff" ] "#ffffff")
                , A.transform ("rotate(" ++ String.fromInt (i * 53) ++ " " ++ f sx ++ " " ++ f sy ++ ")")
                ]
                []
    in
    [ circle [ A.cx (f cx), A.cy (f (cy + 0.03)), A.r "0.43", A.fill "#c98a4a" ] []
    , circle [ A.cx (f cx), A.cy (f cy), A.r "0.42", A.fill "#e8b273" ] []
    , Svg.path [ A.d ("M" ++ f (cx - 0.4) ++ " " ++ f (cy + 0.02) ++ " a0.4 0.4 0 0 1 0.8 0 q-0.08 0.12 -0.14 0 q-0.08 0.16 -0.16 0.02 q-0.1 0.12 -0.18 -0.02 q-0.08 0.14 -0.16 0 q-0.08 0.1 -0.16 0 z"), A.fill glaze ] []
    , g [] (List.map sprinkle (List.range 0 6))
    , circle [ A.cx (f cx), A.cy (f cy), A.r "0.13", A.fill "#c98a4a" ] []
    , circle [ A.cx (f cx), A.cy (f cy), A.r "0.11", A.fill "#cfe8ff" ] []
    , ellipse [ A.cx (f (cx - 0.2)), A.cy (f (cy - 0.24)), A.rx "0.08", A.ry "0.04", A.fill "rgba(255,255,255,0.5)", A.transform ("rotate(-35 " ++ f (cx - 0.2) ++ " " ++ f (cy - 0.24) ++ ")") ] []
    ]


{-| A macaron on wheels: two pastel shells with a cream filling.
-}
macaronCar : Float -> Float -> Float -> Float -> List (Svg msg)
macaronCar at x y len =
    let
        ( shell, dark ) =
            pickOf (round (at * 7)) [ ( "#9fe6c8", "#7cc9a8" ), ( "#ffb3d1", "#e68fb3" ), ( "#c9a6ff", "#a886e6" ), ( "#ffe08a", "#e6c266" ) ] ( "#9fe6c8", "#7cc9a8" )

        feet top =
            Svg.path [ A.d ("M" ++ f (x + 0.08) ++ " " ++ f top ++ String.concat (List.repeat (floor ((len - 0.16) / 0.1)) " q0.025 0.05 0.05 0 q0.025 -0.05 0.05 0")), A.stroke dark, A.strokeWidth "0.035", A.fill "none" ] []
    in
    [ rect [ A.x (f x), A.y (f (y + 0.5)), A.width (f len), A.height "0.3", A.rx "0.15", A.fill dark ] []
    , rect [ A.x (f x), A.y (f (y + 0.48)), A.width (f len), A.height "0.24", A.rx "0.12", A.fill shell ] []
    , feet (y + 0.5)
    , rect [ A.x (f (x + 0.06)), A.y (f (y + 0.36)), A.width (f (len - 0.12)), A.height "0.14", A.rx "0.07", A.fill "#fffaf2" ] []
    , rect [ A.x (f x), A.y (f (y + 0.04)), A.width (f len), A.height "0.34", A.rx "0.17", A.fill dark ] []
    , rect [ A.x (f x), A.y (f (y + 0.02)), A.width (f len), A.height "0.28", A.rx "0.14", A.fill shell ] []
    , feet (y + 0.34)
    , rect [ A.x (f (x + 0.2)), A.y (f (y + 0.08)), A.width (f (len - 0.6)), A.height "0.06", A.rx "0.03", A.fill "rgba(255,255,255,0.55)" ] []
    ]


{-| A truck carrying a whole layer cake, strawberries on top.
-}
cakeTruck : Bool -> Float -> Float -> Float -> List (Svg msg)
cakeTruck right x y len =
    let
        cabX =
            if right then
                x + len - 0.72

            else
                x

        bedX =
            if right then
                x

            else
                x + 0.78

        bedW =
            len - 0.78

        cakeLayer top hgt color =
            rect [ A.x (f (bedX + 0.08)), A.y (f top), A.width (f (bedW - 0.16)), A.height (f hgt), A.fill color ] []
    in
    [ rect [ A.x (f bedX), A.y (f (y + 0.6)), A.width (f bedW), A.height "0.2", A.rx "0.06", A.fill "#e6e1ec" ] []
    , rect [ A.x (f (bedX + 0.08)), A.y (f (y - 0.12)), A.width (f (bedW - 0.16)), A.height "0.76", A.rx "0.1", A.fill "#f2cf94" ] []
    , cakeLayer (y + 0.1) 0.07 "#fffaf2"
    , cakeLayer (y + 0.14) 0.05 "#ff8fb0"
    , cakeLayer (y + 0.36) 0.07 "#fffaf2"
    , cakeLayer (y + 0.4) 0.05 "#ff8fb0"
    , rect [ A.x (f (bedX + 0.06)), A.y (f (y - 0.18)), A.width (f (bedW - 0.12)), A.height "0.16", A.rx "0.08", A.fill "#ffffff" ] []
    , Svg.path [ A.d ("M" ++ f (bedX + 0.08) ++ " " ++ f (y - 0.04) ++ String.concat (List.repeat (floor ((bedW - 0.16) / 0.2)) " q0.05 0.12 0.1 0 q0.05 0.06 0.1 0")), A.stroke "#ffffff", A.strokeWidth "0.06", A.fill "none", A.strokeLinecap "round" ] []
    , g []
        (List.map
            (\i ->
                let
                    sx =
                        bedX + 0.3 + toFloat i * 0.36
                in
                g []
                    [ Svg.path [ A.d ("M" ++ f (sx - 0.09) ++ " " ++ f (y - 0.22) ++ " q0.09 0.24 0.18 0 q-0.09 -0.08 -0.18 0 z"), A.fill "#e8384f" ] []
                    , Svg.path [ A.d ("M" ++ f (sx - 0.07) ++ " " ++ f (y - 0.23) ++ " l0.07 0.03 l0.07 -0.03"), A.stroke "#4f9e3a", A.strokeWidth "0.03", A.fill "none" ] []
                    ]
            )
            (List.range 0 (floor ((bedW - 0.5) / 0.36)))
        )
    , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.72", A.rx "0.16", A.fill "#7cc9a8" ] []
    , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.56", A.rx "0.16", A.fill "#9fe6c8" ] []
    , rect [ A.x (f (if right then cabX + 0.42 else cabX + 0.1)), A.y (f (y + 0.13)), A.width "0.2", A.height "0.4", A.rx "0.06", A.fill "#cfe8ff" ] []
    ]



-- THE ANCIENT GRAVEYARD


stoneA : String
stoneA =
    "#e2ddd2"


stoneB : String
stoneB =
    "#aaa498"


moss : String
moss =
    "#7f9466"


{-| The Ancient Graveyard's scenery, where trees would be: weathered
statues (angels, an old king, urns on plinths), obelisks, broken columns,
mossy headstones, Celtic crosses and dark cypresses.
-}
graveyard : Float -> Float -> Int -> Svg msg
graveyard x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.82

        shadow =
            ellipse [ A.cx (f (cx + 0.05)), A.cy (f (y + 0.8)), A.rx "0.38", A.ry "0.13", A.fill "rgba(40,50,40,0.22)" ] []

        plinth w hgt =
            [ rect [ A.x (f (cx - w / 2)), A.y (f (base - hgt)), A.width (f w), A.height (f hgt), A.rx "0.03", A.fill stoneB ] []
            , rect [ A.x (f (cx - w / 2 - 0.03)), A.y (f (base - hgt)), A.width (f (w + 0.06)), A.height "0.06", A.rx "0.02", A.fill stoneA ] []
            ]

        mossAt mx my rx =
            ellipse [ A.cx (f mx), A.cy (f my), A.rx (f rx), A.ry (f (rx * 0.45)), A.fill moss ] []

        -- Everything here stands a little larger than life.
        big =
            A.transform ("translate(" ++ f cx ++ " " ++ f base ++ ") scale(1.25) translate(" ++ f -cx ++ " " ++ f -base ++ ")")
    in
    g [ big ] [ graveyardPiece cx base h shadow plinth mossAt ]


graveyardPiece : Float -> Float -> Int -> Svg msg -> (Float -> Float -> List (Svg msg)) -> (Float -> Float -> Float -> Svg msg) -> Svg msg
graveyardPiece cx base h shadow plinth mossAt =
    case modBy 8 h of
        0 ->
            -- An angel with folded wings on a plinth.
            g [ A.class "statue" ]
                ([ shadow ]
                    ++ plinth 0.44 0.22
                    ++ [ ellipse [ A.cx (f (cx - 0.14)), A.cy (f (base - 0.55)), A.rx "0.13", A.ry "0.26", A.fill stoneB, A.transform ("rotate(-14 " ++ f (cx - 0.14) ++ " " ++ f (base - 0.55) ++ ")") ] []
                       , ellipse [ A.cx (f (cx + 0.14)), A.cy (f (base - 0.55)), A.rx "0.13", A.ry "0.26", A.fill stoneB, A.transform ("rotate(14 " ++ f (cx + 0.14) ++ " " ++ f (base - 0.55) ++ ")") ] []
                       , Svg.path [ A.d ("M" ++ f (cx - 0.16) ++ " " ++ f (base - 0.22) ++ " L" ++ f (cx - 0.08) ++ " " ++ f (base - 0.68) ++ " L" ++ f (cx + 0.08) ++ " " ++ f (base - 0.68) ++ " L" ++ f (cx + 0.16) ++ " " ++ f (base - 0.22) ++ " Z"), A.fill stoneA ] []
                       , Svg.path [ A.d ("M" ++ f (cx - 0.02) ++ " " ++ f (base - 0.6) ++ " L" ++ f (cx - 0.05) ++ " " ++ f (base - 0.26) ++ " M" ++ f (cx + 0.06) ++ " " ++ f (base - 0.6) ++ " L" ++ f (cx + 0.08) ++ " " ++ f (base - 0.26)), A.stroke stoneB, A.strokeWidth "0.02" ] []
                       , circle [ A.cx (f cx), A.cy (f (base - 0.78)), A.r "0.1", A.fill stoneA ] []
                       , ellipse [ A.cx (f cx), A.cy (f (base - 0.9)), A.rx "0.1", A.ry "0.025", A.fill "none", A.stroke stoneB, A.strokeWidth "0.025" ] []
                       , mossAt (cx - 0.12) (base - 0.22) 0.08
                       ]
                )

        1 ->
            -- An old king's bust on a column, crown and all.
            g [ A.class "statue" ]
                ([ shadow ]
                    ++ plinth 0.34 0.46
                    ++ [ Svg.path [ A.d ("M" ++ f (cx - 0.18) ++ " " ++ f (base - 0.46) ++ " q0 -0.16 0.18 -0.18 q0.18 0.02 0.18 0.18 z"), A.fill stoneA ] []
                       , circle [ A.cx (f cx), A.cy (f (base - 0.72)), A.r "0.12", A.fill stoneA ] []
                       , Svg.path [ A.d ("M" ++ f (cx - 0.12) ++ " " ++ f (base - 0.8) ++ " l0 -0.12 l0.06 0.06 l0.06 -0.08 l0.06 0.08 l0.06 -0.06 l0 0.12 z"), A.fill stoneB ] []
                       , Svg.path [ A.d ("M" ++ f (cx - 0.06) ++ " " ++ f (base - 0.64) ++ " q0.06 0.08 0.12 0"), A.stroke stoneB, A.strokeWidth "0.02", A.fill "none" ] []
                       , mossAt (cx + 0.1) (base - 0.46) 0.07
                       , rect [ A.x (f (cx - 0.08)), A.y (f (base - 0.36)), A.width "0.16", A.height "0.03", A.fill "#8a857a" ] []
                       ]
                )

        2 ->
            -- An obelisk.
            g [ A.class "statue" ]
                ([ shadow ]
                    ++ plinth 0.4 0.14
                    ++ [ Svg.polygon [ A.points (f (cx - 0.13) ++ "," ++ f (base - 0.14) ++ " " ++ f (cx - 0.08) ++ "," ++ f (base - 0.95) ++ " " ++ f cx ++ "," ++ f (base - 1.08) ++ " " ++ f (cx + 0.08) ++ "," ++ f (base - 0.95) ++ " " ++ f (cx + 0.13) ++ "," ++ f (base - 0.14)), A.fill stoneA ] []
                       , Svg.polygon [ A.points (f cx ++ "," ++ f (base - 1.08) ++ " " ++ f (cx + 0.08) ++ "," ++ f (base - 0.95) ++ " " ++ f (cx + 0.13) ++ "," ++ f (base - 0.14) ++ " " ++ f (cx + 0.03) ++ "," ++ f (base - 0.14)), A.fill stoneB ] []
                       , mossAt (cx - 0.08) (base - 0.2) 0.07
                       ]
                )

        3 ->
            -- A broken column, its top fallen beside it.
            g [ A.class "statue" ]
                ([ shadow ]
                    ++ plinth 0.36 0.1
                    ++ [ Svg.path [ A.d ("M" ++ f (cx - 0.12) ++ " " ++ f (base - 0.1) ++ " L" ++ f (cx - 0.12) ++ " " ++ f (base - 0.7) ++ " l0.06 0.05 l0.05 -0.09 l0.06 0.07 l0.07 -0.04 L" ++ f (cx + 0.12) ++ " " ++ f (base - 0.1) ++ " Z"), A.fill stoneA ] []
                       , rect [ A.x (f (cx - 0.05)), A.y (f (base - 0.62)), A.width "0.03", A.height "0.5", A.fill stoneB ] []
                       , rect [ A.x (f (cx + 0.04)), A.y (f (base - 0.62)), A.width "0.03", A.height "0.5", A.fill stoneB ] []
                       , rect [ A.x (f (cx + 0.12)), A.y (f (base - 0.12)), A.width "0.3", A.height "0.14", A.rx "0.05", A.fill stoneB, A.transform ("rotate(8 " ++ f (cx + 0.2) ++ " " ++ f base ++ ")") ] []
                       , mossAt (cx + 0.02) (base - 0.12) 0.1
                       ]
                )

        4 ->
            -- A stone urn on a plinth.
            g [ A.class "statue" ]
                ([ shadow ]
                    ++ plinth 0.36 0.36
                    ++ [ Svg.path [ A.d ("M" ++ f (cx - 0.06) ++ " " ++ f (base - 0.36) ++ " l-0.04 -0.06 q-0.14 -0.04 -0.12 -0.2 q0.02 -0.12 0.14 -0.14 l-0.04 -0.06 h0.24 l-0.04 0.06 q0.12 0.02 0.14 0.14 q0.02 0.16 -0.12 0.2 l-0.04 0.06 z"), A.fill stoneA ] []
                       , Svg.path [ A.d ("M" ++ f (cx + 0.1) ++ " " ++ f (base - 0.6) ++ " q0.12 0.02 0.12 0.14"), A.stroke stoneB, A.strokeWidth "0.03", A.fill "none" ] []
                       , mossAt (cx - 0.1) (base - 0.36) 0.08
                       ]
                )

        5 ->
            -- A Celtic cross.
            g [ A.class "gravestone" ]
                [ shadow
                , rect [ A.x (f (cx - 0.06)), A.y (f (base - 0.86)), A.width "0.12", A.height "0.86", A.fill stoneA ] []
                , rect [ A.x (f (cx - 0.24)), A.y (f (base - 0.66)), A.width "0.48", A.height "0.11", A.fill stoneA ] []
                , circle [ A.cx (f cx), A.cy (f (base - 0.61)), A.r "0.15", A.fill "none", A.stroke stoneA, A.strokeWidth "0.05" ] []
                , rect [ A.x (f (cx + 0.02)), A.y (f (base - 0.86)), A.width "0.04", A.height "0.86", A.fill stoneB ] []
                , rect [ A.x (f (cx - 0.12)), A.y (f (base - 0.1)), A.width "0.24", A.height "0.1", A.fill stoneB ] []
                , mossAt (cx - 0.04) (base - 0.08) 0.1
                ]

        6 ->
            -- A tall, dark cypress.
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.04)), A.y (f (base - 0.16)), A.width "0.08", A.height "0.16", A.fill "#5a4a3a" ] []
                , ellipse [ A.cx (f cx), A.cy (f (base - 0.62)), A.rx "0.2", A.ry "0.54", A.fill "#2f4a36" ] []
                , ellipse [ A.cx (f (cx - 0.05)), A.cy (f (base - 0.68)), A.rx "0.1", A.ry "0.42", A.fill "#3c5c43" ] []
                ]

        _ ->
            -- Mossy headstones, leaning this way and that.
            let
                tilt =
                    toFloat (modBy 13 (h // 8)) - 6

                stone sx w hgt =
                    g [ A.transform ("rotate(" ++ f tilt ++ " " ++ f sx ++ " " ++ f base ++ ")") ]
                        [ Svg.path [ A.d ("M" ++ f (sx - w / 2) ++ " " ++ f base ++ " L" ++ f (sx - w / 2) ++ " " ++ f (base - hgt + w / 2) ++ " A" ++ f (w / 2) ++ " " ++ f (w / 2) ++ " 0 0 1 " ++ f (sx + w / 2) ++ " " ++ f (base - hgt + w / 2) ++ " L" ++ f (sx + w / 2) ++ " " ++ f base ++ " Z"), A.fill stoneA ] []
                        , Svg.path [ A.d ("M" ++ f (sx + w / 2 - 0.06) ++ " " ++ f base ++ " L" ++ f (sx + w / 2 - 0.06) ++ " " ++ f (base - hgt + w / 2) ++ " A" ++ f (w / 2) ++ " " ++ f (w / 2) ++ " 0 0 1 " ++ f (sx + w / 2) ++ " " ++ f (base - hgt + w / 2) ++ " L" ++ f (sx + w / 2) ++ " " ++ f base ++ " Z"), A.fill stoneB ] []
                        , rect [ A.x (f (sx - w / 4)), A.y (f (base - hgt + w / 2)), A.width (f (w / 2)), A.height "0.03", A.fill stoneB ] []
                        , rect [ A.x (f (sx - w / 5)), A.y (f (base - hgt + w / 2 + 0.08)), A.width (f (w / 2.5)), A.height "0.025", A.fill stoneB ] []
                        , mossAt (sx - w / 4) (base - hgt + w / 2 - 0.02) (w / 4)
                        ]
            in
            g [ A.class "gravestone" ]
                ([ shadow, stone (cx - 0.02) 0.42 0.62 ]
                    ++ (if modBy 2 (h // 3) == 0 then
                            [ stone (cx + 0.27) 0.22 0.34 ]

                        else
                            []
                       )
                    ++ [ ellipse [ A.cx (f cx), A.cy (f base), A.rx "0.32", A.ry "0.05", A.fill "#6f8a4e" ] [] ]
                )


{-| An old log in the graveyard's moat: moss on top and a trail of ivy.
-}
mossyLog : Float -> Float -> World.Mover -> Svg msg
mossyLog x y m =
    g []
        (log x y m
            :: rect [ A.x (f (x + 0.15)), A.y (f (y + 0.14)), A.width (f (m.len - 0.5)), A.height "0.12", A.rx "0.06", A.fill moss ] []
            :: List.map
                (\i ->
                    let
                        lx =
                            x + 0.3 + toFloat i * 0.45
                    in
                    ellipse [ A.cx (f lx), A.cy (f (y + 0.3 + toFloat (modBy 2 i) * 0.12)), A.rx "0.07", A.ry "0.045", A.fill "#5f7a48", A.transform ("rotate(" ++ String.fromInt (modBy 2 i * 60 - 30) ++ " " ++ f lx ++ " " ++ f (y + 0.3) ++ ")") ] []
                )
                (List.range 0 (floor ((m.len - 0.6) / 0.45)))
        )


{-| An old black carriage with brass lamps and big spoked wheels.
-}
carriage : Bool -> Float -> Float -> Float -> List (Svg msg)
carriage right x y len =
    let
        wheel wx r =
            g []
                [ circle [ A.cx (f wx), A.cy (f (y + 0.7)), A.r (f r), A.fill "none", A.stroke "#3a2f28", A.strokeWidth "0.05" ] []
                , Svg.path [ A.d ("M" ++ f (wx - r) ++ " " ++ f (y + 0.7) ++ " h" ++ f (2 * r) ++ " M" ++ f wx ++ " " ++ f (y + 0.7 - r) ++ " v" ++ f (2 * r)), A.stroke "#3a2f28", A.strokeWidth "0.025" ] []
                ]

        lampX =
            if right then
                x + len - 0.12

            else
                x + 0.12
    in
    [ Svg.path [ A.d ("M" ++ f (x + 0.12) ++ " " ++ f (y + 0.56) ++ " L" ++ f (x + 0.06) ++ " " ++ f (y + 0.12) ++ " Q" ++ f (x + len / 2) ++ " " ++ f (y - 0.08) ++ " " ++ f (x + len - 0.06) ++ " " ++ f (y + 0.12) ++ " L" ++ f (x + len - 0.12) ++ " " ++ f (y + 0.56) ++ " Z"), A.fill "#2c2a33" ] []
    , rect [ A.x (f (x + len / 2 - 0.2)), A.y (f (y + 0.16)), A.width "0.4", A.height "0.24", A.rx "0.05", A.fill "#8fa3a8" ] []
    , rect [ A.x (f (x + 0.08)), A.y (f (y + 0.46)), A.width (f (len - 0.16)), A.height "0.05", A.fill "#b08d3e" ] []
    , rect [ A.x (f (lampX - 0.04)), A.y (f (y + 0.02)), A.width "0.08", A.height "0.12", A.rx "0.02", A.fill "#ffe08a" ] []
    , wheel (x + 0.3) 0.2
    , wheel (x + len - 0.3) 0.2
    ]


{-| A cart hauling a stone statue to its new spot.
-}
statueCart : Bool -> Float -> Float -> Float -> List (Svg msg)
statueCart right x y len =
    let
        cabX =
            if right then
                x + len - 0.72

            else
                x

        bedX =
            if right then
                x

            else
                x + 0.78

        bedW =
            len - 0.78

        sx =
            bedX + bedW / 2
    in
    [ rect [ A.x (f bedX), A.y (f (y + 0.44)), A.width (f bedW), A.height "0.3", A.rx "0.05", A.fill "#6b5240" ] []
    , rect [ A.x (f bedX), A.y (f (y + 0.44)), A.width (f bedW), A.height "0.08", A.fill "#86684f" ] []
    , rect [ A.x (f (sx - 0.22)), A.y (f (y + 0.3)), A.width "0.44", A.height "0.14", A.rx "0.03", A.fill stoneB ] []
    , Svg.path [ A.d ("M" ++ f (sx - 0.14) ++ " " ++ f (y + 0.3) ++ " L" ++ f (sx - 0.07) ++ " " ++ f (y - 0.08) ++ " L" ++ f (sx + 0.07) ++ " " ++ f (y - 0.08) ++ " L" ++ f (sx + 0.14) ++ " " ++ f (y + 0.3) ++ " Z"), A.fill stoneA ] []
    , circle [ A.cx (f sx), A.cy (f (y - 0.17)), A.r "0.1", A.fill stoneA ] []
    , ellipse [ A.cx (f (sx - 0.15)), A.cy (f (y + 0.02)), A.rx "0.1", A.ry "0.2", A.fill stoneB, A.transform ("rotate(-14 " ++ f (sx - 0.15) ++ " " ++ f (y + 0.02) ++ ")") ] []
    , Svg.path [ A.d ("M" ++ f (sx - 0.3) ++ " " ++ f (y + 0.44) ++ " L" ++ f (sx - 0.05) ++ " " ++ f (y + 0.02) ++ " M" ++ f (sx + 0.3) ++ " " ++ f (y + 0.44) ++ " L" ++ f (sx + 0.05) ++ " " ++ f (y + 0.02)), A.stroke "#c9a86a", A.strokeWidth "0.03" ] []
    , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.72", A.rx "0.16", A.fill "#3d4a35" ] []
    , rect [ A.x (f cabX), A.y (f (y + 0.05)), A.width "0.72", A.height "0.56", A.rx "0.16", A.fill "#4f5f45" ] []
    , rect [ A.x (f (if right then cabX + 0.42 else cabX + 0.1)), A.y (f (y + 0.13)), A.width "0.2", A.height "0.4", A.rx "0.06", A.fill "#cfe8ff" ] []
    ]



-- THE CAMPGROUND


{-| The Campground's scenery: tents in all colors, campfires in a ring of
stones, and the odd pine.
-}
camp : Float -> Float -> Int -> Svg msg
camp x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.84

        shadow =
            ellipse [ A.cx (f (cx + 0.05)), A.cy (f (base - 0.02)), A.rx "0.42", A.ry "0.12", A.fill "rgba(40,60,20,0.22)" ] []
    in
    g [ A.transform ("translate(" ++ f cx ++ " " ++ f base ++ ") scale(1.2) translate(" ++ f -cx ++ " " ++ f -base ++ ")") ]
        [ campPiece cx base h shadow ]


campPiece : Float -> Float -> Int -> Svg msg -> Svg msg
campPiece cx base h shadow =
    case modBy 7 h of
        0 ->
            campfire cx base

        1 ->
            campfire cx base

        2 ->
            -- A tall pine.
            g []
                [ shadow
                , rect [ A.x (f (cx - 0.05)), A.y (f (base - 0.2)), A.width "0.1", A.height "0.2", A.fill "#6b4a2e" ] []
                , Svg.polygon [ A.points (f (cx - 0.36) ++ "," ++ f (base - 0.18) ++ " " ++ f cx ++ "," ++ f (base - 0.62) ++ " " ++ f (cx + 0.36) ++ "," ++ f (base - 0.18)), A.fill "#2f6b3f" ] []
                , Svg.polygon [ A.points (f (cx - 0.3) ++ "," ++ f (base - 0.44) ++ " " ++ f cx ++ "," ++ f (base - 0.86) ++ " " ++ f (cx + 0.3) ++ "," ++ f (base - 0.44)), A.fill "#3a7d4a" ] []
                , Svg.polygon [ A.points (f (cx - 0.22) ++ "," ++ f (base - 0.68) ++ " " ++ f cx ++ "," ++ f (base - 1.06) ++ " " ++ f (cx + 0.22) ++ "," ++ f (base - 0.68)), A.fill "#46905a" ] []
                ]

        _ ->
            -- A tent, door flap open.
            let
                ( cloth, shade ) =
                    pickOf (h // 7) [ ( "#e8743a", "#c25a26" ), ( "#3f8fb3", "#2f7399" ), ( "#ffd23f", "#e0b21c" ), ( "#5e9447", "#477536" ), ( "#d9534f", "#b53e3a" ) ] ( "#e8743a", "#c25a26" )

                left =
                    cx - 0.42

                right =
                    cx + 0.42

                top =
                    base - 0.66
            in
            g [ A.class "tent" ]
                [ shadow
                , Svg.polygon [ A.points (f left ++ "," ++ f base ++ " " ++ f cx ++ "," ++ f top ++ " " ++ f right ++ "," ++ f base), A.fill cloth ] []
                , Svg.polygon [ A.points (f cx ++ "," ++ f top ++ " " ++ f right ++ "," ++ f base ++ " " ++ f (cx + 0.2) ++ "," ++ f base), A.fill shade ] []
                , Svg.polygon [ A.points (f (cx - 0.15) ++ "," ++ f base ++ " " ++ f cx ++ "," ++ f (base - 0.42) ++ " " ++ f (cx + 0.15) ++ "," ++ f base), A.fill "#3b2f2a" ] []
                , Svg.polygon [ A.points (f cx ++ "," ++ f (base - 0.42) ++ " " ++ f (cx + 0.15) ++ "," ++ f base ++ " " ++ f (cx + 0.26) ++ "," ++ f (base - 0.06)), A.fill shade ] []
                , Svg.path [ A.d ("M" ++ f cx ++ " " ++ f top ++ " l0 -0.12 M" ++ f left ++ " " ++ f base ++ " l-0.1 0.02 M" ++ f right ++ " " ++ f base ++ " l0.1 0.02"), A.stroke "#6b4a2e", A.strokeWidth "0.03", A.strokeLinecap "round" ] []
                , circle [ A.cx (f cx), A.cy (f (base - 0.25)), A.r "0.035", A.fill "#ffe08a", A.opacity "0.8" ] []
                ]


{-| A campfire: logs in a ring of stones, flames and a wisp of smoke.
-}
campfire : Float -> Float -> Svg msg
campfire cx base =
    g [ A.class "campfire" ]
        ([ circle [ A.cx (f cx), A.cy (f (base - 0.3)), A.r "0.45", A.fill "rgba(255,170,60,0.12)" ] []
         , ellipse [ A.cx (f cx), A.cy (f (base - 0.06)), A.rx "0.36", A.ry "0.13", A.fill "#4a3a30" ] []
         ]
            ++ List.map
                (\k ->
                    let
                        a =
                            toFloat k * 2 * pi / 9

                        sx =
                            cx + cos a * 0.34

                        sy =
                            base - 0.06 + sin a * 0.12
                    in
                    ellipse [ A.cx (f sx), A.cy (f sy), A.rx "0.08", A.ry "0.06", A.fill (if modBy 2 k == 0 then "#a8a397" else "#8c877c") ] []
                )
                (List.range 0 8)
            ++ [ rect [ A.x (f (cx - 0.22)), A.y (f (base - 0.14)), A.width "0.44", A.height "0.08", A.rx "0.04", A.fill "#7a4a2a", A.transform ("rotate(18 " ++ f cx ++ " " ++ f (base - 0.1) ++ ")") ] []
               , rect [ A.x (f (cx - 0.22)), A.y (f (base - 0.14)), A.width "0.44", A.height "0.08", A.rx "0.04", A.fill "#8b5a34", A.transform ("rotate(-18 " ++ f cx ++ " " ++ f (base - 0.1) ++ ")") ] []
               , Svg.path [ A.d ("M" ++ f (cx - 0.16) ++ " " ++ f (base - 0.12) ++ " q-0.04 -0.22 0.08 -0.34 q-0.02 0.12 0.06 0.16 q0 -0.24 0.12 -0.36 q0.02 0.18 0.1 0.26 q0.06 0.14 -0.04 0.28 z"), A.fill "#ff7a2c" ] []
               , Svg.path [ A.d ("M" ++ f (cx - 0.08) ++ " " ++ f (base - 0.12) ++ " q-0.02 -0.14 0.06 -0.22 q0 0.1 0.06 0.12 q0.02 -0.08 0.06 -0.14 q0.06 0.14 -0.02 0.24 z"), A.fill "#ffd23f" ] []
               , Svg.path [ A.d ("M" ++ f (cx + 0.04) ++ " " ++ f (base - 0.62) ++ " q-0.1 -0.12 0 -0.24 q0.1 -0.12 0 -0.24"), A.stroke "rgba(255,255,255,0.45)", A.strokeWidth "0.05", A.fill "none", A.strokeLinecap "round" ] []
               ]
        )


{-| A backpack floating in the lake, to hop on.
-}
backpack : Float -> Float -> Int -> Svg msg
backpack cx y c =
    let
        ( bag, dark ) =
            pickOf c [ ( "#e8743a", "#c25a26" ), ( "#3f8fb3", "#2f7399" ), ( "#d9534f", "#b53e3a" ), ( "#5e9447", "#477536" ), ( "#ffd23f", "#e0b21c" ) ] ( "#e8743a", "#c25a26" )
    in
    g [ A.class "backpack" ]
        [ ellipse [ A.cx (f cx), A.cy (f (y + 0.68)), A.rx "0.42", A.ry "0.12", A.fill "rgba(255,255,255,0.35)" ] []
        , rect [ A.x (f (cx - 0.34)), A.y (f (y + 0.14)), A.width "0.68", A.height "0.6", A.rx "0.2", A.fill dark ] []
        , rect [ A.x (f (cx - 0.34)), A.y (f (y + 0.1)), A.width "0.68", A.height "0.54", A.rx "0.2", A.fill bag ] []
        , Svg.path [ A.d ("M" ++ f (cx - 0.34) ++ " " ++ f (y + 0.3) ++ " q0.34 -0.2 0.68 0 v-0.06 q0 -0.2 -0.2 -0.2 h-0.28 q-0.2 0 -0.2 0.2 z"), A.fill dark ] []
        , rect [ A.x (f (cx - 0.2)), A.y (f (y + 0.4)), A.width "0.4", A.height "0.2", A.rx "0.07", A.fill dark ] []
        , rect [ A.x (f (cx - 0.04)), A.y (f (y + 0.38)), A.width "0.08", A.height "0.06", A.rx "0.02", A.fill "#d6d1c4" ] []
        , rect [ A.x (f (cx - 0.3)), A.y (f (y + 0.62)), A.width "0.6", A.height "0.1", A.rx "0.05", A.fill "#4a6b3a" ] []
        , Svg.path [ A.d ("M" ++ f (cx - 0.1) ++ " " ++ f (y + 0.1) ++ " q0.1 -0.14 0.2 0"), A.stroke "#3b2f2a", A.strokeWidth "0.04", A.fill "none" ] []
        ]


{-| A canoe gliding across the lake, paddle aboard.
-}
canoe : Bool -> Float -> Float -> World.Mover -> Svg msg
canoe right x y m =
    let
        len =
            m.len

        ( hull, dark ) =
            pickOf (round (m.at * 7)) [ ( "#d9534f", "#b53e3a" ), ( "#3f8fb3", "#2f7399" ), ( "#e8a23d", "#c4832a" ), ( "#5e9447", "#477536" ) ] ( "#d9534f", "#b53e3a" )

        hullPath top bottom =
            "M" ++ f x ++ " " ++ f top ++ " Q" ++ f (x + 0.25) ++ " " ++ f bottom ++ " " ++ f (x + len / 2) ++ " " ++ f bottom ++ " Q" ++ f (x + len - 0.25) ++ " " ++ f bottom ++ " " ++ f (x + len) ++ " " ++ f top ++ " Z"
    in
    g [ A.class "canoe" ]
        ([ Svg.path [ A.d (hullPath (y + 0.22) (y + 0.92)), A.fill dark ] []
         , Svg.path [ A.d (hullPath (y + 0.18) (y + 0.82)), A.fill hull ] []
         , rect [ A.x (f (x + 0.25)), A.y (f (y + 0.2)), A.width (f (len - 0.5)), A.height "0.1", A.rx "0.05", A.fill "#8b5a34" ] []
         , rect [ A.x (f (x + 0.25)), A.y (f (y + 0.44)), A.width (f (len - 0.5)), A.height "0.05", A.fill "rgba(255,255,255,0.35)" ] []
         ]
            ++ List.map (\k -> rect [ A.x (f (x + len * k - 0.04)), A.y (f (y + 0.2)), A.width "0.08", A.height "0.36", A.fill "#c49a6c" ] []) [ 0.33, 0.66 ]
            ++ [ Svg.path [ A.d ("M" ++ f (x + len * 0.4) ++ " " ++ f (y + 0.12) ++ " L" ++ f (x + len * 0.62) ++ " " ++ f (y + 0.36)), A.stroke "#8b5a34", A.strokeWidth "0.04", A.strokeLinecap "round" ] []
               , ellipse [ A.cx (f (x + len * 0.65)), A.cy (f (y + 0.39)), A.rx "0.08", A.ry "0.04", A.fill "#8b5a34", A.transform ("rotate(45 " ++ f (x + len * 0.65) ++ " " ++ f (y + 0.39) ++ ")") ] []
               , ellipse [ A.cx (f (if right then x + len - 0.15 else x + 0.15)), A.cy (f (y + 0.22)), A.rx "0.06", A.ry "0.03", A.fill "#f4f1e8" ] []
               ]
        )


{-| A little two-tone camper van with a pop-top roof and curtains.
-}
camperVan : Float -> Bool -> Float -> Float -> Float -> List (Svg msg)
camperVan at right x y len =
    let
        ( body, dark ) =
            pickOf (round (at * 7)) [ ( "#5bb8b0", "#43968f" ), ( "#e8743a", "#c25a26" ), ( "#ffd23f", "#e0b21c" ), ( "#8fbf5a", "#6f9f3f" ) ] ( "#5bb8b0", "#43968f" )

        frontX =
            if right then
                x + len - 0.36

            else
                x + 0.12
    in
    [ rect [ A.x (f x), A.y (f (y + 0.08)), A.width (f len), A.height "0.74", A.rx "0.2", A.fill dark ] []
    , rect [ A.x (f x), A.y (f (y + 0.08)), A.width (f len), A.height "0.6", A.rx "0.2", A.fill body ] []
    , rect [ A.x (f x), A.y (f (y + 0.4)), A.width (f len), A.height "0.28", A.rx "0.1", A.fill "#f4f1e8" ] []
    , rect [ A.x (f (x + 0.18)), A.y (f (y - 0.06)), A.width (f (len - 0.36)), A.height "0.16", A.rx "0.06", A.fill "#f4f1e8" ] []
    , rect [ A.x (f frontX), A.y (f (y + 0.14)), A.width "0.24", A.height "0.24", A.rx "0.05", A.fill "#cfe8ff" ] []
    , rect [ A.x (f (if right then x + 0.16 else x + len - 0.52)), A.y (f (y + 0.14)), A.width "0.36", A.height "0.22", A.rx "0.04", A.fill "#cfe8ff" ] []
    , rect [ A.x (f (if right then x + 0.16 else x + len - 0.52)), A.y (f (y + 0.14)), A.width "0.36", A.height "0.08", A.fill "#f2a3b3" ] []
    ]


{-| A big RV: a long white motorhome with a stripe, windows, a bike on the
back and a cab over the driver.
-}
rv : Bool -> Float -> Float -> Float -> List (Svg msg)
rv right x y len =
    let
        cabX =
            if right then
                x + len - 0.5

            else
                x

        backX =
            if right then
                x - 0.08

            else
                x + len - 0.02
    in
    [ rect [ A.x (f x), A.y (f (y - 0.12)), A.width (f len), A.height "0.94", A.rx "0.14", A.fill "#d6d1c4" ] []
    , rect [ A.x (f x), A.y (f (y - 0.12)), A.width (f len), A.height "0.78", A.rx "0.14", A.fill "#f7f5ee" ] []
    , rect [ A.x (f x), A.y (f (y + 0.42)), A.width (f len), A.height "0.08", A.fill "#e8743a" ] []
    , rect [ A.x (f x), A.y (f (y + 0.52)), A.width (f len), A.height "0.04", A.fill "#c2571d" ] []
    , rect [ A.x (f (if right then cabX + 0.18 else cabX + 0.08)), A.y (f (y + 0.02)), A.width "0.24", A.height "0.32", A.rx "0.06", A.fill "#cfe8ff" ] []
    , rect [ A.x (f (if right then x + 0.3 else x + len - 1.2)), A.y (f (y + 0.04)), A.width "0.5", A.height "0.24", A.rx "0.04", A.fill "#5b6b80" ] []
    , rect [ A.x (f (if right then x + 0.95 else x + len - 1.65)), A.y (f (y + 0.04)), A.width "0.3", A.height "0.24", A.rx "0.04", A.fill "#5b6b80" ] []
    , rect [ A.x (f (if right then x + 0.3 else x + len - 1.2)), A.y (f (y - 0.2)), A.width "0.5", A.height "0.1", A.rx "0.03", A.fill "#c2571d" ] []
    , circle [ A.cx (f backX), A.cy (f (y + 0.3)), A.r "0.1", A.fill "none", A.stroke "#3b2f2a", A.strokeWidth "0.025" ] []
    , circle [ A.cx (f backX), A.cy (f (y + 0.58)), A.r "0.1", A.fill "none", A.stroke "#3b2f2a", A.strokeWidth "0.025" ] []
    ]



-- PIRATE COVE


{-| Pirate Cove's docks: three weathered boards with seams, staggered
joints and nails, and the odd coil of rope or seagull on top.
-}
dock : Row -> Float -> Svg msg
dock r y =
    let
        wood =
            if modBy 2 r.y == 0 then
                "#b3814f"

            else
                "#aa7847"

        joint b c =
            let
                h =
                    World.hash (r.look + 505 + b * 17) c

                x =
                    toFloat c + toFloat (modBy 100 h) / 100

                top =
                    y + toFloat b * 0.34
            in
            if modBy 5 h > 1 then
                []

            else
                [ rect [ A.x (f x), A.y (f top), A.width "0.025", A.height "0.34", A.fill "#7d5532" ] []
                , circle [ A.cx (f (x - 0.06)), A.cy (f (top + 0.17)), A.r "0.018", A.fill "#5e4630" ] []
                , circle [ A.cx (f (x + 0.085)), A.cy (f (top + 0.17)), A.r "0.018", A.fill "#5e4630" ] []
                ]
    in
    g [ A.class "dock" ]
        ([ rect [ A.x "-30", A.y (f y), A.width "71", A.height "1.02", A.fill wood ] []
         , rect [ A.x "-30", A.y (f (y + 0.04)), A.width "71", A.height "0.04", A.fill "rgba(255,255,255,0.12)" ] []
         , rect [ A.x "-30", A.y (f (y + 0.33)), A.width "71", A.height "0.025", A.fill "#7d5532" ] []
         , rect [ A.x "-30", A.y (f (y + 0.67)), A.width "71", A.height "0.025", A.fill "#7d5532" ] []
         , rect [ A.x "-30", A.y (f (y + 0.97)), A.width "71", A.height "0.05", A.fill "#6b4728" ] []
         ]
            ++ List.concatMap (\b -> List.concatMap (joint b) (List.range -8 18)) [ 0, 1, 2 ]
            ++ List.filterMap (tuft r) (List.range -8 18)
        )


{-| Pirate Cove's scenery: treasure chests spilling gold, stacks of
barrels, cannons with a pile of cannonballs, and flag masts.
-}
pirateProp : Float -> Float -> Int -> Svg msg
pirateProp x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.84

        shadow =
            ellipse [ A.cx (f (cx + 0.05)), A.cy (f (base - 0.02)), A.rx "0.42", A.ry "0.12", A.fill "rgba(60,35,15,0.25)" ] []

        piece =
            case modBy 6 h of
                0 ->
                    treasureChest cx base shadow

                1 ->
                    treasureChest cx base shadow

                2 ->
                    cannon cx base shadow

                3 ->
                    flagMast cx base

                _ ->
                    g []
                        ([ shadow ]
                            ++ barrelUp (cx - 0.2) base 0.36 0.46
                            ++ barrelUp (cx + 0.2) base 0.36 0.46
                            ++ barrelUp cx (base - 0.42) 0.34 0.42
                        )
    in
    g [ A.transform ("translate(" ++ f cx ++ " " ++ f base ++ ") scale(1.2) translate(" ++ f -cx ++ " " ++ f -base ++ ")") ]
        [ piece ]


{-| An upright barrel: staves, two iron hoops and a lid.
-}
barrelUp : Float -> Float -> Float -> Float -> List (Svg msg)
barrelUp bx bottom w ht =
    [ rect [ A.x (f (bx - w / 2)), A.y (f (bottom - ht)), A.width (f w), A.height (f ht), A.rx (f (w * 0.28)), A.fill "#8a5a2e" ] []
    , rect [ A.x (f (bx - w / 2 + 0.03)), A.y (f (bottom - ht)), A.width (f (w - 0.06)), A.height (f (ht - 0.03)), A.rx (f (w * 0.26)), A.fill "#a86c3a" ] []
    , rect [ A.x (f (bx - w * 0.3)), A.y (f (bottom - ht + 0.06)), A.width "0.04", A.height (f (ht - 0.12)), A.rx "0.02", A.fill "rgba(255,255,255,0.18)" ] []
    , rect [ A.x (f (bx - w / 2)), A.y (f (bottom - ht * 0.8)), A.width (f w), A.height "0.04", A.fill "#4a3a2e" ] []
    , rect [ A.x (f (bx - w / 2)), A.y (f (bottom - ht * 0.28)), A.width (f w), A.height "0.04", A.fill "#4a3a2e" ] []
    , ellipse [ A.cx (f bx), A.cy (f (bottom - ht + 0.02)), A.rx (f (w * 0.42)), A.ry "0.05", A.fill "#c08850" ] []
    ]


{-| An open treasure chest heaped with gold coins and a gem or two.
-}
treasureChest : Float -> Float -> Svg msg -> Svg msg
treasureChest cx base shadow =
    g [ A.class "treasure" ]
        [ shadow
        , rect [ A.x (f (cx - 0.36)), A.y (f (base - 0.7)), A.width "0.72", A.height "0.26", A.rx "0.12", A.fill "#6f4521" ] []
        , rect [ A.x (f (cx - 0.32)), A.y (f (base - 0.66)), A.width "0.64", A.height "0.18", A.rx "0.09", A.fill "#4a2e14" ] []
        , ellipse [ A.cx (f cx), A.cy (f (base - 0.44)), A.rx "0.33", A.ry "0.12", A.fill "#f2b81f" ] []
        , ellipse [ A.cx (f cx), A.cy (f (base - 0.47)), A.rx "0.26", A.ry "0.09", A.fill "#ffd23f" ] []
        , circle [ A.cx (f (cx - 0.15)), A.cy (f (base - 0.5)), A.r "0.05", A.fill "#ffe680", A.stroke "#e0a81a", A.strokeWidth "0.015" ] []
        , circle [ A.cx (f (cx + 0.12)), A.cy (f (base - 0.52)), A.r "0.05", A.fill "#ffe680", A.stroke "#e0a81a", A.strokeWidth "0.015" ] []
        , Svg.polygon [ A.points (f (cx - 0.02) ++ "," ++ f (base - 0.6) ++ " " ++ f (cx + 0.04) ++ "," ++ f (base - 0.54) ++ " " ++ f (cx - 0.02) ++ "," ++ f (base - 0.46) ++ " " ++ f (cx - 0.08) ++ "," ++ f (base - 0.54)), A.fill "#e8413a" ] []
        , circle [ A.cx (f (cx + 0.22)), A.cy (f (base - 0.45)), A.r "0.035", A.fill "#4fc3f7" ] []
        , rect [ A.x (f (cx - 0.36)), A.y (f (base - 0.44)), A.width "0.72", A.height "0.44", A.rx "0.06", A.fill "#6f4521" ] []
        , rect [ A.x (f (cx - 0.36)), A.y (f (base - 0.44)), A.width "0.72", A.height "0.38", A.rx "0.06", A.fill "#8b5a2b" ] []
        , rect [ A.x (f (cx - 0.36)), A.y (f (base - 0.44)), A.width "0.72", A.height "0.05", A.fill "#e8b923" ] []
        , rect [ A.x (f (cx - 0.27)), A.y (f (base - 0.44)), A.width "0.06", A.height "0.44", A.fill "#e8b923" ] []
        , rect [ A.x (f (cx + 0.21)), A.y (f (base - 0.44)), A.width "0.06", A.height "0.44", A.fill "#e8b923" ] []
        , rect [ A.x (f (cx - 0.06)), A.y (f (base - 0.38)), A.width "0.12", A.height "0.13", A.rx "0.02", A.fill "#e8b923" ] []
        , circle [ A.cx (f cx), A.cy (f (base - 0.32)), A.r "0.02", A.fill "#4a2e14" ] []
        ]


{-| A cannon on its wooden carriage, with cannonballs stacked beside it.
-}
cannon : Float -> Float -> Svg msg -> Svg msg
cannon cx base shadow =
    let
        ball bx by =
            g []
                [ circle [ A.cx (f bx), A.cy (f by), A.r "0.075", A.fill "#2f3238" ] []
                , circle [ A.cx (f (bx - 0.025)), A.cy (f (by - 0.025)), A.r "0.02", A.fill "rgba(255,255,255,0.35)" ] []
                ]
    in
    g [ A.class "cannon" ]
        [ shadow
        , rect [ A.x (f (cx - 0.34)), A.y (f (base - 0.28)), A.width "0.48", A.height "0.18", A.rx "0.04", A.fill "#7a4a26" ] []
        , g [ A.transform ("rotate(-14 " ++ f (cx - 0.1) ++ " " ++ f (base - 0.34) ++ ")") ]
            [ rect [ A.x (f (cx - 0.42)), A.y (f (base - 0.44)), A.width "0.66", A.height "0.2", A.rx "0.1", A.fill "#2f3238" ] []
            , rect [ A.x (f (cx - 0.36)), A.y (f (base - 0.42)), A.width "0.5", A.height "0.04", A.rx "0.02", A.fill "rgba(255,255,255,0.25)" ] []
            , ellipse [ A.cx (f (cx + 0.24)), A.cy (f (base - 0.34)), A.rx "0.05", A.ry "0.12", A.fill "#454951" ] []
            , ellipse [ A.cx (f (cx + 0.25)), A.cy (f (base - 0.34)), A.rx "0.025", A.ry "0.07", A.fill "#15171b" ] []
            ]
        , circle [ A.cx (f (cx - 0.16)), A.cy (f (base - 0.1)), A.r "0.12", A.fill "#5e3b1c" ] []
        , circle [ A.cx (f (cx - 0.16)), A.cy (f (base - 0.1)), A.r "0.04", A.fill "#d9b36c" ] []
        , ball (cx + 0.22) (base - 0.07)
        , ball (cx + 0.37) (base - 0.07)
        , ball (cx + 0.295) (base - 0.19)
        ]


{-| A flag mast with a black pirate flag: a friendly skull and
crossbones.
-}
flagMast : Float -> Float -> Svg msg
flagMast cx base =
    let
        fx =
            cx + 0.03

        fy =
            base - 1.18

        sx =
            fx + 0.23

        sy =
            fy + 0.15
    in
    g [ A.class "flag-mast" ]
        [ ellipse [ A.cx (f cx), A.cy (f (base - 0.02)), A.rx "0.2", A.ry "0.07", A.fill "rgba(60,35,15,0.25)" ] []
        , rect [ A.x (f (cx - 0.035)), A.y (f (base - 1.24)), A.width "0.07", A.height "1.24", A.rx "0.03", A.fill "#6b4728" ] []
        , circle [ A.cx (f cx), A.cy (f (base - 1.26)), A.r "0.05", A.fill "#e8b923" ] []
        , Svg.path [ A.d ("M" ++ f fx ++ " " ++ f fy ++ " q0.12 -0.05 0.24 0 t0.24 0 v0.32 q-0.12 -0.05 -0.24 0 t-0.24 0 z"), A.fill "#2b2433" ] []
        , Svg.path [ A.d ("M" ++ f (sx - 0.09) ++ " " ++ f (sy + 0.02) ++ " l0.18 0.1 M" ++ f (sx + 0.09) ++ " " ++ f (sy + 0.02) ++ " l-0.18 0.1"), A.stroke "#f4efe2", A.strokeWidth "0.03", A.strokeLinecap "round" ] []
        , circle [ A.cx (f sx), A.cy (f (sy - 0.01)), A.r "0.065", A.fill "#f4efe2" ] []
        , circle [ A.cx (f (sx - 0.022)), A.cy (f (sy - 0.015)), A.r "0.016", A.fill "#2b2433" ] []
        , circle [ A.cx (f (sx + 0.022)), A.cy (f (sy - 0.015)), A.r "0.016", A.fill "#2b2433" ] []
        ]


{-| A barrel bobbing in the sea, to hop on.
-}
floatingBarrel : Float -> Float -> Svg msg
floatingBarrel cx y =
    g [ A.class "float-barrel" ]
        [ ellipse [ A.cx (f cx), A.cy (f (y + 0.7)), A.rx "0.42", A.ry "0.12", A.fill "rgba(255,255,255,0.35)" ] []
        , rect [ A.x (f (cx - 0.3)), A.y (f (y + 0.12)), A.width "0.6", A.height "0.6", A.rx "0.16", A.fill "#7d5532" ] []
        , rect [ A.x (f (cx - 0.3)), A.y (f (y + 0.12)), A.width "0.6", A.height "0.54", A.rx "0.16", A.fill "#a86c3a" ] []
        , rect [ A.x (f (cx - 0.3)), A.y (f (y + 0.3)), A.width "0.6", A.height "0.05", A.fill "#4a3a2e" ] []
        , rect [ A.x (f (cx - 0.3)), A.y (f (y + 0.56)), A.width "0.6", A.height "0.05", A.fill "#4a3a2e" ] []
        , ellipse [ A.cx (f cx), A.cy (f (y + 0.16)), A.rx "0.29", A.ry "0.1", A.fill "#c08850" ] []
        , ellipse [ A.cx (f cx), A.cy (f (y + 0.16)), A.rx "0.2", A.ry "0.06", A.fill "none", A.stroke "#8a5a2e", A.strokeWidth "0.02" ] []
        ]


{-| A little pirate ship sailing the cove: a wooden hull with a gold
stripe and gun ports, a deck to stand on, sails and a black flag.
-}
pirateShip : Bool -> Float -> Float -> World.Mover -> Svg msg
pirateShip right x y m =
    let
        len =
            m.len

        bowX =
            if right then
                x + len

            else
                x

        sternX =
            if right then
                x

            else
                x + len

        toward d =
            if right then
                d

            else
                -d

        hull =
            "M" ++ f sternX ++ " " ++ f (y + 0.12)
                ++ " L" ++ f (bowX + toward 0.08) ++ " " ++ f (y + 0.26)
                ++ " Q" ++ f (bowX - toward 0.1) ++ " " ++ f (y + 0.86) ++ " " ++ f (bowX - toward 0.45) ++ " " ++ f (y + 0.9)
                ++ " L" ++ f (sternX + toward 0.15) ++ " " ++ f (y + 0.9)
                ++ " Q" ++ f (sternX - toward 0.02) ++ " " ++ f (y + 0.6) ++ " " ++ f sternX ++ " " ++ f (y + 0.12)
                ++ " Z"

        masts =
            if len > 3 then
                [ 0.32, 0.68 ]

            else
                [ 0.5 ]

        mast k =
            let
                mx =
                    x + len * k

                st =
                    y - 0.26

                sb =
                    y + 0.18
            in
            [ rect [ A.x (f (mx - 0.035)), A.y (f (y - 0.36)), A.width "0.07", A.height "0.66", A.fill "#5e3b1c" ] []
            , Svg.path [ A.d ("M" ++ f (mx - 0.3) ++ " " ++ f st ++ " Q" ++ f mx ++ " " ++ f (st - 0.05) ++ " " ++ f (mx + 0.3) ++ " " ++ f st ++ " Q" ++ f (mx + 0.3 + toward 0.08) ++ " " ++ f ((st + sb) / 2) ++ " " ++ f (mx + 0.28) ++ " " ++ f sb ++ " Q" ++ f mx ++ " " ++ f (sb + 0.05) ++ " " ++ f (mx - 0.28) ++ " " ++ f sb ++ " Q" ++ f (mx - 0.3 + toward 0.08) ++ " " ++ f ((st + sb) / 2) ++ " " ++ f (mx - 0.3) ++ " " ++ f st ++ " Z"), A.fill "#f4efe2", A.stroke "#d6cfbf", A.strokeWidth "0.02" ] []
            , circle [ A.cx (f mx), A.cy (f ((st + sb) / 2 - 0.02)), A.r "0.055", A.fill "#2b2433" ] []
            , circle [ A.cx (f (mx - 0.018)), A.cy (f ((st + sb) / 2 - 0.025)), A.r "0.012", A.fill "#f4efe2" ] []
            , circle [ A.cx (f (mx + 0.018)), A.cy (f ((st + sb) / 2 - 0.025)), A.r "0.012", A.fill "#f4efe2" ] []
            , Svg.path [ A.d ("M" ++ f mx ++ " " ++ f (y - 0.36) ++ " l" ++ f (-(toward 0.22)) ++ " 0.05 l" ++ f (toward 0.22) ++ " 0.06 z"), A.fill "#2b2433" ] []
            ]
    in
    g [ A.class "pirate-ship" ]
        ([ Svg.path [ A.d hull, A.fill "#5e3b1c" ] []
         , Svg.path [ A.d hull, A.fill "#7a4a26", A.transform "translate(0 -0.06)" ] []
         , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.12)), A.width (f (len - 0.24)), A.height "0.16", A.rx "0.05", A.fill "#c49a6c" ] []
         , rect [ A.x (f (x + 0.18)), A.y (f (y + 0.42)), A.width (f (len - 0.4)), A.height "0.06", A.fill "#e8b923" ] []
         ]
            ++ List.map (\i -> circle [ A.cx (f (x + 0.45 + toFloat i * 0.5)), A.cy (f (y + 0.62)), A.r "0.06", A.fill "#2b2433" ] []) (List.range 0 (floor ((len - 0.8) / 0.5)))
            ++ List.concatMap mast masts
        )


{-| A big barrel rolling along the harbour road.
-}
rollingBarrel : Bool -> Float -> Float -> Float -> List (Svg msg)
rollingBarrel right x y len =
    let
        endX =
            if right then
                x + len - 0.14

            else
                x + 0.14

        -- Staves slide round as it rolls.
        roll =
            (x * 3 - toFloat (floor (x * 3))) * 0.3
    in
    [ rect [ A.x (f x), A.y (f (y + 0.12)), A.width (f len), A.height "0.74", A.rx "0.32", A.fill "#7d5532" ] []
    , rect [ A.x (f x), A.y (f (y + 0.12)), A.width (f len), A.height "0.66", A.rx "0.32", A.fill "#a86c3a" ] []
    , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.2 + roll)), A.width (f (len - 0.24)), A.height "0.025", A.fill "#8a5a2e" ] []
    , rect [ A.x (f (x + 0.12)), A.y (f (y + 0.5 + roll * 0.6)), A.width (f (len - 0.24)), A.height "0.025", A.fill "#8a5a2e" ] []
    , rect [ A.x (f (x + 0.24)), A.y (f (y + 0.14)), A.width "0.08", A.height "0.7", A.fill "#4a3a2e" ] []
    , rect [ A.x (f (x + len - 0.32)), A.y (f (y + 0.14)), A.width "0.08", A.height "0.7", A.fill "#4a3a2e" ] []
    , ellipse [ A.cx (f endX), A.cy (f (y + 0.47)), A.rx "0.13", A.ry "0.33", A.fill "#c08850" ] []
    , ellipse [ A.cx (f endX), A.cy (f (y + 0.47)), A.rx "0.07", A.ry "0.2", A.fill "none", A.stroke "#8a5a2e", A.strokeWidth "0.02" ] []
    ]


{-| A wooden wagon heaped with gold, gems glinting, a little black flag
on the back.
-}
treasureWagon : Bool -> Float -> Float -> Float -> List (Svg msg)
treasureWagon right x y len =
    let
        backX =
            if right then
                x + 0.2

            else
                x + len - 0.2

        wheel wx =
            g []
                [ circle [ A.cx (f wx), A.cy (f (y + 0.78)), A.r "0.17", A.fill "#5e3b1c" ] []
                , circle [ A.cx (f wx), A.cy (f (y + 0.78)), A.r "0.12", A.fill "none", A.stroke "#8a5a2e", A.strokeWidth "0.03" ] []
                , circle [ A.cx (f wx), A.cy (f (y + 0.78)), A.r "0.04", A.fill "#d9b36c" ] []
                ]

        goldCoin cx cy =
            circle [ A.cx (f cx), A.cy (f cy), A.r "0.06", A.fill "#ffe680", A.stroke "#e0a81a", A.strokeWidth "0.015" ] []
    in
    [ rect [ A.x (f (backX - 0.02)), A.y (f (y - 0.5)), A.width "0.04", A.height "0.6", A.fill "#5e3b1c" ] []
    , Svg.path [ A.d ("M" ++ f backX ++ " " ++ f (y - 0.5) ++ " l" ++ f (if right then -0.3 else 0.3) ++ " 0.04 l" ++ f (if right then 0.3 else -0.3) ++ " 0.16 z"), A.fill "#2b2433" ] []
    , Svg.path [ A.d ("M" ++ f (x + 0.15) ++ " " ++ f (y + 0.22) ++ " Q" ++ f (x + len * 0.3) ++ " " ++ f (y - 0.2) ++ " " ++ f (x + len / 2) ++ " " ++ f (y - 0.18) ++ " Q" ++ f (x + len * 0.7) ++ " " ++ f (y - 0.2) ++ " " ++ f (x + len - 0.15) ++ " " ++ f (y + 0.22) ++ " Z"), A.fill "#f2b81f" ] []
    , goldCoin (x + len * 0.3) (y - 0.02)
    , goldCoin (x + len * 0.5) (y - 0.1)
    , goldCoin (x + len * 0.68) (y + 0.0)
    , circle [ A.cx (f (x + len * 0.42)), A.cy (f (y + 0.06)), A.r "0.05", A.fill "#e8413a" ] []
    , circle [ A.cx (f (x + len * 0.6)), A.cy (f (y + 0.1)), A.r "0.045", A.fill "#4fc3f7" ] []
    , rect [ A.x (f x), A.y (f (y + 0.18)), A.width (f len), A.height "0.56", A.rx "0.08", A.fill "#6f4521" ] []
    , rect [ A.x (f x), A.y (f (y + 0.18)), A.width (f len), A.height "0.48", A.rx "0.08", A.fill "#8b5a2b" ] []
    , rect [ A.x (f x), A.y (f (y + 0.38)), A.width (f len), A.height "0.025", A.fill "#6f4521" ] []
    , rect [ A.x (f x), A.y (f (y + 0.18)), A.width (f len), A.height "0.05", A.fill "#e8b923" ] []
    , wheel (x + 0.45)
    , wheel (x + len - 0.45)
    ]



-- THE FARM


{-| The Farm's scenery: big red barns, silos, hay bales, cows, pigs,
sheep, chickens and a scarecrow.
-}
farmProp : Float -> Float -> Int -> Svg msg
farmProp x y h =
    let
        cx =
            x + 0.5

        base =
            y + 0.84

        shadow w =
            ellipse [ A.cx (f (cx + 0.04)), A.cy (f (base - 0.02)), A.rx (f w), A.ry "0.11", A.fill "rgba(40,70,20,0.22)" ] []

        dir =
            if modBy 2 (h // 11) == 0 then
                1

            else
                -1

        animal shape s =
            g [] [ shadow 0.36, g [ A.transform ("translate(" ++ f cx ++ " " ++ f base ++ ") scale(" ++ f s ++ ")") ] shape ]
    in
    case modBy 10 h of
        0 ->
            barn cx base (shadow 0.5)

        1 ->
            barn cx base (shadow 0.5)

        2 ->
            silo cx base (shadow 0.3)

        3 ->
            hayBales cx base (shadow 0.44)

        4 ->
            animal (cowShape dir 0) 1.0

        5 ->
            animal (pigShape dir) 1.0

        6 ->
            animal (sheepShape dir) 1.0

        7 ->
            g []
                [ shadow 0.4
                , g [ A.transform ("translate(" ++ f (cx - 0.16) ++ " " ++ f base ++ ")") ] (henShape dir)
                , g [ A.transform ("translate(" ++ f (cx + 0.2) ++ " " ++ f (base - 0.12) ++ ") scale(0.9)") ] (henShape -dir)
                , g [ A.transform ("translate(" ++ f (cx + 0.08) ++ " " ++ f (base + 0.02) ++ ")") ] (chickShape dir)
                ]

        8 ->
            scarecrow cx base (shadow 0.3)

        _ ->
            hayBales cx base (shadow 0.44)


{-| A big red barn: gambrel roof, white trim, crossed doors and a hayloft.
-}
barn : Float -> Float -> Svg msg -> Svg msg
barn cx base shadow =
    let
        pt ( dx, dy ) =
            f (cx + dx) ++ "," ++ f (base + dy)

        poly ps fill =
            Svg.polygon [ A.points (String.join " " (List.map pt ps)), A.fill fill ] []
    in
    g [ A.class "barn" ]
        [ shadow
        , rect [ A.x (f (cx - 0.44)), A.y (f (base - 0.62)), A.width "0.88", A.height "0.62", A.fill "#c8352f" ] []
        , rect [ A.x (f (cx + 0.2)), A.y (f (base - 0.62)), A.width "0.24", A.height "0.62", A.fill "#a82b27" ] []
        , poly [ ( -0.5, -0.6 ), ( -0.38, -0.86 ), ( 0, -1.04 ), ( 0.38, -0.86 ), ( 0.5, -0.6 ) ] "#5b4b4f"
        , poly [ ( -0.44, -0.62 ), ( -0.34, -0.84 ), ( 0, -1.0 ), ( 0.34, -0.84 ), ( 0.44, -0.62 ) ] "#e04a42"
        , Svg.path [ A.d ("M" ++ pt ( -0.44, -0.62 ) ++ " L" ++ pt ( -0.34, -0.84 ) ++ " L" ++ pt ( 0, -1.0 ) ++ " L" ++ pt ( 0.34, -0.84 ) ++ " L" ++ pt ( 0.44, -0.62 )), A.stroke "#ffffff", A.strokeWidth "0.04", A.fill "none", A.strokeLinejoin "round" ] []
        , rect [ A.x (f (cx - 0.1)), A.y (f (base - 0.84)), A.width "0.2", A.height "0.16", A.fill "#5b3a2a", A.stroke "#ffffff", A.strokeWidth "0.03" ] []
        , rect [ A.x (f (cx - 0.22)), A.y (f (base - 0.42)), A.width "0.44", A.height "0.42", A.fill "#a82b27", A.stroke "#ffffff", A.strokeWidth "0.04" ] []
        , Svg.path [ A.d ("M" ++ pt ( -0.22, -0.42 ) ++ " L" ++ pt ( 0.22, 0 ) ++ " M" ++ pt ( 0.22, -0.42 ) ++ " L" ++ pt ( -0.22, 0 ) ++ " M" ++ pt ( 0, -0.42 ) ++ " L" ++ pt ( 0, 0 )), A.stroke "#ffffff", A.strokeWidth "0.035" ] []
        , rect [ A.x (f (cx - 0.44)), A.y (f (base - 0.64)), A.width "0.88", A.height "0.04", A.fill "#ffffff" ] []
        ]


{-| A tall silo with a domed cap and metal bands.
-}
silo : Float -> Float -> Svg msg -> Svg msg
silo cx base shadow =
    g [ A.class "silo" ]
        ([ shadow
         , rect [ A.x (f (cx - 0.24)), A.y (f (base - 1.08)), A.width "0.48", A.height "1.08", A.fill "#c9d2d9" ] []
         , rect [ A.x (f (cx + 0.08)), A.y (f (base - 1.08)), A.width "0.16", A.height "1.08", A.fill "#a9b5bf" ] []
         , rect [ A.x (f (cx - 0.16)), A.y (f (base - 1.08)), A.width "0.06", A.height "1.08", A.fill "rgba(255,255,255,0.5)" ] []
         ]
            ++ List.map (\k -> rect [ A.x (f (cx - 0.24)), A.y (f (base - 0.2 - toFloat k * 0.2)), A.width "0.48", A.height "0.025", A.fill "#8f9ba5" ] []) (List.range 0 4)
            ++ [ Svg.path [ A.d ("M" ++ f (cx - 0.27) ++ " " ++ f (base - 1.06) ++ " q0.27 -0.42 0.54 0 z"), A.fill "#d64541" ] []
               , Svg.path [ A.d ("M" ++ f (cx - 0.2) ++ " " ++ f (base - 1.12) ++ " q0.08 -0.16 0.2 -0.2"), A.stroke "rgba(255,255,255,0.5)", A.strokeWidth "0.04", A.fill "none", A.strokeLinecap "round" ] []
               ]
        )


{-| A round hay bale beside a little stack of square ones.
-}
hayBales : Float -> Float -> Svg msg -> Svg msg
hayBales cx base shadow =
    let
        square bx by =
            g []
                [ rect [ A.x (f bx), A.y (f by), A.width "0.34", A.height "0.22", A.rx "0.04", A.fill "#e6bd4a" ] []
                , rect [ A.x (f bx), A.y (f by), A.width "0.34", A.height "0.07", A.rx "0.03", A.fill "#f2cf63" ] []
                , rect [ A.x (f (bx + 0.09)), A.y (f by), A.width "0.025", A.height "0.22", A.fill "#a0763a" ] []
                , rect [ A.x (f (bx + 0.23)), A.y (f by), A.width "0.025", A.height "0.22", A.fill "#a0763a" ] []
                ]

        rx =
            cx - 0.14
    in
    g [ A.class "hay" ]
        [ shadow
        , square (cx + 0.06) (base - 0.22)
        , square (cx + 0.1) (base - 0.44)
        , circle [ A.cx (f rx), A.cy (f (base - 0.3)), A.r "0.3", A.fill "#d9ad3f" ] []
        , circle [ A.cx (f rx), A.cy (f (base - 0.3)), A.r "0.27", A.fill "#f0c85a" ] []
        , Svg.path [ A.d ("M" ++ f rx ++ " " ++ f (base - 0.3) ++ " m0.04 0 a0.04 0.04 0 1 0 -0.08 0 a0.1 0.1 0 1 0 0.18 0 a0.17 0.17 0 1 0 -0.32 0"), A.stroke "#c49a35", A.strokeWidth "0.025", A.fill "none" ] []
        , Svg.path [ A.d ("M" ++ f (rx - 0.27) ++ " " ++ f (base - 0.34) ++ " l-0.06 -0.03 M" ++ f (rx + 0.2) ++ " " ++ f (base - 0.52) ++ " l0.05 -0.05"), A.stroke "#f2cf63", A.strokeWidth "0.025", A.strokeLinecap "round" ] []
        ]


{-| A scarecrow: straw hat, burlap face and a patched plaid shirt.
-}
scarecrow : Float -> Float -> Svg msg -> Svg msg
scarecrow cx base shadow =
    g [ A.class "scarecrow" ]
        [ shadow
        , rect [ A.x (f (cx - 0.035)), A.y (f (base - 0.86)), A.width "0.07", A.height "0.86", A.fill "#7a5232" ] []
        , rect [ A.x (f (cx - 0.38)), A.y (f (base - 0.6)), A.width "0.76", A.height "0.06", A.fill "#7a5232" ] []
        , Svg.polygon [ A.points (f (cx - 0.36) ++ "," ++ f (base - 0.62) ++ " " ++ f (cx + 0.36) ++ "," ++ f (base - 0.62) ++ " " ++ f (cx + 0.2) ++ "," ++ f (base - 0.5) ++ " " ++ f (cx + 0.16) ++ "," ++ f (base - 0.24) ++ " " ++ f (cx - 0.16) ++ "," ++ f (base - 0.24) ++ " " ++ f (cx - 0.2) ++ "," ++ f (base - 0.5)), A.fill "#d64541" ] []
        , Svg.path [ A.d ("M" ++ f (cx - 0.16) ++ " " ++ f (base - 0.44) ++ " h0.32 M" ++ f (cx - 0.16) ++ " " ++ f (base - 0.34) ++ " h0.32 M" ++ f (cx - 0.06) ++ " " ++ f (base - 0.6) ++ " v0.36 M" ++ f (cx + 0.06) ++ " " ++ f (base - 0.6) ++ " v0.36"), A.stroke "rgba(255,255,255,0.35)", A.strokeWidth "0.025" ] []
        , rect [ A.x (f (cx + 0.02)), A.y (f (base - 0.42)), A.width "0.1", A.height "0.1", A.fill "#3f7fbf" ] []
        , Svg.path [ A.d ("M" ++ f (cx - 0.36) ++ " " ++ f (base - 0.6) ++ " l-0.07 0.06 m0.07 -0.06 l-0.06 0.1 M" ++ f (cx + 0.36) ++ " " ++ f (base - 0.6) ++ " l0.07 0.06 m-0.07 -0.06 l0.06 0.1 M" ++ f (cx - 0.08) ++ " " ++ f (base - 0.24) ++ " l-0.02 0.1 M" ++ f (cx + 0.08) ++ " " ++ f (base - 0.24) ++ " l0.02 0.1"), A.stroke "#f2cf63", A.strokeWidth "0.03", A.strokeLinecap "round" ] []
        , circle [ A.cx (f cx), A.cy (f (base - 0.76)), A.r "0.14", A.fill "#e3c99a" ] []
        , circle [ A.cx (f (cx - 0.05)), A.cy (f (base - 0.78)), A.r "0.022", A.fill "#3b2f2a" ] []
        , circle [ A.cx (f (cx + 0.05)), A.cy (f (base - 0.78)), A.r "0.022", A.fill "#3b2f2a" ] []
        , Svg.path [ A.d ("M" ++ f (cx - 0.06) ++ " " ++ f (base - 0.71) ++ " q0.06 0.05 0.12 0"), A.stroke "#3b2f2a", A.strokeWidth "0.02", A.fill "none", A.strokeLinecap "round" ] []
        , ellipse [ A.cx (f cx), A.cy (f (base - 0.86)), A.rx "0.26", A.ry "0.06", A.fill "#d9ad3f" ] []
        , Svg.path [ A.d ("M" ++ f (cx - 0.13) ++ " " ++ f (base - 0.86) ++ " q0.01 -0.16 0.13 -0.16 q0.12 0 0.13 0.16 z"), A.fill "#e6bd4a" ] []
        , rect [ A.x (f (cx - 0.13)), A.y (f (base - 0.91)), A.width "0.26", A.height "0.04", A.fill "#d64541" ] []
        ]


{-| A cow side on, feet at (0, 0), facing `dir`. `step` lifts alternate
legs as she walks.
-}
cowShape : Float -> Float -> List (Svg msg)
cowShape dir step =
    let
        p ( dx, dy ) =
            f (dir * dx) ++ " " ++ f dy

        leg lx d =
            g []
                [ rect [ A.x (f (dir * lx - 0.04)), A.y (f (-0.3 - d)), A.width "0.08", A.height "0.3", A.fill "#f1ede2" ] []
                , rect [ A.x (f (dir * lx - 0.04)), A.y (f (-0.05 - d)), A.width "0.08", A.height "0.05", A.fill "#4a3c36" ] []
                ]

        spot ( dx, dy ) rx ry =
            ellipse [ A.cx (f (dir * dx)), A.cy (f dy), A.rx (f rx), A.ry (f ry), A.fill "#2f2a30" ] []
    in
    [ leg 0.2 step
    , leg -0.2 -step
    , Svg.path [ A.d ("M" ++ p ( -0.34, -0.5 ) ++ " Q" ++ p ( -0.44, -0.4 ) ++ " " ++ p ( -0.4, -0.24 )), A.stroke "#f1ede2", A.strokeWidth "0.035", A.fill "none", A.strokeLinecap "round" ] []
    , circle [ A.cx (f (dir * -0.4)), A.cy "-0.23", A.r "0.04", A.fill "#2f2a30" ] []
    , ellipse [ A.cx "0", A.cy "-0.42", A.rx "0.36", A.ry "0.19", A.fill "#e4dfd2" ] []
    , ellipse [ A.cx "0", A.cy "-0.44", A.rx "0.35", A.ry "0.17", A.fill "#fbfaf6" ] []
    , spot ( -0.13, -0.47 ) 0.11 0.07
    , spot ( 0.12, -0.4 ) 0.08 0.06
    , spot ( -0.02, -0.33 ) 0.05 0.03
    , ellipse [ A.cx (f (dir * -0.06)), A.cy "-0.25", A.rx "0.07", A.ry "0.04", A.fill "#f2a3b3" ] []
    , leg 0.12 -step
    , leg -0.28 step
    , ellipse [ A.cx (f (dir * 0.32)), A.cy "-0.62", A.rx "0.07", A.ry "0.035", A.fill "#2f2a30", A.transform ("rotate(" ++ f (dir * -20) ++ " " ++ f (dir * 0.32) ++ " -0.62)") ] []
    , Svg.path [ A.d ("M" ++ p ( 0.38, -0.64 ) ++ " q" ++ f (dir * -0.02) ++ " -0.08 " ++ f (dir * 0.03) ++ " -0.1 M" ++ p ( 0.48, -0.64 ) ++ " q" ++ f (dir * 0.02) ++ " -0.08 " ++ f (dir * -0.03) ++ " -0.1"), A.stroke "#efe2b8", A.strokeWidth "0.03", A.fill "none", A.strokeLinecap "round" ] []
    , ellipse [ A.cx (f (dir * 0.43)), A.cy "-0.54", A.rx "0.12", A.ry "0.12", A.fill "#fbfaf6" ] []
    , ellipse [ A.cx (f (dir * 0.5)), A.cy "-0.47", A.rx "0.09", A.ry "0.065", A.fill "#f2a3b3" ] []
    , circle [ A.cx (f (dir * 0.47)), A.cy "-0.47", A.r "0.014", A.fill "#b3566b" ] []
    , circle [ A.cx (f (dir * 0.53)), A.cy "-0.47", A.r "0.014", A.fill "#b3566b" ] []
    , circle [ A.cx (f (dir * 0.43)), A.cy "-0.58", A.r "0.022", A.fill "#2b2433" ] []
    ]


{-| A pink pig side on, feet at (0, 0), with a curly tail.
-}
pigShape : Float -> List (Svg msg)
pigShape dir =
    let
        leg lx =
            rect [ A.x (f (dir * lx - 0.045)), A.y "-0.16", A.width "0.09", A.height "0.16", A.rx "0.03", A.fill "#e98ea2" ] []
    in
    [ leg 0.16
    , leg -0.18
    , Svg.path [ A.d ("M" ++ f (dir * -0.3) ++ " -0.32 q" ++ f (dir * -0.1) ++ " -0.02 " ++ f (dir * -0.08) ++ " -0.08 q" ++ f (dir * 0.02) ++ " -0.05 " ++ f (dir * -0.04) ++ " -0.04"), A.stroke "#e98ea2", A.strokeWidth "0.03", A.fill "none", A.strokeLinecap "round" ] []
    , ellipse [ A.cx "0", A.cy "-0.28", A.rx "0.32", A.ry "0.19", A.fill "#e98ea2" ] []
    , ellipse [ A.cx "0", A.cy "-0.3", A.rx "0.31", A.ry "0.17", A.fill "#f7b3c2" ] []
    , ellipse [ A.cx (f (dir * -0.06)), A.cy "-0.38", A.rx "0.14", A.ry "0.05", A.fill "rgba(255,255,255,0.4)" ] []
    , leg 0.08
    , leg -0.26
    , circle [ A.cx (f (dir * 0.32)), A.cy "-0.36", A.r "0.14", A.fill "#f7b3c2" ] []
    , Svg.polygon [ A.points (f (dir * 0.24) ++ ",-0.46 " ++ f (dir * 0.32) ++ ",-0.56 " ++ f (dir * 0.34) ++ ",-0.46"), A.fill "#e98ea2" ] []
    , ellipse [ A.cx (f (dir * 0.45)), A.cy "-0.33", A.rx "0.05", A.ry "0.065", A.fill "#ee93a7" ] []
    , circle [ A.cx (f (dir * 0.45)), A.cy "-0.35", A.r "0.012", A.fill "#b3566b" ] []
    , circle [ A.cx (f (dir * 0.45)), A.cy "-0.31", A.r "0.012", A.fill "#b3566b" ] []
    , circle [ A.cx (f (dir * 0.35)), A.cy "-0.41", A.r "0.02", A.fill "#2b2433" ] []
    ]


{-| A fluffy sheep side on, feet at (0, 0), with a dark face.
-}
sheepShape : Float -> List (Svg msg)
sheepShape dir =
    let
        leg lx =
            rect [ A.x (f (dir * lx - 0.03)), A.y "-0.22", A.width "0.06", A.height "0.22", A.fill "#3b3540" ] []

        puff ( dx, dy ) r =
            circle [ A.cx (f (dir * dx)), A.cy (f dy), A.r (f r), A.fill "#fbf8f1", A.stroke "#e2dccd", A.strokeWidth "0.02" ] []
    in
    [ leg 0.16, leg -0.18, leg 0.06, leg -0.26 ]
        ++ List.map (\( pt, r ) -> puff pt r) [ ( ( -0.22, -0.36 ), 0.13 ), ( ( -0.06, -0.42 ), 0.15 ), ( ( 0.12, -0.38 ), 0.14 ), ( ( -0.12, -0.26 ), 0.12 ), ( ( 0.06, -0.26 ), 0.12 ), ( ( 0.2, -0.28 ), 0.1 ) ]
        ++ [ ellipse [ A.cx (f (dir * 0.32)), A.cy "-0.4", A.rx "0.09", A.ry "0.12", A.fill "#3b3540" ] []
           , ellipse [ A.cx (f (dir * 0.25)), A.cy "-0.46", A.rx "0.07", A.ry "0.03", A.fill "#3b3540" ] []
           , circle [ A.cx (f (dir * 0.29)), A.cy "-0.5", A.r "0.06", A.fill "#fbf8f1" ] []
           , circle [ A.cx (f (dir * 0.35)), A.cy "-0.42", A.r "0.018", A.fill "#ffffff" ] []
           ]


{-| A white hen, feet at (0, 0).
-}
henShape : Float -> List (Svg msg)
henShape dir =
    [ Svg.path [ A.d ("M" ++ f (dir * -0.02) ++ " -0.03 v0.03 M" ++ f (dir * 0.04) ++ " -0.03 v0.03"), A.stroke "#f2a516", A.strokeWidth "0.025" ] []
    , Svg.polygon [ A.points (f (dir * -0.1) ++ ",-0.14 " ++ f (dir * -0.2) ++ ",-0.26 " ++ f (dir * -0.04) ++ ",-0.18"), A.fill "#ece6d8" ] []
    , ellipse [ A.cx "0", A.cy "-0.12", A.rx "0.13", A.ry "0.1", A.fill "#fbfaf6" ] []
    , ellipse [ A.cx (f (dir * -0.02)), A.cy "-0.12", A.rx "0.06", A.ry "0.04", A.fill "#ece6d8" ] []
    , circle [ A.cx (f (dir * 0.1)), A.cy "-0.22", A.r "0.06", A.fill "#fbfaf6" ] []
    , Svg.path [ A.d ("M" ++ f (dir * 0.07) ++ " -0.27 q" ++ f (dir * 0.02) ++ " -0.05 " ++ f (dir * 0.04) ++ " 0 q" ++ f (dir * 0.02) ++ " -0.05 " ++ f (dir * 0.04) ++ " 0.01"), A.fill "#e0413a" ] []
    , Svg.polygon [ A.points (f (dir * 0.15) ++ ",-0.23 " ++ f (dir * 0.21) ++ ",-0.21 " ++ f (dir * 0.15) ++ ",-0.19"), A.fill "#f2a516" ] []
    , ellipse [ A.cx (f (dir * 0.14)), A.cy "-0.17", A.rx "0.018", A.ry "0.028", A.fill "#e0413a" ] []
    , circle [ A.cx (f (dir * 0.11)), A.cy "-0.23", A.r "0.012", A.fill "#2b2433" ] []
    ]


{-| A fluffy yellow chick, feet at (0, 0).
-}
chickShape : Float -> List (Svg msg)
chickShape dir =
    [ circle [ A.cx "0", A.cy "-0.06", A.r "0.06", A.fill "#ffd23f" ] []
    , circle [ A.cx (f (dir * 0.04)), A.cy "-0.12", A.r "0.04", A.fill "#ffdc5c" ] []
    , Svg.polygon [ A.points (f (dir * 0.075) ++ ",-0.125 " ++ f (dir * 0.11) ++ ",-0.115 " ++ f (dir * 0.075) ++ ",-0.105"), A.fill "#f2a516" ] []
    , circle [ A.cx (f (dir * 0.05)), A.cy "-0.13", A.r "0.008", A.fill "#2b2433" ] []
    ]


{-| A duck floating on the pond, to hop on: white, or a mallard.
-}
duck : Float -> Float -> Int -> Svg msg
duck cx y c =
    let
        mallard =
            modBy 3 c == 1

        ( body, wing, head ) =
            if mallard then
                ( "#b49a7a", "#8f7658", "#2f7d4a" )

            else
                ( "#fbfaf6", "#e4dfd2", "#fbfaf6" )

        dir =
            if modBy 2 c == 0 then
                1

            else
                -1
    in
    g [ A.class "duck" ]
        ([ ellipse [ A.cx (f cx), A.cy (f (y + 0.7)), A.rx "0.42", A.ry "0.12", A.fill "rgba(255,255,255,0.35)" ] []
         , Svg.polygon [ A.points (f (cx - dir * 0.28) ++ "," ++ f (y + 0.5) ++ " " ++ f (cx - dir * 0.42) ++ "," ++ f (y + 0.36) ++ " " ++ f (cx - dir * 0.2) ++ "," ++ f (y + 0.44)), A.fill body ] []
         , ellipse [ A.cx (f cx), A.cy (f (y + 0.56)), A.rx "0.34", A.ry "0.18", A.fill body ] []
         , ellipse [ A.cx (f (cx - dir * 0.04)), A.cy (f (y + 0.52)), A.rx "0.18", A.ry "0.09", A.fill wing ] []
         , circle [ A.cx (f (cx + dir * 0.22)), A.cy (f (y + 0.28)), A.r "0.14", A.fill head ] []
         , ellipse [ A.cx (f (cx + dir * 0.37)), A.cy (f (y + 0.31)), A.rx "0.08", A.ry "0.04", A.fill "#f29a1f" ] []
         , circle [ A.cx (f (cx + dir * 0.26)), A.cy (f (y + 0.25)), A.r "0.022", A.fill "#2b2433" ] []
         ]
            ++ (if mallard then
                    [ rect [ A.x (f (cx + dir * 0.22 - 0.1)), A.y (f (y + 0.4)), A.width "0.2", A.height "0.03", A.fill "#ffffff" ] [] ]

                else
                    []
               )
        )


{-| Hay bales strapped onto a wooden pallet, drifting along the creek.
-}
hayRaft : Float -> Float -> World.Mover -> Svg msg
hayRaft x y m =
    let
        n =
            max 1 (floor (m.len / 0.6))

        w =
            m.len / toFloat n

        bale i =
            let
                bx =
                    x + toFloat i * w + 0.03
            in
            g []
                [ rect [ A.x (f bx), A.y (f (y + 0.16)), A.width (f (w - 0.06)), A.height "0.56", A.rx "0.08", A.fill (if modBy 2 i == 0 then "#e6bd4a" else "#dcb03f") ] []
                , rect [ A.x (f bx), A.y (f (y + 0.16)), A.width (f (w - 0.06)), A.height "0.14", A.rx "0.06", A.fill "#f2cf63" ] []
                , rect [ A.x (f bx), A.y (f (y + 0.34)), A.width (f (w - 0.06)), A.height "0.03", A.fill "#a0763a" ] []
                , rect [ A.x (f bx), A.y (f (y + 0.54)), A.width (f (w - 0.06)), A.height "0.03", A.fill "#a0763a" ] []
                , Svg.path [ A.d ("M" ++ f (bx + 0.08) ++ " " ++ f (y + 0.22) ++ " l0.1 0.03 M" ++ f (bx + w - 0.3) ++ " " ++ f (y + 0.46) ++ " l0.12 -0.02"), A.stroke "#f7dd8a", A.strokeWidth "0.025", A.strokeLinecap "round" ] []
                ]
    in
    g [ A.class "hay-raft" ]
        ([ rect [ A.x (f x), A.y (f (y + 0.6)), A.width (f m.len), A.height "0.3", A.rx "0.06", A.fill "#7a5232" ] []
         , rect [ A.x (f x), A.y (f (y + 0.6)), A.width (f m.len), A.height "0.08", A.fill "#9b6a3c" ] []
         ]
            ++ List.map bale (List.range 0 (n - 1))
        )


{-| A farm pickup: a cab up front and an open bed with a hay bale or
milk churns in the back.
-}
pickupTruck : Float -> Bool -> Float -> Float -> Float -> List (Svg msg)
pickupTruck at right x y len =
    let
        k =
            round (at * 7)

        ( body, dark ) =
            pickOf k [ ( "#d64541", "#b23431" ), ( "#3f7fbf", "#2f6399" ), ( "#6aa84f", "#4f8a3a" ), ( "#f4f1e8", "#d6d1c4" ) ] ( "#d64541", "#b23431" )

        cabX =
            if right then
                x + len - 0.6

            else
                x + 0.08

        bedX =
            if right then
                x + 0.06

            else
                x + 0.6
    in
    [ rect [ A.x (f x), A.y (f (y + 0.3)), A.width (f len), A.height "0.5", A.rx "0.14", A.fill dark ] []
    , rect [ A.x (f x), A.y (f (y + 0.3)), A.width (f len), A.height "0.38", A.rx "0.14", A.fill body ] []
    , rect [ A.x (f cabX), A.y (f (y + 0.0)), A.width "0.52", A.height "0.5", A.rx "0.1", A.fill body ] []
    , rect [ A.x (f (if right then cabX + 0.28 else cabX + 0.06)), A.y (f (y + 0.07)), A.width "0.18", A.height "0.22", A.rx "0.04", A.fill "#cfe8ff" ] []
    , rect [ A.x (f bedX), A.y (f (y + 0.22)), A.width "0.62", A.height "0.14", A.rx "0.04", A.fill dark ] []
    ]
        ++ (if modBy 2 k == 0 then
                [ rect [ A.x (f (bedX + 0.1)), A.y (f (y - 0.02)), A.width "0.42", A.height "0.3", A.rx "0.05", A.fill "#e6bd4a" ] []
                , rect [ A.x (f (bedX + 0.1)), A.y (f (y - 0.02)), A.width "0.42", A.height "0.08", A.rx "0.04", A.fill "#f2cf63" ] []
                , rect [ A.x (f (bedX + 0.22)), A.y (f (y - 0.02)), A.width "0.025", A.height "0.3", A.fill "#a0763a" ] []
                , rect [ A.x (f (bedX + 0.38)), A.y (f (y - 0.02)), A.width "0.025", A.height "0.3", A.fill "#a0763a" ] []
                ]

            else
                List.concatMap
                    (\i ->
                        let
                            mx =
                                bedX + 0.1 + toFloat i * 0.22
                        in
                        [ rect [ A.x (f mx), A.y (f (y - 0.04)), A.width "0.18", A.height "0.32", A.rx "0.05", A.fill "#c9d2d9" ] []
                        , rect [ A.x (f (mx + 0.04)), A.y (f (y - 0.1)), A.width "0.1", A.height "0.08", A.rx "0.02", A.fill "#a9b5bf" ] []
                        , rect [ A.x (f mx), A.y (f (y + 0.08)), A.width "0.18", A.height "0.03", A.fill "#8f9ba5" ] []
                        ]
                    )
                    [ 0, 1 ]
           )


{-| A cow wandering down the farm lane, a bell round her neck.
-}
cowWalking : Bool -> Float -> Float -> Float -> Float -> List (Svg msg)
cowWalking right t x y len =
    let
        dir =
            if right then
                1

            else
                -1

        cx =
            x + len / 2

        step =
            abs (sin (t * 10 + x * 3)) * 0.06
    in
    [ g [ A.transform ("translate(" ++ f cx ++ " " ++ f (y + 0.9) ++ ") scale(1.3)") ]
        (cowShape dir step
            ++ [ circle [ A.cx (f (dir * 0.34)), A.cy "-0.4", A.r "0.04", A.fill "#ffd23f", A.stroke "#c49a35", A.strokeWidth "0.015" ] [] ]
        )
    ]


{-| A combine harvester: a wide yellow header with a turning reel up
front, a red body, a glass cab and an unloading pipe out the back.
-}
combineHarvester : Bool -> Float -> Float -> Float -> Float -> List (Svg msg)
combineHarvester right t x y len =
    let
        headX =
            if right then
                x + len - 0.55

            else
                x

        bodyX =
            if right then
                x

            else
                x + 0.5

        bodyW =
            len - 0.5

        cabX =
            if right then
                bodyX + bodyW - 0.58

            else
                bodyX + 0.08

        reelX =
            headX + 0.28

        reelY =
            y + 0.36

        spoke i =
            let
                a =
                    t * 6 + toFloat i * pi / 3
            in
            Svg.path [ A.d ("M" ++ f reelX ++ " " ++ f reelY ++ " l" ++ f (cos a * 0.26) ++ " " ++ f (sin a * 0.26)), A.stroke "#7a6a2a", A.strokeWidth "0.03", A.strokeLinecap "round" ] []

        pipeStart =
            if right then
                bodyX + 0.3

            else
                bodyX + bodyW - 0.3

        back =
            if right then
                -1

            else
                1
    in
    [ rect [ A.x (f bodyX), A.y (f (y + 0.12)), A.width (f bodyW), A.height "0.7", A.rx "0.16", A.fill "#a82b27" ] []
    , rect [ A.x (f bodyX), A.y (f (y + 0.12)), A.width (f bodyW), A.height "0.54", A.rx "0.16", A.fill "#d64541" ] []
    , rect [ A.x (f (if right then bodyX + 0.12 else bodyX + bodyW - 0.92)), A.y (f (y - 0.1)), A.width "0.8", A.height "0.34", A.rx "0.08", A.fill "#b23431" ] []
    , rect [ A.x (f (if right then bodyX + 0.16 else bodyX + bodyW - 0.88)), A.y (f (y - 0.14)), A.width "0.72", A.height "0.1", A.rx "0.04", A.fill "#f2cf63" ] []
    , Svg.path [ A.d ("M" ++ f pipeStart ++ " " ++ f (y + 0.0) ++ " l" ++ f (back * 0.5) ++ " -0.28"), A.stroke "#8f9ba5", A.strokeWidth "0.08", A.strokeLinecap "round" ] []
    , rect [ A.x (f cabX), A.y (f (y - 0.3)), A.width "0.5", A.height "0.48", A.rx "0.08", A.fill "#b23431" ] []
    , rect [ A.x (f (cabX + 0.06)), A.y (f (y - 0.24)), A.width "0.38", A.height "0.32", A.rx "0.05", A.fill "#cfe8ff" ] []
    , rect [ A.x (f (cabX + 0.04)), A.y (f (y - 0.34)), A.width "0.42", A.height "0.06", A.rx "0.03", A.fill "#f4f1e8" ] []
    , circle [ A.cx (f (bodyX + bodyW / 2)), A.cy (f (y + 0.7)), A.r "0.24", A.fill "#2c2f3a" ] []
    , circle [ A.cx (f (bodyX + bodyW / 2)), A.cy (f (y + 0.7)), A.r "0.1", A.fill "#f2cf63" ] []
    , rect [ A.x (f headX), A.y (f (y + 0.38)), A.width "0.55", A.height "0.46", A.rx "0.06", A.fill "#d9a92a" ] []
    , rect [ A.x (f headX), A.y (f (y + 0.38)), A.width "0.55", A.height "0.12", A.rx "0.05", A.fill "#f2cf63" ] []
    , Svg.path [ A.d ("M" ++ f headX ++ " " ++ f (y + 0.62) ++ " h0.55 M" ++ f headX ++ " " ++ f (y + 0.74) ++ " h0.55"), A.stroke "#a8801c", A.strokeWidth "0.025" ] []
    , circle [ A.cx (f reelX), A.cy (f reelY), A.r "0.27", A.fill "none", A.stroke "#e6bd4a", A.strokeWidth "0.04" ] []
    ]
        ++ List.map spoke (List.range 0 5)
        ++ [ circle [ A.cx (f reelX), A.cy (f reelY), A.r "0.05", A.fill "#7a6a2a" ] [] ]
