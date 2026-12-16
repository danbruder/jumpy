module World exposing
    ( Hit(..)
    , levelCode
    , readLevelCode
    , Kind(..)
    , Mover
    , Row
    , World
    , check
    , cols
    , difficulty
    , drift
    , ensure
    , hash
    , init
    , moverX
    , row
    , trainX
    , trainWarning
    , blocked
    , burger
    , doubleDecker
    , hotDog
    , f1
    , iceCream
    , bacon
    , egg
    , sushi
    , tractor
    , snowplow
    , sleigh
    , present
    , buggy
    , fireTruck
    , ambulance
    , toothbrush
    , birthdayCar
    , birthdayTruck
    , starCar
    , paradeFloat
    , cupcakeCar
    , donutCar
    , macaronCar
    , cakeTruck
    , candy
    , graveyard
    , campground
    , camperVan
    , rv
    , farm
    , pickup
    , cow
    , combine
    , pirate
    , rollingBarrel
    , treasureWagon
    , carriage
    , statueCart
    , birthday
    , birthdaySign
    , boulder
    , pumpkin
    , ghost
    , cottonCandy
    , rainbowTruck
    , makiRoll
    , police
    , pizzaVan
    , taxi
    , ladybug
    , crab
    , surfVan
    , cruise
    , raceLane
    , zone
    , purpleCoin
    , rainbowCoin
    , initWith
    , allZones
    , dailyZones
    , zoneStart
    , tanker
    , schoolBus
    , scooter
    , waterTaxi
    , dino
    , shroomCar
    , logTruck
    , moonRover
    , ufo
    , defaultZones
    , submerged
    , sinkingSoon
    , initPlan
    , planGoal
    )

{-| The world: an endless stack of rows built from a seed. Every page that
plays the same seed builds exactly the same rows, and every moving thing's
place is a function of the round's clock, so four browsers see the same
traffic without the server simulating anything.

Rows count up from 0 (the start line). Columns 0 to 10 are playable;
movers wrap around a longer loop so they enter and leave off screen.

-}

import Array exposing (Array)
import Bitwise


cols : Int
cols =
    11


{-| Special vehicle looks (ordinary cars are 0 to 5).
-}
hotDog : Int
hotDog =
    6


burger : Int
burger =
    7


doubleDecker : Int
doubleDecker =
    8


{-| More snacks on wheels: an ice cream truck, a rasher of bacon and a
fried egg.
-}
iceCream : Int
iceCream =
    10


bacon : Int
bacon =
    11


egg : Int
egg =
    12


{-| A sushi car: only rolls through Sakura Valley.
-}
sushi : Int
sushi =
    13


{-| Each zone's own specials. -}
tractor : Int
tractor =
    14


snowplow : Int
snowplow =
    15


sleigh : Int
sleigh =
    16


present : Int
present =
    17


buggy : Int
buggy =
    18


fireTruck : Int
fireTruck =
    19


boulder : Int
boulder =
    20


pumpkin : Int
pumpkin =
    21


ghost : Int
ghost =
    22


cottonCandy : Int
cottonCandy =
    23


rainbowTruck : Int
rainbowTruck =
    24


makiRoll : Int
makiRoll =
    25


police : Int
police =
    26


pizzaVan : Int
pizzaVan =
    27


taxi : Int
taxi =
    28


ladybug : Int
ladybug =
    29


crab : Int
crab =
    30


surfVan : Int
surfVan =
    31


tanker : Int
tanker =
    32


schoolBus : Int
schoolBus =
    33


dino : Int
dino =
    35


shroomCar : Int
shroomCar =
    36


logTruck : Int
logTruck =
    37


{-| The Moon's own: a six-wheeled rover and a little flying saucer.
-}
moonRover : Int
moonRover =
    38


ufo : Int
ufo =
    39


{-| The legendary toothbrush car: golden, sparkly and very, very rare.
Any world's truck lane might get one.
-}
toothbrush : Int
toothbrush =
    41


{-| The Birthday world's own: a little car with a cake on its roof and a
truck carrying a giant wrapped present.
-}
birthdayCar : Int
birthdayCar =
    42


birthdayTruck : Int
birthdayTruck =
    43


{-| The Fourth of July's own: a star-spangled car and a parade float.
-}
starCar : Int
starCar =
    44


paradeFloat : Int
paradeFloat =
    45


{-| Candy World's own: only desserts drive here. Cupcakes, donuts and
macarons on wheels, and trucks carrying a whole layer cake.
-}
cupcakeCar : Int
cupcakeCar =
    46


donutCar : Int
donutCar =
    47


macaronCar : Int
macaronCar =
    48


cakeTruck : Int
cakeTruck =
    49


{-| The Ancient Graveyard (16): old, mossy and misty rather than spooky.
Statues and gravestones stand where trees would, the roads are cobbled,
and old carriages and carts hauling statues roll along them.
-}
graveyard : Int
graveyard =
    16


carriage : Int
carriage =
    50


statueCart : Int
statueCart =
    51


{-| The Campground (17): tents and campfires where trees would be,
floating backpacks for lily pads, canoes for logs, and nothing but
campers on the roads (little camper vans and big RVs).
-}
campground : Int
campground =
    17


camperVan : Int
camperVan =
    52


rv : Int
rv =
    53


{-| The Farm (18): red barns, silos, hay bales and farm animals where
trees would be, ducks for lily pads, hay-bale rafts for logs, and farm
traffic only: pickups and cows in the car lanes, tractors and combine
harvesters in the truck lanes.
-}
farm : Int
farm =
    18


pickup : Int
pickup =
    54


cow : Int
cow =
    55


combine : Int
combine =
    56


{-| Pirate Cove (19): wooden docks to hop along, treasure chests,
barrels, cannons and flag masts where trees would be, a choppy sea with
little pirate ships for logs and floating barrels for lily pads, and
harbour roads with rolling barrels and treasure wagons.
-}
pirate : Int
pirate =
    19


rollingBarrel : Int
rollingBarrel =
    60


treasureWagon : Int
treasureWagon =
    61


{-| Candy World (15): dessert cars only, rivers of chocolate cake batter
with Swiss-roll logs, candy canes for trees and popsicle trains.
-}
candy : Int
candy =
    15


{-| The Birthday world (13). It isn't one you pick: once in a long while
it takes a zone's place, as a surprise. Its traffic is friendly (cars stop
for you), its trees are cakes, its logs are candles, and 15 rows in
there's a big Happy Birthday sign.
-}
birthday : Int
birthday =
    13


{-| The row of the Happy Birthday sign, if row y is it.
-}
birthdaySign : Row -> Bool
birthdaySign r =
    r.zone == birthday && modBy zoneLength r.y == 15


{-| An ambulance, out as often as the fire trucks.
-}
ambulance : Int
ambulance =
    40


scooter : Int
scooter =
    34


{-| A water taxi on a city river (the look of a floater).
-}
waterTaxi : Int
waterTaxi =
    2


{-| A cruise ship on a city river (the look of a floater).
-}
cruise : Int
cruise =
    1


{-| A Formula 1 car: one to a lane, rare and very fast.
-}
f1 : Int
f1 =
    9


raceLane : Row -> Bool
raceLane r =
    r.kind == Road && List.any (\m -> m.look == f1) r.movers


type Kind
    = Grass
    | Road
    | River
    | Rail


type alias Mover =
    { at : Float
    , len : Float
    , look : Int
    , sinks : Bool
    }


type alias Row =
    { y : Int
    , kind : Kind
    , trees : List Int
    , pads : List Int
    , dir : Float
    , speed : Float
    , movers : List Mover
    , period : Float
    , phase : Float
    , look : Int
    , coins : List Int
    , zone : Int
    , entry : Bool
    }


type alias World =
    { seed : Int
    , zones : List Int
    , rows : Array Row
    , gen : Gen
    , plan : Array ( Char, Int )
    }


type alias Gen =
    { kind : Kind
    , left : Int
    , lastRiverDir : Float
    , n : Int
    }



-- RANDOM: a 32-bit hash, the same on every page.


imul : Int -> Int -> Int
imul a b =
    let
        ah =
            Bitwise.and (Bitwise.shiftRightZfBy 16 a) 0xFFFF

        al =
            Bitwise.and a 0xFFFF

        bh =
            Bitwise.and (Bitwise.shiftRightZfBy 16 b) 0xFFFF

        bl =
            Bitwise.and b 0xFFFF
    in
    Bitwise.shiftRightZfBy 0 (al * bl + Bitwise.shiftLeftBy 16 (ah * bl + al * bh))


hash : Int -> Int -> Int
hash a b =
    let
        h1 =
            imul (Bitwise.xor a (imul b 0x9E3779B1)) 0x85EBCA6B

        h2 =
            imul (Bitwise.xor h1 (Bitwise.shiftRightZfBy 13 h1)) 0xC2B2AE35
    in
    Bitwise.shiftRightZfBy 0 (Bitwise.xor h2 (Bitwise.shiftRightZfBy 16 h2))


{-| A number in [0, 1) for row `y`, draw `k`.
-}
rand : Int -> Int -> Int -> Float
rand seed y k =
    toFloat (hash (hash seed (y + 7919)) k) / 4294967296


pick : Float -> Int -> Int -> Int
pick r lo hi =
    lo + min (hi - lo) (floor (r * toFloat (hi - lo + 1)))


{-| 0 at the start, 1 by row 600: a gentle ramp.
-}
difficulty : Int -> Float
difficulty y =
    clamp 0 1 (toFloat y / 600)



-- BUILDING ROWS


init : Int -> World
init seed =
    initWith defaultZones seed


{-| A world that goes through only these zones (in world order). An empty
list means all of them.
-}
initWith : List Int -> Int -> World
initWith zs seed =
    let
        picked =
            List.filter (\z -> List.member z zs) allZones
    in
    ensure 80
        { seed = seed
        , zones =
            if List.isEmpty picked then
                defaultZones

            else
                picked
        , rows = Array.empty
        , gen = { kind = Grass, left = 4, lastRiverDir = 1, n = 0 }
        , plan = Array.empty
        }


{-| A level someone built: their rows in order (bottom first), each a
letter and its own world. Letters: g grass, t trees, r road, f busy road,
x race lane, w river, p lily pads, l rail. Row 0 is the start, the rows
follow, then a finish row, then a hedge you can't get past. Traffic comes
from `seed`.
-}
initPlan : List ( Char, Int ) -> Int -> World
initPlan pieces seed =
    ensure (List.length pieces + 6)
        { seed = seed
        , zones = List.map Tuple.second pieces |> List.take 1
        , rows = Array.empty
        , gen = { kind = Grass, left = 0, lastRiverDir = 1, n = 0 }
        , plan = Array.fromList pieces
        }


{-| The finish row of a built level (nothing for an endless world).
-}
planGoal : World -> Maybe Int
planGoal world =
    if Array.isEmpty world.plan then
        Nothing

    else
        Just (Array.length world.plan + 1)


{-| Every zone, in the order a world goes through them: meadow (0), the
Farm (18), beach
(9), city (10), desert (2), volcano (4), snow (1), night (3), the Ancient
Graveyard (16), Fourth of
July (14), sakura (6), the Campground (17), Pirate Cove (19), Crimson Forest (11), North Pole (7), the Moon (12),
Candy World (15), Birthday Bash (13), Rainbow Realm (5). Birthday Bash is
off unless you pick it; either way it also turns up now and then by
surprise (see `zoneAt`).
-}
allZones : List Int
allZones =
    [ 0, 18, 9, 10, 2, 4, 1, 3, 16, 14, 6, 17, 19, 11, 7, 12, 15, 13, 5 ]


{-| The zones on until someone picks their own: everything but the
Crimson Forest, the Moon and Birthday Bash, which you turn on yourself.
-}
defaultZones : List Int
defaultZones =
    List.filter (\z -> z /= 11 && z /= 12 && z /= birthday) allZones


{-| The daily challenge's worlds: every world that's on by default, in
world order, the same as a fresh solo run. Only the rows change from day
to day (they come from the day's seed), so everyone gets the same road.
-}
dailyZones : List Int
dailyZones =
    defaultZones


{-| Make sure rows up to `y` exist.
-}
ensure : Int -> World -> World
ensure y world =
    if Array.length world.rows > y + 1 then
        world

    else
        ensure y (next world)


next : World -> World
next world =
    if Array.isEmpty world.plan then
        nextEndless world

    else
        nextPlanned world


nextPlanned : World -> World
nextPlanned world =
    let
        y =
            Array.length world.rows

        r =
            rand world.seed y

        g =
            world.gen

        prev =
            Array.get (y - 1) world.rows

        n =
            Array.length world.plan

        ( piece, rowZone ) =
            if y == 0 then
                ( 'o', Array.get 0 world.plan |> Maybe.map Tuple.second |> Maybe.withDefault 0 )

            else if y == n + 1 then
                ( 'o', Array.get (n - 1) world.plan |> Maybe.map Tuple.second |> Maybe.withDefault 0 )

            else if y > n + 1 then
                ( 'h', Array.get (n - 1) world.plan |> Maybe.map Tuple.second |> Maybe.withDefault 0 )

            else
                Array.get (y - 1) world.plan |> Maybe.withDefault ( 'g', 0 )

        -- Try a few rolls of the dice until a row comes out the way it
        -- was asked for (a road that isn't a race lane, a river with logs).
        until ok kind =
            let
                go k =
                    let
                        tried =
                            build (hash world.seed (y * 131 + k)) (always rowZone) y kind g prev
                    in
                    if ok tried || k > 40 then
                        tried

                    else
                        go (k + 1)
            in
            go 0

        grassRow =
            build world.seed (always rowZone) y Grass g prev

        prevPads =
            prev |> Maybe.map .pads |> Maybe.withDefault []

        made0 =
            case piece of
                'o' ->
                    { grassRow | trees = [] }

                'h' ->
                    { grassRow | trees = List.range 0 (cols - 1) }

                't' ->
                    let
                        -- A thicket with a few gaps, one of them lined up
                        -- with a gap below when there's a thicket there.
                        gapBelow =
                            case prev of
                                Just p ->
                                    if p.kind == Grass && List.length p.trees > 4 then
                                        List.filter (\c -> not (List.member c p.trees)) (List.range 0 (cols - 1)) |> List.head |> Maybe.map List.singleton |> Maybe.withDefault []

                                    else
                                        []

                                Nothing ->
                                    []

                        open =
                            pick (r 12) 0 (cols - 1) :: pick (r 13) 0 (cols - 1) :: pick (r 14) 0 (cols - 1) :: gapBelow ++ prevPads
                    in
                    { grassRow | trees = List.filter (\c -> not (List.member c open)) (List.range 0 (cols - 1)) }

                'r' ->
                    until (\m -> not (raceLane m) && m.speed < 6) Road

                'f' ->
                    let
                        m =
                            until (\x -> not (raceLane x) && List.length x.movers >= 3) Road
                    in
                    { m | speed = m.speed * 1.5 + 1.5 }

                'x' ->
                    let
                        m =
                            until (always True) Road
                    in
                    { m | speed = 13, movers = [ { at = r 17 * f1Cycle * 0.2, len = 1.9, look = f1, sinks = False } ] }

                'w' ->
                    until (\m -> m.speed > 0) River

                'p' ->
                    let
                        m =
                            until (always True) River

                        blockedBelow =
                            prev |> Maybe.map .trees |> Maybe.withDefault []

                        pads =
                            List.range 0 6
                                |> List.map (\i -> pick (r (50 + i)) 0 (cols - 1))
                                |> List.filter (\c -> not (List.member c blockedBelow))
                                |> unique
                    in
                    { m
                        | speed = 0
                        , movers = []
                        , pads =
                            if List.length pads < 2 then
                                List.filter (\c -> not (List.member c blockedBelow)) (List.range 0 (cols - 1)) |> List.take 3

                            else
                                pads
                    }

                'l' ->
                    until (always True) Rail

                _ ->
                    grassRow

        -- No coins in built levels: they'd be too easy to farm.
        -- A new world starts with bunting, like a zone border.
        made =
            { made0 | coins = [], entry = made0.kind == Grass && (prev |> Maybe.map (\p -> p.zone /= rowZone) |> Maybe.withDefault False) }
    in
    { world
        | rows = Array.push made world.rows
        , gen =
            { kind = made.kind
            , left = 0
            , lastRiverDir = if made.kind == River && made.speed > 0 then made.dir else g.lastRiverDir
            , n = g.n + 1
            }
    }


nextEndless : World -> World
nextEndless world =
    let
        y =
            Array.length world.rows

        r =
            rand world.seed y

        d =
            difficulty y

        g =
            world.gen

        prev =
            Array.get (y - 1) world.rows

        ( kind0, left0 ) =
            if g.left > 0 then
                ( g.kind, g.left - 1 )

            else if g.kind /= Grass then
                -- A breather between hazards (shorter as it gets harder).
                ( Grass, pick (r 1) 0 (if d > 0.5 then 1 else 2) )

            else
                let
                    k =
                        r 2

                    -- Each zone leans its own way: deserts and cities are
                    -- mostly road, the beach, rainbow and volcano mostly
                    -- water (or lava), sakura loves its trains.
                    ( railP, roadP ) =
                        case zoneAt world.seed world.zones y of
                            13 ->
                                ( 0.0, 0.6 )

                            14 ->
                                ( 0.18, 0.62 )

                            15 ->
                                ( 0.24, 0.6 )

                            16 ->
                                ( 0.15, 0.58 )

                            17 ->
                                ( 0.12, 0.52 )

                            18 ->
                                ( 0.12, 0.55 )

                            19 ->
                                -- Pirates love the sea, and there are no trains.
                                ( 0.0, 0.45 )

                            9 ->
                                ( 0.1, 0.45 )

                            2 ->
                                ( 0.22, 0.85 )

                            6 ->
                                ( 0.32, 0.7 )

                            10 ->
                                ( 0.24, 0.8 )

                            5 ->
                                ( 0.1, 0.45 )

                            4 ->
                                ( 0.14, 0.5 )

                            12 ->
                                ( 0.16, 0.55 )

                            3 ->
                                ( 0.2, 0.72 )

                            _ ->
                                ( 0.2, 0.6 )
                in
                if y > 12 && k < railP then
                    ( Rail, pick (r 3) 0 1 )

                else if k < roadP then
                    -- Roads widen slowly: two lanes at most to start, three
                    -- from about row 100, four from about 300, five from 500.
                    ( Road, pick (r 3) 0 (1 + round (3 * d)) )

                else
                    ( River, pick (r 3) 0 2 )

        -- Zone borders are grass, so each zone's hazards stay its own.
        ( kind, left ) =
            if gateway y || (zoneAt world.seed world.zones y == birthday && modBy zoneLength y == 15) then
                ( Grass, 0 )

            else
                ( kind0, left0 )

        made =
            build world.seed (zoneAt world.seed world.zones) y kind g prev |> withCoins (r 80) (r 81)
    in
    { world
        | rows = Array.push made world.rows
        , gen =
            { kind = kind
            , left = left
            , lastRiverDir = if kind == River && made.speed > 0 then made.dir else g.lastRiverDir
            , n = g.n + 1
            }
    }


build : Int -> (Int -> Int) -> Int -> Kind -> Gen -> Maybe Row -> Row
build seed zoneOf y kind g prev =
    let
        isCity =
            zoneOf y == 10

        r =
            rand seed y

        d =
            difficulty y

        dir =
            if r 10 < 0.5 then
                1

            else
                -1

        base =
            { y = y, kind = kind, trees = [], pads = [], dir = dir, speed = 0, movers = [], period = 0, phase = 0, look = pick (r 11) 0 999, coins = [], zone = zoneOf y, entry = zoneStart y && zoneOf (y - 1) /= zoneOf y }
    in
    case kind of
        Grass ->
            if y < 3 || (base.zone == birthday && modBy zoneLength y == 15) then
                -- The start, and the Birthday world's party row.
                { base | trees = [] }

            else
                let
                    -- One column always stays open, and nothing grows in
                    -- front of a lily pad.
                    open =
                        pick (r 12) 1 9

                    avoid =
                        open :: (prev |> Maybe.map .pads |> Maybe.withDefault [])

                    -- The graveyard is crowded with statues and stones.
                    count =
                        if base.zone == graveyard then
                            pick (r 13) 1 (3 + round (2 * d))

                        else
                            pick (r 13) 0 (2 + round (2 * d))

                    trees =
                        List.range 0 (count - 1)
                            |> List.map (\i -> pick (r (20 + i)) 0 (cols - 1))
                            |> List.filter (\c -> not (List.member c avoid))
                in
                { base | trees = unique trees }

        Road ->
            let
                truck =
                    r 14 < 0.3

                len =
                    if truck then
                        2.3

                    else
                        1.3

                speed =
                    (if truck then
                        1.4

                     else
                        2.0
                    )
                        + r 15 * 1.6
                        + d * 2.4

                n =
                    pick (r 16) 2 (if truck then 3 else 4)

                z =
                    zoneOf y

                -- Each zone has its own specials: a long one for truck
                -- lanes and a short one for car lanes. City stretches
                -- have the double-decker and taxis. Hot dogs and burgers
                -- turn up anywhere.
                zoneTruck i =
                    if isCity then
                        if r (80 + i) < 0.3 then
                            doubleDecker

                        else if r (80 + i) < 0.45 then
                            fireTruck

                        else if r (80 + i) < 0.6 then
                            ambulance

                        else if r (80 + i) < 0.8 then
                            schoolBus

                        else
                            tanker

                    else
                        case z of
                            0 ->
                                if r (80 + i) < 0.35 then
                                    iceCream

                                else
                                    tractor

                            1 ->
                                snowplow

                            7 ->
                                sleigh

                            2 ->
                                if r (80 + i) < 0.5 then
                                    iceCream

                                else
                                    tanker

                            4 ->
                                if r (80 + i) < 0.5 then
                                    fireTruck

                                else
                                    ambulance

                            8 ->
                                ghost

                            11 ->
                                logTruck

                            12 ->
                                moonRover

                            14 ->
                                paradeFloat

                            16 ->
                                statueCart

                            9 ->
                                surfVan

                            5 ->
                                rainbowTruck

                            6 ->
                                makiRoll

                            _ ->
                                pizzaVan

                zoneCar i =
                    if isCity then
                        Just
                            (if r (85 + i) < 0.5 then
                                taxi

                             else if r (85 + i) < 0.75 then
                                police

                             else
                                scooter
                            )

                    else
                        case z of
                            0 ->
                                Just ladybug

                            1 ->
                                Nothing

                            7 ->
                                Just present

                            2 ->
                                Just buggy

                            4 ->
                                Just (if r (85 + i) < 0.5 then dino else boulder)

                            8 ->
                                Just pumpkin

                            11 ->
                                Just shroomCar

                            12 ->
                                Just ufo

                            14 ->
                                Just starCar

                            16 ->
                                Just carriage

                            9 ->
                                Just crab

                            5 ->
                                Just cottonCandy

                            6 ->
                                Just sushi

                            _ ->
                                Just police

                look i =
                    let
                        k =
                            r (60 + i)
                    in
                    if truck && r (90 + i) < 0.012 then
                        toothbrush

                    else if truck && k < 0.07 then
                        hotDog

                    else if truck && k < 0.2 then
                        zoneTruck i

                    else if not truck && k < 0.12 then
                        burger

                    else
                        case ( truck || k >= 0.22, zoneCar i ) of
                            ( False, Just special ) ->
                                special

                            _ ->
                                pick (r (30 + i)) 0 5
            in
            if z == birthday then
                -- Only birthday cars and trucks here.
                { base | speed = speed * 0.85, movers = spread (r 17) n len (cycleFor len) (\_ -> if truck then birthdayTruck else birthdayCar) (\i -> r (40 + i)) }

            else if z == campground then
                -- Campers only: vans in the car lanes, RVs in the truck lanes.
                { base | speed = speed * 0.9, movers = spread (r 17) n len (cycleFor len) (\_ -> if truck then rv else camperVan) (\i -> r (40 + i)) }

            else if z == pirate then
                -- Barrels roll along the harbour; trucks are treasure wagons.
                { base | speed = speed * 0.9, movers = spread (r 17) n len (cycleFor len) (\_ -> if truck then treasureWagon else rollingBarrel) (\i -> r (40 + i)) }

            else if z == farm then
                -- Farm traffic only: pickups and the odd cow in the car
                -- lanes, tractors and combines in the truck lanes.
                { base | speed = speed * 0.85, movers = spread (r 17) n len (cycleFor len) (\i -> if truck then (if r (60 + i) < 0.55 then tractor else combine) else if r (60 + i) < 0.6 then pickup else cow) (\i -> r (40 + i)) }

            else if z == candy then
                -- Desserts only: no race cars, no bacon.
                { base | speed = speed, movers = spread (r 17) n len (cycleFor len) (\i -> dessert truck (r (60 + i))) (\i -> r (40 + i)) }

            else if y >= 8 && r 23 < 0.02 then
                -- Breakfast: very rare, and bacon and eggs come together.
                { base | speed = speed, movers = spread (r 17) 4 1.3 (cycleFor 1.3) (\i -> if modBy 2 i == 0 then bacon else egg) (\i -> r (40 + i)) }

            else if y >= 8 && r 19 < 0.045 then
                -- A race lane: empty, until a race car screams through.
                { base | speed = 13 + d * 3, movers = [ { at = r 17 * f1Cycle, len = 1.9, look = f1, sinks = False } ] }

            else
                { base | speed = speed, movers = spread (r 17) n len (cycleFor len) look (\i -> r (40 + i)) }

        River ->
            let
                padsRow =
                    r 18 < 0.18 && (prev |> Maybe.map (\p -> p.kind /= River || p.speed > 0) |> Maybe.withDefault True)

                blockedBelow =
                    prev |> Maybe.map .trees |> Maybe.withDefault []
            in
            if padsRow then
                let
                    pads =
                        List.range 0 6
                            |> List.map (\i -> pick (r (50 + i)) 0 (cols - 1))
                            |> List.filter (\c -> not (List.member c blockedBelow))
                            |> unique
                in
                { base
                    | pads =
                        if List.length pads < 2 then
                            [ 3, 7 ]

                        else
                            pads
                }

            else
                let
                    len =
                        toFloat (pick (r 19) 2 (4 - round d)) + 0.2

                    riverDir =
                        if g.kind == River then
                            -g.lastRiverDir

                        else
                            dir
                in
                if isCity && r 21 < 0.08 then
                    -- A cruise ship: one long, slow, steady ride.
                    { base
                        | dir = riverDir
                        , speed = 0.8 + r 15 * 0.6 + d * 0.8
                        , movers = spread (r 17) 2 5.4 20 (always cruise) (\i -> r (40 + i))
                    }

                else
                    { base
                        | dir = riverDir
                        , speed = 0.9 + r 15 * 1.2 + d * 1.4
                        , movers =
                            spread (r 17) 3 len 20 (always (if isCity && r 22 < 0.35 then waterTaxi else 0)) (\i -> r (40 + i))
                                -- Deeper in, some logs bob under now and then.
                                |> List.indexedMap (\i m -> { m | sinks = y > 60 && i > 0 && r (70 + i) < (if zoneOf y == 4 then 0.4 else 0.2) })
                    }

        Rail ->
            { base | period = 4 + r 15 * 3.5 - d * 1.2, phase = r 16 * 10 }


{-| Now and then a coin to grab, on grass or road.
-}
withCoins : Float -> Float -> Row -> Row
withCoins chance where_ r =
    let
        c =
            pick where_ 0 (cols - 1)
    in
    if r.y >= 3 && chance < 0.24 && (r.kind == Grass || r.kind == Road) && not (List.member c r.trees) then
        { r | coins = [ c ] }

    else
        r


{-| Is this row's coin a rare metallic purple one (worth 5)? About 1
coin in 13, picked from the row's own dice so every page agrees.
-}
purpleCoin : Row -> Bool
purpleCoin r =
    not (rainbowCoin r) && modBy 13 (r.look * 7 + r.y * 5) == 0


{-| Is this row's coin the super-rare rainbow diamond coin (worth 20)?
About 1 coin in 60.
-}
rainbowCoin : Row -> Bool
rainbowCoin r =
    modBy 60 (r.look * 3 + r.y * 11 + 17) == 0


{-| Which zone row y is in, for a world going through these zones (in
order, 30 rows each, then round again).
-}
zone : List Int -> Int -> Int
zone zs y =
    let
        n =
            max 1 (List.length zs)
    in
    List.drop (modBy n (max 0 y // zoneLength)) zs |> List.head |> Maybe.withDefault 0


{-| Which dessert drives in a Candy World lane, from a roll of the dice.
-}
dessert : Bool -> Float -> Int
dessert truck k =
    if truck then
        if k < 0.6 then
            cakeTruck

        else
            iceCream

    else if k < 0.28 then
        cupcakeCar

    else if k < 0.54 then
        donutCar

    else if k < 0.8 then
        macaronCar

    else
        cottonCandy


{-| The zone row y is really in: usually `zone`, but about one zone in
forty (never the first) is the Birthday world instead, for that seed.
-}
zoneAt : Int -> List Int -> Int -> Int
zoneAt seed zs y =
    let
        k =
            max 0 y // zoneLength
    in
    if k >= 1 && toFloat (hash (hash seed 0xB17D) k) / 4294967296 < 0.025 then
        birthday

    else
        zone zs y


{-| Rows in a zone.
-}
zoneLength : Int
zoneLength =
    30


{-| Whether row y is within a zone's gateway: its first two rows or the
last row before it. Gateways are always grass, so a zone's roads and
rivers never spill into the next, and every border is a breather.
-}
gateway : Int -> Bool
gateway y =
    let
        m =
            modBy zoneLength y
    in
    y >= zoneLength - 1 && (m <= 1 || m == zoneLength - 1)


{-| The first row of a zone (not the very start).
-}
zoneStart : Int -> Bool
zoneStart y =
    y >= zoneLength && modBy zoneLength y == 0


sinkPhase : Float -> Mover -> Float
sinkPhase t m =
    loop (t + m.at * 0.37) 10


{-| A sinking log is under water.
-}
submerged : Float -> Mover -> Bool
submerged t m =
    m.sinks && sinkPhase t m > 8.4 && sinkPhase t m < 9.6


{-| A sinking log is about to go under (it shudders).
-}
sinkingSoon : Float -> Mover -> Bool
sinkingSoon t m =
    m.sinks && sinkPhase t m > 7.4 && sinkPhase t m <= 8.4


{-| A race car laps a long way off screen, so it only shows up now and then.
-}
f1Cycle : Float
f1Cycle =
    150


cycleFor : Float -> Float
cycleFor len =
    if len > 2 then
        24

    else
        21


{-| `n` movers of length `len`, evenly-ish around a loop of `cycle`.
-}
spread : Float -> Int -> Float -> Float -> (Int -> Int) -> (Int -> Float) -> List Mover
spread start n len cycle look jitter =
    let
        gap =
            cycle / toFloat n
    in
    List.range 0 (n - 1)
        |> List.map
            (\i ->
                { at = start * cycle + toFloat i * gap + (jitter i - 0.5) * max 0 (gap - len - 2.5)
                , len = len
                , look = look i
                , sinks = False
                }
            )


unique : List Int -> List Int
unique =
    List.foldr
        (\c acc ->
            if List.member c acc then
                acc

            else
                c :: acc
        )
        []



-- WHERE THINGS ARE AT TIME t (seconds into the round)


row : Int -> World -> Row
row y world =
    case Array.get y world.rows of
        Just r ->
            r

        Nothing ->
            -- Behind the start: a hedge of trees.
            { y = y, kind = Grass, trees = List.range 0 (cols - 1), pads = [], dir = 1, speed = 0, movers = [], period = 0, phase = 0, look = abs y * 37, coins = [], zone = 0, entry = False }


loop : Float -> Float -> Float
loop x m =
    x - m * toFloat (floor (x / m))


{-| The left edge of a mover at time `t`.
-}
moverX : Row -> Float -> Mover -> Float
moverX r t m =
    let
        cycle =
            if r.kind == River then
                20

            else if m.look == f1 then
                f1Cycle

            else
                cycleFor m.len

        margin =
            (cycle - toFloat cols) / 2
    in
    loop (m.at + r.dir * r.speed * t) cycle - margin


trainLen : Float
trainLen =
    16


trainSpeed : Float
trainSpeed =
    26


{-| The train's left edge, if it's anywhere near the screen.
-}
trainX : Row -> Float -> Maybe Float
trainX r t =
    let
        tau =
            loop (t + r.phase) r.period

        travelled =
            trainSpeed * tau
    in
    if travelled > toFloat cols + trainLen + 8 then
        Nothing

    else if r.dir > 0 then
        Just (-trainLen - 4 + travelled)

    else
        Just (toFloat cols + 4 - travelled)


{-| The signal flashes for the last 1.3s before a train.
-}
trainWarning : Row -> Float -> Bool
trainWarning r t =
    let
        tau =
            loop (t + r.phase) r.period
    in
    tau > r.period - 1.3 || tau < 0.9



-- WHAT HAPPENS TO A HOPPER


type Hit
    = Safe
    | Squashed
    | Splash
    | Swept
    | Train


overlaps : Float -> Float -> Float -> Float -> Bool
overlaps a1 a2 b1 b2 =
    a1 < b2 && b1 < a2


{-| What happens to a hopper standing at (x, y) at time t.
-}
check : World -> Float -> Float -> Int -> Hit
check world t x y =
    let
        r =
            row y world
    in
    case r.kind of
        Grass ->
            Safe

        Road ->
            if r.zone == birthday then
                -- Birthday traffic always stops to let you cross.
                Safe

            else if List.any (\m -> overlaps (x + 0.22) (x + 0.78) (moverX r t m + 0.05) (moverX r t m + m.len - 0.05)) r.movers then
                Squashed

            else
                Safe

        Rail ->
            case trainX r t of
                Just tx ->
                    if overlaps (x + 0.15) (x + 0.85) tx (tx + trainLen) then
                        Train

                    else
                        Safe

                Nothing ->
                    Safe

        River ->
            if x < -0.45 || x > toFloat cols - 0.55 then
                Swept

            else if r.speed == 0 then
                if List.member (round x) r.pads && abs (x - toFloat (round x)) < 0.3 then
                    Safe

                else
                    Splash

            else if List.any (\m -> not (submerged t m) && onLog (moverX r t m) m.len (x + 0.5)) r.movers then
                Safe

            else
                Splash


{-| How far a log carries you in `dt` seconds.
-}
drift : World -> Int -> Float -> Float
drift world y dt =
    let
        r =
            row y world
    in
    if r.kind == River then
        r.dir * r.speed * dt

    else
        0


{-| A tree (or the edge of the world) is in the way.
-}
blocked : World -> Float -> Int -> Bool
blocked world x y =
    let
        c =
            round x
    in
    c < 0 || c > cols - 1 || List.member c (row y world).trees


onLog : Float -> Float -> Float -> Bool
onLog mx len c =
    c > mx - 0.05 && c < mx + len + 0.05


-- LEVEL CODES


{-| A level as one short code a friend can type: the seed and the worlds it
goes through, packed together (worlds as bits above the 31-bit seed) and
written in base 36, like "K3F9QZ2A".
-}
levelCode : Int -> List Int -> String
levelCode seed zones =
    let
        mask =
            List.foldl (\z acc -> Bitwise.or acc (Bitwise.shiftLeftBy z 1)) 0 (List.filter (\z -> List.member z allZones) zones)
    in
    toBase36 (mask * 2147483648 + modBy 2147483648 seed)


{-| A typed code back to its seed and worlds. Spaces, dashes and case don't
matter; a code naming no real world is no level.
-}
readLevelCode : String -> Maybe ( Int, List Int )
readLevelCode raw =
    let
        clean =
            String.toUpper raw |> String.filter Char.isAlphaNum

        digit c =
            let
                n =
                    Char.toCode c
            in
            if n >= 48 && n <= 57 then
                n - 48

            else
                n - 55

        value =
            String.foldl (\c acc -> acc * 36 + digit c) 0 clean

        seed =
            modBy 2147483648 value

        mask =
            round (toFloat (value - seed) / 2147483648)

        zones =
            List.filter (\z -> Bitwise.and mask (Bitwise.shiftLeftBy z 1) /= 0) allZones

        known =
            List.foldl (\z acc -> Bitwise.or acc (Bitwise.shiftLeftBy z 1)) 0 zones
    in
    if clean == "" || String.length clean > 10 || seed > 2147483647 || List.isEmpty zones || known /= mask then
        Nothing

    else
        Just ( seed, zones )


toBase36 : Int -> String
toBase36 n =
    let
        d =
            modBy 36 n

        c =
            if d < 10 then
                Char.fromCode (48 + d)

            else
                Char.fromCode (55 + d)

        rest =
            round (toFloat (n - d) / 36)
    in
    if rest == 0 then
        String.fromChar c

    else
        toBase36 rest ++ String.fromChar c
