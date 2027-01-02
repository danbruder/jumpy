port module Main exposing (main)

{-| Jump!: hop forward across roads, rivers and rails for as long as you
can. Solo runs play entirely on this page (offline too); party rooms share
one seeded world with up to three friends over a websocket.
-}

import Admin
import Browser
import Builder
import Browser.Events
import Browser.Navigation as Nav
import Daily
import Dict exposing (Dict)
import Draw
import Html exposing (..)
import Html.Attributes as A exposing (class, classList)
import Html.Events as E
import Http
import Ideas
import Json.Decode as D
import Json.Encode as JE
import Level
import Set exposing (Set)
import Svg
import Svg.Attributes as SA
import Time
import Url exposing (Url)
import World exposing (World)



-- PORTS


port wsOpen : String -> Cmd msg


port wsClose : () -> Cmd msg


port wsSend : JE.Value -> Cmd msg


{-| A signed-in player's solo run, over the live socket, for friends to watch.
-}
port soloSend : JE.Value -> Cmd msg


port wsMessage : (D.Value -> msg) -> Sub msg


port wsStatus : (Bool -> msg) -> Sub msg


port netStatus : (Bool -> msg) -> Sub msg


port swipe : (String -> msg) -> Sub msg


port saveName : String -> Cmd msg


port saveBest : Int -> Cmd msg


{-| This device's run count and total, for the average.
-}
port saveRuns : { runs : Int, total : Int, recent : List Int } -> Cmd msg


{-| Queued in the browser and sent when there's a connection.
-}
port submitScore : { name : String, score : Int, daily : String } -> Cmd msg


{-| Coins, the hoppers you own, and the one you play as.
-}
port saveWallet : { coins : Int, owned : List String, skin : String } -> Cmd msg


{-| The zones you've picked for your worlds.
-}
port saveBiomes : List Int -> Cmd msg


port saveDaily : { date : String, best : Int } -> Cmd msg


port setMuted : Bool -> Cmd msg


{-| The browser offers "install" (Android, desktop Chrome).
-}
port installReady : (Bool -> msg) -> Sub msg


port promptInstall : () -> Cmd msg


port dismissInstall : () -> Cmd msg


port topScores : (D.Value -> msg) -> Sub msg


port sound : String -> Cmd msg


{-| Remember who's signed in (empty strings: nobody).
-}
port saveAccount : { token : String, name : String } -> Cmd msg


{-| The live view, pushed over the page's live socket whenever it changes:
how many are playing, who's online, your friends, the scores' version.
-}
port live : (D.Value -> msg) -> Sub msg


{-| The page's local date, sent when it changes (midnight, or waking up a
tab left open overnight).
-}
port newDay : (String -> msg) -> Sub msg


port copyText : String -> Cmd msg


{-| Remember starred levels on this device. -}
port saveFavs : List Fav -> Cmd msg


{-| Remember the levels you built on this device. -}
port saveLevels : List Level.Saved -> Cmd msg


{-| While a run is on, a new deploy doesn't reload the page.
-}
port busy : Bool -> Cmd msg


{-| Join a video call (static/index.html hands it to Piper): this room's, or
with `who` the one around that player's solo runs.
-}
port callOpen : { room : String, pid : String, who : Maybe String } -> Cmd msg


{-| Hang up, if we're in one.
-}
port callClose : () -> Cmd msg


{-| The call this page is in: `{ id, error }`, both nullable.
-}
port callChanged : (D.Value -> msg) -> Sub msg


{-| How much of the window the game has: a call can take the top or a side.
-}
port gameArea : ({ w : Float, h : Float } -> msg) -> Sub msg



-- MODEL


type Page
    = Home
    | Solo
    | Daily
    | Party String
    | AdminPage
    | Leaderboard
    | Favorites
    | BuilderPage
    | LevelPlay String
    | FriendPage String
    | WatchBuild String
    | IdeasPage


{-| A starred level: its seed and the worlds it goes through. -}
type alias Fav =
    { seed : Int, zones : List Int, at : Float }


{-| Your record: best run, how many runs, and their total (for the
average). Signed in, it's your account's across every device, matching the
leaderboard; as a guest, this device's.
-}
type alias Stats =
    { best : Int, runs : Int, total : Int, recent : List Int, wins : Int }


{-| A friend's page: what your own Me page shows, for them. -}
type alias FriendInfo =
    { name : String, skin : String, stats : Stats, levels : List { code : String, name : String } }


type alias Flags =
    { name : String
    , best : Int
    , pid : String
    , w : Float
    , h : Float
    , online : Bool
    , now : Float
    , origin : String
    , coins : Int
    , owned : List String
    , skin : String
    , favs : List Fav
    , levels : List Level.Saved
    , biomes : List Int
    , muted : Bool
    , today : String
    , dailyBest : Int
    , runs : Int
    , total : Int
    , recent : List Int
    , install : String
    , token : String
    , account : String
    , fresh : List Int
    , calls : Bool
    }


type alias Hopper =
    { x : Float
    , y : Int
    , fromX : Float
    , fromY : Int
    , hop : Float
    , facing : Int
    , best : Int
    , dead : Maybe ( String, Float )
    , queued : Maybe Int
    }


type alias Fx =
    { x : Float, y : Float, kind : String, at : Float }


type alias Run =
    { world : World
    , startAt : Float
    , me : Hopper
    , fog : Float
    , cam : Float
    , camX : Float
    , lastT : Float
    , sentAt : Float
    , fx : List Fx
    , slot : Maybe Int
    , watching : Bool
    , round : Int
    , moved : Bool
    , newBest : Bool
    , taken : Set ( Int, Int )
    , got : Int
    , cheered : Bool
    , race : Bool
    , explore : Bool
    }


type alias Seat =
    { slot : Int
    , name : String
    , online : Bool
    , playing : Bool
    , alive : Bool
    , best : Int
    , how : Maybe String
    , skin : String
    , wins : Int
    , calling : Bool
    }


type alias Room =
    { id : String
    , phase : String
    , round : Int
    , seed : Int
    , startAt : Float
    , now : Float
    , you : Maybe Int
    , full : Bool
    , seats : List Seat
    , mode : String
    , zones : List Int
    , level : Maybe String
    , goal : Int

    -- Only when watching a solo run.
    , call : Maybe SoloCall
    }


{-| The video call around someone's solo runs: its id, whose runs, who else is
in it, and whether the server knows we are.
-}
type alias SoloCall =
    { id : String, who : String, names : List String, inside : Bool }


type alias Other =
    { x : Float, y : Float, tx : Float, ty : Float, best : Int }


type alias Score =
    { name : String, score : Int, online : Bool, wins : Int }


{-| The sign-in and friends sheets.
-}
type Panel
    = ClaimP
    | LoginP
    | RememberP
    | FriendsP
    | ModeP
    | FeedbackP


{-| The feedback sheet: what kind of note, what it says, and whether it
went through.
-}
type alias Feedback =
    { kind : String, text : String, sent : Bool }


emptyFeedback : Feedback
emptyFeedback =
    { kind = "idea", text = "", sent = False }


type alias Form =
    { name : String, pass : String, code : String, error : Maybe String, busy : Bool }


emptyForm : Form
emptyForm =
    { name = "", pass = "", code = "", error = Nothing, busy = False }


type alias Friend =
    { name : String, status : String, online : Bool, inRoom : Bool, roomFull : Bool, roomMode : String, solo : Bool, building : Maybe ( String, String ) }


type alias Account =
    { name : String, coins : Int, owned : List String, skin : String, zones : Maybe (List Int), admin : Bool }


type alias Model =
    { key : Nav.Key
    , origin : String
    , page : Page
    , name : String
    , draft : String
    , best : Int
    , pid : String
    , w : Float
    , h : Float
    , online : Bool
    , top : Maybe (List Score)
    , now : Float
    , backdrop : World
    , backStart : Float
    , run : Maybe Run
    , room : Maybe Room
    , offset : Maybe Float
    , connected : Bool
    , joined : Bool
    , notice : Maybe String
    , others : Dict Int Other
    , copied : Bool
    , code : String
    , busyNow : Bool
    , coins : Int
    , owned : List String
    , skin : String
    , favs : List Fav
    , level : Maybe Fav
    , favSeed : String
    , favNote : Maybe String
    , copiedSeed : Maybe Fav
    , biomes : List Int
    , fresh : List Int
    , muted : Bool
    , today : String
    , stats : Maybe Stats
    , localRuns : Stats
    , dailyBest : Int
    , dailyTop : Maybe (List Score)
    , board : String
    , full : List Score
    , fullMore : Bool
    , fullLoading : Bool
    , shop : Bool
    , shopTab : String
    , shopFilter : String
    , install : String
    , emotes : List Emote
    , toast : Maybe ( String, Float )
    , banner : Maybe ( Int, Float )
    , cheerSign : Maybe ( String, Float )
    , live : Maybe ( Int, Int )
    , token : String
    , account : Maybe String
    , admin : Bool
    , adminView : Admin.Model
    , ideas : Ideas.Model
    , panel : Maybe Panel
    , form : Form
    , friends : List Friend
    , friendDraft : String
    , feedback : Feedback
    , suggest : List String
    , onlineNames : List String
    , scoresVersion : Maybe Int
    , explore : Bool
    , watchers : Int
    , watcherNames : List String
    , says : List Say
    , invite : Maybe { from : String, room : String, at : Float }
    , invited : List String
    , sayDraft : String
    , sayNote : Maybe ( String, Float )
    , cheers : List Cheer
    , builder : Builder.Model
    , levels : List Level.Saved
    , levelNote : Maybe String
    , levelDraft : String
    , copiedLevel : Maybe String
    , friendLevels : List FriendLevel
    , levelTab : LevelTab
    , levelQueue : LevelChanges
    , levelSent : LevelChanges
    , levelBusy : Bool
    , confirmRemove : Maybe String
    , friendInfo : Maybe (Result String FriendInfo)
    , watchB : Maybe ( String, Builder.Model )
    , levelTimes : Maybe (List ( String, Int ))
    , levelBack : String
    , codeBox : Bool

    -- Whether there are video calls here, the room whose call this page is
    -- in, and why the last one ended.
    , calls : Bool
    , call : Maybe String
    , callNote : Maybe ( String, Float )

    -- The call around our own solo runs.
    , soloCall : Maybe SoloCall
    }


{-| Level changes not on the server yet: saved (or renamed) and taken out.
-}
type alias LevelChanges =
    { add : List Level.Saved, remove : List String }


noChanges : LevelChanges
noChanges =
    { add = [], remove = [] }


{-| The tabs on the levels page. -}
type LevelTab
    = FavTab
    | MadeTab
    | FriendsTab


{-| A level a friend built. -}
type alias FriendLevel =
    { by : String, code : String, name : String }


{-| The live view: counts, friends, who's online, new scores.
-}
gotLive : D.Value -> Model -> ( Model, Cmd Msg )
gotLive v model =
    case D.decodeValue liveDecoder v of
        Ok l ->
            let
                newScores =
                    model.scoresVersion /= Nothing && model.scoresVersion /= Just l.scores

                next =
                    syncWatch
                        { model
                            | live = Just ( l.players, l.rooms )
                            , onlineNames = l.online
                            , friends =
                                if l.signedIn then
                                    l.friends

                                else
                                    model.friends
                            , scoresVersion = Just l.scores
                            , watchers = l.watchers
                            , watcherNames = l.watcherNames
                            , soloCall = l.call
                        }
            in
            ( next
            , Cmd.batch
                [ if newScores then
                    Cmd.batch [ fetchScores, fetchDaily model.today ]

                  else
                    Cmd.none
                , if isSoloRun model.page && rings model model.soloCall l.call then
                    sound "call"

                  else
                    Cmd.none
                , if isSoloRun model.page then
                    tellCall next

                  else
                    Cmd.none
                ]
            )

        Err _ ->
            ( model, Cmd.none )


{-| An emoji a watcher sent to cheer you on, floating up your screen.
-}
type alias Cheer =
    { e : Int, from : String, at : Float }


{-| A message a watching friend sent, shown at the top of your screen.
-}
type alias Say =
    { from : String, text : String, at : Float }


type alias Emote =
    { slot : Int, e : Int, at : Float }


{-| Hoppers to play as: id, name, price in coins.
-}
skins : List ( String, String, Int )
skins =
    [ ( "pip", "Pip", 0 )
    , ( "bunny", "Bunny", 10 )
    , ( "pig", "Pig", 15 )
    , ( "dog", "Dog", 15 )
    , ( "panda", "Panda", 20 )
    , ( "fish", "Fish", 20 )
    , ( "penguin", "Penguin", 20 )
    , ( "tropical", "Tropical Fish", 25 )
    , ( "turtle", "Sea Turtle", 30 )
    , ( "squid", "Squid", 40 )
    , ( "fox", "Fox", 25 )
    , ( "parrot", "Parrot", 25 )
    , ( "giraffe", "Giraffe", 30 )
    , ( "peppermint", "Peppermint", 30 )
    , ( "dragon", "Dragon", 35 )
    , ( "lion", "Lion", 35 )
    , ( "frog", "Frog", 40 )
    , ( "ninja", "Ninja", 45 )
    , ( "pirate", "Pirate", 50 )
    , ( "hotsauce", "Hot Sauce", 50 )
    , ( "dolphin", "Dolphin", 55 )
    , ( "whale", "Whale", 65 )
    , ( "astronaut", "Astronaut", 70 )
    , ( "unicorn", "Unicorn", 60 )
    , ( "duck", "Duck", 80 )
    , ( "lava", "Lava", 90 )
    , ( "ev", "Sizzle Sue", 100 )
    , ( "cat", "Cat", 120 )
    , ( "robot", "Robot", 200 )
    ]


{-| A hopper that was removed from the shop falls back to Pip.
-}
knownSkin : String -> String
knownSkin skin =
    if List.any (\( k, _, _ ) -> k == skin) skins then
        skin

    else
        "pip"


{-| Hoppers taken out of the shop give back what they cost: the price
goes back into Jumpbux and the hopper leaves the owned list.
-}
refundRemoved : Int -> List String -> ( Int, List String )
refundRemoved coins owned =
    let
        removed =
            [ ( "starship", 150 ) ]

        back =
            List.filter (\( k, _ ) -> List.member k owned) removed
                |> List.map Tuple.second
                |> List.sum
    in
    ( coins + back, List.filter (\k -> not (List.any (\( r, _ ) -> r == k) removed)) owned )


emojis : List String
emojis =
    [ "👋", "😂", "😱", "🔥", "🫧", "👍" ]


emojiAt : Int -> String
emojiAt i =
    List.drop i emojis |> List.head |> Maybe.withDefault "👋"


main : Program Flags Model Msg
main =
    Browser.application
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        , onUrlRequest = LinkClicked
        , onUrlChange = UrlChanged
        }


init : Flags -> Url -> Nav.Key -> ( Model, Cmd Msg )
init flags url key =
    let
        model =
            { key = key
            , origin = flags.origin
            , page = Home
            , name = flags.name
            , draft = flags.name
            , best = flags.best
            , stats = Nothing
            , localRuns = { best = flags.best, runs = flags.runs, total = flags.total, recent = flags.recent, wins = 0 }
            , pid = flags.pid
            , w = flags.w
            , h = flags.h
            , online = flags.online
            , top = Nothing
            , now = flags.now
            , backdrop = World.init 20261208
            , backStart = flags.now
            , run = Nothing
            , room = Nothing
            , offset = Nothing
            , connected = False
            , joined = False
            , notice = Nothing
            , others = Dict.empty
            , copied = False
            , code = ""
            , busyNow = False
            , coins = Tuple.first (refundRemoved flags.coins flags.owned)
            , owned = Tuple.second (refundRemoved flags.coins flags.owned)
            , skin = knownSkin flags.skin
            , favs = flags.favs
            , level = Nothing
            , favSeed = ""
            , favNote = Nothing
            , copiedSeed = Nothing
            , biomes =
                if List.isEmpty (List.filter (\z -> List.member z flags.biomes) World.allZones) then
                    World.defaultZones

                else
                    List.filter (\z -> List.member z flags.biomes) World.allZones
            , fresh = flags.fresh
            , muted = flags.muted
            , today = flags.today
            , dailyBest = flags.dailyBest
            , dailyTop = Nothing
            , board = "daily"
            , full = []
            , fullMore = False
            , fullLoading = False
            , shop = False
            , shopTab = "hoppers"
            , shopFilter = "all"
            , install = flags.install
            , emotes = []
            , toast = Nothing
            , banner = Nothing
            , cheerSign = Nothing
            , live = Nothing
            , token = flags.token
            , admin = False
            , adminView = Tuple.first (Admin.init "")
            , ideas = Ideas.empty
            , account =
                if flags.token /= "" && flags.account /= "" then
                    Just flags.account

                else
                    Nothing
            , panel = Nothing
            , form = emptyForm
            , friends = []
            , friendDraft = ""
            , feedback = emptyFeedback
            , suggest = []
            , onlineNames = []
            , scoresVersion = Nothing
            , explore = False
            , watchers = 0
            , watcherNames = []
            , says = []
            , invite = Nothing
            , invited = []
            , sayDraft = ""
            , sayNote = Nothing
            , cheers = []
            , builder = Builder.init
            , levels = flags.levels
            , levelNote = Nothing
            , levelDraft = ""
            , copiedLevel = Nothing
            , friendLevels = []
            , levelTab = MadeTab
            , levelQueue = noChanges
            , levelSent = noChanges
            , levelBusy = False
            , confirmRemove = Nothing
            , friendInfo = Nothing
            , watchB = Nothing
            , levelTimes = Nothing
            , levelBack = "/"
            , codeBox = False
            , calls = flags.calls
            , call = Nothing
            , callNote = Nothing
            , soloCall = Nothing
            }

        ( routed, cmd ) =
            route url model
    in
    ( routed
    , Cmd.batch
        [ cmd
        , if List.member "starship" flags.owned then
            -- Only this device: a signed-in account gets its own refund
            -- when it loads, so it is never paid twice.
            saveWallet { coins = routed.coins, owned = routed.owned, skin = routed.skin }

          else
            Cmd.none
        , fetchScores
        , fetchDaily flags.today
        , if flags.token /= "" && flags.online then
            rpc "me" [ ( "token", JE.string flags.token ) ] GotMe (D.field "account" accountDecoder)

          else if flags.name /= "" && flags.online then
            -- A guest name someone has claimed since can't be used any more.
            rpc "cleanName" [ ( "name", JE.string flags.name ) ] GuestChecked (D.field "claimed" D.bool)

          else
            Cmd.none
        ]
    )


route : Url -> Model -> ( Model, Cmd Msg )
route url model =
    let
        left =
            { model | run = Nothing, room = Nothing, others = Dict.empty, joined = False, connected = False, notice = Nothing, offset = Nothing, level = Nothing, favNote = Nothing, copiedSeed = Nothing }

        -- The call with your watchers carries on into your next run, and ends
        -- when you stop playing.
        soloLeaving =
            Cmd.batch
                [ soloSend (JE.object [ ( "type", JE.string "soloEnd" ) ])
                , case String.split "/" (String.dropLeft 1 url.path) of
                    [ "play" ] ->
                        Cmd.none

                    [ "daily" ] ->
                        Cmd.none

                    [ "level", _ ] ->
                        Cmd.none

                    _ ->
                        callClose ()
                ]

        leaving =
            case model.page of
                Party _ ->
                    -- The call is the room's: it ends for you with the room.
                    Cmd.batch [ wsClose (), callClose () ]

                Solo ->
                    soloLeaving

                Daily ->
                    soloLeaving

                LevelPlay _ ->
                    soloLeaving

                BuilderPage ->
                    soloSend (JE.object [ ( "type", JE.string "buildEnd" ) ])

                _ ->
                    Cmd.none
    in
    case String.split "/" (String.dropLeft 1 url.path) of
        [ "play" ] ->
            ( startSolo { left | page = Solo, level = model.level }, leaving )

        [ "daily" ] ->
            ( startSolo { left | page = Daily }, leaving )

        [ "leaderboard" ] ->
            ( { left | page = Leaderboard, full = [], fullMore = False, fullLoading = True, shop = False }, Cmd.batch [ leaving, fetchFull model 0 ] )

        [ "favorites" ] ->
            route { url | path = "/me" } model

        [ "levels" ] ->
            route { url | path = "/me" } model

        [ "watchbuild", n ] ->
            let
                name =
                    Url.percentDecode n |> Maybe.withDefault n
            in
            ( syncWatch { left | page = WatchBuild name, shop = False, watchB = Nothing }, leaving )

        [ "friend", n ] ->
            let
                name =
                    Url.percentDecode n |> Maybe.withDefault n
            in
            ( { left | page = FriendPage name, shop = False, friendInfo = Nothing }
            , Cmd.batch [ leaving, fetchFriendInfo model name ]
            )

        [ "me" ] ->
            ( { left | page = Favorites, shop = False }, Cmd.batch [ leaving, syncFavs model [], syncLevels model model.levels [], fetchFriendLevels model ] )

        [ "build" ] ->
            let
                b =
                    model.builder
            in
            withBuildState
                ( { left
                    | page = BuilderPage
                    , shop = False
                    , builder =
                        if b.editing == Nothing && String.trim b.name == "" then
                            { b | name = defaultLevelName model }

                        else
                            b
                  }
                , leaving
                )

        [ "build", c ] ->
            let
                lc =
                    Url.percentDecode c |> Maybe.withDefault c
            in
            case Builder.fromCode lc (List.filter (\l -> l.code == lc) model.levels |> List.head) of
                Just b ->
                    withBuildState ( { left | page = BuilderPage, builder = ownedZone model b, shop = False }, leaving )

                Nothing ->
                    ( { left | page = BuilderPage, shop = False }, leaving )

        [ "level", c ] ->
            let
                lc =
                    Url.percentDecode c |> Maybe.withDefault c
            in
            case Level.parse lc of
                Just _ ->
                    let
                        -- Back goes where you came from: the builder only
                        -- if you were building it, never for a friend's.
                        back =
                            case model.page of
                                BuilderPage ->
                                    "/build"

                                Favorites ->
                                    "/me"

                                LevelPlay _ ->
                                    model.levelBack

                                _ ->
                                    "/"
                    in
                    ( startSolo { left | page = LevelPlay lc, shop = False, levelBack = back, levelTimes = Nothing }
                    , Cmd.batch [ leaving, levelTimesRpc "levelTimes" [ ( "code", JE.string lc ) ] ]
                    )

                Nothing ->
                    ( { left | page = Home, notice = Just "That level code didn't work.", shop = False }, Cmd.batch [ leaving, fetchScores, fetchDaily model.today ] )

        [ "ideas" ] ->
            let
                ( iv, cmd ) =
                    if model.account /= Nothing then
                        Ideas.load model.token

                    else
                        ( Ideas.empty, Cmd.none )
            in
            ( { left | page = IdeasPage, ideas = iv, shop = False }, Cmd.batch [ leaving, Cmd.map IdeasMsg cmd ] )

        [ "admin" ] ->
            let
                ( av, cmd ) =
                    Admin.init model.token
            in
            ( { left | page = AdminPage, adminView = av, shop = False }, Cmd.batch [ leaving, Cmd.map AdminMsg cmd ] )

        [ "watch", who ] ->
            let
                id =
                    "watch/" ++ (Url.percentDecode who |> Maybe.withDefault who)
            in
            if model.page == Party id then
                ( model, Cmd.none )

            else
                ( { left | page = Party id, backdrop = World.init 7, backStart = model.now }
                , Cmd.batch [ leaving, wsOpen id ]
                )

        [ "r", id ] ->
            if model.page == Party id then
                ( model, Cmd.none )

            else
                ( { left | page = Party id, backdrop = World.init (World.hash 77 (String.length id * 31 + idNumber id)), backStart = model.now }
                , Cmd.batch [ leaving, wsOpen id ]
                )

        _ ->
            ( { left | page = Home, shop = False }, Cmd.batch [ leaving, fetchScores, fetchDaily model.today ] )


idNumber : String -> Int
idNumber id =
    String.foldl (\c acc -> World.hash acc (Char.toCode c)) 1 id


newHopper : Float -> Hopper
newHopper x =
    { x = x, y = 0, fromX = x, fromY = 0, hop = 1, facing = 0, best = 0, dead = Nothing, queued = Nothing }


startSolo : Model -> Model
startSolo model =
    { model
        | run =
            Just
                { world =
                    case ( model.page, Maybe.andThen Level.parse (builtCode model) ) of
                      ( Daily, _ ) ->
                        World.initWith World.dailyZones (Daily.seed model.today)

                      ( LevelPlay _, Just rows ) ->
                        Level.world rows

                      _ ->
                        case model.level of
                            Just fav ->
                                World.initWith fav.zones fav.seed

                            Nothing ->
                                World.initWith (myZones model) (modBy 2147483647 (round model.now))
                , startAt = model.now
                , me = newHopper 5
                , fog = -5
                , cam = 2.5
                , camX = 5.5
                , lastT = 0
                , sentAt = 0
                , fx = []
                , slot = Nothing
                , watching = False
                , round = 0
                , moved = False
                , newBest = False
                , taken = Set.empty
                , got = 0
                , cheered = False
                , race = False
                , explore = model.explore && model.page == Solo
                }
    }


{-| The code of the built level being played, if that's what's on.
-}
builtCode : Model -> Maybe String
builtCode model =
    case model.page of
        LevelPlay c ->
            Just c

        _ ->
            Nothing


{-| Where each seat starts on the line.
-}
startCol : Int -> Float
startCol slot =
    case slot of
        0 ->
            4

        1 ->
            6

        2 ->
            3

        _ ->
            7


startParty : Room -> Model -> Model
startParty room model =
    let
        mine =
            room.you
                |> Maybe.andThen (\s -> List.filter (\seat -> seat.slot == s) room.seats |> List.head)
                |> Maybe.map .playing
                |> Maybe.withDefault False

        slot =
            Maybe.withDefault 0 room.you

        me =
            newHopper (startCol slot)
    in
    { model
        | run =
            Just
                { world =
                    case Maybe.andThen Level.parse room.level of
                        Just rows ->
                            Level.world rows

                        Nothing ->
                            World.initWith room.zones room.seed
                , startAt = room.startAt
                , me =
                    if mine then
                        me

                    else
                        { me | dead = Just ( "waiting", 0 ) }
                , fog = -5
                , cam = 2.5
                , camX = 5.5
                , lastT = -10
                , sentAt = 0
                , fx = []
                , slot = room.you
                , watching = not mine
                , round = room.round
                , moved = False
                , newBest = False
                , taken = Set.empty
                , got = 0
                , cheered = False
                , race = room.mode == "race"
                , explore = False
                }
        , emotes = []
        , toast = Nothing
        , others =
            room.seats
                |> List.filter (\s -> s.playing && Just s.slot /= room.you)
                |> List.map (\s -> ( s.slot, { x = startCol s.slot, y = 0, tx = startCol s.slot, ty = 0, best = 0 } ))
                |> Dict.fromList
    }



-- UPDATE


type Msg
    = Frame Time.Posix
    | Key String
    | Swipe String
    | Resized { w : Float, h : Float }
    | StartCall
    | CallChanged D.Value
    | LinkClicked Browser.UrlRequest
    | UrlChanged Url
    | Go String
    | AdminMsg Admin.Msg
    | IdeasMsg Ideas.Msg
    | Draft String
    | SaveName
    | NameChecked String (Result Http.Error ( String, Bool ))
    | CreateRoom String
    | TypeCode String
    | JoinCode
    | RoomFound (Result Http.Error String)
    | RoomCreated (Result Http.Error String)
    | GotScores (Result Http.Error (List Score))
    | PushedScores D.Value
    | WsMessage D.Value
    | WsStatus Bool
    | NetStatus Bool
    | Live D.Value
    | StartRound
    | Again
    | Copy
    | OpenShop
    | OpenPanel Panel
    | ClosePanel
    | FeedbackKind String
    | FeedbackText String
    | SendFeedback
    | FeedbackSent (Result String ())
    | FormName String
    | FormPass String
    | SubmitForm
    | GotAuth Panel (Result String { token : String, account : Account })
    | GotMe (Result String Account)
    | LogOut
    | FriendDraft String
    | GotSuggest String (Result String (List String))
    | AddNamed String
    | AddFriend
    | FriendAction String String
    | GotFriends (Result String (List Friend))
    | GotStats (Result String Stats)
    | FriendDone (Result String ())
    | JoinFriend String
    | GotFriendRoom (Result String String)
    | GuestChecked (Result String Bool)
    | CloseShop
    | ShopTab String
    | OpenWorlds
    | ShopFilter String
    | Wear String
    | ToggleBiome Int
    | BuyWorld Int
    | Buy String Int
    | ToggleMute
    | ToggleExplore
    | ShowBoard String
    | ShowFull String
    | LoadMore
    | GotFull Int (Result Http.Error ( List Score, Bool ))
    | GotDaily (Result Http.Error (List Score))
    | SendEmote Int
    | SayDraft String
    | SaySend
    | InviteFriend String
    | Invited String (Result String ())
    | AcceptInvite
    | DismissInvite
    | NewDay String
    | ToggleFav
    | ToggleFavDaily
    | GotFavs (Result String (List Fav))
    | FavSeedInput String
    | AddSeed
    | CopySeed Fav
    | PlayFav Fav
    | BuilderMsg Builder.Msg
    | GotLevels (Result String (List Level.Saved))
    | LevelsSaved (Result String (List Level.Saved))
    | RemoveLevel String
    | CopyLevel String
    | LevelDraft String
    | AddLevelCode
    | GotFriendLevels (Result String (List FriendLevel))
    | OpenLevels LevelTab
    | ToggleCodeBox
    | RemixLevel String String
    | AskRemove (Maybe String)
    | OpenFriend String
    | GotFriendInfo (Result String FriendInfo)
    | GotLevelTimes (Result String (List ( String, Int )))
    | RaceLevel String
    | Unfav Fav
    | InstallReady Bool
    | Install
    | DismissInstall
    | NoOp


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Frame posix ->
            frame (toFloat (Time.posixToMillis posix)) model

        Key k ->
            case direction k of
                Just d ->
                    hop d model

                Nothing ->
                    if (k == "Enter" || k == " ") && soloOver model then
                        update Again model

                    else
                        ( model, Cmd.none )

        Swipe s ->
            case direction s of
                Just d ->
                    hop d model

                Nothing ->
                    ( model, Cmd.none )

        Resized to ->
            ( { model | w = to.w, h = to.h }, Cmd.none )

        StartCall ->
            case ( soloCallHere model, model.page ) of
                ( Just c, _ ) ->
                    ( { model | callNote = Nothing }, callOpen { room = c.id, pid = model.pid, who = Just c.who } )

                ( Nothing, Party id ) ->
                    ( { model | callNote = Nothing }, callOpen { room = id, pid = model.pid, who = Nothing } )

                _ ->
                    ( model, Cmd.none )

        CallChanged v ->
            let
                now =
                    D.decodeValue (D.field "id" D.string) v |> Result.toMaybe

                next =
                    { model
                        | call = now
                        , callNote = D.decodeValue (D.field "error" D.string) v |> Result.toMaybe |> Maybe.map (\why -> ( why, model.now ))
                    }
            in
            ( next
            , if model.call /= Nothing && now == Nothing then
                -- We may have left the page the call was on, so both sockets
                -- hear it.
                Cmd.batch [ inCall False, soloCalling False ]

              else
                tellCall next
            )

        AdminMsg m ->
            let
                ( av, cmd ) =
                    Admin.update model.token m model.adminView
            in
            ( { model | adminView = av }, Cmd.map AdminMsg cmd )

        IdeasMsg m ->
            let
                ( iv, cmd ) =
                    Ideas.update model.token m model.ideas
            in
            ( { model | ideas = iv }, Cmd.map IdeasMsg cmd )

        LinkClicked (Browser.Internal url) ->
            ( model, Nav.pushUrl model.key (Url.toString url) )

        LinkClicked (Browser.External href) ->
            ( model, Nav.load href )

        UrlChanged url ->
            route url model

        Go path ->
            ( model, Nav.pushUrl model.key path )

        Draft s ->
            ( { model | draft = s }, Cmd.none )

        SaveName ->
            let
                n =
                    String.trim model.draft |> String.left 16
            in
            if n == "" then
                ( model, Cmd.none )

            else if model.online then
                -- The server says how it will show (rude names get swapped).
                ( model
                , Http.post
                    { url = "/rpc/cleanName"
                    , body = Http.jsonBody (JE.object [ ( "name", JE.string n ) ])
                    , expect = Http.expectJson (NameChecked n) (D.map2 Tuple.pair (D.field "name" D.string) (D.field "claimed" D.bool))
                    }
                )

            else
                setName n model

        NameChecked typed result ->
            case result of
                Ok ( n, True ) ->
                    ( { model | notice = Just ("“" ++ n ++ "” is claimed. Log in if it's yours, or pick another name.") }, Cmd.none )

                Ok ( n, False ) ->
                    setName n { model | notice = Nothing }

                Err _ ->
                    setName typed model

        CreateRoom mode ->
            ( { model | panel = Nothing }
            , Http.post
                { url = "/rpc/createRoom"
                , body = Http.jsonBody (JE.object [ ( "mode", JE.string mode ), ( "zones", JE.list JE.int (myZones model) ) ])
                , expect = Http.expectJson RoomCreated (D.field "id" D.string)
                }
            )

        TypeCode c ->
            ( { model | code = String.left 12 c, notice = Nothing }, Cmd.none )

        JoinCode ->
            if String.trim model.code == "" then
                ( model, Cmd.none )

            else
                ( model
                , Http.post
                    { url = "/rpc/findRoom"
                    , body = Http.jsonBody (JE.object [ ( "code", JE.string model.code ) ])
                    , expect = Http.expectJson RoomFound (D.field "id" D.string)
                    }
                )

        RoomFound (Ok id) ->
            ( { model | code = "" }, Nav.pushUrl model.key ("/r/" ++ id) )

        RoomFound (Err (Http.BadStatus _)) ->
            ( { model | notice = Just "No room with that code. Check the numbers?" }, Cmd.none )

        RoomFound (Err _) ->
            ( { model | notice = Just "Couldn't reach the server to find that room." }, Cmd.none )

        RoomCreated (Ok id) ->
            ( model, Nav.pushUrl model.key ("/r/" ++ id) )

        RoomCreated (Err _) ->
            ( { model | notice = Just "Couldn't reach the server to make a room. Solo works offline!" }, Cmd.none )

        GotScores (Ok top) ->
            ( { model | top = Just top }, fetchStats model )

        GotStats (Ok st) ->
            ( { model | stats = Just st }, Cmd.none )

        GotStats (Err _) ->
            ( model, Cmd.none )

        GotScores (Err _) ->
            ( model, Cmd.none )

        PushedScores v ->
            case D.decodeValue (D.list scoreDecoder) v of
                Ok top ->
                    ( { model | top = Just top }, fetchDaily model.today )

                Err _ ->
                    ( model, Cmd.none )

        WsStatus up ->
            if up then
                join { model | connected = True, joined = False }

            else
                ( { model | connected = False, joined = False }, Cmd.none )

        Live v ->
            case D.decodeValue (D.map3 Cheer (D.field "e" D.int) (D.field "from" D.string) (D.succeed model.now)) v |> Result.toMaybe |> Maybe.andThen (\c -> if D.decodeValue (D.field "type" D.string) v == Ok "cheer" then Just c else Nothing) of
                Just c ->
                    ( { model | cheers = c :: List.filter (\x -> model.now - x.at < 3500) model.cheers |> List.take 12 }, Cmd.none )

                Nothing ->
                    case ( D.decodeValue (D.field "type" D.string) v, D.decodeValue (D.map2 Tuple.pair (D.field "from" D.string) (D.field "text" D.string)) v ) of
                        ( Ok "say", Ok ( from, txt ) ) ->
                            ( { model | says = List.take 2 ({ from = from, text = txt, at = model.now } :: List.filter (\x -> model.now - x.at < 5000) model.says) }, Cmd.none )

                        ( Ok "invite", _ ) ->
                            case D.decodeValue (D.map2 Tuple.pair (D.field "from" D.string) (D.field "room" D.string)) v of
                                Ok ( from, room ) ->
                                    if model.page == Party room then
                                        ( model, Cmd.none )

                                    else
                                        ( { model | invite = Just { from = from, room = room, at = model.now } }, sound "coin" )

                                Err _ ->
                                    ( model, Cmd.none )

                        _ ->
                            gotLive v model

        InviteFriend who ->
            ( { model | invited = who :: model.invited }
            , rpc "invite" [ ( "token", JE.string model.token ), ( "name", JE.string who ) ] (Invited who) (D.succeed ())
            )

        Invited _ (Ok ()) ->
            ( model, Cmd.none )

        Invited who (Err e) ->
            ( { model | invited = List.filter (\n -> n /= who) model.invited, notice = Just e }, Cmd.none )

        AcceptInvite ->
            case model.invite of
                Just inv ->
                    ( { model | invite = Nothing, panel = Nothing }, Nav.pushUrl model.key ("/r/" ++ inv.room) )

                Nothing ->
                    ( model, Cmd.none )

        DismissInvite ->
            ( { model | invite = Nothing }, Cmd.none )

        SayDraft s ->
            ( { model | sayDraft = String.left 60 s, sayNote = Nothing }, Cmd.none )

        SaySend ->
            if String.trim model.sayDraft == "" then
                ( model, Cmd.none )

            else
                ( model, wsSend (JE.object [ ( "type", JE.string "say" ), ( "text", JE.string model.sayDraft ) ]) )

        NetStatus on ->
            ( { model | online = on }
            , if on then
                fetchScores

              else
                Cmd.none
            )

        WsMessage v ->
            case D.decodeValue (D.field "type" D.string) v of
                Ok "room" ->
                    case D.decodeValue roomDecoder v of
                        Ok room ->
                            gotRoom room (D.decodeValue (D.field "recvAt" D.float) v |> Result.withDefault model.now) model

                        Err _ ->
                            ( model, Cmd.none )

                Ok "pos" ->
                    case D.decodeValue posDecoder v of
                        Ok ( slot, ( x, y ), best ) ->
                            if Just slot == Maybe.andThen .slot model.run then
                                ( model, Cmd.none )

                            else
                                ( { model
                                    | others =
                                        Dict.update slot
                                            (\o ->
                                                case o of
                                                    Just other ->
                                                        Just { other | tx = x, ty = toFloat y, best = max other.best best }

                                                    Nothing ->
                                                        Just { x = x, y = toFloat y, tx = x, ty = toFloat y, best = best }
                                            )
                                            model.others
                                  }
                                , Cmd.none
                                )

                        Err _ ->
                            ( model, Cmd.none )

                Ok "emote" ->
                    case D.decodeValue (D.map2 Tuple.pair (D.field "slot" D.int) (D.field "e" D.int)) v of
                        Ok ( slot, e ) ->
                            ( { model | emotes = { slot = slot, e = e, at = model.now } :: List.filter (\x -> x.slot /= slot) model.emotes }, Cmd.none )

                        Err _ ->
                            ( model, Cmd.none )

                Ok "cheer" ->
                    -- Someone in the room who's out, watching, cheering everyone on.
                    case D.decodeValue (D.map2 Tuple.pair (D.field "e" D.int) (D.field "from" D.string)) v of
                        Ok ( e, from ) ->
                            ( { model | cheers = { e = e, from = from, at = model.now } :: List.filter (\x -> model.now - x.at < 3500) model.cheers |> List.take 12 }, Cmd.none )

                        Err _ ->
                            ( model, Cmd.none )

                Ok "say" ->
                    case D.decodeValue (D.map2 Tuple.pair (D.field "from" D.string) (D.field "text" D.string)) v of
                        Ok ( from, txt ) ->
                            ( { model | says = List.take 2 ({ from = from, text = txt, at = model.now } :: List.filter (\x -> model.now - x.at < 5000) model.says) }, Cmd.none )

                        Err _ ->
                            ( model, Cmd.none )

                Ok "said" ->
                    ( { model | sayDraft = "", sayNote = Just ( "Sent!", model.now ) }, Cmd.none )

                Ok "sayError" ->
                    ( { model | sayNote = Just ( D.decodeValue (D.field "message" D.string) v |> Result.withDefault "Couldn't send that.", model.now ) }, Cmd.none )

                Ok "error" ->
                    let
                        message =
                            D.decodeValue (D.field "message" D.string) v |> Result.withDefault ""
                    in
                    if String.contains "is claimed" message then
                        -- A guest under someone's claimed name: ask for another.
                        ( { model | notice = Just message, name = "", draft = "", joined = False }, Cmd.batch [ saveName "", callClose () ] )

                    else if String.contains "full" message then
                        -- No seat (any more): the call is for the room's hoppers.
                        ( { model | notice = Just message }, callClose () )

                    else
                        ( { model | notice = Just message }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        StartRound ->
            ( model, wsSend (JE.object [ ( "type", JE.string "start" ) ]) )

        ToggleExplore ->
            let
                m =
                    { model | explore = not model.explore }
            in
            ( startSolo m
            , Cmd.batch
                [ sound "start"
                , if model.account /= Nothing then
                    soloSend (JE.object [ ( "type", JE.string "soloEnd" ) ])

                  else
                    Cmd.none
                ]
            )

        Again ->
            case model.page of
                Solo ->
                    ( startSolo model, sound "start" )

                Daily ->
                    ( startSolo model, sound "start" )

                Party _ ->
                    update StartRound model

                Home ->
                    ( model, Cmd.none )

                AdminPage ->
                    ( model, Cmd.none )

                Leaderboard ->
                    ( model, Cmd.none )

                Favorites ->
                    ( model, Cmd.none )

                IdeasPage ->
                    ( model, Cmd.none )

                FriendPage _ ->
                    ( model, Cmd.none )

                WatchBuild _ ->
                    ( model, Cmd.none )

                BuilderPage ->
                    ( model, Cmd.none )

                LevelPlay _ ->
                    ( startSolo model, sound "start" )

        Copy ->
            case model.page of
                Party id ->
                    ( { model | copied = True }, copyText (model.origin ++ "/r/" ++ id) )

                _ ->
                    ( model, Cmd.none )

        OpenPanel panel ->
            let
                -- Claiming or logging in starts from the name you've already
                -- typed or saved, so you only add a password. Claimed names
                -- can't have spaces, so those are squeezed out.
                known =
                    [ model.form.name, model.draft, model.name ]
                        |> List.map (String.trim >> String.words >> String.concat >> String.left 16)
                        |> List.filter ((/=) "")
                        |> List.head
                        |> Maybe.withDefault ""

                m =
                    { model | panel = Just panel, form = { emptyForm | name = known }, shop = False }
            in
            if panel == FriendsP then
                ( m, fetchFriends m )

            else if panel == FeedbackP then
                -- A sent note starts fresh; an unsent draft is kept.
                ( { m | feedback = if model.feedback.sent then emptyFeedback else model.feedback }, Cmd.none )

            else
                ( m, Cmd.none )

        ClosePanel ->
            ( { model | panel = Nothing, form = emptyForm }, Cmd.none )

        FeedbackKind k ->
            let
                fb =
                    model.feedback
            in
            ( { model | feedback = { fb | kind = k } }, Cmd.none )

        FeedbackText t ->
            let
                fb =
                    model.feedback
            in
            ( { model | feedback = { fb | text = String.left feedbackMax t } }, Cmd.none )

        SendFeedback ->
            if model.form.busy || String.length (String.trim model.feedback.text) < 3 then
                ( model, Cmd.none )

            else
                ( { model | form = { emptyForm | busy = True } }
                , rpc "sendFeedback"
                    [ ( "token", JE.string model.token )
                    , ( "name", JE.string model.name )
                    , ( "kind", JE.string model.feedback.kind )
                    , ( "message", JE.string model.feedback.text )
                    ]
                    FeedbackSent
                    (D.succeed ())
                )

        FeedbackSent (Ok ()) ->
            -- On the ideas page, the new note shows up in the list.
            ( { model | form = emptyForm, feedback = { emptyFeedback | sent = True } }
            , if model.page == IdeasPage && model.account /= Nothing then
                Cmd.map IdeasMsg (Tuple.second (Ideas.load model.token))

              else
                Cmd.none
            )

        FeedbackSent (Err e) ->
            ( { model | form = { emptyForm | error = Just e } }, Cmd.none )

        FormName v ->
            ( { model | form = setFormName v model.form }, Cmd.none )

        FormPass v ->
            ( { model | form = setFormPass v model.form }, Cmd.none )

        SubmitForm ->
            case model.panel of
                Just panel ->
                    let
                        fm =
                            model.form

                        auth =
                            D.map2 (\t a -> { token = t, account = a })
                                (D.field "token" D.string)
                                (D.field "account" accountDecoder)

                        fields =
                            case panel of
                                ClaimP ->
                                    Just
                                        ( "claim"
                                        , [ ( "name", JE.string fm.name )
                                          , ( "password", JE.string fm.pass )
                                          , ( "coins", JE.int model.coins )
                                          , ( "owned", JE.list JE.string model.owned )
                                          , ( "skin", JE.string model.skin )
                                          ]
                                        )

                                LoginP ->
                                    Just ( "login", [ ( "name", JE.string fm.name ), ( "password", JE.string fm.pass ) ] )

                                _ ->
                                    Nothing
                    in
                    case fields of
                        Just ( method, body ) ->
                            ( { model | form = { fm | busy = True, error = Nothing } }, rpc method body (GotAuth panel) auth )

                        Nothing ->
                            ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        GotAuth panel (Ok r) ->
            let
                acc =
                    r.account

                -- Signing in on this device: the account's hoppers join the
                -- ones here, and its coins and pick win.
                m =
                    { model
                        | token = r.token
                        , account = Just acc.name
                        , admin = acc.admin
                        , name = acc.name
                        , draft = acc.name
                        , coins =
                            Tuple.first
                                (refundRemoved
                                    (if panel == ClaimP then
                                        model.coins

                                     else
                                        acc.coins
                                    )
                                    acc.owned
                                )
                        , owned = Tuple.second (refundRemoved 0 (unique (model.owned ++ acc.owned)))
                        , skin = knownSkin acc.skin
                        , panel =
                            if panel == ClaimP then
                                Just RememberP

                            else
                                Nothing
                        , form = emptyForm
                        , notice = Nothing
                    }


                ( m2, zonesCmd ) =
                    adoptZones acc m
            in
            join m2
                |> addCmd
                    (if m2.page == IdeasPage then
                        Cmd.map IdeasMsg (Tuple.second (Ideas.load r.token))

                     else
                        Cmd.none
                    )
                |> addCmd (Cmd.batch [ saveAccount { token = r.token, name = acc.name }, saveName acc.name, wallet m2, zonesCmd, fetchStats m2, syncFavs m2 m2.favs, syncLevels m2 m2.levels [], fetchFriendLevels m2 ])

        GotAuth _ (Err e) ->
            let
                fm =
                    model.form
            in
            ( { model | form = { fm | busy = False, error = Just e } }, Cmd.none )

        GotMe (Ok acc) ->
            let
                m =
                    { model | account = Just acc.name, admin = acc.admin, name = acc.name, draft = acc.name, coins = Tuple.first (refundRemoved acc.coins acc.owned), owned = Tuple.second (refundRemoved 0 (unique (model.owned ++ acc.owned))), skin = knownSkin acc.skin }


                ( m2, zonesCmd ) =
                    adoptZones acc m
            in
            ( m2, Cmd.batch [ saveName acc.name, wallet m2, fetchFriends m2, zonesCmd, fetchStats m2, syncFavs m2 m2.favs, syncLevels m2 m2.levels [], fetchFriendLevels m2 ] )

        GotMe (Err e) ->
            if e == "Please sign in again." then
                ( { model | token = "", account = Nothing, admin = False }, saveAccount { token = "", name = "" } )

            else
                ( model, Cmd.none )

        LogOut ->
            ( { model | token = "", account = Nothing, admin = False, friends = [], panel = Nothing }
            , Cmd.batch
                [ saveAccount { token = "", name = "" }
                , rpc "logout" [ ( "token", JE.string model.token ) ] (\_ -> NoOp) (D.succeed ())
                ]
            )

        FriendDraft v ->
            let
                typed =
                    String.left 16 v
            in
            if String.trim typed == "" then
                ( { model | friendDraft = typed, suggest = [] }, Cmd.none )

            else
                ( { model | friendDraft = typed }
                , rpc "searchNames" [ ( "token", JE.string model.token ), ( "name", JE.string typed ) ] (GotSuggest typed) (D.field "names" (D.list D.string))
                )

        GotSuggest typed (Ok names) ->
            if typed == model.friendDraft then
                ( { model | suggest = names }, Cmd.none )

            else
                ( model, Cmd.none )

        GotSuggest _ (Err _) ->
            ( model, Cmd.none )

        AddNamed who ->
            ( { model | friendDraft = "", suggest = [] }, rpc "addFriend" [ ( "token", JE.string model.token ), ( "name", JE.string who ) ] FriendDone (D.succeed ()) )

        AddFriend ->
            if String.trim model.friendDraft == "" then
                ( model, Cmd.none )

            else
                ( { model | friendDraft = "", suggest = [] }, rpc "addFriend" [ ( "token", JE.string model.token ), ( "name", JE.string model.friendDraft ) ] FriendDone (D.succeed ()) )

        FriendAction method who ->
            ( model, rpc method [ ( "token", JE.string model.token ), ( "name", JE.string who ) ] FriendDone (D.succeed ()) )

        FriendDone (Ok ()) ->
            ( { model | form = emptyForm }, fetchFriends model )

        FriendDone (Err e) ->
            ( { model | form = { emptyForm | error = Just e } }, fetchFriends model )

        GotFriends (Ok list) ->
            ( { model | friends = list }, Cmd.none )

        GotFriends (Err _) ->
            ( model, Cmd.none )

        JoinFriend who ->
            ( { model | notice = Nothing, form = emptyForm }, rpc "friendRoom" [ ( "token", JE.string model.token ), ( "name", JE.string who ) ] GotFriendRoom (D.field "room" D.string) )

        GotFriendRoom (Ok room) ->
            ( { model | panel = Nothing }, Nav.pushUrl model.key ("/r/" ++ room) )

        GotFriendRoom (Err e) ->
            ( { model | notice = Just e, form = { emptyForm | error = Just e } }, Cmd.none )

        GuestChecked (Ok True) ->
            if model.account == Nothing && model.name /= "" then
                ( { model | notice = Just ("“" ++ model.name ++ "” has been claimed by someone. Pick another name, or log in if it's yours."), name = "", draft = "" }, saveName "" )

            else
                ( model, Cmd.none )

        GuestChecked _ ->
            ( model, Cmd.none )

        OpenShop ->
            ( { model | shop = True }, Cmd.none )

        CloseShop ->
            ( { model | shop = False }, Cmd.none )

        OpenWorlds ->
            ( { model | shop = True, shopTab = "worlds" }, Cmd.none )

        ShopTab t ->
            ( { model | shopTab = t }, Cmd.none )

        ShopFilter f ->
            ( { model | shopFilter = f }, Cmd.none )

        ToggleBiome z ->
            if not (worldUnlocked model z) then
                ( model, Cmd.none )

            else
            let
                -- What's on now: the picked worlds you've unlocked.
                mine =
                    myZones model

                next =
                    if List.member z mine then
                        List.filter ((/=) z) mine

                    else
                        List.filter (\b -> b == z || List.member b mine) World.allZones
            in
            if List.isEmpty next then
                -- Keep at least one.
                ( model, Cmd.none )

            else
                let
                    m =
                        { model | biomes = next, fresh = [] }
                in
                ( m, Cmd.batch [ saveBiomes next, syncZones m ] )

        Wear skin ->
            if List.member skin model.owned || skin == "pip" then
                let
                    m =
                        { model | skin = skin }
                in
                ( m, wallet m )

            else
                ( model, Cmd.none )

        BuyWorld z ->
            let
                price =
                    worldPrice z

                key =
                    "z" ++ String.fromInt z
            in
            if model.coins >= price && not (worldUnlocked model z) then
                let
                    m =
                        { model | coins = model.coins - price, owned = key :: model.owned }
                in
                -- Bought, and switched on right away.
                if List.member z (myZones m) then
                    ( m, Cmd.batch [ wallet m, sound "best" ] )

                else
                    Tuple.mapSecond (\c -> Cmd.batch [ wallet m, sound "best", c ]) (update (ToggleBiome z) m)

            else
                ( model, Cmd.none )

        Buy skin price ->
            if model.coins >= price && not (List.member skin model.owned) then
                let
                    m =
                        { model | coins = model.coins - price, owned = skin :: model.owned, skin = skin }
                in
                ( m, Cmd.batch [ wallet m, sound "best" ] )

            else
                ( model, Cmd.none )

        ToggleMute ->
            ( { model | muted = not model.muted }, setMuted (not model.muted) )

        ShowFull b ->
            let
                m =
                    { model | board = b, full = [], fullMore = False, fullLoading = True }
            in
            ( m, fetchFull m 0 )

        LoadMore ->
            ( { model | fullLoading = True }, fetchFull model (List.length model.full) )

        GotFull offset (Ok ( rows, more )) ->
            if offset == List.length model.full then
                ( { model | full = model.full ++ rows, fullMore = more, fullLoading = False }, Cmd.none )

            else
                ( model, Cmd.none )

        GotFull _ (Err _) ->
            ( { model | fullLoading = False, notice = Just "Couldn't load the leaderboard. Check your connection and try again." }, Cmd.none )

        ShowBoard b ->
            ( { model | board = b }
            , if b == "daily" then
                fetchDaily model.today

              else
                Cmd.none
            )

        GotDaily (Ok top) ->
            ( { model | dailyTop = Just top }, Cmd.none )

        GotDaily (Err _) ->
            ( model, Cmd.none )

        ToggleFav ->
            case model.run of
                Just run ->
                    let
                        fav =
                            { seed = run.world.seed, zones = run.world.zones, at = model.now }
                    in
                    toggleFav fav model

                Nothing ->
                    ( model, Cmd.none )

        ToggleFavDaily ->
            toggleFav (todaysFav model) model

        GotFavs (Ok l) ->
            ( { model | favs = l }, saveFavs l )

        GotFavs (Err _) ->
            ( model, Cmd.none )

        FavSeedInput v ->
            ( { model | favSeed = String.toUpper v |> String.filter Char.isAlphaNum |> String.left 10, favNote = Nothing }, Cmd.none )

        AddSeed ->
            case World.readLevelCode model.favSeed of
                Just ( seed, zones ) ->
                    let
                        ( m, cmd ) =
                            addFav { seed = seed, zones = zones, at = model.now } model
                    in
                    ( { m | favSeed = "", favNote = Just ("Added " ++ zoneWords zones ++ " to your favorites!") }, cmd )

                Nothing ->
                    ( { model | favNote = Just "That code isn't a level. Check it and try again." }, Cmd.none )

        CopySeed fav ->
            ( { model | copiedSeed = Just fav }, copyText (World.levelCode fav.seed fav.zones) )

        BuilderMsg bm ->
            let
                ( b, out ) =
                    Builder.update bm (ownedZone model model.builder)

                m =
                    { model | builder = ownedZone model b }
            in
            case out of
                Just (Builder.PlayIt c) ->
                    ( m, Nav.pushUrl model.key ("/level/" ++ c) )

                Just (Builder.SaveIt sv) ->
                    (if sv.name == "" then
                        -- No name yet: it gets the next "Level N".
                        let
                            nm =
                                defaultLevelName m
                        in
                        saveLevel sv.code nm sv.replaces { m | builder = { b | name = nm } }

                     else
                        saveLevel sv.code sv.name sv.replaces m
                    )
                        |> (\( m2, c2 ) -> ( m2, Cmd.batch [ c2, buildState m2 ] ))

                Just (Builder.CopyIt c) ->
                    ( m, copyText (model.origin ++ "/level/" ++ c) )

                Just (Builder.FriendsIt c) ->
                    update (RaceLevel c) m

                Nothing ->
                    ( m, Cmd.none )

        RaceLevel c ->
            ( model
            , Http.post
                { url = "/rpc/createRoom"
                , body = Http.jsonBody (JE.object [ ( "mode", JE.string "race" ), ( "zones", JE.list JE.int model.biomes ), ( "level", JE.string c ) ])
                , expect = Http.expectJson RoomCreated (D.field "id" D.string)
                }
            )

        GotLevels (Ok l) ->
            if model.levelBusy || model.levelQueue /= noChanges then
                -- A save is on its way; its answer has the newer list.
                ( model, Cmd.none )

            else
                ( { model | levels = l }, saveLevels l )

        LevelsSaved (Ok l) ->
            let
                m =
                    { model | levelBusy = False, levelSent = noChanges }
            in
            if m.levelQueue == noChanges then
                ( { m | levels = l }, saveLevels l )

            else
                flushLevels m

        LevelsSaved (Err _) ->
            -- Keep what didn't go; it goes with the next change.
            ( { model | levelBusy = False, levelSent = noChanges, levelQueue = mergeChanges model.levelQueue model.levelSent }, Cmd.none )

        GotLevels (Err _) ->
            ( model, Cmd.none )

        OpenLevels tab ->
            ( { model | levelTab = tab, codeBox = False, levelNote = Nothing, favNote = Nothing }
            , if model.page == Favorites then
                Cmd.none

              else
                Nav.pushUrl model.key "/me"
            )

        OpenFriend n ->
            ( { model | panel = Nothing }, Nav.pushUrl model.key ("/friend/" ++ Url.percentEncode n) )

        GotLevelTimes (Ok l) ->
            ( { model | levelTimes = Just l }, Cmd.none )

        GotLevelTimes (Err _) ->
            ( model, Cmd.none )

        GotFriendInfo r ->
            ( { model | friendInfo = Just r }, Cmd.none )

        AskRemove c ->
            ( { model | confirmRemove = c }, Cmd.none )

        ToggleCodeBox ->
            ( { model | codeBox = not model.codeBox }, Cmd.none )

        RemixLevel c name ->
            -- A friend's level is theirs: you get your own copy to change.
            case Builder.fromCode c Nothing of
                Just b ->
                    ( { model | builder = ownedZone model { b | name = String.left 30 (name ++ " remix") } }, Nav.pushUrl model.key "/build" )

                Nothing ->
                    ( model, Cmd.none )

        GotFriendLevels (Ok l) ->
            ( { model | friendLevels = l }, Cmd.none )

        GotFriendLevels (Err _) ->
            ( model, Cmd.none )

        RemoveLevel c ->
            let
                l =
                    List.filter (\x -> x.code /= c) model.levels
            in
            queueLevels [] [ c ] { model | levels = l, confirmRemove = Nothing }
                |> addCmd (saveLevels l)

        CopyLevel c ->
            -- Copied in today's (shortest) spelling.
            -- A link anyone can tap, in today's (shortest) spelling.
            ( { model | copiedLevel = Just c }, copyText (model.origin ++ "/level/" ++ (Level.parse c |> Maybe.map Level.code |> Maybe.withDefault c)) )

        LevelDraft v ->
            ( { model | levelDraft = String.left 220 v, levelNote = Nothing }, Cmd.none )

        AddLevelCode ->
            case Level.parse model.levelDraft of
                Just rows ->
                    let
                        ( m, cmd ) =
                            saveLevel (Level.code rows) "A friend's level" Nothing model
                    in
                    ( { m | levelDraft = "", levelNote = Just "Added to your levels." }, Cmd.batch [ cmd, sound "coin" ] )

                Nothing ->
                    ( { model | levelNote = Just "That isn't a built level's code. Check it and try again." }, Cmd.none )

        PlayFav fav ->
            if sameLevel fav (todaysFav model) then
                -- Today's daily still counts for today's board.
                ( model, Nav.pushUrl model.key "/daily" )

            else
                ( { model | level = Just fav }, Nav.pushUrl model.key "/play" )

        Unfav fav ->
            unfav fav model

        NewDay day ->
            let
                midRun =
                    model.page == Daily && (model.run |> Maybe.map (\r -> r.me.dead == Nothing) |> Maybe.withDefault False)
            in
            if day == model.today || midRun then
                -- A daily run in progress finishes on its own day.
                ( model, Cmd.none )

            else
                ( { model | today = day, dailyBest = 0 }, fetchDaily day )

        SendEmote i ->
            ( model, wsSend (JE.object [ ( "type", JE.string "emote" ), ( "e", JE.int i ) ]) )

        InstallReady ok ->
            ( { model
                | install =
                    if ok then
                        "prompt"

                    else
                        ""
              }
            , Cmd.none
            )

        Install ->
            ( { model | install = "" }, promptInstall () )

        DismissInstall ->
            ( { model | install = "" }, dismissInstall () )

        NoOp ->
            ( model, Cmd.none )


setName : String -> Model -> ( Model, Cmd Msg )
setName n model =
    join { model | name = n, draft = n } |> addCmd (saveName n)


addCmd : Cmd Msg -> ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
addCmd c ( m, cmd ) =
    ( m, Cmd.batch [ cmd, c ] )


{-| Take a seat once the socket is up and we have a name.
-}
join : Model -> ( Model, Cmd Msg )
join model =
    case model.page of
        Party _ ->
            if model.connected && not model.joined && model.name /= "" then
                ( { model | joined = True }
                , wsSend (JE.object [ ( "type", JE.string "join" ), ( "pid", JE.string model.pid ), ( "name", JE.string model.name ), ( "skin", JE.string model.skin ), ( "token", JE.string model.token ) ])
                )

            else
                ( model, Cmd.none )

        _ ->
            ( model, Cmd.none )


gotRoom : Room -> Float -> Model -> ( Model, Cmd Msg )
gotRoom room recvAt model =
    let
        sample =
            room.now - recvAt

        offset =
            case model.offset of
                Just o ->
                    -- The largest sample had the least delay.
                    Just (max o sample)

                Nothing ->
                    Just sample

        -- The room may have tidied the name we joined with.
        serverName =
            room.you |> Maybe.andThen (\slot -> List.filter (\seat -> seat.slot == slot) room.seats |> List.head) |> Maybe.map .name

        renamed =
            case serverName of
                Just n ->
                    n /= model.name

                Nothing ->
                    False

        withRoom =
            { model
                | room = Just room
                , offset = offset
                , notice = if room.you /= Nothing then Nothing else model.notice
                , name = if renamed then Maybe.withDefault model.name serverName else model.name
                , draft = if renamed then Maybe.withDefault model.draft serverName else model.draft
            }

        -- Someone's in the call who wasn't, and we aren't.
        ringing =
            model.calls
                && model.call
                == Nothing
                && room.you
                /= Nothing
                && model.room
                /= Nothing
                && not (List.isEmpty (callers room))
                && List.isEmpty (model.room |> Maybe.map callers |> Maybe.withDefault [])
                || rings model (Maybe.andThen .call model.room) room.call

        fresh =
            room.phase /= "lobby" && Maybe.map .round model.run /= Just room.round

        started =
            if fresh then
                startParty room withRoom

            else
                withRoom
    in
    ( { started
        | others =
            -- Keep only hoppers still in the room.
            Dict.filter (\slot _ -> List.any (\s -> s.slot == slot && s.playing) room.seats) started.others
      }
    , Cmd.batch
        [ if fresh && room.phase == "playing" then
            sound "start"

          else
            Cmd.none
        , if renamed then
            saveName (Maybe.withDefault model.name serverName)

          else
            Cmd.none
        , if ringing then
            sound "call"

          else
            Cmd.none
        , tellCall started
        ]
    )


{-| The others in the room's video call.
-}
callers : Room -> List Seat
callers room =
    List.filter (\s -> s.calling && Just s.slot /= room.you) room.seats


inCall : Bool -> Cmd Msg
inCall on =
    wsSend (JE.object [ ( "type", JE.string "call" ), ( "on", JE.bool on ) ])


{-| The same for the call with the friends watching us.
-}
soloCalling : Bool -> Cmd Msg
soloCalling on =
    soloSend (JE.object [ ( "type", JE.string "soloCall" ), ( "on", JE.bool on ) ])


isSoloRun : Page -> Bool
isSoloRun page =
    case page of
        Solo ->
            True

        Daily ->
            True

        LevelPlay _ ->
            True

        _ ->
            False


{-| The call around the solo run on screen: ours, or the one we're watching.
-}
soloCallHere : Model -> Maybe SoloCall
soloCallHere model =
    if isSoloRun model.page then
        model.soloCall

    else
        Maybe.andThen .call model.room


{-| Someone started a call around a solo run, and we aren't in it.
-}
rings : Model -> Maybe SoloCall -> Maybe SoloCall -> Bool
rings model before now =
    case ( before, now ) of
        ( Just b, Just c ) ->
            model.calls && model.call == Nothing && List.isEmpty b.names && not (List.isEmpty c.names)

        _ ->
            False


{-| Let the others know we're in the call, if the server doesn't have it: we
just joined, or the socket is new.
-}
tellCall : Model -> Cmd Msg
tellCall model =
    case ( soloCallHere model, model.room ) of
        ( Just c, _ ) ->
            if model.call /= Just c.id || c.inside then
                Cmd.none

            else if isSoloRun model.page then
                soloCalling True

            else
                inCall True

        ( Nothing, Just room ) ->
            if model.call == Just room.id && List.any (\s -> Just s.slot == room.you && not s.calling) room.seats then
                inCall True

            else
                Cmd.none

        _ ->
            Cmd.none


soloPage : Page -> Bool
soloPage page =
    page == Solo || page == Daily


soloOver : Model -> Bool
soloOver model =
    soloPage model.page && (model.run |> Maybe.map (\r -> r.me.dead /= Nothing) |> Maybe.withDefault False)


direction : String -> Maybe Int
direction k =
    case k of
        "ArrowUp" ->
            Just 0

        "w" ->
            Just 0

        "W" ->
            Just 0

        "up" ->
            Just 0

        "ArrowRight" ->
            Just 1

        "d" ->
            Just 1

        "D" ->
            Just 1

        "right" ->
            Just 1

        "ArrowDown" ->
            Just 2

        "s" ->
            Just 2

        "S" ->
            Just 2

        "down" ->
            Just 2

        "ArrowLeft" ->
            Just 3

        "a" ->
            Just 3

        "A" ->
            Just 3

        "left" ->
            Just 3

        _ ->
            Nothing


{-| The round's clock, in seconds (negative during the countdown).
-}
clock : Model -> Run -> Float
clock model run =
    let
        shift =
            case model.page of
                Party _ ->
                    Maybe.withDefault 0 model.offset

                _ ->
                    0
    in
    (model.now + shift - run.startAt) / 1000


hopTime : Float
hopTime =
    0.12


hop : Int -> Model -> ( Model, Cmd Msg )
hop d model =
    case model.run of
        Just run ->
            if (soloPage model.page || builtCode model /= Nothing) && run.me.dead /= Nothing && not run.explore then
                -- A swipe or arrow after the dust settles starts again.
                if clock model run - (Maybe.map Tuple.second run.me.dead |> Maybe.withDefault 0) > 0.7 then
                    update Again model

                else
                    ( model, Cmd.none )

            else if run.me.dead /= Nothing || clock model run < 0 then
                ( model, Cmd.none )

            else if run.me.hop < 1 then
                ( { model | run = Just { run | me = setQueued d run.me } }, Cmd.none )

            else
                let
                    ( me, moved ) =
                        startHop run.world d run.me
                in
                ( { model | run = Just { run | me = me, moved = run.moved || moved } }
                , if moved then
                    Cmd.batch [ sound "hop", sendPos model run me ]

                  else
                    sound "bump"
                )

        Nothing ->
            ( model, Cmd.none )


setQueued : Int -> Hopper -> Hopper
setQueued d me =
    { me | queued = Just d }


startHop : World -> Int -> Hopper -> ( Hopper, Bool )
startHop world d me =
    let
        ( dx, dy ) =
            case d of
                0 ->
                    ( 0, 1 )

                1 ->
                    ( 1, 0 )

                2 ->
                    ( 0, -1 )

                _ ->
                    ( -1, 0 )

        ty =
            me.y + dy

        onRiver =
            (World.row ty world).kind == World.River && (World.row ty world).speed > 0

        tx =
            if onRiver then
                me.x + dx

            else
                toFloat (round (me.x + dx))

        turned =
            { me | facing = d, queued = Nothing }
    in
    if World.blocked world tx ty || (World.row ty world).kind == World.River && (tx < -0.4 || tx > toFloat World.cols - 0.6) then
        ( turned, False )

    else
        ( { turned | x = tx, y = ty, fromX = me.x, fromY = me.y, hop = 0, best = max me.best ty }, True )


sendPos : Model -> Run -> Hopper -> Cmd Msg
sendPos model run me =
    case model.page of
        Party _ ->
            wsSend (JE.object [ ( "type", JE.string "pos" ), ( "x", JE.float me.x ), ( "y", JE.int me.y ), ( "best", JE.int me.best ) ])

        _ ->
            if model.account /= Nothing then
                soloSend
                    (JE.object
                        [ ( "type", JE.string "soloPos" )
                        , ( "seed", JE.int run.world.seed )
                        , ( "t", JE.float (clock model run) )
                        , ( "x", JE.float me.x )
                        , ( "y", JE.int me.y )
                        , ( "best", JE.int me.best )
                        , ( "skin", JE.string model.skin )
                        , ( "zones", JE.list JE.int run.world.zones )
                        , ( "level", builtCode model |> Maybe.map JE.string |> Maybe.withDefault JE.null )
                        ]
                    )

            else
                Cmd.none


frame : Float -> Model -> ( Model, Cmd Msg )
frame now model0 =
    let
        model =
            { model0 | now = now }

        dtFrame =
            clamp 0 0.1 ((now - model0.now) / 1000)

        others =
            Dict.map
                (\_ o ->
                    let
                        k =
                            min 1 (dtFrame * 14)
                    in
                    { o | x = o.x + (o.tx - o.x) * k, y = o.y + (o.ty - o.y) * k }
                )
                model.others

        backdrop =
            World.ensure (ceiling ((now - model.backStart) / 1000 * 0.6) + 40) model.backdrop
    in
    case model.run of
        Just run ->
            let
                ( run2, cmd ) =
                    step model (clock model run) run

                gained =
                    run2.got - run.got

                justDied =
                    run.me.dead == Nothing && run2.me.dead /= Nothing

                -- First time over a zone's edge this run.
                arrived =
                    (run2.me.y >= 20 || World.planGoal run2.world /= Nothing)
                        && run2.me.y > run.me.best
                        && (World.row run2.me.y run2.world).zone /= (World.row run.me.best run2.world).zone
                        && run2.me.dead == Nothing
                        && not run2.watching

                -- Every 100 hops a sign drops from the sky to cheer you on.
                milestone =
                    run2.me.best // 100 > run.me.best // 100
                        && run2.me.best > 0
                        && (run2.me.dead == Nothing || run2.race || run2.explore)
                        && not run2.watching

                -- "You passed Ann!" when your best goes past someone's.
                passed =
                    case ( model.page, model.room ) of
                        ( Party _, Just room ) ->
                            room.seats
                                |> List.filter (\seat -> seat.playing && Just seat.slot /= run.slot)
                                |> List.filter (\seat -> liveBest model seat > 0 && run.me.best <= liveBest model seat && run2.me.best > liveBest model seat)
                                |> List.head
                                |> Maybe.map .name

                        _ ->
                            Nothing

                updated =
                    { model
                        | run = Just run2
                        , others = others
                        , backdrop = backdrop
                        , busyNow = run2.me.dead == Nothing
                        , coins = model.coins + gained
                        , best =
                            if justDied && model.page == Solo && not run2.explore then
                                max model.best run2.me.best

                            else
                                model.best
                        , localRuns =
                            if justDied && (model.page == Solo || model.page == Daily) && not run2.explore && run2.me.best > 0 then
                                { best = max model.localRuns.best run2.me.best, runs = model.localRuns.runs + 1, total = model.localRuns.total + run2.me.best, recent = lastRuns (model.localRuns.recent ++ [ run2.me.best ]), wins = 0 }

                            else
                                model.localRuns
                        , dailyBest =
                            if justDied && model.page == Daily then
                                max model.dailyBest run2.me.best

                            else
                                model.dailyBest
                        , toast =
                            case passed of
                                Just n ->
                                    Just ( "You passed " ++ n ++ "!", now )

                                Nothing ->
                                    model.toast |> Maybe.andThen (\( m, at ) -> if now - at < 1800 then Just ( m, at ) else Nothing)
                        , emotes = List.filter (\e -> now - e.at < 2500) model.emotes
                        , banner =
                            if arrived then
                                Just ( (World.row run2.me.y run2.world).zone, now )

                            else
                                model.banner
                        , cheerSign =
                            if gained >= 20 then
                                Just ( "💎 JACKPOT! +20", now )

                            else if milestone then
                                Just ( cheerWord (run2.me.best // 100 + round now), now )

                            else
                                model.cheerSign |> Maybe.andThen (\( w, at ) -> if now - at < 3000 then Just ( w, at ) else Nothing)
                    }
            in
            ( updated
            , Cmd.batch
                [ cmd
                , if arrived then
                    sound "zone"

                  else if milestone then
                    sound "cheer"

                  else
                    Cmd.none
                , if run2.me.dead == Nothing && not run2.watching && trainComing run run2 then
                    sound "ding"

                  else
                    Cmd.none
                , if gained > 0 then
                    wallet updated

                  else
                    Cmd.none
                , if (run2.me.dead == Nothing) /= model.busyNow then
                    busy (run2.me.dead == Nothing)

                  else
                    Cmd.none
                ]
            )

        Nothing ->
            ( { model | others = others, backdrop = backdrop }
            , if model.busyNow then
                busy False

              else
                Cmd.none
            )


wallet : Model -> Cmd Msg
wallet model =
    Cmd.batch
        [ saveWallet { coins = model.coins, owned = model.owned, skin = model.skin }
        , if model.account /= Nothing && model.online then
            rpc "saveWallet"
                [ ( "token", JE.string model.token )
                , ( "coins", JE.int model.coins )
                , ( "owned", JE.list JE.string model.owned )
                , ( "skin", JE.string model.skin )
                ]
                (\_ -> NoOp)
                (D.succeed ())

          else
            Cmd.none
        ]


unique : List String -> List String
unique =
    List.foldl
        (\x acc ->
            if List.member x acc then
                acc

            else
                acc ++ [ x ]
        )
        []


setFormName : String -> Form -> Form
setFormName v fm =
    { fm | name = String.left 16 v, error = Nothing }


setFormPass : String -> Form -> Form
setFormPass v fm =
    { fm | pass = String.left 128 v, error = Nothing }


{-| POST to /rpc/{method}; a 400's message comes back as the error.
-}
rpc : String -> List ( String, JE.Value ) -> (Result String a -> msg) -> D.Decoder a -> Cmd msg
rpc method fields toMsg decoder =
    Http.post
        { url = "/rpc/" ++ method
        , body = Http.jsonBody (JE.object fields)
        , expect =
            Http.expectStringResponse toMsg
                (\res ->
                    case res of
                        Http.GoodStatus_ _ body ->
                            D.decodeString decoder body |> Result.mapError (\_ -> "Something went wrong.")

                        Http.BadStatus_ _ body ->
                            Err (D.decodeString (D.field "error" D.string) body |> Result.withDefault "Something went wrong.")

                        _ ->
                            Err "Couldn't reach the server."
                )
        }


{-| Keep the last 40 runs for the graph.
-}
lastRuns : List Int -> List Int
lastRuns l =
    List.drop (List.length l - 40) l


{-| Your record, signed in or not (see `Stats`).
-}
myStats : Model -> Stats
myStats model =
    case ( model.account, model.stats ) of
        ( Just _, Just s ) ->
            s

        _ ->
            { best = max model.best model.localRuns.best, runs = model.localRuns.runs, total = model.localRuns.total, recent = model.localRuns.recent, wins = 0 }


{-| A line graph of your recent runs, oldest on the left, with your
average as a dashed line.
-}
runsGraph : Stats -> Html Msg
runsGraph st =
    let

        pts =
            st.recent

        n =
            List.length pts

        top =
            List.maximum pts |> Maybe.withDefault 1 |> max 10 |> toFloat

        w =
            300.0

        h =
            110.0

        px i =
            if n <= 1 then
                w / 2

            else
                8 + toFloat i * (w - 16) / toFloat (n - 1)

        py v =
            h - 10 - toFloat v / top * (h - 24)

        -- The same average as next to your best: every run, not just
        -- the ones on the graph.
        avg =
            if st.runs == 0 then
                0

            else
                toFloat st.total / toFloat st.runs

        line =
            pts |> List.indexedMap (\i v -> String.fromFloat (px i) ++ "," ++ String.fromFloat (py v)) |> String.join " "

        area =
            String.fromFloat (px 0) ++ "," ++ String.fromFloat (h - 10) ++ " " ++ line ++ " " ++ String.fromFloat (px (n - 1)) ++ "," ++ String.fromFloat (h - 10)

        bestI =
            pts |> List.indexedMap Tuple.pair |> List.foldl (\( i, v ) ( bi, bv ) -> if v >= bv then ( i, v ) else ( bi, bv )) ( 0, -1 )
    in
    if n < 2 then
        p [ class "muted small-note" ] [ text "Play a few runs and your scores show up here as a line." ]

    else
        div [ class "runs" ]
            [ div [ class "runs-head" ]
                [ b [] [ text "📈 My runs" ]
                , span [ class "muted" ] [ text ("Last " ++ String.fromInt n ++ " runs · dashed line: average " ++ String.fromInt (round avg)) ]
                ]
            , Svg.svg [ SA.viewBox ("0 0 " ++ String.fromFloat w ++ " " ++ String.fromFloat h), SA.class "runs-graph", A.attribute "role" "img", A.attribute "aria-label" ("Your last " ++ String.fromInt n ++ " scores, best " ++ String.fromInt (Tuple.second bestI)) ]
                [ Svg.line [ SA.x1 "8", SA.x2 (String.fromFloat (w - 8)), SA.y1 (String.fromFloat (h - 10)), SA.y2 (String.fromFloat (h - 10)), SA.class "runs-axis" ] []
                , Svg.polygon [ SA.points area, SA.class "runs-area" ] []
                , Svg.line [ SA.x1 "8", SA.x2 (String.fromFloat (w - 8)), SA.y1 (String.fromFloat (py (round avg))), SA.y2 (String.fromFloat (py (round avg))), SA.class "runs-avg" ] []
                , Svg.polyline [ SA.points line, SA.class "runs-line" ] []
                , Svg.circle [ SA.cx (String.fromFloat (px (n - 1))), SA.cy (String.fromFloat (py (List.reverse pts |> List.head |> Maybe.withDefault 0))), SA.r "4", SA.class "runs-dot" ] []
                , Svg.circle [ SA.cx (String.fromFloat (px (Tuple.first bestI))), SA.cy (String.fromFloat (py (Tuple.second bestI))), SA.r "4", SA.class "runs-best" ] []
                , Svg.text_ [ SA.x (String.fromFloat (px (Tuple.first bestI))), SA.y (String.fromFloat (py (Tuple.second bestI) - 8)), SA.textAnchor "middle", SA.class "runs-label" ] [ Svg.text (String.fromInt (Tuple.second bestI)) ]
                ]
            ]


fetchStats : Model -> Cmd Msg
fetchStats model =
    if model.account /= Nothing && model.token /= "" then
        rpc "myStats" [ ( "token", JE.string model.token ) ] GotStats (D.map5 Stats (D.field "best" D.int) (D.field "runs" D.int) (D.field "total" D.int) (D.oneOf [ D.field "recent" (D.list D.int), D.succeed [] ]) winsField)

    else
        Cmd.none


fetchFriends : Model -> Cmd Msg
fetchFriends model =
    if model.account /= Nothing then
        rpc "friends" [ ( "token", JE.string model.token ) ] GotFriends (D.field "friends" (D.list friendDecoder))

    else
        Cmd.none


friendDecoder : D.Decoder Friend
friendDecoder =
    D.map8 Friend
        (D.field "name" D.string)
        (D.field "status" D.string)
        (D.field "online" D.bool)
        (D.field "inRoom" D.bool)
        (D.oneOf [ D.field "roomFull" D.bool, D.succeed False ])
        (D.oneOf [ D.field "roomMode" D.string, D.succeed "" ])
        (D.oneOf [ D.field "solo" D.bool, D.succeed False ])
        (D.oneOf [ D.field "building" (D.nullable (D.map2 Tuple.pair (D.field "code" D.string) (D.field "name" D.string))), D.succeed Nothing ])


accountDecoder : D.Decoder Account
accountDecoder =
    D.map6 Account
        (D.field "name" D.string)
        (D.field "coins" D.int)
        (D.field "owned" (D.list D.string))
        (D.field "skin" D.string)
        (D.oneOf [ D.field "zones" (D.nullable (D.list D.int)), D.succeed Nothing ])
        (D.oneOf [ D.field "admin" D.bool, D.succeed False ])


{-| Signed in: the account's world picks win if it has any; otherwise this
device's picks become the account's.
-}
adoptZones : Account -> Model -> ( Model, Cmd Msg )
adoptZones acc model =
    case acc.zones |> Maybe.map (\zs -> List.filter (\z -> List.member z zs) World.allZones) of
        Just (z :: rest) ->
            let
                -- Worlds new since this device last loaded start on.
                zs =
                    List.filter (\w -> List.member w (z :: rest) || List.member w model.fresh) World.allZones

                m =
                    { model | biomes = zs, fresh = [] }
            in
            ( m
            , Cmd.batch
                [ saveBiomes zs
                , if zs /= z :: rest then
                    syncZones m

                  else
                    Cmd.none
                ]
            )

        _ ->
            ( model, syncZones model )


{-| Save the world picks to the account, when signed in.
-}
syncZones : Model -> Cmd Msg
syncZones model =
    if model.token /= "" && model.online then
        rpc "saveZones" [ ( "token", JE.string model.token ), ( "zones", JE.list JE.int model.biomes ) ] (\_ -> NoOp) (D.succeed ())

    else
        Cmd.none


{-| A crossing near you just started flashing: a train is on its way.
-}
trainComing : Run -> Run -> Bool
trainComing before after =
    List.range (after.me.y - 1) (after.me.y + 5)
        |> List.any
            (\y ->
                let
                    r =
                        World.row y after.world
                in
                r.kind == World.Rail && World.trainWarning r after.lastT && not (World.trainWarning r before.lastT)
            )


{-| Where a racer comes back: the nearest grass at least five rows behind
where they were hit, in the open column closest to where they were.
-}
respawnAt : Int -> World -> Hopper -> Hopper
respawnAt back world me =
    let
        grassBelow y =
            if y <= 0 || (World.row y world).kind == World.Grass then
                max 0 y

            else
                grassBelow (y - 1)

        ry =
            grassBelow (me.y - back)

        trees =
            (World.row ry world).trees

        open =
            List.range 0 (World.cols - 1)
                |> List.filter (\c -> not (List.member c trees))
                |> List.sortBy (\c -> abs (toFloat c - me.x))
                |> List.head
                |> Maybe.withDefault 5

        fresh =
            newHopper (toFloat open)
    in
    { fresh | y = ry, fromY = ry, best = me.best }


step : Model -> Float -> Run -> ( Run, Cmd Msg )
step model t run =
    let
        dt =
            clamp 0 0.1 (t - run.lastT)

        world =
            World.ensure (run.me.best + 40 + maxOther model) run.world

        -- Racing: a moment after you're hit, you're back a few rows behind.
        respawned =
            case run.me.dead of
                Just ( _, at ) ->
                    (run.race || run.explore) && not run.watching && t - at > 1 && t > 0

                Nothing ->
                    False

        me0 =
            if respawned then
                respawnAt
                    (if run.explore then
                        0

                     else
                        5
                    )
                    world
                    run.me

            else
                run.me

        -- Finish the hop in the air, then any queued hop.
        ( me1, hopped ) =
            if me0.hop < 1 && me0.dead == Nothing then
                let
                    h =
                        min 1 (me0.hop + dt / hopTime)

                    landed =
                        { me0 | hop = h }
                in
                if h >= 1 then
                    case landed.queued of
                        Just d ->
                            -- Landing in a river waits a frame, so the water
                            -- gets its say before the next hop (spamming
                            -- hops used to skip right over it).
                            if (World.row landed.y world).kind == World.River then
                                ( landed, False )

                            else
                                startHop world d landed

                        Nothing ->
                            ( landed, False )

                else
                    ( landed, False )

            else
                case ( me0.queued, me0.dead ) of
                    ( Just d, Nothing ) ->
                        startHop world d me0

                    _ ->
                        ( { me0 | queued = Nothing }, False )

        -- Ride the log.
        me2 =
            if me1.hop >= 1 && me1.dead == Nothing then
                let
                    dx =
                        World.drift world me1.y dt

                    -- Explore is invincible: the river carries you to the
                    -- edge, never off it.
                    nx =
                        if run.explore then
                            clamp 0 (toFloat (World.cols - 1)) (me1.x + dx)

                        else
                            me1.x + dx
                in
                { me1 | x = nx, fromX = nx }

            else
                me1

        alive =
            me2.dead == Nothing && not run.watching

        hit =
            if not alive || t < 0 || run.explore then
                -- Explore is invincible: cars, trains and water can't hurt.
                World.Safe

            else if me2.hop >= 1 || (me2.hop >= 0.5 && (World.row me2.y world).kind /= World.River) then
                World.check world t me2.x me2.y

            else
                World.Safe

        fogSpeed =
            0.45 + 0.55 * World.difficulty me2.best

        fogOn =
            (run.moved || run.slot /= Nothing) && t > 0 && not run.race && not run.explore && World.planGoal run.world == Nothing

        fog =
            if fogOn then
                max (run.fog + dt * fogSpeed) (toFloat me2.best - 7)

            else
                run.fog

        how =
            case hit of
                World.Squashed ->
                    Just "squashed"

                World.Train ->
                    Just "train"

                World.Splash ->
                    Just "splash"

                World.Swept ->
                    Just "swept"

                World.Safe ->
                    if alive && toFloat me2.y < fog - 0.2 then
                        Just "fog"

                    else
                        Nothing

        me3 =
            case how of
                Just k ->
                    { me2 | dead = Just ( k, t ), hop = 1, fromX = me2.x, fromY = me2.y }

                Nothing ->
                    me2

        died =
            how /= Nothing

        -- A built level: reaching the flag ends it, happily.
        finished =
            case World.planGoal world of
                Just goal ->
                    me3.dead == Nothing && me3.hop >= 1 && me3.y >= goal && not run.watching && run.slot == Nothing

                Nothing ->
                    False

        me4 =
            if finished then
                { me3 | dead = Just ( "finish", t ) }

            else
                me3

        built =
            builtCode model /= Nothing

        newFx =
            case how of
                Just "splash" ->
                    [ { x = me3.x, y = toFloat me3.y, kind = "splash", at = t } ]

                Just "swept" ->
                    [ { x = me3.x, y = toFloat me3.y, kind = "splash", at = t } ]

                Just "fog" ->
                    []

                Just _ ->
                    [ { x = me3.x, y = toFloat me3.y, kind = "stars", at = t } ]

                Nothing ->
                    []

        -- Follow yourself, or the leader once you're out of a party round.
        ( followX, followY ) =
            case ( me3.dead, (run.slot /= Nothing && not run.race) || run.watching ) of
                ( Just _, True ) ->
                    Dict.values model.others
                        |> leader model
                        |> Maybe.withDefault ( me3.x, toFloat me3.y )

                _ ->
                    let
                        p =
                            ease me3.hop
                    in
                    ( me3.fromX + (me3.x - me3.fromX) * p, toFloat me3.fromY + toFloat (me3.y - me3.fromY) * p )

        camTarget =
            followY + 2.2

        cam =
            run.cam + (camTarget - run.cam) * min 1 (dt * 4)

        vw =
            viewWidth model

        camX =
            if vw >= toFloat World.cols + 1 then
                toFloat World.cols / 2

            else
                clamp (vw / 2 - 0.5) (toFloat World.cols + 0.5 - vw / 2) (run.camX + (followX + 0.5 - run.camX) * min 1 (dt * 4))

        onLog =
            me3.dead == Nothing && (World.row me3.y world).kind == World.River && me3.hop >= 1

        resend =
            (onLog && t - run.sentAt > 0.12) || hopped || respawned

        prevBest =
            if model.page == Daily then
                model.dailyBest

            else
                model.best

        isNewBest =
            died && soloPage model.page && me3.best > prevBest && not run.explore

        -- Grab a coin by landing on it.
        coinHere =
            me3.dead == Nothing && me3.hop >= 1 && List.member (round me3.x) (World.row me3.y world).coins && not (Set.member ( round me3.x, me3.y ) run.taken)

        -- A purple coin is worth 5 and bursts into confetti.
        purpleHere =
            coinHere && World.purpleCoin (World.row me3.y world)

        -- The rainbow diamond coin is worth 20: the biggest party.
        rainbowHere =
            coinHere && World.rainbowCoin (World.row me3.y world)

        -- Confetti the moment you beat your best.
        cheer =
            not run.cheered && soloPage model.page && prevBest >= 5 && me3.best > prevBest && me3.dead == Nothing

        -- 15 rows into the Birthday world: a party!
        party =
            me3.dead == Nothing && me3.y > run.me.y && World.birthdaySign (World.row me3.y world)

        cmds =
            Cmd.batch
                [ if hopped then
                    sound "hop"

                  else
                    Cmd.none
                , if rainbowHere then
                    sound "coin20"

                  else if purpleHere then
                    sound "coin5"

                  else if coinHere then
                    sound "coin"

                  else
                    Cmd.none
                , if cheer || party then
                    sound "best"

                  else
                    Cmd.none
                , if finished then
                    Cmd.batch
                        [ sound "best"
                        , if model.account /= Nothing then
                            soloSend (JE.object [ ( "type", JE.string "soloOut" ), ( "how", JE.string "finish" ), ( "best", JE.int me3.y ) ])

                          else
                            Cmd.none
                        , case ( builtCode model, model.account ) of
                            ( Just c, Just _ ) ->
                                -- Your time goes on the level's board (the server checks it).
                                levelTimesRpc "levelFinish" [ ( "token", JE.string model.token ), ( "code", JE.string c ), ( "ms", JE.int (round (t * 1000)) ) ]

                            _ ->
                                Cmd.none
                        ]

                  else
                    Cmd.none
                , if resend then
                    sendPos model run me3

                  else
                    Cmd.none
                , if died then
                    Cmd.batch
                        [ sound (Maybe.withDefault "squashed" how)
                        , case model.page of
                            Party _ ->
                                if run.race then
                                    Cmd.none

                                else
                                    wsSend (JE.object [ ( "type", JE.string "out" ), ( "best", JE.int me3.best ), ( "how", JE.string (Maybe.withDefault "" how) ) ])

                            _ ->
                                if run.explore then
                                    -- Exploring: you're back in a second, and it doesn't count.
                                    Cmd.none

                                else if built then
                                    -- A built level never counts, but friends watching see it.
                                    if model.account /= Nothing then
                                        soloSend (JE.object [ ( "type", JE.string "soloOut" ), ( "how", JE.string (Maybe.withDefault "" how) ), ( "best", JE.int me3.best ) ])

                                    else
                                        Cmd.none

                                else
                                    Cmd.batch
                                        [ if model.account /= Nothing then
                                            soloSend (JE.object [ ( "type", JE.string "soloOut" ), ( "how", JE.string (Maybe.withDefault "" how) ), ( "best", JE.int me3.best ) ])

                                          else
                                            Cmd.none
                                        , if me3.best > 0 && model.account /= Nothing then
                                            submitScore
                                                { name = nameOr model
                                                , score = me3.best
                                                , daily =
                                                    if model.page == Daily then
                                                        model.today

                                                    else
                                                        ""
                                                }

                                          else
                                            Cmd.none
                                        , if me3.best > 0 then
                                            saveRuns { runs = model.localRuns.runs + 1, total = model.localRuns.total + me3.best, recent = lastRuns (model.localRuns.recent ++ [ me3.best ]) }

                                          else
                                            Cmd.none
                                        , if isNewBest && model.page == Daily then
                                            saveDaily { date = model.today, best = me3.best }

                                          else if isNewBest then
                                            saveBest me3.best

                                          else
                                            Cmd.none
                                        ]
                        ]

                  else
                    Cmd.none
                ]
    in
    ( { run
        | world = world
        , me = me4
        , fog = fog
        , cam = cam
        , camX = camX
        , lastT = t
        , sentAt = if resend then t else run.sentAt
        , fx =
            newFx
                ++ (if rainbowHere then
                        { x = me3.x, y = toFloat me3.y, kind = "coin20", at = t }
                            :: List.map (\dx -> { x = me3.x + dx, y = toFloat me3.y, kind = "confetti", at = t }) [ -1.5, 0, 1.5 ]

                    else if purpleHere then
                        [ { x = me3.x, y = toFloat me3.y, kind = "coin5", at = t }, { x = me3.x, y = toFloat me3.y, kind = "confetti", at = t } ]

                    else if coinHere then
                        [ { x = me3.x, y = toFloat me3.y, kind = "coin", at = t } ]

                    else
                        []
                   )
                ++ (if cheer || finished then
                        [ { x = me3.x, y = toFloat me3.y, kind = "confetti", at = t } ]

                    else
                        []
                   )
                ++ (if party then
                        List.map (\cx -> { x = cx, y = toFloat me3.y, kind = "confetti", at = t }) [ 1, 3, 5, 7, 9 ]

                    else
                        []
                   )
                ++ List.filter (\e -> t - e.at < 1.5) run.fx
        , newBest = run.newBest || isNewBest
        , taken =
            if coinHere then
                Set.insert ( round me3.x, me3.y ) run.taken

            else
                run.taken
        , got =
            if rainbowHere then
                run.got + 20

            else if purpleHere then
                run.got + 5

            else if coinHere then
                run.got + 1

            else
                run.got
        , cheered = run.cheered || cheer
      }
    , cmds
    )


leader : Model -> List Other -> Maybe ( Float, Float )
leader model others =
    let
        aliveSlots =
            model.room |> Maybe.map (.seats >> List.filter .alive >> List.map .slot) |> Maybe.withDefault []
    in
    model.others
        |> Dict.toList
        |> List.filter (\( s, _ ) -> List.member s aliveSlots)
        |> List.map Tuple.second
        |> (\l ->
                if List.isEmpty l then
                    others

                else
                    l
           )
        |> List.sortBy (\o -> -o.y)
        |> List.head
        |> Maybe.map (\o -> ( o.x, o.y ))


maxOther : Model -> Int
maxOther model =
    Dict.values model.others |> List.map (\o -> round o.ty) |> List.maximum |> Maybe.withDefault 0 |> max 0


ease : Float -> Float
ease p =
    1 - (1 - p) * (1 - p)


nameOr : Model -> String
nameOr model =
    if model.name == "" then
        "Hopper"

    else
        model.name



-- VIEW


tileSize : Model -> Float
tileSize model =
    min 72 (min (model.w / 9) (model.h / 11))


viewWidth : Model -> Float
viewWidth model =
    model.w / tileSize model


view : Model -> Browser.Document Msg
view model =
    { title = "Jump!"
    , body =
        [ if model.page == AdminPage || model.page == BuilderPage then
            -- The admin page and the builder sit on a plain background, no
            -- moving world.
            text ""

          else
            div [ class "stage", A.style "transform" (shake model) ] [ stage model ]
        , case model.page of
            Home ->
                home model

            Solo ->
                soloHud model

            Daily ->
                soloHud model

            Party id ->
                if String.startsWith "watch/" id then
                    watchHud model

                else
                    partyHud id model

            AdminPage ->
                Html.map AdminMsg (Admin.view model.now (Maybe.withDefault "" model.account) model.adminView)

            Leaderboard ->
                leaderboardPage model

            Favorites ->
                favoritesPage model

            FriendPage n ->
                friendPage n model

            WatchBuild n ->
                watchBuildPage n model

            IdeasPage ->
                ideasPage model

            BuilderPage ->
                Builder.view model.now
                    BuilderMsg
                    (worldUnlocked model)
                    (\_ -> OpenWorlds)
                    (button [ class "icon-btn", E.onClick (OpenLevels MadeTab), A.attribute "aria-label" "Back to my levels", A.title "My levels" ] [ text "←" ])
                    model.builder

            LevelPlay c ->
                levelHud c model
        , if model.shop && model.page == BuilderPage then
            shop model

          else
            text ""
        , if model.page == Solo || model.page == Daily then
            div [] [ cheersView model, saysView False model ]

          else if isParty model.page then
            div [] [ cheersView model, saysView (partyWatching model) model ]

          else
            text ""
        , if model.page /= Home && model.page /= AdminPage && model.page /= Leaderboard && model.page /= Favorites && model.page /= BuilderPage && model.page /= IdeasPage && not (isFriendPage model.page) && not (isWatchBuild model.page) then
            div [] [ zoneBanner model, cheerSignView model ]

          else
            text ""
        , case model.panel of
            Just panel ->
                panelView panel model

            Nothing ->
                text ""
        , inviteToast model
        ]
    }


{-| A friend's invite to their party room, in the corner: Join or not.
-}
inviteToast : Model -> Html Msg
inviteToast model =
    case model.invite of
        Just inv ->
            if model.now - inv.at < 30000 then
                div [ class "invite-toast", A.attribute "role" "status" ]
                    [ span [ class "invite-text" ] [ text "🎉 ", b [] [ text inv.from ], text " invited you to their party room!" ]
                    , div [ class "invite-actions" ]
                        [ button [ class "btn primary small", E.onClick AcceptInvite ] [ text "Join" ]
                        , button [ class "link", E.onClick DismissInvite, A.attribute "aria-label" "No thanks" ] [ text "Not now" ]
                        ]
                    ]

            else
                text ""

        Nothing ->
            text ""


accountArea : Model -> Html Msg
accountArea model =
    case model.account of
        Just name ->
            div [ class "account-row" ]
                [ span [ class "signed-in" ] [ text "Playing as ", b [] [ text name ] ]
                , button [ class "link", E.onClick LogOut ] [ text "Log out" ]
                ]

        Nothing ->
            div []
                [ nameForm model "Save"
                , p [ class "account-links" ]
                    [ button [ class "link", E.onClick (OpenPanel ClaimP) ] [ text "Claim your name" ]
                    , text " for the leaderboard and friends · "
                    , button [ class "link", E.onClick (OpenPanel LoginP) ] [ text "Log in" ]
                    ]
                ]


panelView : Panel -> Model -> Html Msg
panelView panel model =
    let
        fm =
            model.form

        field label attrs =
            label_ label (input attrs [])

        label_ l inner =
            Html.label [ class "field" ] [ span [] [ text l ], inner ]

        errorLine =
            case fm.error of
                Just e ->
                    p [ class "notice" ] [ text e ]

                Nothing ->
                    text ""

        sheet title body =
            div [ class "overlay center shop-wrap" ]
                [ div [ class "card sheet" ]
                    (div [ class "sheet-head" ]
                        [ h2 [] [ text title ]
                        , button [ class "icon-btn", E.onClick ClosePanel, A.attribute "aria-label" "Close" ] [ text "✕" ]
                        ]
                        :: body
                    )
                ]

        nameField =
            field "Name"
                [ A.value fm.name
                , E.onInput FormName
                , A.maxlength 16
                , A.autocomplete False
                , A.spellcheck False
                , A.attribute "autocapitalize" "off"
                , A.attribute "autocomplete" "username"
                ]

        passField label isNew =
            field label
                [ A.value fm.pass
                , E.onInput FormPass
                , A.type_ "password"
                , A.attribute "autocomplete"
                    (if isNew then
                        "new-password"

                     else
                        "current-password"
                    )
                ]

        submit label =
            button [ class "btn primary big", A.type_ "submit", A.disabled (fm.busy || String.trim fm.name == "" || String.length fm.pass < 6) ] [ text label ]

        authForm rows =
            Html.form [ class "auth-form", E.onSubmit SubmitForm ] rows
    in
    case panel of
        ClaimP ->
            sheet "Claim your name"
                [ p [ class "muted" ] [ text "Pick a password and the name is yours: nobody else can play as it. Your Jumpbux and hoppers come with you, and you'll show up on the leaderboards. There's no email, so a forgotten password can't be reset." ]
                , authForm
                    [ nameField
                    , passField "Password (6 or more characters)" True
                    , errorLine
                    , submit "Claim it"
                    ]
                , p [ class "sheet-foot" ] [ text "Already claimed? ", button [ class "link", E.onClick (OpenPanel LoginP) ] [ text "Log in" ] ]
                ]

        LoginP ->
            sheet "Log in"
                [ authForm
                    [ nameField
                    , passField "Password" False
                    , errorLine
                    , submit "Log in"
                    ]
                , p [ class "sheet-foot" ]
                    [ text "Not claimed yet? "
                    , button [ class "link", E.onClick (OpenPanel ClaimP) ] [ text "Claim a name" ]
                    ]
                ]

        RememberP ->
            sheet "It's yours!"
                [ div [ class "remember" ]
                    [ span [ class "remember-icon", A.attribute "aria-hidden" "true" ] [ text "🔑" ]
                    , p [] [ b [] [ text ("“" ++ Maybe.withDefault "" model.account ++ "” is claimed.") ] ]
                    , p [] [ text "Remember your password. There's no email and no way to recover it, so if you forget it, nobody (not even us) can get you back in." ]
                    ]
                , div [ class "actions" ] [ button [ class "btn primary big", E.onClick ClosePanel ] [ text "Got it" ] ]
                ]

        FeedbackP ->
            feedbackSheet sheet errorLine model

        ModeP ->
            sheet "Play with friends"
                [ p [ class "muted" ] [ text "Pick the game for this room. It stays that way, so friends know what they're joining." ]
                , div [ class "mode-choices" ]
                    (List.map
                        (\( mode, icon, ( title, blurb ) ) ->
                            button [ class "mode-choice", E.onClick (CreateRoom mode) ]
                                [ span [ class "mode-icon", A.attribute "aria-hidden" "true" ] [ text icon ]
                                , span [ class "mode-text" ] [ b [] [ text title ], span [] [ text blurb ] ]
                                , span [ class "daily-go", A.attribute "aria-hidden" "true" ] [ text "›" ]
                                ]
                        )
                        [ ( "classic", "🏆", modeInfo False ), ( "race", "🏁", modeInfo True ) ]
                    )
                ]

        FriendsP ->
            if model.account == Nothing then
                sheet "Friends"
                    [ div [ class "remember" ]
                        [ span [ class "remember-icon", A.attribute "aria-hidden" "true" ] [ text "👥" ]
                        , p [] [ text "Claim a name to add friends, see when they're online, and jump into their rooms." ]
                        ]
                    , div [ class "actions" ]
                        [ button [ class "btn primary big", E.onClick (OpenPanel ClaimP) ] [ text "Claim your name" ]
                        , button [ class "btn", E.onClick (OpenPanel LoginP) ] [ text "Log in" ]
                        ]
                    ]

            else
            let
                incoming =
                    List.filter (\f -> f.status == "incoming") model.friends

                outgoing =
                    List.filter (\f -> f.status == "outgoing") model.friends

                mates =
                    model.friends
                        |> List.filter (\f -> f.status == "friend")
                        |> List.sortBy (\f -> ( friendRank f, String.toLower f.name ))

                row f extra =
                    li [ class "friend" ]
                        (friendAvatar f
                            :: span [ class "friend-name" ]
                                [ if f.status == "friend" then
                                    button [ class "friend-link", E.onClick (OpenFriend f.name) ] [ text f.name ]

                                  else
                                    text f.name
                                , span [ class "friend-status" ]
                                    [ text
                                        (if f.status == "incoming" then
                                            "wants to be friends"

                                         else if f.status == "outgoing" then
                                            "asked"

                                         else if f.inRoom then
                                            roomStatus f

                                         else if f.solo then
                                            "playing solo"

                                         else if f.building /= Nothing then
                                            "building a level"

                                         else if f.online then
                                            "online"

                                         else
                                            "offline"
                                        )
                                    ]
                                ]
                            :: extra
                        )
            in
            sheet "Friends"
                [ Html.form [ class "name-form", E.onSubmit AddFriend ]
                    [ input [ A.value model.friendDraft, E.onInput FriendDraft, A.placeholder "Search for a name", A.attribute "aria-label" "Friend's name", A.autocomplete False, A.spellcheck False, A.attribute "autocapitalize" "off" ] []
                    , button [ class "btn small", A.type_ "submit", A.disabled (String.trim model.friendDraft == "") ] [ text "Add" ]
                    ]
                , if String.trim model.friendDraft /= "" then
                    if List.isEmpty model.suggest then
                        p [ class "muted suggest-none" ] [ text "Nobody by that name yet." ]

                    else
                        ul [ class "suggest" ]
                            (List.map
                                (\n ->
                                    let
                                        known =
                                            model.friends |> List.filter (\fr -> String.toLower fr.name == String.toLower n) |> List.head |> Maybe.map .status
                                    in
                                    li []
                                        [ span [] [ text n ]
                                        , case known of
                                            Just "friend" ->
                                                span [ class "suggest-note" ] [ text "Friends" ]

                                            Just "outgoing" ->
                                                span [ class "suggest-note" ] [ text "Asked" ]

                                            Just _ ->
                                                button [ class "btn small primary", E.onClick (FriendAction "acceptFriend" n) ] [ text "Accept" ]

                                            Nothing ->
                                                button [ class "btn small primary", E.onClick (AddNamed n) ] [ text "Add" ]
                                        ]
                                )
                                model.suggest
                            )

                  else
                    text ""
                , errorLine
                , if List.isEmpty model.friends then
                    p [ class "muted" ] [ text "No friends yet. Add someone by the name they claimed." ]

                  else
                    ul [ class "friends" ]
                        (List.map (\f -> row f [ button [ class "btn small primary", E.onClick (FriendAction "acceptFriend" f.name) ] [ text "Accept" ], button [ class "icon-btn", E.onClick (FriendAction "removeFriend" f.name), A.attribute "aria-label" "Decline" ] [ text "✕" ] ]) incoming
                            ++ List.map
                                (\f ->
                                    row f
                                        [ if f.inRoom || f.solo || f.building /= Nothing then
                                            joinButton f

                                          else
                                            text ""
                                        ]
                                )
                                mates
                            ++ List.map (\f -> row f [ button [ class "icon-btn", E.onClick (FriendAction "removeFriend" f.name), A.attribute "aria-label" "Cancel request" ] [ text "✕" ] ]) outgoing
                        )
                , p [ class "sheet-foot" ]
                    [ text ("Playing as " ++ Maybe.withDefault "" model.account ++ " · ")
                    , button [ class "link", E.onClick LogOut ] [ text "Log out" ]
                    ]
                ]


type alias LiveView =
    { players : Int, rooms : Int, online : List String, friends : List Friend, signedIn : Bool, scores : Int, watchers : Int, watcherNames : List String, call : Maybe SoloCall }


liveDecoder : D.Decoder LiveView
liveDecoder =
    D.map7 LiveView
        (D.field "players" D.int)
        (D.field "rooms" D.int)
        (D.field "online" (D.list D.string))
        (D.field "friends" (D.list friendDecoder))
        (D.field "signedIn" D.bool)
        (D.field "scores" D.int)
        (D.oneOf [ D.field "watchers" D.int, D.succeed 0 ])
        |> D.andThen (\f -> D.map2 f (D.oneOf [ D.field "watcherNames" (D.list D.string), D.succeed [] ]) soloCallDecoder)


{-| Nothing in a party room, for a guest, and where there are no calls.
-}
soloCallDecoder : D.Decoder (Maybe SoloCall)
soloCallDecoder =
    D.maybe
        (D.field "call"
            (D.map4 SoloCall
                (D.field "id" D.string)
                (D.field "who" D.string)
                (D.field "names" (D.list D.string))
                (D.field "in" D.bool)
            )
        )


{-| Whether a claimed name has the game open (the live view lists their
keys: the name in lower case, single-spaced).
-}
isOnline : Model -> String -> Bool
isOnline model name =
    List.member (String.toLower (String.join " " (String.words name))) model.onlineNames


{-| A friend's initial in a circle, with a dot that's green while they're
around.
-}
friendAvatar : Friend -> Html msg
friendAvatar f =
    let
        on =
            f.online || f.inRoom || f.solo || f.building /= Nothing
    in
    span [ classList [ ( "friend-avatar", True ), ( "on", on ) ], A.attribute "aria-hidden" "true" ]
        [ text (String.left 1 f.name |> String.toUpper)
        , i [ classList [ ( "status-dot", True ), ( "on", on ) ] ] []
        ]


roomStatus : Friend -> String
roomStatus f =
    (if f.roomMode == "level" then
        "playing a built level"

     else if f.roomMode == "race" then
        "in a race room"

     else
        "in a classic room"
    )
        ++ (if f.roomFull then
                " (full)"

            else
                ""
           )


{-| Straight into a friend's room, while it has space.
-}
joinButton : Friend -> Html Msg
joinButton f =
    if not f.inRoom && not f.solo && f.building /= Nothing then
        a [ class "btn small", A.href ("/watchbuild/" ++ Url.percentEncode f.name) ] [ text "👀 Watch" ]

    else if not f.inRoom then
        a [ class "btn small", A.href ("/watch/" ++ Url.percentEncode f.name) ] [ text "👀 Watch" ]

    else if f.roomFull then
        span [ class "suggest-note" ] [ text "Full" ]

    else
        button [ class "btn small primary", E.onClick (JoinFriend f.name) ] [ text "Join" ]


{-| A room mode's name and what it means.
-}
modeInfo : Bool -> ( String, String )
modeInfo race =
    if race then
        ( "Race to " ++ String.fromInt raceGoal, "Respawn when you're hit. First to row " ++ String.fromInt raceGoal ++ " wins." )

    else
        ( "Classic", "Everyone hops at once. Last one standing wins." )


{-| Friends you can do something with come first: a room you can join,
then a run you can watch, then a full room, then online, then offline.
-}
friendRank : Friend -> Int
friendRank f =
    if f.inRoom && not f.roomFull then
        0

    else if f.solo || f.building /= Nothing then
        1

    else if f.inRoom then
        2

    else if f.online then
        3

    else
        4


{-| Friends on the home screen: who's around, with a door into their room.
Guests get a nudge to claim a name instead.
-}
friendsCard : Model -> Html Msg
friendsCard model =
    let
        incoming =
            List.length (List.filter (\f -> f.status == "incoming") model.friends)

        mates =
            model.friends
                |> List.filter (\f -> f.status == "friend")
                |> List.sortBy (\f -> ( friendRank f, String.toLower f.name ))

        onlineCount =
            List.length (List.filter (\f -> f.online || f.inRoom) mates)

        head extra =
            div [ class "friends-head" ]
                (h2 []
                    [ text "Friends"
                    , if incoming > 0 then
                        span [ class "badge" ] [ text (String.fromInt incoming) ]

                      else
                        text ""
                    ]
                    :: (if model.account /= Nothing && not (List.isEmpty mates) then
                            span [ classList [ ( "friends-online", True ), ( "none", onlineCount == 0 ) ] ]
                                [ i [ class "live-dot" ] [], text (String.fromInt onlineCount ++ " online") ]

                        else
                            text ""
                       )
                    :: extra
                )
    in
    div [ class "card friends-card" ]
        (case model.account of
            Nothing ->
                [ head []
                , p [ class "muted" ] [ text "Claim a name to add friends, see when they're online, and hop into their rooms." ]
                , div [ class "friends-cta" ]
                    [ button [ class "btn small primary", E.onClick (OpenPanel ClaimP) ] [ text "Claim your name" ]
                    , button [ class "link", E.onClick (OpenPanel LoginP) ] [ text "Log in" ]
                    ]
                ]

            Just _ ->
                [ head [ button [ class "btn small", E.onClick (OpenPanel FriendsP) ] [ text "+ Add" ] ]
                , if incoming > 0 then
                    button [ class "friends-incoming", E.onClick (OpenPanel FriendsP) ]
                        [ text
                            (String.fromInt incoming
                                ++ (if incoming == 1 then
                                        " friend request →"

                                    else
                                        " friend requests →"
                                   )
                            )
                        ]

                  else
                    text ""
                , if List.isEmpty mates then
                    p [ class "muted" ] [ text "No friends yet. Tap Add and search for a name." ]

                  else
                    ul [ class "friends mini" ]
                        (List.map
                            (\f ->
                                li [ class "friend" ]
                                    [ friendAvatar f
                                    , span [ class "friend-name" ]
                                        [ button [ class "friend-link", E.onClick (OpenFriend f.name) ] [ text f.name ]
                                        , span [ class "friend-status" ]
                                            [ text
                                                (if f.inRoom then
                                                    roomStatus f

                                                 else if f.solo then
                                                    "playing solo"

                                                 else if f.building /= Nothing then
                                                    "building a level"

                                                 else if f.online then
                                                    "online"

                                                 else
                                                    "offline"
                                                )
                                            ]
                                        ]
                                    , if f.inRoom || f.solo || f.building /= Nothing then
                                        joinButton f

                                      else
                                        text ""
                                    ]
                            )
                            (List.take 5 mates)
                        )
                , if List.length mates > 5 then
                    button [ class "link friends-more", E.onClick (OpenPanel FriendsP) ] [ text ("See all " ++ String.fromInt (List.length mates) ++ " friends →") ]

                  else
                    text ""
                ]
        )


{-| The name of each part of the world, for the banner as you arrive.
-}
zoneName : Int -> String
zoneName z =
    case z of
        11 ->
            "🍁 Crimson Forest"

        12 ->
            "🚀 The Moon"

        13 ->
            "🎂 Birthday Bash"

        14 ->
            "🎆 Fourth of July"

        15 ->
            "🍭 Candy World"

        16 ->
            "🪦 Ancient Graveyard"

        17 ->
            "🏕️ Campground"

        18 ->
            "🚜 The Farm"

        19 ->
            "🏴‍☠️ Pirate Cove"

        10 ->
            "🏙️ The Big City"

        9 ->
            "🏖️ Sunny Beach"

        1 ->
            "❄️ Winter Land"

        2 ->
            "🌵 Dusty Dunes"

        3 ->
            "🌙 Moonlight Town"

        4 ->
            "🌋 Volcano Valley"

        5 ->
            "🌈 Rainbow Realm"

        6 ->
            "🌸 Sakura Valley"

        7 ->
            "🎅 The North Pole"

        8 ->
            "🎃 Spooky Hollow"

        _ ->
            "🌼 Sunny Meadows"


zoneBanner : Model -> Html msg
zoneBanner model =
    case model.banner of
        Just ( z, at ) ->
            if model.now - at < 3200 then
                div [ class ("zone-banner z" ++ String.fromInt z) ]
                    [ span [ class "zone-small" ] [ text "You made it to" ]
                    , span [ class "zone-big" ] [ text (zoneName z ++ "!") ]
                    ]

            else
                text ""

        Nothing ->
            text ""


{-| The words on the sign that drops in every 100 hops.
-}
cheerWord : Int -> String
cheerWord n =
    case modBy 5 n of
        0 ->
            "Niceeeee"

        1 ->
            "Awesome"

        2 ->
            "Good job"

        3 ->
            "Go Go GO!!"

        _ ->
            "Keep going!"


{-| A sign on two ropes that drops from the sky, swings, and lifts away.
Up top, never over the hopper, and never catches taps.
-}
cheerSignView : Model -> Html msg
cheerSignView model =
    case model.cheerSign of
        Just ( word, at ) ->
            if model.now - at < 2800 then
                div [ classList [ ( "cheer-sign", True ), ( "jackpot", String.startsWith "💎" word ) ], A.attribute "role" "status" ]
                    [ span [ class "cheer-rope left" ] []
                    , span [ class "cheer-rope right" ] []
                    , span [ class "cheer-board" ] [ text word ]
                    ]

            else
                text ""

        Nothing ->
            text ""


stage : Model -> Html Msg
stage model =
    let
        tile =
            tileSize model

        width =
            model.w / tile

        height =
            model.h / tile
    in
    case model.run of
        Just run ->
            let
                t =
                    clock model run

                p =
                    ease run.me.hop

                me =
                    run.me

                mine =
                    if run.watching then
                        []

                    else
                        [ { x = me.fromX + (me.x - me.fromX) * p
                          , y = toFloat me.fromY + toFloat (me.y - me.fromY) * p
                          , lift =
                                if me.hop < 1 then
                                    sin (me.hop * pi) * 0.32

                                else
                                    0
                          , facing = me.facing
                          , color = Maybe.withDefault 0 run.slot
                          , name = Nothing
                          , dead =
                                -- Reaching a built level's flag isn't being out.
                                if Maybe.map Tuple.first me.dead == Just "finish" then
                                    Nothing

                                else
                                    Maybe.map (\( k, at ) -> ( k, t - at )) me.dead
                          , skin = model.skin
                          , collar = run.slot /= Nothing
                          , emote = run.slot |> Maybe.andThen (emoteFor model)
                          }
                        ]

                seats =
                    model.room |> Maybe.map .seats |> Maybe.withDefault []

                friend ( slot, o ) =
                    let
                        seat =
                            List.filter (\s -> s.slot == slot) seats |> List.head
                    in
                    { x = o.x
                    , y = o.y
                    , lift = min 0.3 (abs (o.ty - o.y) * 0.6 + abs (o.tx - o.x) * 0.3)
                    , facing = 2
                    , color = slot
                    , name = Maybe.map .name seat
                    , dead =
                        case seat of
                            Just s ->
                                if s.alive then
                                    Nothing

                                else
                                    Just ( Maybe.withDefault "fog" s.how, 1 )

                            Nothing ->
                                Just ( "fog", 1 )
                    , skin = seat |> Maybe.map .skin |> Maybe.withDefault "pip"
                    , collar = True
                    , emote = emoteFor model slot
                    }
            in
            Draw.scene
                { world = run.world
                , t = t
                , cam = run.cam
                , left = run.camX - width / 2
                , width = width
                , height = height
                , pips = List.map friend (Dict.toList model.others) ++ mine
                , fog =
                    if run.slot == Nothing && not run.moved then
                        Nothing

                    else
                        Just run.fog
                , fx = List.map (\e -> { x = e.x, y = e.y, kind = e.kind, age = t - e.at }) run.fx
                , taken = run.taken
                , goal =
                    if run.race then
                        Just (goalOf model)

                    else
                        World.planGoal run.world
                }

        Nothing ->
            let
                t =
                    (model.now - model.backStart) / 1000
            in
            Draw.scene
                { world = model.backdrop
                , t = t + 20
                , cam = 3 + t * 0.6
                , left = toFloat World.cols / 2 - width / 2
                , width = width
                , height = height
                , pips = []
                , fog = Nothing
                , fx = []
                , taken = Set.empty
                , goal = Nothing
                }


{-| The row that wins this room's race: a built level's flag, or row 100.
-}
goalOf : Model -> Int
goalOf model =
    model.room |> Maybe.map .goal |> Maybe.withDefault raceGoal


{-| The finish row in a race (the server agrees).
-}
raceGoal : Int
raceGoal =
    100


emoteFor : Model -> Int -> Maybe ( String, Float )
emoteFor model slot =
    model.emotes
        |> List.filter (\e -> e.slot == slot)
        |> List.head
        |> Maybe.map (\e -> ( emojiAt e.e, (model.now - e.at) / 1000 ))


{-| How long ago you got flattened, if you did.
-}
smooshedAgo : Model -> Maybe Float
smooshedAgo model =
    model.run
        |> Maybe.andThen
            (\run ->
                case run.me.dead of
                    Just ( how, at ) ->
                        if (how == "squashed" || how == "train") && not run.explore then
                            Just (clock model run - at)

                        else
                            Nothing

                    Nothing ->
                        Nothing
            )


{-| The screen jolts when you're hit.
-}
shake : Model -> String
shake model =
    case smooshedAgo model of
        Just age ->
            if age < 0.45 then
                let
                    k =
                        (1 - age / 0.45) * 9
                in
                "translate(" ++ String.fromFloat (sin (age * 70) * k) ++ "px, " ++ String.fromFloat (cos (age * 55) * k * 0.7) ++ "px)"

            else
                "none"

        Nothing ->
            "none"


{-| How long ago you went in the drink, if you did.
-}
soakedAgo : Model -> Maybe Float
soakedAgo model =
    model.run
        |> Maybe.andThen
            (\run ->
                case run.me.dead of
                    Just ( how, at ) ->
                        if (how == "splash" || how == "swept") && not run.explore then
                            Just (clock model run - at)

                        else
                            Nothing

                    Nothing ->
                        Nothing
            )


smooshedSign : Model -> Html msg
smooshedSign model =
    let
        sign =
            case smooshedAgo model of
                Just age ->
                    Just ( age, False )

                Nothing ->
                    soakedAgo model |> Maybe.map (\age -> ( age, True ))
    in
    case sign of
        Just ( age, wet ) ->
            if age < 2.4 then
                div [ classList [ ( "smooshed", True ), ( "wet", wet ), ( "leaving", age > 1.9 ) ] ]
                    [ div [ class "smooshed-inner" ]
                        [ span [ class "small" ] [ text (if wet then "You've been" else "You got") ]
                        , span [ class "big" ] (List.indexedMap (\i c -> span [ A.style "--i" (String.fromInt i) ] [ text (String.fromChar c) ]) (String.toList (if wet then "RAMUNDOED!" else "SMOOSHED!")))
                        ]
                    ]

            else
                text ""

        Nothing ->
            text ""


muteButton : Model -> Html Msg
muteButton model =
    button [ class "icon-btn mute", E.onClick ToggleMute, A.attribute "aria-label" (if model.muted then "Sound on" else "Sound off") ]
        [ text
            (if model.muted then
                "🔇"

             else
                "🔊"
            )
        ]


coinChip : Int -> Html msg
coinChip n =
    span [ class "coins" ] [ i [ class "coin-icon" ] [], text (String.fromInt n) ]


logo : Html msg
logo =
    h1 [ class "logo" ]
        (List.indexedMap (\i c -> span [ A.style "--i" (String.fromInt i) ] [ text (String.fromChar c) ]) (String.toList "Jump!"))


liveLine : Model -> Html msg
liveLine model =
    case ( model.online, model.live ) of
        ( True, Just ( players, rooms ) ) ->
            p [ class "live" ]
                [ i [ class "live-dot" ] []
                , text
                    (plural players "hopper" "hoppers"
                        ++ " online"
                        ++ (if rooms > 0 then
                                " · " ++ plural rooms "party room" "party rooms" ++ " going"

                            else
                                ""
                           )
                    )
                ]

        _ ->
            text ""


plural : Int -> String -> String -> String
plural n one many =
    String.fromInt n
        ++ " "
        ++ (if n == 1 then
                one

            else
                many
           )


nameForm : Model -> String -> Html Msg
nameForm model cta =
    Html.form [ class "name-form", E.onSubmit SaveName ]
        [ input
            [ A.value model.draft
            , E.onInput Draft
            , A.placeholder "Your name"
            , A.maxlength 16
            , A.attribute "aria-label" "Your name"
            , A.autocomplete False
            , A.spellcheck False
            ]
            []
        , button [ class "btn small", A.type_ "submit", A.disabled (String.trim model.draft == "" || String.trim model.draft == model.name) ] [ text cta ]
        ]


home : Model -> Html Msg
home model =
    div [ class "overlay home" ]
        [ div [ class "top-bar" ]
            [ muteButton model
            , div [ class "top-right" ]
                [ if model.admin then
                    a [ class "chip-btn admin-link", A.href "/admin" ] [ text "🛠 Admin" ]

                  else
                    text ""
                , button [ class "chip-btn", E.onClick OpenShop ] [ coinChip model.coins, span [ class "chip-label" ] [ text "Jumpbux" ] ]
                ]
            ]
        , div [ class "home-main" ]
            [ div [ class "home-col home-left" ]
                [ div [ class "card hero" ]
                [ button [ class "hero-pip", E.onClick OpenShop, A.attribute "aria-label" "Choose your hopper" ] [ Draw.skinPreview model.skin 0 ]
                , logo
                , p [ class "tagline" ] [ text "Hop across roads, rivers and rails. How far can you go?" ]
                , accountArea model
                , div [ class "actions" ]
                    [ button [ class "btn primary big", E.onClick (Go "/play") ] [ text "Play solo" ]
                    , button [ class "btn big", E.onClick (OpenPanel ModeP), A.disabled (not model.online) ] [ text "Play with friends" ]
                    ]
                , liveLine model
                , if model.online then
                    Html.form [ class "join-form", E.onSubmit JoinCode ]
                        [ span [ class "join-label" ] [ text "Got a code?" ]
                        , input
                            [ A.value model.code
                            , E.onInput TypeCode
                            , A.placeholder "123 456"
                            , A.attribute "inputmode" "numeric"
                            , A.attribute "aria-label" "Room code"
                            , A.autocomplete False
                            , A.spellcheck False
                            ]
                            []
                        , button [ class "btn small", A.type_ "submit", A.disabled (String.trim model.code == "") ] [ text "Join" ]
                        ]

                  else
                    text ""
                , p [ class "hint" ]
                    [ text
                        (if model.online then
                            "Friends: make a room, then share the code or the link. Up to four hoppers."

                         else
                            "You're offline. Solo still works, and your scores go up when you're back."
                        )
                    ]
                , notice model
                ]
                , meCard model
                , feedbackCard model
                , installHint model
                ]
            , div [ class "home-col home-side" ]
                [ div [ class "daily-wrap" ]
                  [ button [ class "card daily-card", E.onClick (Go "/daily") ]
                    [ span [ class "daily-icon", A.attribute "aria-hidden" "true" ] [ text "📅" ]
                    , span [ class "daily-text" ]
                        [ b [] [ text "Daily challenge" ]
                        , span []
                            [ text
                                ("Every world in order"
                                    ++ (if model.dailyBest > 0 then
                                            " · your best " ++ String.fromInt model.dailyBest

                                        else
                                            " · new road at midnight Eastern"
                                       )
                                )
                            ]
                        ]
                    , span [ class "daily-go", A.attribute "aria-hidden" "true" ] [ text "›" ]
                    ]
                  , starButton "daily-star" ToggleFavDaily (isFav model (todaysFav model)) "today's daily"
                  ]
                , div [ class "card board" ]
                    [ div [ class "tabs" ]
                        [ button [ classList [ ( "tab", True ), ( "on", model.board == "daily" ) ], E.onClick (ShowBoard "daily") ] [ text "Today's daily" ]
                        , button [ classList [ ( "tab", True ), ( "on", model.board == "all" ) ], E.onClick (ShowBoard "all") ] [ text "All-time farthest" ]
                        ]
                    , scoreList model
                        ((if model.board == "daily" then
                            model.dailyTop

                          else
                            model.top
                         )
                            |> Maybe.map (List.take 5)
                        )
                    , button [ class "link see-all", E.onClick (Go "/leaderboard") ] [ text "See everyone →" ]
                    ]
                , friendsCard model
                ]
            ]
        , p [ class "controls" ] [ text "Arrow keys or WASD to hop. On a phone: tap to hop forward, swipe to turn. Grab Jumpbux for new hoppers!" ]
        , if model.shop then
            shop model

          else
            text ""
        ]


scoreList : Model -> Maybe (List Score) -> Html msg
scoreList model scores =
    case scores of
        Just [] ->
            p [ class "muted" ] [ text "No scores yet. Be the first!" ]

        Just top ->
            ol []
                (List.map
                    (\sc ->
                        li []
                            [ span [ class "board-name" ]
                                [ span [ class "board-text" ] [ text sc.name ]
                                , winsChip sc.wins
                                , if (if model.live == Nothing then sc.online else isOnline model sc.name) then
                                    span [ class "online-now", A.title "Online now" ] [ i [ class "live-dot" ] [], text "online" ]

                                  else
                                    text ""
                                ]
                            , b [] [ text (String.fromInt sc.score) ]
                            ]
                    )
                    top
                )

        Nothing ->
            p [ class "muted" ]
                [ text
                    (if model.online then
                        "Loading…"

                     else
                        "Shows up when you're online."
                    )
                ]


feedbackMax : Int
feedbackMax =
    1000


{-| Signed in, it opens everyone's ideas to vote on (and send your own);
as a guest, straight to the sheet.
-}
feedbackCard : Model -> Html Msg
feedbackCard model =
    button
        [ class "card daily-card feedback-card"
        , E.onClick
            (if model.account /= Nothing then
                Go "/ideas"

             else
                OpenPanel FeedbackP
            )
        ]
        [ span [ class "daily-icon", A.attribute "aria-hidden" "true" ] [ text "💡" ]
        , span [ class "daily-text" ]
            [ b [] [ text "Ideas & feedback" ]
            , span []
                [ text
                    (if model.account /= Nothing then
                        "Vote for what you want next, or send your own idea"

                     else
                        "Ask for a feature, report a bug, or tell us what you think"
                    )
                ]
            ]
        , span [ class "daily-go", A.attribute "aria-hidden" "true" ] [ text "›" ]
        ]


feedbackSheet : (String -> List (Html Msg) -> Html Msg) -> Html Msg -> Model -> Html Msg
feedbackSheet sheet errorLine model =
    let
        fb =
            model.feedback

        kinds =
            [ ( "idea", "💡", "Idea" ), ( "bug", "🐞", "Bug" ), ( "other", "💬", "Other" ) ]

        placeholder =
            case fb.kind of
                "bug" ->
                    "What happened? What were you doing when it went wrong?"

                "other" ->
                    "Tell us anything!"

                _ ->
                    "What should we add? A hopper, a world, a mode…"

        left =
            feedbackMax - String.length fb.text
    in
    if fb.sent then
        sheet "Thank you!"
            [ div [ class "remember" ]
                [ span [ class "remember-icon", A.attribute "aria-hidden" "true" ] [ text "💌" ]
                , p [] [ text "Got it. We read every note, and the best ideas end up in the game." ]
                ]
            , div [ class "actions" ]
                [ if model.account /= Nothing && model.page /= IdeasPage then
                    button [ class "btn primary big", E.onClick (Go "/ideas") ] [ text "See what everyone wants" ]

                  else
                    button [ class "btn primary big", E.onClick ClosePanel ] [ text "Back to hopping" ]
                , button [ class "link", E.onClick (OpenPanel FeedbackP) ] [ text "Send another" ]
                ]
            ]

    else
        sheet "Ideas & feedback"
            [ p [ class "muted" ] [ text "Want something new in Jump!, or found something broken? Tell us here." ]
            , Html.form [ class "auth-form feedback-form", E.onSubmit SendFeedback ]
                [ div [ class "feedback-kinds", A.attribute "role" "radiogroup", A.attribute "aria-label" "What kind of note" ]
                    (List.map
                        (\( k, icon, label ) ->
                            button
                                [ A.type_ "button"
                                , classList [ ( "feedback-kind", True ), ( "on", fb.kind == k ) ]
                                , A.attribute "role" "radio"
                                , A.attribute "aria-checked"
                                    (if fb.kind == k then
                                        "true"

                                     else
                                        "false"
                                    )
                                , E.onClick (FeedbackKind k)
                                ]
                                [ span [ A.attribute "aria-hidden" "true" ] [ text icon ], text label ]
                        )
                        kinds
                    )
                , textarea
                    [ A.value fb.text
                    , E.onInput FeedbackText
                    , A.placeholder placeholder
                    , A.attribute "aria-label" "Your note"
                    , A.maxlength feedbackMax
                    , A.rows 5
                    ]
                    []
                , if left < 150 then
                    span [ class "feedback-left" ] [ text (String.fromInt left ++ " left") ]

                  else
                    text ""
                , errorLine
                , if model.online then
                    button [ class "btn primary big", A.type_ "submit", A.disabled (model.form.busy || String.length (String.trim fb.text) < 3) ]
                        [ text
                            (if model.form.busy then
                                "Sending…"

                             else
                                "Send"
                            )
                        ]

                  else
                    p [ class "notice" ] [ text "You're offline. Your note will wait here until you're back." ]
                ]
            , p [ class "sheet-foot" ]
                [ text
                    (case model.account of
                        Just name ->
                            "Sent as " ++ name ++ "."

                        Nothing ->
                            (if String.trim model.name == "" then
                                ""

                             else
                                "Sent as " ++ model.name ++ ". "
                            )
                                ++ "Please don't share private things like your address."
                    )
                ]
            ]


installHint : Model -> Html Msg
installHint model =
    case model.install of
        "ios" ->
            div [ class "card install" ]
                [ p [] [ b [] [ text "Play it like an app. " ], text "Tap Share, then “Add to Home Screen”. It works offline too." ]
                , button [ class "icon-btn", E.onClick DismissInstall, A.attribute "aria-label" "Dismiss" ] [ text "✕" ]
                ]

        "prompt" ->
            div [ class "card install" ]
                [ p [] [ b [] [ text "Play it like an app. " ], text "Install Jump!; it works offline too." ]
                , button [ class "btn small primary", E.onClick Install ] [ text "Install" ]
                , button [ class "icon-btn", E.onClick DismissInstall, A.attribute "aria-label" "Dismiss" ] [ text "✕" ]
                ]

        _ ->
            text ""


shop : Model -> Html Msg
shop model =
    div [ class "overlay center shop-wrap" ]
        [ div [ class "card shop" ]
            [ div [ class "shop-top" ]
                [ div [ class "shop-head" ]
                    [ div [ class "tabs shop-tabs", A.attribute "role" "tablist" ]
                        [ shopTabBtn model "hoppers" "🐸 Hoppers"
                        , shopTabBtn model "worlds" "🌍 Worlds"
                        ]
                    , coinChip model.coins
                    ]
                , if model.shopTab == "hoppers" then
                    div [ class "skin-filters" ]
                        (List.map
                            (\( f, label ) ->
                                button [ classList [ ( "skin-filter", True ), ( "on", model.shopFilter == f ) ], E.onClick (ShopFilter f), A.attribute "aria-pressed" (if model.shopFilter == f then "true" else "false") ] [ text label ]
                            )
                            [ ( "all", "All" ), ( "mine", "Yours" ), ( "animals", "Animals" ), ( "sea", "Sea" ), ( "fun", "Fun" ) ]
                        )

                  else
                    text ""
                ]
            , if model.shopTab == "hoppers" then
                hoppersTab model

              else
                worldsTab model
            , button [ class "btn primary big", E.onClick CloseShop ] [ text "Done" ]
            ]
        ]


shopTabBtn : Model -> String -> String -> Html Msg
shopTabBtn model t label =
    button
        [ classList [ ( "tab", True ), ( "on", model.shopTab == t ) ]
        , E.onClick (ShopTab t)
        , A.attribute "role" "tab"
        , A.attribute "aria-selected" (if model.shopTab == t then "true" else "false")
        ]
        [ text label ]


{-| Which group a hopper is in, for the picker's filters. -}
skinKind : String -> String
skinKind id =
    if List.member id [ "fish", "tropical", "turtle", "squid", "dolphin", "whale" ] then
        "sea"

    else if List.member id [ "bunny", "pig", "dog", "panda", "penguin", "fox", "parrot", "giraffe", "lion", "frog", "duck", "cat" ] then
        "animals"

    else
        "fun"


hoppersTab : Model -> Html Msg
hoppersTab model =
    let
        owns id =
            id == "pip" || List.member id model.owned

        shown =
            skins
                |> List.filter
                    (\( id, _, _ ) ->
                        case model.shopFilter of
                            "mine" ->
                                owns id

                            "all" ->
                                True

                            f ->
                                skinKind id == f
                    )
    in
    div []
        [ p [ class "muted" ] [ text "Grab Jumpbux on the road to unlock more." ]
        , div [ class "skins" ]
                (List.map
                    (\( id, label, price ) ->
                        let
                            owned =
                                id == "pip" || List.member id model.owned

                            wearing =
                                model.skin == id

                            afford =
                                model.coins >= price
                        in
                        button
                            [ classList [ ( "skin", True ), ( "wearing", wearing ), ( "locked", not owned ) ]
                            , E.onClick
                                (if owned then
                                    Wear id

                                 else if afford then
                                    Buy id price

                                 else
                                    NoOp
                                )
                            , A.disabled (not owned && not afford)
                            ]
                            [ Draw.skinPreview id 0
                            , span [ class "skin-name" ] [ text label ]
                            , span [ class "skin-price" ]
                                (if wearing then
                                    [ text "Playing" ]

                                 else if owned then
                                    [ text "Choose" ]

                                 else
                                    [ coinChip price ]
                                )
                            ]
                    )
                    shown
                )
            ]


{-| What a world costs to unlock. Everyone has Sunny Meadows, The Big
City, Dusty Dunes and Winter Land; the more exotic, the more Jumpbux.
-}
worldPrice : Int -> Int
worldPrice z =
    case z of
        9 ->
            20

        3 ->
            30

        6 ->
            40

        14 ->
            50

        4 ->
            60

        7 ->
            70

        11 ->
            80

        15 ->
            90

        17 ->
            45

        18 ->
            35

        19 ->
            75

        5 ->
            100

        16 ->
            110

        13 ->
            120

        12 ->
            150

        _ ->
            if List.member z freeZones then
                0

            else
                100


{-| New rows in the builder only use worlds you own: a level you open (or
remix) that ends in one you don't starts you back in Sunny Meadows. Rows
already in it keep their worlds.
-}
ownedZone : Model -> Builder.Model -> Builder.Model
ownedZone model b =
    if worldUnlocked model b.zone then
        b

    else
        { b | zone = 0 }


freeZones : List Int
freeZones =
    [ 0, 10, 2, 1 ]


worldUnlocked : Model -> Int -> Bool
worldUnlocked model z =
    worldPrice z == 0 || List.member ("z" ++ String.fromInt z) model.owned


{-| The worlds your solo runs (and rooms you start) go through: the ones
you picked that you've unlocked, or the free ones if that leaves none.
-}
myZones : Model -> List Int
myZones model =
    case List.filter (worldUnlocked model) model.biomes of
        [] ->
            List.filter (\z -> List.member z freeZones) World.allZones

        zs ->
            zs


worldsTab : Model -> Html Msg
worldsTab model =
    div []
            [ p [ class "muted" ] [ text "Pick the places your solo runs go through. Rooms you start use them too. Unlock more with Jumpbux. The daily challenge always goes through every usual world, so you get a peek." ]
            , div [ class "biomes" ]
                (List.map
                    (\z ->
                        let
                            unlocked =
                                worldUnlocked model z

                            on =
                                unlocked && List.member z (myZones model)

                            price =
                                worldPrice z
                        in
                        if unlocked then
                            button
                                [ classList [ ( "biome", True ), ( "on", on ), ( "z" ++ String.fromInt z, True ) ]
                                , E.onClick (ToggleBiome z)
                                , A.attribute "aria-pressed" (if on then "true" else "false")
                                ]
                                [ span [ class "biome-name" ] [ text (zoneName z) ]
                                , span [ class "biome-check", A.attribute "aria-hidden" "true" ] [ text (if on then "✓" else "") ]
                                ]

                        else
                            button
                                [ classList [ ( "biome", True ), ( "locked", True ), ( "z" ++ String.fromInt z, True ) ]
                                , E.onClick (BuyWorld z)
                                , A.disabled (model.coins < price)
                                , A.attribute "aria-label" ("Unlock " ++ zoneName z ++ " for " ++ String.fromInt price ++ " Jumpbux")
                                ]
                                [ span [ class "biome-name" ] [ text (zoneName z) ]
                                , span [ class "biome-price" ] [ coinChip price ]
                                ]
                    )
                    World.allZones
                )
            ]


score : Run -> Html msg
score run =
    div [ class "score" ]
        [ b [] [ text (String.fromInt run.me.best) ] ]


soloHud : Model -> Html Msg
soloHud model =
    case model.run of
        Just run ->
            let
                bestSoFar =
                    if model.page == Daily then
                        model.dailyBest

                    else
                        model.best

                -- Let the smooshed sign have the stage first.
                cardAfter =
                    case smooshedAgo model |> orElse (soakedAgo model) of
                        Just age ->
                            age > 1.1

                        Nothing ->
                            True
            in
            div [ class "hud" ]
                [ playLane model
                , a [ class "home-link", A.href "/", A.attribute "aria-label" "Home" ] [ text "←" ]
                , muteButton model
                , favButton model run
                , answerButton model
                , callNoteView model
                , score run
                , div [ class "chips" ]
                    [ if model.page == Solo then
                        button
                            [ classList [ ( "explore-toggle", True ), ( "on", run.explore ) ]
                            , E.onClick ToggleExplore
                            , A.attribute "aria-pressed" (if run.explore then "true" else "false")
                            , A.title "Explore: respawn where you were hit and keep going. Doesn't count for the leaderboard."
                            ]
                            [ span [ class "explore-icon", A.attribute "aria-hidden" "true" ] [ text "🧭" ]
                            , text "Explore"
                            , i [ class "switch" ] []
                            ]

                      else
                        text ""
                    , if model.watchers > 0 then
                        div [ class "best-chip watchers", A.title (String.join ", " model.watcherNames) ]
                            [ i [ class "live-dot" ] []
                            , text
                                ("👀 "
                                    ++ (case model.watcherNames of
                                            [] ->
                                                String.fromInt model.watchers

                                            names ->
                                                String.join ", " (List.take 3 names)
                                                    ++ (if List.length names > 3 then
                                                            " +" ++ String.fromInt (List.length names - 3)

                                                        else
                                                            ""
                                                       )
                                       )
                                    ++ " watching"
                                )
                            ]

                      else
                        text ""
                    , if run.explore then
                        div [ class "best-chip explore-note" ] [ text "Just exploring: not on the leaderboard" ]

                      else
                        text ""
                    , div [ class "best-chip" ]
                        [ text
                            ((if model.page == Daily then
                                "Today "

                              else
                                "Best "
                             )
                                ++ String.fromInt (max bestSoFar run.me.best)
                            )
                        ]
                    , div [ class "best-chip" ] [ coinChip model.coins ]
                    ]
                , if not run.moved then
                    div [ class "tip" ]
                        [ text
                            (if model.page == Daily then
                                "Today's road · hop to start"

                             else
                                "Hop to start"
                            )
                        ]

                  else
                    text ""
                , smooshedSign model
                , case run.me.dead of
                    Just ( how, _ ) ->
                        if cardAfter && not run.explore then
                            div [ class "overlay center" ]
                                [ div [ class "card over" ]
                                    [ p [ class "how" ] [ text (deathLine how) ]
                                    , div [ class "big-score" ] [ text (String.fromInt run.me.best) ]
                                    , if run.newBest then
                                        p [ class "new-best" ] [ text "New best!" ]

                                      else
                                        p [ class "muted" ] [ text ("Best " ++ String.fromInt (max bestSoFar run.me.best)) ]
                                    , if run.got > 0 then
                                        p [ class "got" ] [ text "+", coinChip run.got ]

                                      else
                                        text ""
                                    , if model.account == Nothing && run.me.best > 0 then
                                        button [ class "claim-nudge", E.onClick (OpenPanel ClaimP) ] [ text "Claim your name to get on the leaderboard →" ]

                                      else
                                        text ""
                                    , div [ class "actions" ]
                                        [ button [ class "btn primary big", E.onClick Again, A.autofocus True ] [ text "Hop again" ]
                                        , if model.page == Daily then
                                            let
                                                on =
                                                    isFav model (runFav run)
                                            in
                                            button
                                                [ classList [ ( "btn star-course", True ), ( "on", on ) ]
                                                , E.onClick ToggleFav
                                                , A.attribute "aria-pressed" (if on then "true" else "false")
                                                ]
                                                [ text (if on then "★ Starred" else "☆ Star this course") ]

                                          else
                                            text ""
                                        , a [ class "btn", A.href "/" ] [ text "Home" ]
                                        ]
                                    ]
                                ]

                        else
                            text ""

                    Nothing ->
                        text ""
                ]

        Nothing ->
            text ""


deathLine : String -> String
deathLine how =
    case how of
        "squashed" ->
            "Smooshed flat!"

        "train" ->
            "The train didn't stop."

        "splash" ->
            "Splash! Hoppers can't swim."

        "swept" ->
            "Swept away downstream."

        "fog" ->
            "The fog caught up with you."

        "left" ->
            "Left the room."

        "finish" ->
            "🏁 Made it to the flag!"

        _ ->
            "Out!"


{-| Cheers from watchers float up the right side of the screen. They never
catch taps, so they can't get in the way.
-}
cheersView : Model -> Html Msg
cheersView model =
    div [ class "cheers", A.attribute "aria-hidden" "true" ]
        (model.cheers
            |> List.filter (\c -> model.now - c.at < 3000)
            |> List.map
                (\c ->
                    div
                        [ class "cheer"
                        , A.style "right" (String.fromInt (4 + modBy 5 (round c.at // 7) * 7) ++ "%")
                        ]
                        [ span [ class "cheer-e" ] [ text (emojiAt c.e) ]
                        , span [ class "cheer-from" ] [ text c.from ]
                        ]
                )
        )


{-| Messages from watching friends: at most two, small, near the top, and
gone after five seconds. They never catch taps.
-}
saysView : Bool -> Model -> Html Msg
saysView overBar model =
    div [ classList [ ( "says", True ), ( "over-bar", overBar ) ], A.attribute "aria-live" "polite" ]
        (model.says
            |> List.filter (\s -> model.now - s.at < 5000)
            |> List.reverse
            |> List.map (\s -> div [ class "say" ] [ b [] [ text s.from ], text (" " ++ s.text) ])
        )


{-| Watching a friend's solo run: their name and score up top, and a note
between runs.
-}
watchHud : Model -> Html Msg
watchHud model =
    let
        seat =
            model.room |> Maybe.andThen (.seats >> List.head)

        phase =
            model.room |> Maybe.map .phase |> Maybe.withDefault "lobby"

        who =
            seat |> Maybe.map .name |> Maybe.withDefault "Your friend"

        card title body =
            div [ class "overlay" ]
                [ div [ class "card watch-card" ]
                    [ h2 [] [ text title ]
                    , p [ class "muted" ] [ text body ]
                    , a [ class "btn", A.href "/" ] [ text "Back home" ]
                    ]
                ]
    in
    div [ class "hud" ]
        [ playLane model
        , a [ class "home-link", A.href "/", A.attribute "aria-label" "Home" ] [ text "←" ]
        , if model.connected && model.notice == Nothing && seat /= Nothing then
            -- One tidy bar along the bottom: cheers on top, the message box under them.
            watchBar who model

          else
            text ""
        , case ( model.connected, model.room |> Maybe.andThen .call ) of
            ( True, Just c ) ->
                callButtonFor False True c.names model

            _ ->
                text ""
        , callNoteView model
        , case seat of
            Just s ->
                div [ class "watch-pill" ]
                    [ span [ class "live-dot" ] []
                    , span [ class "watch-who" ] [ text ("Watching " ++ s.name) ]
                    , b [] [ text (String.fromInt (liveBest model s)) ]
                    ]

            Nothing ->
                text ""
        , if not model.connected then
            div [ class "tip" ] [ text "Connecting…" ]

          else
            case ( model.notice, phase ) of
                ( Just n, _ ) ->
                    card "Can't watch" n

                ( Nothing, "over" ) ->
                    card (who ++ " got " ++ String.fromInt (seat |> Maybe.map .best |> Maybe.withDefault 0)) "Stay here and you'll see their next run as soon as they hop."

                ( Nothing, "lobby" ) ->
                    if model.room == Nothing then
                        text ""

                    else
                        card "Not playing right now" (who ++ " isn't on a solo run. This picks up as soon as they start one.")

                _ ->
                    text ""
        ]


{-| In a party room's lobby: online friends who aren't here yet, each
with an Invite button (it pops a note up in the corner of their screen).
-}
inviteList : List { a | name : String } -> Model -> Html Msg
inviteList seats model =
    let
        here =
            List.map (.name >> String.toLower) seats

        mates =
            model.friends
                |> List.filter (\f -> f.status == "friend" && f.online && not (List.member (String.toLower f.name) here))
                |> List.sortBy (\f -> String.toLower f.name)
    in
    if model.account == Nothing || List.isEmpty mates || List.length seats >= 4 then
        text ""

    else
        div [ class "invite-list" ]
            (div [ class "invite-label" ] [ text "Invite a friend" ]
                :: List.map
                    (\f ->
                        div [ class "invite-row" ]
                            [ span [] [ i [ class "online-dot" ] [], text f.name ]
                            , if List.member f.name model.invited then
                                span [ class "muted" ] [ text "Invited ✓" ]

                              else
                                button [ class "btn small", E.onClick (InviteFriend f.name) ] [ text "Invite" ]
                            ]
                    )
                    (List.take 6 mates)
            )


{-| A watcher's bar along the bottom: cheers on top, the message box
under them. Solo watchers and party players who are out both get it.
-}
watchBar : String -> Model -> Html Msg
watchBar who model =
    div [ class "watch-bar" ]
        [ div [ class "watch-cheers", A.title ("Cheer " ++ who ++ " on") ]
            (List.indexedMap (\i e -> button [ class "emote-btn", E.onClick (SendEmote i), A.attribute "aria-label" ("Cheer " ++ e) ] [ text e ]) emojis)
        , Html.form [ class "say-form", E.onSubmit SaySend ]
            [ input [ A.value model.sayDraft, E.onInput SayDraft, A.maxlength 60, A.placeholder ("Say something to " ++ who), A.attribute "aria-label" ("Message " ++ who), A.attribute "autocomplete" "off" ] []
            , button [ class "btn small primary", A.type_ "submit", A.disabled (String.trim model.sayDraft == "") ] [ text "Send" ]
            , case model.sayNote of
                Just ( note, at ) ->
                    if model.now - at < 3500 then
                        span [ classList [ ( "say-note", True ), ( "ok", note == "Sent!" ) ] ] [ text note ]

                    else
                        text ""

                Nothing ->
                    text ""
            ]
        ]


{-| Out of a party round (or waiting for the next one) and watching the
others: the same cheers and messages a solo watcher has. Not in races,
where you respawn.
-}
partyWatching : Model -> Bool
partyWatching model =
    case ( model.room, model.run ) of
        ( Just room, Just run ) ->
            room.phase
                == "playing"
                && room.you
                /= Nothing
                && model.connected
                && not run.race
                && clock model run
                >= 0
                && (run.watching || run.me.dead /= Nothing)

        _ ->
            False


{-| The columns hoppers use, for a call's bubble to keep off (`keepClear` in
static/index.html), and a little more: `.stage` is 12px bigger all round.
`strip` there does the same sums.
-}
playLane : Model -> Html msg
playLane model =
    div [ class "play-lane", A.attribute "aria-hidden" "true", A.style "width" (String.fromFloat (toFloat World.cols * tileSize model + 24) ++ "px") ] []


{-| Join the room's video call, or start it. In it, the call has its own
buttons. `big` is the one on a card, and the other floats over the game.
-}
callButton : Bool -> Model -> Html Msg
callButton big model =
    case model.room of
        Just room ->
            if room.you == Nothing then
                text ""

            else
                callButtonFor big False (callers room |> List.map .name) model

        Nothing ->
            text ""


{-| On our own solo run: only there once a friend who's watching has called.
-}
answerButton : Model -> Html Msg
answerButton model =
    case model.soloCall |> Maybe.map .names |> Maybe.withDefault [] of
        [] ->
            text ""

        names ->
            callButtonFor False False names model


{-| `there` are the others in the call. `wordy`: say what it is, even before
anyone's in it.
-}
callButtonFor : Bool -> Bool -> List String -> Model -> Html Msg
callButtonFor big wordy there model =
    if not model.calls || model.call /= Nothing then
        text ""

    else
        let
            label =
                if List.isEmpty there then
                    "Video call"

                else
                    "Join " ++ String.join ", " there ++ " on video"
        in
        button
            [ classList [ ( "btn small call-card", big ), ( "icon-btn call-btn", not big ), ( "wordy", wordy ), ( "ringing", not (List.isEmpty there) ) ]
            , E.onClick StartCall
            , A.attribute "aria-label" label
            , A.title label
            ]
            [ span [ class "call-icon", A.attribute "aria-hidden" "true" ] []
            , if big || (wordy && List.isEmpty there) then
                span [ class "call-label" ] [ text label ]

              else if List.isEmpty there then
                text ""

              else
                span [ class "call-label" ] [ text "Join" ]
            ]


{-| Why the call ended, for a few seconds.
-}
callNoteView : Model -> Html msg
callNoteView model =
    case model.callNote of
        Just ( why, at ) ->
            if model.now - at < 6000 then
                div [ class "call-note", A.attribute "role" "status" ] [ text why ]

            else
                text ""

        Nothing ->
            text ""


partyHud : String -> Model -> Html Msg
partyHud id model =
    let
        seats =
            model.room |> Maybe.map .seats |> Maybe.withDefault []

        phase =
            model.room |> Maybe.map .phase |> Maybe.withDefault "lobby"

        roster =
            div [ class "roster" ]
                (List.map
                    (\s ->
                        div [ classList [ ( "chip", True ), ( "out", phase /= "lobby" && not s.alive ), ( "you", Just s.slot == Maybe.andThen .you model.room ) ] ]
                            [ i [ class ("dot c" ++ String.fromInt s.slot) ] []
                            , span [] [ text s.name ]
                            , if s.wins > 0 then
                                span [ class "wins" ] [ text ("🏆" ++ String.fromInt s.wins) ]

                              else
                                text ""
                            , if phase /= "lobby" && s.playing then
                                b []
                                    [ text
                                        (String.fromInt (liveBest model s)
                                            ++ (if race then
                                                    "/" ++ String.fromInt (goalOf model)

                                                else
                                                    ""
                                               )
                                        )
                                    ]

                              else
                                text ""
                            ]
                    )
                    seats
                )

        link =
            model.origin ++ "/r/" ++ id

        race =
            Maybe.map .mode model.room == Just "race"

        modePicker =
            let
                ( title, blurb ) =
                    case model.room |> Maybe.andThen .level of
                        Just _ ->
                            ( "Built level", "A level someone built. Respawn when you're hit. First to the 🏁 on row " ++ String.fromInt (goalOf model) ++ " wins." )

                        Nothing ->
                            modeInfo race
            in
            div [ class "mode-badge" ]
                [ span [ class "mode-icon", A.attribute "aria-hidden" "true" ]
                    [ text
                        (if race then
                            "🏁"

                         else
                            "🏆"
                        )
                    ]
                , span [ class "mode-text" ] [ b [] [ text title ], span [] [ text blurb ] ]
                ]

        joinCode =
            if String.length id == 6 && String.all Char.isDigit id then
                div [ class "join-code" ]
                    [ span [ class "join-code-label" ] [ text "Join code" ]
                    , b [] [ text (String.left 3 id ++ " " ++ String.dropLeft 3 id) ]
                    , span [ class "join-code-how" ] [ text ("Friends tap Got a code? on " ++ String.replace "https://" "" model.origin) ]
                    ]

            else
                text ""

        share =
            div [ class "share" ]
                [ input [ A.value link, A.readonly True, A.id "share-link", A.attribute "aria-label" "Room link" ] []
                , button [ class "btn small", E.onClick Copy ]
                    [ text
                        (if model.copied then
                            "Copied!"

                         else
                            "Copy link"
                        )
                    ]
                ]

        youIn =
            model.room |> Maybe.andThen .you |> (/=) Nothing

        full =
            model.room |> Maybe.map .full |> Maybe.withDefault False
    in
    div [ class "hud" ]
        [ playLane model
        , a [ class "home-link", A.href "/", A.attribute "aria-label" "Leave room" ] [ text "←" ]
        , muteButton model
        , if phase == "playing" then
            callButton False model

          else
            text ""
        , callNoteView model
        , case model.toast of
            Just ( m, _ ) ->
                div [ class "toast" ] [ text m ]

            Nothing ->
                text ""
        , if phase == "playing" then
            smooshedSign model

          else
            text ""
        , case model.run of
            Just run ->
                if phase == "playing" && not run.watching then
                    score run

                else
                    text ""

            Nothing ->
                text ""
        , roster
        , if partyWatching model && model.name /= "" then
            watchBar "everyone" model

          else
            text ""
        , if not model.connected then
            div [ class "tip" ] [ text "Connecting…" ]

          else
            text ""
        , if model.name == "" then
            div [ class "overlay center" ]
                [ div [ class "card" ]
                    [ logo
                    , p [ class "tagline" ] [ text "You've been invited to hop! What should we call you?" ]
                    , nameForm model "Join"
                    , notice model
                    , p [ class "account-links" ] [ text "Claimed a name? ", button [ class "link", E.onClick (OpenPanel LoginP) ] [ text "Log in" ] ]
                    ]
                ]

          else
            case phase of
                "lobby" ->
                    div [ class "overlay center" ]
                        [ div [ class "card lobby" ]
                            [ h2 [] [ text "Party room" ]
                            , p [ class "muted" ] [ text "Up to three friends can join. Everyone plays the same road at the same time." ]
                            , joinCode
                            , share
                            , div [ class "slots" ]
                                (List.map
                                    (\slot ->
                                        case List.filter (\s -> s.slot == slot) seats |> List.head of
                                            Just s ->
                                                div [ class "slot" ] [ i [ class ("dot c" ++ String.fromInt slot) ] [], text s.name ]

                                            Nothing ->
                                                div [ class "slot empty" ] [ i [ class ("dot c" ++ String.fromInt slot) ] [], text "Waiting for a hopper…" ]
                                    )
                                    (List.range 0 3)
                                )
                            , callButton True model
                            , modePicker
                            , inviteList seats model
                            , notice model
                            , if youIn then
                                button [ class "btn primary big", E.onClick StartRound ] [ text "Start!" ]

                              else if full then
                                p [ class "muted" ] [ text "This room is full. You'll watch the next round." ]

                              else
                                text ""
                            ]
                        ]

                "playing" ->
                    case model.run of
                        Just run ->
                            let
                                t =
                                    clock model run
                            in
                            if t < 0 then
                                div [ class "overlay center countdown" ] [ div [ class "count" ] [ text (String.fromInt (ceiling -t)) ] ]

                            else if run.watching then
                                div [ classList [ ( "tip", True ), ( "over-bar", partyWatching model ) ] ] [ text "Watching this round. You're in the next one!" ]

                            else
                                case run.me.dead of
                                    Just ( how, _ ) ->
                                        div [ classList [ ( "tip out", True ), ( "over-bar", partyWatching model ) ] ]
                                            [ text
                                                (if run.race then
                                                    deathLine how ++ " Back in a sec…"

                                                 else
                                                    deathLine how ++ " Watching the others…"
                                                )
                                            ]

                                    Nothing ->
                                        if t < 1.2 then
                                            div [ class "tip go" ] [ text "Go!" ]

                                        else
                                            text ""

                        Nothing ->
                            text ""

                _ ->
                    div [ class "overlay center" ]
                        [ div [ class "card over" ]
                            [ h2 []
                                [ text
                                    (case roundWinner seats of
                                        Just w ->
                                            if race && w.best < goalOf model then
                                                "Race over"

                                            else if race then
                                                w.name ++ " won the race!"

                                            else
                                                w.name ++ " wins the round!"

                                        Nothing ->
                                            "Round over"
                                    )
                                ]
                            , ol [ class "results" ]
                                (seats
                                    |> List.filter .playing
                                    |> List.sortBy (\s -> -s.best)
                                    |> List.indexedMap
                                        (\n s ->
                                            li []
                                                [ span [ class "place" ] [ text (medal n) ]
                                                , i [ class ("dot c" ++ String.fromInt s.slot) ] []
                                                , span [ class "who" ] [ text s.name ]
                                                , span [ class "how" ]
                                                    [ text
                                                        (if race then
                                                            ""

                                                         else
                                                            deathLine (Maybe.withDefault "" s.how)
                                                        )
                                                    ]
                                                , if s.wins > 0 then
                                                    span [ class "wins" ] [ text ("🏆" ++ String.fromInt s.wins) ]

                                                  else
                                                    text ""
                                                , b [] [ text (String.fromInt s.best) ]
                                                ]
                                        )
                                )
                            , modePicker
                            , notice model
                            , if youIn then
                                button [ class "btn primary big", E.onClick StartRound, A.autofocus True ] [ text "Play again" ]

                              else
                                text ""
                            , callButton True model
                            , share
                            ]
                        ]
        ]


{-| A seat's score right now: the room's record, or fresher news from a hop.
-}
liveBest : Model -> Seat -> Int
liveBest model seat =
    let
        mine =
            model.run |> Maybe.andThen (\r -> if r.slot == Just seat.slot && not r.watching then Just r.me.best else Nothing)

        heard =
            Dict.get seat.slot model.others |> Maybe.map .best |> Maybe.withDefault 0
    in
    case mine of
        Just m ->
            max m seat.best

        Nothing ->
            max heard seat.best


roundWinner : List Seat -> Maybe Seat
roundWinner seats =
    let
        playing =
            List.filter .playing seats

        top =
            playing |> List.map .best |> List.maximum |> Maybe.withDefault 0
    in
    case List.filter (\s -> s.best == top) playing of
        [ w ] ->
            if top > 0 then
                Just w

            else
                Nothing

        _ ->
            Nothing


medal : Int -> String
medal n =
    case n of
        0 ->
            "🥇"

        1 ->
            "🥈"

        2 ->
            "🥉"

        _ ->
            String.fromInt (n + 1)


notice : Model -> Html msg
notice model =
    case model.notice of
        Just n ->
            p [ class "notice" ] [ text n ]

        Nothing ->
            text ""



-- DECODERS AND HTTP


scoreDecoder : D.Decoder Score
scoreDecoder =
    D.map4 Score (D.field "name" D.string) (D.field "score" D.int) (D.oneOf [ D.field "online" D.bool, D.succeed False ]) winsField


{-| How many daily challenges they've won (topped the board when the day
ended at midnight Eastern).
-}
winsField : D.Decoder Int
winsField =
    D.oneOf [ D.field "wins" D.int, D.succeed 0 ]


{-| A little trophy with their daily wins, next to a name on the boards.
-}
winsChip : Int -> Html msg
winsChip n =
    if n > 0 then
        span [ class "wins-chip", A.title (plural n "daily challenge won" "daily challenges won") ] [ text ("🏆 " ++ String.fromInt n) ]

    else
        text ""


{-| "🏆 Won 3 daily challenges", for Me and friends' pages.
-}
winsLine : Int -> Html msg
winsLine n =
    if n > 0 then
        p [ class "wins-line" ] [ text ("🏆 Won " ++ plural n "daily challenge" "daily challenges") ]

    else
        text ""


{-| A page of the full leaderboard (all time, or today's daily), 100 at a
time.
-}
fetchFull : Model -> Int -> Cmd Msg
fetchFull model offset =
    Http.post
        { url = "/rpc/scores"
        , body =
            Http.jsonBody
                (JE.object
                    ([ ( "offset", JE.int offset ), ( "limit", JE.int 100 ) ]
                        ++ (if model.board == "daily" then
                                [ ( "daily", JE.string model.today ) ]

                            else
                                []
                           )
                    )
                )
        , expect = Http.expectJson (GotFull offset) (D.map2 Tuple.pair (D.field "top" (D.list scoreDecoder)) (D.oneOf [ D.field "more" D.bool, D.succeed False ]))
        }


{-| Everyone on the board, 100 at a time with a button for more.
-}
leaderboardPage : Model -> Html Msg
leaderboardPage model =
    let
        me =
            Maybe.withDefault "" model.account

        row i sc =
            li [ classList [ ( "me", sc.name == me ) ] ]
                [ i_ [ class "rank" ] [ text (String.fromInt (i + 1)) ]
                , span [ class "board-name" ]
                    [ span [ class "board-text" ] [ text sc.name ]
                    , winsChip sc.wins
                    , if (if model.live == Nothing then sc.online else isOnline model sc.name) then
                        span [ class "online-now", A.title "Online now" ] [ Html.i [ class "live-dot" ] [], text "online" ]

                      else
                        text ""
                    ]
                , b [] [ text (String.fromInt sc.score) ]
                ]

        i_ =
            Html.span
    in
    div [ class "overlay home" ]
        [ div [ class "top-bar" ]
            [ button [ class "chip-btn", E.onClick (Go "/") ] [ text "← Home" ] ]
        , div [ class "card board full-board" ]
            [ h2 [] [ text "Leaderboard" ]
            , div [ class "tabs" ]
                [ button [ classList [ ( "tab", True ), ( "on", model.board == "daily" ) ], E.onClick (ShowFull "daily") ] [ text "Today's daily" ]
                , button [ classList [ ( "tab", True ), ( "on", model.board == "all" ) ], E.onClick (ShowFull "all") ] [ text "All-time farthest" ]
                ]
            , if List.isEmpty model.full && not model.fullLoading then
                p [ class "muted" ] [ text "No scores yet. Be the first!" ]

              else
                ol [ class "full-list" ] (List.indexedMap row model.full)
            , if model.fullLoading then
                p [ class "muted center-text" ] [ text "Loading…" ]

              else if model.fullMore then
                button [ class "btn more-btn", E.onClick LoadMore ] [ text "Show 100 more" ]

              else
                text ""
            , notice model
            ]
        ]


fetchDaily : String -> Cmd Msg
fetchDaily day =
    Http.post
        { url = "/rpc/scores"
        , body = Http.jsonBody (JE.object [ ( "daily", JE.string day ) ])
        , expect = Http.expectJson GotDaily (D.field "top" (D.list scoreDecoder))
        }


fetchScores : Cmd Msg
fetchScores =
    Http.post
        { url = "/rpc/scores"
        , body = Http.jsonBody (JE.object [])
        , expect = Http.expectJson GotScores (D.field "top" (D.list scoreDecoder))
        }


seatDecoder : D.Decoder Seat
seatDecoder =
    D.map8 Seat
        (D.field "slot" D.int)
        (D.field "name" D.string)
        (D.field "online" D.bool)
        (D.field "playing" D.bool)
        (D.field "alive" D.bool)
        (D.field "best" D.int)
        (D.field "how" (D.nullable D.string))
        (D.oneOf [ D.field "skin" D.string, D.succeed "pip" ])
        |> D.andThen (\mk -> D.map mk (D.oneOf [ D.field "wins" D.int, D.succeed 0 ]))
        |> D.andThen (\mk -> D.map mk (D.oneOf [ D.field "calling" D.bool, D.succeed False ]))


roomDecoder : D.Decoder Room
roomDecoder =
    D.map8 Room
        (D.field "id" D.string)
        (D.field "phase" D.string)
        (D.field "round" D.int)
        (D.field "seed" D.int)
        (D.field "startAt" D.float)
        (D.field "now" D.float)
        (D.field "you" (D.nullable D.int))
        (D.field "full" D.bool)
        |> D.andThen (\f -> D.map3 (\seats mode zones -> f seats mode zones) (D.field "seats" (D.list seatDecoder)) (D.oneOf [ D.field "mode" D.string, D.succeed "normal" ]) (D.oneOf [ D.field "zones" (D.list D.int), D.succeed [] ]))
        |> D.andThen (\f -> D.map3 f (D.oneOf [ D.field "level" (D.nullable D.string), D.succeed Nothing ]) (D.oneOf [ D.field "goal" D.int, D.succeed raceGoal ]) soloCallDecoder)


posDecoder : D.Decoder ( Int, ( Float, Int ), Int )
posDecoder =
    D.map4 (\slot x y best -> ( slot, ( x, y ), best ))
        (D.field "slot" D.int)
        (D.field "x" D.float)
        (D.field "y" D.int)
        (D.field "best" D.int)



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Browser.Events.onAnimationFrame Frame
        , Browser.Events.onKeyDown (D.map Key (D.field "key" D.string))
        , gameArea Resized
        , callChanged CallChanged
        , swipe Swipe
        , wsMessage WsMessage
        , wsStatus WsStatus
        , netStatus NetStatus
        , topScores PushedScores
        , live Live
        , newDay NewDay
        , installReady InstallReady
        , if model.page == AdminPage then
            Sub.map AdminMsg Admin.subscriptions

          else
            Sub.none
        ]


orElse : Maybe a -> Maybe a -> Maybe a
orElse other first =
    case first of
        Just _ ->
            first

        Nothing ->
            other


-- FAVORITE LEVELS


sameLevel : Fav -> Fav -> Bool
sameLevel a b =
    a.seed == b.seed && List.sort a.zones == List.sort b.zones


isFav : Model -> Fav -> Bool
isFav model fav =
    List.any (sameLevel fav) model.favs


addFav : Fav -> Model -> ( Model, Cmd Msg )
addFav fav model =
    let
        l =
            fav :: List.filter (not << sameLevel fav) model.favs |> List.take 200
    in
    ( { model | favs = l }, Cmd.batch [ saveFavs l, syncFavs model [ fav ], sound "coin" ] )


toggleFav : Fav -> Model -> ( Model, Cmd Msg )
toggleFav fav model =
    if isFav model fav then
        unfav fav model

    else
        addFav fav model


{-| Today's daily challenge, as a favorite.
-}
todaysFav : Model -> Fav
todaysFav model =
    { seed = Daily.seed model.today, zones = World.dailyZones, at = model.now }


unfav : Fav -> Model -> ( Model, Cmd Msg )
unfav fav model =
    let
        l =
            List.filter (not << sameLevel fav) model.favs
    in
    ( { model | favs = l }
    , Cmd.batch
        [ saveFavs l
        , if model.account /= Nothing && model.token /= "" && model.online then
            rpc "unfavorite" [ ( "token", JE.string model.token ), ( "seed", JE.int fav.seed ), ( "zones", JE.list JE.int fav.zones ) ] GotFavs favsDecoder

          else
            Cmd.none
        ]
    )


{-| Signed in, your favorites live on your account: send any new ones and
take back the whole list.
-}
syncFavs : Model -> List Fav -> Cmd Msg
syncFavs model add =
    if model.account /= Nothing && model.token /= "" && model.online then
        rpc "favorites"
            [ ( "token", JE.string model.token )
            , ( "add", JE.list (\f -> JE.object [ ( "seed", JE.int f.seed ), ( "zones", JE.list JE.int f.zones ), ( "at", JE.int (round f.at) ) ]) add )
            ]
            GotFavs
            favsDecoder

    else
        Cmd.none


favsDecoder : D.Decoder (List Fav)
favsDecoder =
    D.field "favorites"
        (D.list
            (D.map3 Fav
                (D.field "seed" D.int)
                (D.field "zones" (D.list D.int))
                (D.field "at" D.float)
            )
        )


zoneIcons : List Int -> String
zoneIcons zones =
    zones |> List.map (zoneName >> String.words >> List.head >> Maybe.withDefault "") |> String.concat


favButton : Model -> Run -> Html Msg
favButton model run =
    starButton "fav-btn" ToggleFav (isFav model (runFav run)) "this level"


{-| The level being played, as a favorite. -}
runFav : Run -> Fav
runFav run =
    { seed = run.world.seed, zones = run.world.zones, at = 0 }


starButton : String -> Msg -> Bool -> String -> Html Msg
starButton cls msg on what =
    button
        [ classList [ ( "icon-btn " ++ cls, True ), ( "on", on ) ]
        , E.onClick msg
        , A.attribute "aria-pressed" (if on then "true" else "false")
        , A.attribute "aria-label" ("Favorite " ++ what)
        , A.title (if on then "In your favorites" else "Save " ++ what ++ " to your favorites")
        ]
        [ text (if on then "★" else "☆") ]


{-| "Meadow, Beach and City": a favorite's name is the worlds it goes
through.
-}
zoneWords : List Int -> String
zoneWords zones =
    let
        names =
            zones |> List.map (zoneName >> String.words >> List.drop 1 >> List.filter (\w -> w /= "The") >> String.join " ")
    in
    case List.reverse names of
        [] ->
            "A level"

        [ one ] ->
            one

        last :: rest ->
            String.join ", " (List.reverse rest) ++ " and " ++ last


{-| One level in a list: its worlds as a big picture, its name, a small
line under it, and its buttons (Play last, always).
-}
levelTile : String -> String -> String -> List (Html Msg) -> Html Msg
levelTile icons name sub buttons =
    li [ class "lv" ]
        [ span [ class "lv-pic", A.attribute "aria-hidden" "true" ] [ text icons ]
        , span [ class "lv-info" ]
            [ span [ class "lv-name" ] [ text name ]
            , if sub == "" then
                text ""

              else
                span [ class "lv-sub" ] [ text sub ]
            ]
        , span [ class "lv-btns" ] buttons
        ]


favRow : Model -> Fav -> Html Msg
favRow model fav =
    let
        ( icon, name, sub ) =
            case Daily.dayOf model.today fav.seed of
                Just day ->
                    ( "📅"
                    , if day == model.today then
                        "Today's daily"

                      else
                        "Daily challenge"
                    , Daily.label day
                    )

                Nothing ->
                    ( zoneIcons fav.zones, zoneWords fav.zones, "" )
    in
    levelTile icon
        name
        sub
        [ button [ class "icon-btn lv-x", E.onClick (Unfav fav), A.attribute "aria-label" "Take out of favorites", A.title "Take out of favorites" ] [ text "✕" ]
        , button [ class "btn primary small", E.onClick (PlayFav fav) ] [ text "▶ Play" ]
        ]


{-| Everyone's ideas and bugs, to vote on. Signed-in players only.
-}
ideasPage : Model -> Html Msg
ideasPage model =
    div [ class "overlay home" ]
        [ div [ class "top-bar" ]
            [ button [ class "chip-btn", E.onClick (Go "/") ] [ text "← Home" ] ]
        , div [ class "card ideas-page" ]
            [ h2 [] [ text "💡 Ideas & bugs" ]
            , case model.account of
                Just _ ->
                    div []
                        [ p [ class "muted" ] [ text "Tap ▲ if you want it, ▼ if you don't. The most wanted go to the top." ]
                        , button [ class "btn primary idea-send", E.onClick (OpenPanel FeedbackP) ] [ text "＋ Send your idea" ]
                        , Html.map IdeasMsg (Ideas.view model.ideas)
                        ]

                Nothing ->
                    div [ class "ideas-locked" ]
                        [ p [] [ text "Sign in to see everyone's ideas and vote for your favorites." ]
                        , div [ class "actions" ]
                            [ button [ class "btn primary big", E.onClick (OpenPanel ClaimP) ] [ text "Claim your name" ]
                            , button [ class "link", E.onClick (OpenPanel LoginP) ] [ text "Log in" ]
                            , button [ class "link", E.onClick (OpenPanel FeedbackP) ] [ text "Just send an idea" ]
                            ]
                        ]
            ]
        ]


{-| On home: one small card that opens your page (`/me`): your runs, your
levels and the builder live there.
-}
meCard : Model -> Html Msg
meCard model =
    button [ class "card daily-card me-card", E.onClick (Go "/me") ]
        [ span [ class "daily-icon me-pip", A.attribute "aria-hidden" "true" ] [ Draw.skinPreview model.skin 0 ]
        , span [ class "daily-text" ]
            [ b [] [ text (Maybe.withDefault "Me" model.account) ]
            , span [] [ text "My runs, my levels, build a level" ]
            ]
        , span [ class "daily-go", A.attribute "aria-hidden" "true" ] [ text "›" ]
        ]


{-| The levels page: three tabs, each a plain list with big Play buttons.
Codes stay out of sight; "Got a code?" opens a box to type one.
-}
favoritesPage : Model -> Html Msg
favoritesPage model =
    let
        tab t label count =
            button
                [ classList [ ( "lv-tab", True ), ( "on", model.levelTab == t ) ]
                , E.onClick (OpenLevels t)
                , A.attribute "aria-pressed" (if model.levelTab == t then "true" else "false")
                ]
                [ text label, span [ class "lv-count" ] [ text (String.fromInt count) ] ]

        empty icon line extra =
            div [ class "lv-empty" ] (span [ class "lv-empty-icon", A.attribute "aria-hidden" "true" ] [ text icon ] :: p [] [ text line ] :: extra)

        note n =
            case n of
                Just t ->
                    p [ class "fav-note" ] [ text t ]

                Nothing ->
                    text ""

        codeBox form =
            div [ class "code-box" ]
                [ button [ class "link", E.onClick ToggleCodeBox ] [ text (if model.codeBox then "Hide" else "Got a level code?") ]
                , if model.codeBox then
                    form

                  else
                    text ""
                ]

        body =
            case model.levelTab of
                FavTab ->
                    [ if List.isEmpty model.favs then
                        empty "⭐" "No favorites yet. While you play, tap the ☆ at the top to keep that level here. The daily challenge has one too." []

                      else
                        ul [ class "lv-list" ] (List.map (favRow model) model.favs)
                    , note model.favNote
                    , if model.account == Nothing && not (List.isEmpty model.favs) then
                        p [ class "muted small-note" ] [ text "Saved on this device. Claim your name to keep them everywhere." ]

                      else
                        text ""
                    , codeBox
                        (Html.form [ class "name-form seed-form", E.onSubmit AddSeed ]
                            [ input
                                [ A.value model.favSeed
                                , E.onInput FavSeedInput
                                , A.placeholder "Type the code"
                                , A.attribute "aria-label" "Level code"
                                , A.attribute "autocapitalize" "characters"
                                , A.autocomplete False
                                , A.spellcheck False
                                ]
                                []
                            , button [ class "btn small", A.type_ "submit", A.disabled (model.favSeed == "") ] [ text "Add" ]
                            ]
                        )
                    ]

                MadeTab ->
                    [ a [ class "btn primary build-link", A.href "/build" ] [ text "🛠️ Build a new level" ]
                    , if List.isEmpty model.levels then
                        empty "🛠️" "You haven't made a level yet. Tap Build, add some rows, then tap Save." []

                      else
                        ul [ class "lv-list" ] (List.map (levelRow model) model.levels)
                    , note model.levelNote
                    , if model.account == Nothing then
                        div [ class "lv-claim" ]
                            [ p [] [ text "These are only on this device and can get lost. Claim your name to keep your levels safe forever." ]
                            , button [ class "btn small primary", E.onClick (OpenPanel ClaimP) ] [ text "Claim your name" ]
                            ]

                      else
                        text ""
                    , codeBox (levelCodeForm model)
                    ]

                FriendsTab ->
                    [ if model.account == Nothing then
                        empty "👯" "Claim your name and add friends. Levels they make show up here." []

                      else if List.isEmpty model.friendLevels then
                        empty "👯" "Nothing yet. When your friends make levels, they show up here." []

                      else
                        ul [ class "lv-list" ] (List.map (friendLevelRow model) model.friendLevels)
                    ]
    in
    div [ class "overlay home" ]
        [ div [ class "top-bar" ]
            [ button [ class "chip-btn", E.onClick (Go "/") ] [ text "← Home" ] ]
        , div [ class "card favs-page me-page" ]
            [ div [ class "me-head" ]
                [ span [ class "me-pip", A.attribute "aria-hidden" "true" ] [ Draw.skinPreview model.skin 0 ]
                , h2 [] [ text (Maybe.withDefault "Me" model.account) ]
                ]
            , let
                st =
                    myStats model
              in
              if st.best > 0 then
                p [ class "best" ]
                    [ text ("My best: " ++ String.fromInt st.best)
                    , if st.runs > 0 then
                        span [ class "avg" ] [ text (" · Average: " ++ String.fromInt (round (toFloat st.total / toFloat st.runs))) ]

                      else
                        text ""
                    ]

              else
                text ""
            , winsLine (myStats model).wins
            , runsGraph (myStats model)
            ]
        , div [ class "card favs-page levels-page" ]
            (h2 [] [ text "🎮 My levels" ]
                :: div [ class "lv-tabs" ]
                    [ tab MadeTab "🛠️ I made" (List.length model.levels)
                    , tab FavTab "⭐ Favorites" (List.length model.favs)
                    , tab FriendsTab "👯 Friends" (List.length model.friendLevels)
                    ]
                :: body
            )
        ]


levelCodeForm : Model -> Html Msg
levelCodeForm model =
    Html.form [ class "name-form seed-form", E.onSubmit AddLevelCode ]
        [ input
            [ A.value model.levelDraft
            , E.onInput LevelDraft
            , A.placeholder "Type the code"
            , A.attribute "aria-label" "Built level code"
            , A.attribute "autocapitalize" "off"
            , A.autocomplete False
            , A.spellcheck False
            ]
            []
        , button [ class "btn small", A.type_ "submit", A.disabled (model.levelDraft == "") ] [ text "Add" ]
        ]



-- LEVELS YOU BUILT


{-| Put a level in your list (newest first), in place of the one it was
edited from.
-}
saveLevel : String -> String -> Maybe String -> Model -> ( Model, Cmd Msg )
saveLevel c name replaces model =
    let
        gone =
            case replaces of
                Just old ->
                    if old /= c then
                        [ old ]

                    else
                        []

                Nothing ->
                    []

        l =
            { code = c, name = name, at = model.now }
                :: List.filter (\x -> x.code /= c && not (List.member x.code gone)) model.levels
                |> List.take 200
    in
    queueLevels (List.take 1 l) gone { model | levels = l }
        |> addCmd (saveLevels l)


{-| Signed in, each change goes to your account, one request at a time
in order, so a slow answer never brings back an older list.
-}
queueLevels : List Level.Saved -> List String -> Model -> ( Model, Cmd Msg )
queueLevels add remove model =
    if model.account == Nothing || model.token == "" then
        ( model, Cmd.none )

    else
        flushLevels { model | levelQueue = mergeChanges model.levelQueue { add = add, remove = remove } }


{-| Newer changes (second) win over older ones (first). -}
mergeChanges : LevelChanges -> LevelChanges -> LevelChanges
mergeChanges old new =
    let
        newCodes =
            List.map .code new.add
    in
    { add = new.add ++ List.filter (\x -> not (List.member x.code newCodes) && not (List.member x.code new.remove)) old.add
    , remove = new.remove ++ List.filter (\c -> not (List.member c newCodes) && not (List.member c new.remove)) old.remove
    }


flushLevels : Model -> ( Model, Cmd Msg )
flushLevels model =
    if model.levelBusy || model.levelQueue == noChanges || not model.online || model.token == "" then
        ( model, Cmd.none )

    else
        ( { model | levelBusy = True, levelSent = model.levelQueue, levelQueue = noChanges }
        , levelsRpc model.token model.levelQueue.add model.levelQueue.remove LevelsSaved
        )


{-| "Level 3" when you've made two: the first number no level of yours
is called yet.
-}
defaultLevelName : Model -> String
defaultLevelName model =
    let
        free n =
            if List.any (\l -> l.name == "Level " ++ String.fromInt n) model.levels then
                free (n + 1)

            else
                "Level " ++ String.fromInt n
    in
    free (List.length model.levels + 1)


{-| Signed in, the levels you built live on your account: send new ones
and ones taken out, and take back the whole list.
-}
syncLevels : Model -> List Level.Saved -> List String -> Cmd Msg
syncLevels model add remove =
    if model.account /= Nothing && model.token /= "" && model.online then
        levelsRpc model.token add remove GotLevels

    else
        Cmd.none


levelsRpc : String -> List Level.Saved -> List String -> (Result String (List Level.Saved) -> Msg) -> Cmd Msg
levelsRpc token add remove toMsg =
        rpc "levels"
            [ ( "token", JE.string token )
            , ( "add", JE.list (\l -> JE.object [ ( "code", JE.string l.code ), ( "name", JE.string l.name ), ( "at", JE.int (round l.at) ) ]) add )
            , ( "remove", JE.list JE.string remove )
            ]
            toMsg
            (D.field "levels"
                (D.list
                    (D.map3 Level.Saved
                        (D.field "code" D.string)
                        (D.field "name" D.string)
                        (D.field "at" D.float)
                    )
                )
            )


levelRow : Model -> Level.Saved -> Html Msg
levelRow model l =
    if model.confirmRemove == Just l.code then
        levelTile (levelIcons l.code)
            ("Delete " ++ l.name ++ "?")
            "It's gone for good."
            [ button [ class "lv-small", E.onClick (AskRemove Nothing) ] [ text "No" ]
            , button [ class "btn small danger-fill", E.onClick (RemoveLevel l.code) ] [ text "Yes, delete" ]
            ]

    else
        levelTile (levelIcons l.code)
            l.name
            (levelSize l.code)
            [ button [ class "icon-btn lv-x", E.onClick (AskRemove (Just l.code)), A.attribute "aria-label" ("Delete " ++ l.name), A.title "Delete" ] [ text "✕" ]
            , button [ class "lv-small", E.onClick (CopyLevel l.code), A.title "Copy a link to send a friend" ]
                [ text (if model.copiedLevel == Just l.code then "✓ Copied" else "🔗 Share") ]
            , a [ class "lv-small", A.href ("/build/" ++ l.code) ] [ text "✏️ Edit" ]
            , a [ class "btn primary small", A.href ("/level/" ++ l.code) ] [ text "▶ Play" ]
            ]


{-| The worlds a built level goes through, as emoji. -}
levelIcons : String -> String
levelIcons c =
    case Level.parse c of
        Just rows ->
            zoneIcons (dedupe (List.map Tuple.second rows) |> List.take 3)

        Nothing ->
            "🛠️"


{-| "12 rows" for a level code. -}
levelSize : String -> String
levelSize c =
    case Level.parse c of
        Just rows ->
            plural (List.length rows) "row" "rows"

        Nothing ->
            ""


{-| Playing a level you built: no fog, no score, reach the flag.
-}
levelHud : String -> Model -> Html Msg
levelHud c model =
    case model.run of
        Just run ->
            let
                goal =
                    World.planGoal run.world |> Maybe.withDefault 1

                cardAfter =
                    case smooshedAgo model |> orElse (soakedAgo model) of
                        Just age ->
                            age > 1.1

                        Nothing ->
                            True

                name =
                    case model.levels |> List.filter (\l -> l.code == c) |> List.head of
                        Just l ->
                            l.name

                        Nothing ->
                            if Builder.code model.builder == c && String.trim model.builder.name /= "" then
                                String.trim model.builder.name

                            else
                                case model.friendLevels |> List.filter (\l -> l.code == c) |> List.head of
                                    Just l ->
                                        l.name ++ " by " ++ l.by

                                    Nothing ->
                                        "Built level"

                -- Only your own levels open in the builder. Someone
                -- else's you can remix into a copy of your own.
                mine =
                    model.levelBack == "/build" || List.any (\l -> l.code == c) model.levels

                editBtn =
                    if mine then
                        a [ class "btn", A.href (if model.levelBack == "/build" then "/build" else "/build/" ++ c) ] [ text "✏️ Edit level" ]

                    else
                        button [ class "btn", E.onClick (RemixLevel c (model.friendLevels |> List.filter (\l -> l.code == c) |> List.head |> Maybe.map .name |> Maybe.withDefault "Level")) ] [ text "🎨 Remix" ]
            in
            div [ class "hud" ]
                [ playLane model
                , a [ class "home-link", A.href model.levelBack, A.attribute "aria-label" "Back" ] [ text "←" ]
                , muteButton model
                , answerButton model
                , callNoteView model
                , div [ class "score" ] [ b [] [ text (String.fromInt (min goal run.me.best) ++ "/" ++ String.fromInt goal) ] ]
                , div [ class "chips" ] [ div [ class "best-chip" ] [ text ("🛠️ " ++ name) ] ]
                , if not run.moved then
                    div [ class "tip" ]
                        [ text "Reach the 🏁 · hop to start"
                        , case model.levelTimes of
                            Just (( n, ms ) :: _) ->
                                span [ class "tip-record" ] [ text ("🏆 " ++ n ++ " · " ++ secs ms) ]

                            _ ->
                                text ""
                        ]

                  else
                    text ""
                , smooshedSign model
                , case run.me.dead of
                    Just ( "finish", at ) ->
                        div [ class "overlay center" ]
                            [ div [ class "card over" ]
                                [ p [ class "how" ] [ text "🏁 You made it!" ]
                                , div [ class "big-score" ] [ text (String.fromFloat (toFloat (round (at * 10)) / 10) ++ "s") ]
                                , p [ class "muted" ] [ text name ]
                                , levelBoard model
                                , div [ class "actions" ]
                                    [ button [ class "btn primary big", E.onClick Again, A.autofocus True ] [ text "Play again" ]
                                    , button [ class "btn", E.onClick (RaceLevel c), A.disabled (not model.online) ] [ text "👯 Race friends" ]
                                    , editBtn
                                    ]
                                ]
                            ]

                    Just ( how, _ ) ->
                        if cardAfter then
                            div [ class "overlay center" ]
                                [ div [ class "card over" ]
                                    [ p [ class "how" ] [ text (deathLine how) ]
                                    , div [ class "big-score" ] [ text (String.fromInt (min goal run.me.best) ++ "/" ++ String.fromInt goal) ]
                                    , div [ class "actions" ]
                                        [ button [ class "btn primary big", E.onClick Again, A.autofocus True ] [ text "Try again" ]
                                        , editBtn
                                        ]
                                    ]
                                ]

                        else
                            text ""

                    Nothing ->
                        text ""
                ]

        Nothing ->
            text ""


{-| Each world once, first seen first.
-}
dedupe : List Int -> List Int
dedupe =
    List.foldl (\z acc -> if List.member z acc then acc else acc ++ [ z ]) []



-- LEVELS FRIENDS BUILT


fetchFriendLevels : Model -> Cmd Msg
fetchFriendLevels model =
    if model.account /= Nothing && model.token /= "" && model.online then
        rpc "friendLevels"
            [ ( "token", JE.string model.token ) ]
            GotFriendLevels
            (D.field "levels"
                (D.list
                    (D.map3 FriendLevel
                        (D.field "by" D.string)
                        (D.field "code" D.string)
                        (D.field "name" D.string)
                    )
                )
            )

    else
        Cmd.none


friendLevelRow : Model -> FriendLevel -> Html Msg
friendLevelRow _ l =
    levelTile (levelIcons l.code)
        l.name
        ("by " ++ l.by ++ " · " ++ levelSize l.code)
        [ button [ class "lv-small", E.onClick (RemixLevel l.code l.name), A.title "Make your own copy to change" ] [ text "🎨 Remix" ]
        , a [ class "btn primary small", A.href ("/level/" ++ l.code) ] [ text "▶ Play" ]
        ]



-- A FRIEND'S PAGE


fetchFriendInfo : Model -> String -> Cmd Msg
fetchFriendInfo model name =
    if model.token /= "" && model.online then
        rpc "friendPage"
            [ ( "token", JE.string model.token ), ( "name", JE.string name ) ]
            GotFriendInfo
            (D.map4 FriendInfo
                (D.field "name" D.string)
                (D.field "skin" D.string)
                (D.map5 Stats (D.field "best" D.int) (D.field "runs" D.int) (D.field "total" D.int) (D.field "recent" (D.list D.int)) winsField)
                (D.field "levels" (D.list (D.map2 (\c n -> { code = c, name = n }) (D.field "code" D.string) (D.field "name" D.string))))
            )

    else
        Cmd.none


{-| Their hopper, best, average and runs, and the levels they made: play
them or remix them into your own. Friends only.
-}
friendPage : String -> Model -> Html Msg
friendPage name model =
    let
        now =
            model.friends |> List.filter (\f -> f.status == "friend" && String.toLower f.name == String.toLower name) |> List.head

        top =
            div [ class "top-bar" ] [ button [ class "chip-btn", E.onClick (Go "/") ] [ text "← Home" ] ]
    in
    case model.friendInfo of
        Just (Ok info) ->
            div [ class "overlay home" ]
                [ top
                , div [ class "card favs-page me-page" ]
                    [ div [ class "me-head" ]
                        [ span [ class "me-pip", A.attribute "aria-hidden" "true" ] [ Draw.skinPreview info.skin 0 ]
                        , h2 [] [ text info.name ]
                        , case now of
                            Just f ->
                                span [ class "friend-page-act" ]
                                    [ if f.inRoom || f.solo || f.building /= Nothing then
                                        joinButton f

                                      else
                                        span [ classList [ ( "friend-status", True ), ( "on", f.online ) ] ] [ text (if f.online then "online" else "offline") ]
                                    ]

                            Nothing ->
                                text ""
                        ]
                    , if info.stats.best > 0 then
                        p [ class "best" ]
                            [ text ("Best: " ++ String.fromInt info.stats.best)
                            , if info.stats.runs > 0 then
                                span [ class "avg" ] [ text (" · Average: " ++ String.fromInt (round (toFloat info.stats.total / toFloat info.stats.runs))) ]

                              else
                                text ""
                            ]

                      else
                        text ""
                    , winsLine info.stats.wins
                    , if List.length info.stats.recent < 2 then
                        p [ class "muted small-note" ] [ text (info.name ++ " hasn't played many runs yet.") ]

                      else
                        runsGraph info.stats
                    ]
                , div [ class "card favs-page levels-page" ]
                    [ h2 [] [ text ("🛠️ Levels " ++ info.name ++ " made") ]
                    , if List.isEmpty info.levels then
                        div [ class "lv-empty" ] [ span [ class "lv-empty-icon", A.attribute "aria-hidden" "true" ] [ text "🛠️" ], p [] [ text "No levels yet." ] ]

                      else
                        ul [ class "lv-list" ]
                            (List.map
                                (\l ->
                                    levelTile (levelIcons l.code)
                                        l.name
                                        (levelSize l.code)
                                        [ button [ class "lv-small", E.onClick (RemixLevel l.code l.name), A.title "Make your own copy to change" ] [ text "🎨 Remix" ]
                                        , a [ class "btn primary small", A.href ("/level/" ++ l.code) ] [ text "▶ Play" ]
                                        ]
                                )
                                info.levels
                            )
                    ]
                ]

        Just (Err e) ->
            div [ class "overlay home" ] [ top, div [ class "card favs-page" ] [ p [] [ text e ] ] ]

        Nothing ->
            div [ class "overlay home" ]
                [ top
                , div [ class "card favs-page" ]
                    [ p [ class "muted" ]
                        [ text
                            (if model.account == Nothing then
                                "Sign in to see your friends' pages."

                             else
                                "Loading…"
                            )
                        ]
                    ]
                ]


isParty : Page -> Bool
isParty page =
    case page of
        Party _ ->
            True

        _ ->
            False


isFriendPage : Page -> Bool
isFriendPage page =
    case page of
        FriendPage _ ->
            True

        _ ->
            False



isWatchBuild : Page -> Bool
isWatchBuild page =
    case page of
        WatchBuild _ ->
            True

        _ ->
            False


{-| Tell friends what you're building (a signed-in page; the server
ignores guests).
-}
buildState : Model -> Cmd Msg
buildState model =
    if model.page == BuilderPage && not (List.isEmpty model.builder.rows) then
        soloSend
            (JE.object
                [ ( "type", JE.string "buildState" )
                , ( "code", JE.string (Builder.code model.builder) )
                , ( "name", JE.string model.builder.name )
                ]
            )

    else
        Cmd.none


{-| Watching a friend build: keep a copy of their level as it is now,
rebuilt only when it changes.
-}
syncWatch : Model -> Model
syncWatch model =
    case model.page of
        WatchBuild who ->
            let
                now =
                    model.friends
                        |> List.filter (\f -> String.toLower f.name == String.toLower who)
                        |> List.head
                        |> Maybe.andThen .building
            in
            case now of
                Just ( c, name ) ->
                    if Maybe.map Tuple.first model.watchB == Just c then
                        case model.watchB of
                            Just ( _, b ) ->
                                { model | watchB = Just ( c, { b | name = name } ) }

                            Nothing ->
                                model

                    else
                        case Builder.fromCode c Nothing of
                            Just b ->
                                { model | watchB = Just ( c, { b | name = name } ) }

                            Nothing ->
                                model

                Nothing ->
                    { model | watchB = Nothing }

        _ ->
            model


watchBuildPage : String -> Model -> Html Msg
watchBuildPage who model =
    let
        back =
            button [ class "icon-btn", E.onClick (OpenFriend who), A.attribute "aria-label" ("Back to " ++ who ++ "'s page") ] [ text "←" ]
    in
    case model.watchB of
        Just ( _, b ) ->
            Builder.watchView model.now (\_ -> NoOp) back who b

        Nothing ->
            div [ class "overlay home" ]
                [ div [ class "top-bar" ] [ button [ class "chip-btn", E.onClick (OpenFriend who) ] [ text ("← " ++ who) ] ]
                , div [ class "card favs-page lv-empty" ]
                    [ span [ class "lv-empty-icon", A.attribute "aria-hidden" "true" ] [ text "🛠️" ]
                    , p []
                        [ text
                            (if model.account == Nothing then
                                "Sign in to watch your friends build."

                             else
                                who ++ " isn't building right now. This page shows their level as soon as they start."
                            )
                        ]
                    ]
                ]



withBuildState : ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
withBuildState ( m, c ) =
    ( m, Cmd.batch [ c, buildState m ] )



levelTimesRpc : String -> List ( String, JE.Value ) -> Cmd Msg
levelTimesRpc method args =
    rpc method args GotLevelTimes (D.field "times" (D.list (D.map2 Tuple.pair (D.field "name" D.string) (D.field "ms" D.int))))


secs : Int -> String
secs ms =
    String.fromFloat (toFloat (round (toFloat ms / 100)) / 10) ++ "s"


{-| A built level's fastest finishes, yours marked. -}
levelBoard : Model -> Html Msg
levelBoard model =
    case model.levelTimes of
        Just ((_ :: _) as times) ->
            div [ class "level-board" ]
                [ b [] [ text "🏆 Fastest" ]
                , ol []
                    (List.map
                        (\( n, ms ) ->
                            li [ classList [ ( "me", Just n == model.account ) ] ]
                                [ span [] [ text n ], b [] [ text (secs ms) ] ]
                        )
                        (List.take 5 times)
                    )
                , if model.account == Nothing then
                    p [ class "muted small-note" ] [ text "Claim your name to get on the board." ]

                  else
                    text ""
                ]

        Just [] ->
            p [ class "muted small-note" ]
                [ text
                    (if model.account == Nothing then
                        "No times yet. Claim your name to set the first one!"

                     else
                        "No times yet. Be the first!"
                    )
                ]

        Nothing ->
            text ""
