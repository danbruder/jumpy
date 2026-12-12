module Admin exposing (Model, Msg, init, subscriptions, update, view)

{-| The admin page (`/admin`): who's around, who's new and where from, and
bans. Only admins' sign-ins get data back; everyone else sees a note.
-}

import Html exposing (..)
import Html.Attributes as A exposing (class, classList)
import Html.Events as E
import Http
import Json.Decode as D
import Json.Encode as JE
import Time



-- DATA


type alias Seat =
    { name : String, claimed : Bool, online : Bool, net : String, country : String }


type alias Room =
    { id : String, mode : String, phase : String, seats : List Seat }


type alias Arrival =
    { kind : String, from : String, room : String, with : List String }


type alias Player =
    { name : String
    , created : String
    , country : String
    , net : String
    , arrival : Maybe Arrival
    , seen : Maybe String
    , seenCountry : String
    , seenNet : String
    , ban : Int
    , friends : Int
    , best : Maybe Int
    }


type alias Request =
    { from : String, to : String, accepted : Bool, at : String }


type alias Note =
    { id : Int
    , kind : String
    , message : String
    , name : String
    , claimed : Bool
    , gone : Bool
    , country : String
    , net : String
    , at : String
    , done : Bool
    , public : Bool
    , up : Int
    , down : Int
    }


type alias NetBan =
    { net : String, ban : Int, note : String }


type alias Overview =
    { players : Int
    , online : List String
    , rooms : List Room
    , watching : List ( String, String )
    , signups : List Player
    , requests : List Request
    , banned : List ( String, Int )
    , netBans : List NetBan
    , feedback : List Note
    }


overviewDecoder : D.Decoder Overview
overviewDecoder =
    let
        seat =
            D.map5 Seat
                (D.field "name" D.string)
                (D.field "claimed" D.bool)
                (D.field "online" D.bool)
                (D.field "net" D.string)
                (D.field "country" D.string)

        room =
            D.map4 Room (D.field "id" D.string) (D.field "mode" D.string) (D.field "phase" D.string) (D.field "seats" (D.list seat))

        arrival =
            D.map4 Arrival
                (D.field "kind" D.string)
                (D.oneOf [ D.field "from" D.string, D.succeed "" ])
                (D.oneOf [ D.field "room" D.string, D.succeed "" ])
                (D.oneOf [ D.field "with" (D.list D.string), D.succeed [] ])

        player =
            D.succeed Player
                |> field "name" D.string
                |> field "created" D.string
                |> field "country" D.string
                |> field "net" D.string
                |> field "arrival" (D.nullable arrival)
                |> field "seen" (D.nullable D.string)
                |> field "seenCountry" D.string
                |> field "seenNet" D.string
                |> field "ban" D.int
                |> field "friends" D.int
                |> field "best" (D.nullable D.int)

        field name dec =
            D.map2 (|>) (D.field name dec)

        note =
            D.succeed Note
                |> field "id" D.int
                |> field "kind" D.string
                |> field "message" D.string
                |> field "name" D.string
                |> field "claimed" D.bool
                |> field "gone" D.bool
                |> field "country" D.string
                |> field "net" D.string
                |> field "at" D.string
                |> field "done" D.bool
                |> field "public" D.bool
                |> field "up" D.int
                |> field "down" D.int
    in
    D.succeed Overview
        |> field "players" D.int
        |> field "online" (D.list D.string)
        |> field "rooms" (D.list room)
        |> field "watching" (D.list (D.map2 Tuple.pair (D.field "watcher" D.string) (D.field "player" D.string)))
        |> field "signups" (D.list player)
        |> field "requests" (D.list (D.map4 Request (D.field "from" D.string) (D.field "to" D.string) (D.field "accepted" D.bool) (D.field "at" D.string)))
        |> field "banned" (D.list (D.map2 Tuple.pair (D.field "name" D.string) (D.field "ban" D.int)))
        |> field "netBans" (D.list (D.map3 NetBan (D.field "net" D.string) (D.field "ban" D.int) (D.field "note" D.string)))
        |> field "feedback" (D.list note)



-- MODEL


type Tab
    = Live
    | Players
    | Friends
    | Feedback
    | Bans


{-| Something that needs a yes first.
-}
type Ask
    = Delete String
    | Rename String
    | Ban String Int
    | BanNet String Int
    | MarkNote Int Bool
    | DeleteNote Int


type alias Model =
    { data : Maybe Overview
    , denied : Bool
    , error : Maybe String
    , tab : Tab
    , search : String
    , ask : Maybe Ask
    , busy : Bool
    , toast : Maybe String
    , renameTo : String
    , open : Maybe String
    }


init : String -> ( Model, Cmd Msg )
init token =
    ( { data = Nothing, denied = False, error = Nothing, tab = Live, search = "", ask = Nothing, busy = False, toast = Nothing, renameTo = "", open = Nothing }
    , fetch token
    )


type Msg
    = Got (Result String Overview)
    | Tick
    | SetTab Tab
    | Search String
    | Ask Ask
    | Cancel
    | Confirm
    | Act Ask
    | Done String (Result String ())
    | RenameTo String
    | Open (Maybe String)


fetch : String -> Cmd Msg
fetch token =
    rpc "adminOverview" [ ( "token", JE.string token ) ] Got overviewDecoder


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


send : String -> String -> Ask -> Cmd Msg
send token renameTo ask =
    let
        tok =
            ( "token", JE.string token )

        ( method, fields, said ) =
            case ask of
                Delete name ->
                    ( "adminDelete", [ tok, ( "name", JE.string name ) ], name ++ " was deleted." )

                Rename name ->
                    ( "adminRename", [ tok, ( "name", JE.string name ), ( "to", JE.string renameTo ) ], name ++ " is now " ++ String.trim renameTo ++ "." )

                Ban name level ->
                    ( "adminBan", [ tok, ( "name", JE.string name ), ( "ban", JE.int level ) ], name ++ banSaid level )

                BanNet net level ->
                    ( "adminBanNet", [ tok, ( "net", JE.string net ), ( "ban", JE.int level ) ], "Network " ++ net ++ banSaid level )

                MarkNote id done ->
                    ( "adminFeedback"
                    , [ tok, ( "id", JE.int id ), ( "done", JE.bool done ) ]
                    , if done then
                        "Marked done."

                      else
                        "Back in new."
                    )

                DeleteNote id ->
                    ( "adminFeedback", [ tok, ( "id", JE.int id ), ( "delete", JE.bool True ) ], "Note deleted." )
    in
    rpc method fields (Done said) (D.succeed ())


banSaid : Int -> String
banSaid level =
    case level of
        0 ->
            " is back to normal."

        1 ->
            " is shadow banned."

        _ ->
            " is hard banned."


update : String -> Msg -> Model -> ( Model, Cmd Msg )
update token msg model =
    case msg of
        Got (Ok d) ->
            ( { model | data = Just d, denied = False, error = Nothing }, Cmd.none )

        Got (Err e) ->
            if model.data == Nothing then
                ( { model | denied = e == "No such method.", error = Just e }, Cmd.none )

            else
                ( { model | error = Just e }, Cmd.none )

        Tick ->
            if model.denied || model.busy then
                ( model, Cmd.none )

            else
                ( { model | toast = Nothing }, fetch token )

        SetTab t ->
            ( { model | tab = t, open = Nothing }, Cmd.none )

        Search s ->
            ( { model | search = s }, Cmd.none )

        Ask a ->
            -- Lifting a ban or a shadow ban needs no second thought.
            case a of
                Ban _ 0 ->
                    update token (Act a) model

                Ban _ 1 ->
                    update token (Act a) model

                BanNet _ 0 ->
                    update token (Act a) model

                MarkNote _ _ ->
                    update token (Act a) model

                Rename name ->
                    ( { model | ask = Just a, renameTo = name }, Cmd.none )

                _ ->
                    ( { model | ask = Just a }, Cmd.none )

        RenameTo t ->
            ( { model | renameTo = t }, Cmd.none )

        Open o ->
            ( { model | open = o }, Cmd.none )

        Cancel ->
            ( { model | ask = Nothing }, Cmd.none )

        Confirm ->
            case model.ask of
                Just a ->
                    update token (Act a) { model | ask = Nothing }

                Nothing ->
                    ( model, Cmd.none )

        Act a ->
            let
                -- The player's card goes with their old name.
                open =
                    case a of
                        Delete _ ->
                            Nothing

                        Rename _ ->
                            Nothing

                        _ ->
                            model.open
            in
            ( { model | busy = True, toast = Nothing, open = open }, send token model.renameTo a )

        Done said (Ok ()) ->
            ( { model | busy = False, toast = Just said }, fetch token )

        Done _ (Err e) ->
            ( { model | busy = False, toast = Just e }, Cmd.none )


subscriptions : Sub Msg
subscriptions =
    Time.every 10000 (\_ -> Tick)



-- VIEW


{-| `me`: the signed-in admin's name (their own card has no ban buttons).
-}
view : Float -> String -> Model -> Html Msg
view now me model =
    div [ class "overlay admin" ]
        (case ( model.data, model.denied ) of
            ( _, True ) ->
                [ div [ class "card admin-note" ]
                    [ div [ class "remember-icon" ] [ text "🔒" ]
                    , h2 [] [ text "Admins only" ]
                    , p [] [ text "Sign in with an admin name on the home page, then come back." ]
                    , a [ class "btn primary", A.href "/" ] [ text "Home" ]
                    ]
                ]

            ( Nothing, _ ) ->
                [ div [ class "card admin-note" ]
                    [ p [ class "muted" ] [ text (Maybe.withDefault "Loading…" model.error) ] ]
                ]

            ( Just d, _ ) ->
                [ topBar model
                , stats now d
                , tabs model d
                , case model.tab of
                    Live ->
                        liveTab d

                    Players ->
                        playersTab now me model d

                    Friends ->
                        friendsTab now d

                    Feedback ->
                        feedbackTab now model d

                    Bans ->
                        bansTab d
                , p [ class "admin-foot" ]
                    [ text "Countries: "
                    , a [ A.href "https://db-ip.com", A.target "_blank", A.rel "noopener" ] [ text "IP Geolocation by DB-IP" ]
                    , text " (CC BY 4.0). We keep a scrambled network tag, never IP addresses."
                    ]
                , case ( model.tab, model.open |> Maybe.andThen (\n -> List.head (List.filter (\pl -> pl.name == n) d.signups)) ) of
                    ( Players, Just pl ) ->
                        playerSheet now (String.toLower pl.name == String.toLower me) model d pl

                    _ ->
                        text ""
                , case model.ask of
                    Just ask ->
                        confirmSheet model ask

                    Nothing ->
                        text ""
                , case model.toast of
                    Just t ->
                        div [ class "admin-toast" ] [ text t ]

                    Nothing ->
                        text ""
                ]
        )


topBar : Model -> Html Msg
topBar model =
    div [ class "admin-top" ]
        [ a [ class "chip-btn", A.href "/" ] [ text "‹ Home" ]
        , h1 [] [ text "Admin" ]
        , span
            [ classList [ ( "admin-live", True ), ( "off", model.error /= Nothing ) ] ]
            [ text
                (if model.error /= Nothing then
                    "Offline"

                 else
                    "Live"
                )
            ]
        ]


stats : Float -> Overview -> Html Msg
stats now d =
    let
        today =
            List.length (List.filter (\pl -> now - toMs pl.created < 86400000) d.signups)

        tile n label icon =
            div [ class "stat" ]
                [ span [ class "stat-icon", A.attribute "aria-hidden" "true" ] [ text icon ]
                , b [] [ text (String.fromInt n) ]
                , span [] [ text label ]
                ]
    in
    div [ class "admin-stats" ]
        [ tile d.players "tabs open" "🐸"
        , tile (List.length d.online) "signed in" "🟢"
        , tile (List.length d.rooms) "rooms" "🎉"
        , tile today "new today" "✨"
        ]


tabs : Model -> Overview -> Html Msg
tabs model d =
    let
        tab t label count =
            button [ classList [ ( "tab", True ), ( "on", model.tab == t ) ], E.onClick (SetTab t) ]
                [ text label
                , if count > 0 then
                    span [ class "tab-count" ] [ text (String.fromInt count) ]

                  else
                    text ""
                ]
    in
    div [ class "tabs admin-tabs" ]
        [ tab Live "Live" (List.length d.rooms)
        , tab Players "Players" 0
        , tab Friends "Friends" 0
        , tab Feedback "Feedback" (List.length (List.filter (not << .done) d.feedback))
        , tab Bans "Bans" (List.length d.banned + List.length d.netBans)
        ]


card : String -> List (Html Msg) -> Html Msg
card title body =
    div [ class "card admin-card" ] (h2 [] [ text title ] :: body)


empty : String -> Html msg
empty t =
    p [ class "muted admin-empty" ] [ text t ]


liveTab : Overview -> Html Msg
liveTab d =
    div [ class "admin-grid" ]
        [ card "Rooms"
            (if List.isEmpty d.rooms then
                [ empty "No rooms open right now." ]

             else
                List.map (roomView d) d.rooms
            )
        , div [ class "admin-col" ]
            [ card "Online"
                (if List.isEmpty d.online then
                    [ empty "Nobody signed in is online." ]

                 else
                    [ div [ class "chips" ] (List.map (\n -> span [ class "chip" ] [ span [ class "dot" ] [], text n ]) d.online) ]
                )
            , card "Watching"
                (if List.isEmpty d.watching then
                    [ empty "Nobody is watching anyone." ]

                 else
                    List.map (\( w, pl ) -> div [ class "admin-line" ] [ b [] [ text w ], text " 👀 ", b [] [ text pl ] ]) d.watching
                )
            ]
        ]


roomView : Overview -> Room -> Html Msg
roomView d r =
    div [ class "admin-room" ]
        [ div [ class "admin-room-head" ]
            [ span [ class "code" ] [ text (String.left 3 r.id ++ " " ++ String.dropLeft 3 r.id) ]
            , span [ class "badge" ]
                [ text
                    (if r.mode == "race" then
                        "Race"

                     else
                        "Classic"
                    )
                ]
            , span [ class "muted" ] [ text r.phase ]
            ]
        , div [] (List.map (seatView d) r.seats)
        ]


seatView : Overview -> Seat -> Html Msg
seatView d s =
    div [ classList [ ( "admin-seat", True ), ( "gone", not s.online ) ] ]
        [ span [ class "flag" ] [ text (flag s.country) ]
        , b [] [ text s.name ]
        , span [ classList [ ( "badge", True ), ( "guest", not s.claimed ) ] ]
            [ text
                (if s.claimed then
                    "claimed"

                 else
                    "guest"
                )
            ]
        , netTag d s.net
        , span [ class "grow" ] []
        , if s.claimed then
            button [ class "btn small", E.onClick (Ask (Ban s.name 1)) ] [ text "Shadow ban" ]

          else if s.net /= "" then
            button [ class "btn small", E.onClick (Ask (BanNet s.net 1)) ] [ text "Shadow ban network" ]

          else
            text ""
        ]


{-| Names seen on a network, to spot one place behind several names.
-}
namesOn : Overview -> String -> List String
namesOn d net =
    List.filter (\pl -> net /= "" && (pl.net == net || pl.seenNet == net)) d.signups |> List.map .name


netBan : Overview -> String -> Int
netBan d net =
    List.filter (\b -> b.net == net) d.netBans |> List.head |> Maybe.map .ban |> Maybe.withDefault 0


netTag : Overview -> String -> Html Msg
netTag d net =
    if net == "" then
        text ""

    else
        let
            names =
                namesOn d net

            shared =
                List.length names > 1
        in
        span
            [ classList [ ( "net", True ), ( "shared", shared ), ( "banned", netBan d net > 0 ) ]
            , A.title
                (if shared then
                    "Same connection as: " ++ String.join ", " names

                 else
                    "Network tag"
                )
            ]
            [ text
                ("🌐 "
                    ++ net
                    ++ (if shared then
                            " ×" ++ String.fromInt (List.length names)

                        else
                            ""
                       )
                )
            ]


playersTab : Float -> String -> Model -> Overview -> Html Msg
playersTab now me model d =
    let
        q =
            String.toLower (String.trim model.search)

        shown =
            List.filter (\pl -> q == "" || String.contains q (String.toLower pl.name) || String.contains q pl.net) d.signups
    in
    div [ class "admin-wide" ]
        [ div [ class "card admin-search" ]
            [ input [ A.value model.search, E.onInput Search, A.placeholder "Search names or network tags", A.attribute "aria-label" "Search players", A.autocomplete False, A.spellcheck False ] []
            , span [ class "muted" ] [ text (String.fromInt (List.length shown) ++ " players") ]
            ]
        , if List.isEmpty shown then
            div [ class "card admin-card" ] [ empty "No players match." ]

          else
            div [ class "card admin-card admin-players" ] (List.map (playerRow now d) shown)
        ]


{-| One compact line per player; tapping it opens their card with the actions.
-}
playerRow : Float -> Overview -> Player -> Html Msg
playerRow now d pl =
    button [ classList [ ( "admin-prow", True ), ( "banned", pl.ban > 0 ) ], E.onClick (Open (Just pl.name)) ]
        [ span [ class "flag big" ] [ text (flag pl.country) ]
        , span [ class "grow admin-prow-main" ]
            [ b [] [ text pl.name ]
            , span [ class "muted small" ]
                [ text
                    -- Seen first: on a phone the joined part is what gets cut.
                    ("Seen "
                        ++ (pl.seen |> Maybe.map (ago now) |> Maybe.withDefault "never")
                        ++ " · joined "
                        ++ ago now pl.created
                    )
                ]
            ]
        , case pl.ban of
            0 ->
                if List.length (namesOn d pl.net) > 1 then
                    span [ class "badge" ] [ text ("🌐 ×" ++ String.fromInt (List.length (namesOn d pl.net))) ]

                else
                    text ""

            1 ->
                span [ class "badge warn" ] [ text "Shadow" ]

            _ ->
                span [ class "badge bad" ] [ text "Hard ban" ]
        , span [ class "fact" ] [ text ("🏆 " ++ (pl.best |> Maybe.map String.fromInt |> Maybe.withDefault "–")) ]
        , span [ class "admin-chev", A.attribute "aria-hidden" "true" ] [ text "›" ]
        ]


playerSheet : Float -> Bool -> Model -> Overview -> Player -> Html Msg
playerSheet now isMe model d pl =
    div [ class "overlay center shop-wrap admin-detail-wrap", E.onClick (Open Nothing) ]
        [ div [ class "admin-detail", E.stopPropagationOn "click" (D.succeed ( Open (Just pl.name), True )) ]
            [ playerView now isMe model d pl ]
        ]


playerView : Float -> Bool -> Model -> Overview -> Player -> Html Msg
playerView now isMe model d pl =
    let
        how =
            case pl.arrival of
                Nothing ->
                    "Hasn't been back since claiming"

                Just arr ->
                    (case arr.kind of
                        "room" ->
                            "Room link"
                                ++ (if arr.room /= "" then
                                        " " ++ arr.room

                                    else
                                        ""
                                   )
                                ++ (if List.isEmpty arr.with then
                                        ""

                                    else
                                        " with " ++ String.join ", " arr.with
                                   )

                        "watch" ->
                            "Watch link"

                        "before" ->
                            "Played before tracking"

                        _ ->
                            "Came straight here"
                    )
                        ++ (if arr.from /= "" then
                                " · via " ++ arr.from

                            else
                                ""
                           )

        level l label =
            button
                [ classList [ ( "seg", True ), ( "on", pl.ban == l ), ( "danger", l > 0 ) ]
                , E.onClick (Ask (Ban pl.name l))
                , A.disabled (model.busy || pl.ban == l)
                ]
                [ text label ]

        nb =
            netBan d pl.net
    in
    div [ classList [ ( "card admin-player", True ), ( "banned", pl.ban > 0 ) ] ]
        [ div [ class "admin-player-head" ]
            [ span [ class "flag big" ] [ text (flag pl.country) ]
            , div [ class "grow" ]
                [ b [ class "pname" ] [ text pl.name ]
                , div [ class "muted small" ]
                    [ text
                        ("Joined "
                            ++ ago now pl.created
                            ++ " · seen "
                            ++ (pl.seen |> Maybe.map (ago now) |> Maybe.withDefault "never")
                            ++ (if pl.seenCountry /= "" && pl.seenCountry /= pl.country then
                                    " from " ++ flag pl.seenCountry

                                else
                                    ""
                               )
                        )
                    ]
                ]
            , case pl.ban of
                0 ->
                    text ""

                1 ->
                    span [ class "badge warn" ] [ text "Shadow" ]

                _ ->
                    span [ class "badge bad" ] [ text "Hard ban" ]
            , button [ class "icon-btn admin-close", E.onClick (Open Nothing), A.attribute "aria-label" "Close" ] [ text "✕" ]
            ]
        , div [ class "admin-how" ] [ text how ]
        , div [ class "admin-facts" ]
            [ netTag d pl.net
            , if pl.seenNet /= "" && pl.seenNet /= pl.net then
                netTag d pl.seenNet

              else
                text ""
            , span [ class "fact" ] [ text ("👫 " ++ String.fromInt pl.friends) ]
            , span [ class "fact" ] [ text ("🏆 " ++ (pl.best |> Maybe.map String.fromInt |> Maybe.withDefault "–")) ]
            ]
        , if isMe then
            div [ class "admin-actions" ] [ span [ class "badge ok" ] [ text "That's you" ] ]

          else
            div [ class "admin-actions" ]
            [ div [ class "segs" ] [ level 0 "OK", level 1 "Shadow", level 2 "Hard" ]
            , span [ class "grow" ] []
            , if pl.net /= "" then
                button [ class "btn small", E.onClick (Ask (BanNet pl.net (if nb > 0 then 0 else 1))), A.disabled model.busy ]
                    [ text
                        (if nb > 0 then
                            "Unban network"

                         else
                            "Ban network"
                        )
                    ]

              else
                text ""
            , button [ class "btn small", E.onClick (Ask (Rename pl.name)), A.disabled model.busy ] [ text "Rename" ]
            , button [ class "btn small danger", E.onClick (Ask (Delete pl.name)), A.disabled model.busy ] [ text "Delete" ]
            ]
        ]


friendsTab : Float -> Overview -> Html Msg
friendsTab now d =
    div [ class "admin-wide" ]
        [ card "Friend requests"
            (if List.isEmpty d.requests then
                [ empty "No friend requests yet." ]

             else
                List.map
                    (\r ->
                        div [ class "admin-line" ]
                            [ b [] [ text r.from ]
                            , text " → "
                            , b [] [ text r.to ]
                            , span [ class "grow" ] []
                            , span
                                [ classList [ ( "badge", True ), ( "ok", r.accepted ) ] ]
                                [ text
                                    (if r.accepted then
                                        "friends"

                                     else
                                        "pending"
                                    )
                                ]
                            , span [ class "muted small" ] [ text (ago now r.at) ]
                            ]
                    )
                    d.requests
            )
        ]


bansTab : Overview -> Html Msg
bansTab d =
    div [ class "admin-wide" ]
        [ card "Bans"
            ([ p [ class "admin-explain" ]
                [ b [] [ text "Shadow: " ]
                , text "they can still play solo, but nobody else sees them. Friend requests go nowhere, rooms are always full, no watching, and they're off the leaderboards. "
                , b [] [ text "Hard: " ]
                , text "a name can't sign in; a network can't use anything online."
                ]
             ]
                ++ (if List.isEmpty d.banned && List.isEmpty d.netBans then
                        [ empty "Nobody is banned." ]

                    else
                        List.map
                            (\( name, lvl ) ->
                                div [ class "admin-line" ]
                                    [ b [] [ text name ], levelBadge lvl, span [ class "grow" ] [], button [ class "btn small", E.onClick (Ask (Ban name 0)) ] [ text "Lift" ] ]
                            )
                            d.banned
                            ++ List.map
                                (\nb ->
                                    div [ class "admin-line" ]
                                        [ span [ class "net banned" ] [ text ("🌐 " ++ nb.net) ]
                                        , levelBadge nb.ban
                                        , span [ class "muted small" ] [ text nb.note ]
                                        , span [ class "grow" ] []
                                        , button [ class "btn small", E.onClick (Ask (BanNet nb.net 0)) ] [ text "Lift" ]
                                        ]
                                )
                                d.netBans
                   )
            )
        ]


feedbackTab : Float -> Model -> Overview -> Html Msg
feedbackTab now model d =
    let
        ( fresh, done ) =
            List.partition (not << .done) d.feedback

        kindBadge k =
            case k of
                "idea" ->
                    span [ class "badge note-kind idea" ] [ text "💡 Idea" ]

                "bug" ->
                    span [ class "badge note-kind bug" ] [ text "🐞 Bug" ]

                _ ->
                    span [ class "badge note-kind" ] [ text "💬 Other" ]

        noteView n =
            div [ classList [ ( "admin-note-item", True ), ( "done", n.done ) ] ]
                [ div [ class "admin-line" ]
                    [ kindBadge n.kind
                    , b [] [ text n.name ]
                    , if not n.claimed then
                        span [ class "muted small" ] [ text "guest" ]

                      else if n.gone then
                        span [ class "muted small" ] [ text "deleted" ]

                      else
                        text ""
                    , span [ class "muted small" ] [ text (flag n.country) ]
                    , if n.public then
                        span [ class "badge", A.title (String.fromInt n.up ++ " up, " ++ String.fromInt n.down ++ " down") ] [ text ("▲" ++ String.fromInt n.up ++ " ▼" ++ String.fromInt n.down) ]

                      else
                        span [ class "badge warn", A.title "Has a link, contact details or a rude word, so players don't see it on /ideas" ] [ text "Admins only" ]
                    , span [ class "grow" ] []
                    , span [ class "muted small" ] [ text (ago now n.at) ]
                    ]
                , p [ class "admin-note-text" ] [ text n.message ]
                , div [ class "admin-line" ]
                    [ span [ class "net" ] [ text ("🌐 " ++ n.net) ]
                    , span [ class "grow" ] []
                    , button [ class "btn small", E.onClick (Ask (MarkNote n.id (not n.done))), A.disabled model.busy ]
                        [ text
                            (if n.done then
                                "Back to new"

                             else
                                "Done ✓"
                            )
                        ]
                    , button [ class "btn small danger", E.onClick (Ask (DeleteNote n.id)), A.disabled model.busy ] [ text "Delete" ]
                    ]
                ]
    in
    div [ class "admin-wide" ]
        [ card ("New feedback (" ++ String.fromInt (List.length fresh) ++ ")")
            (if List.isEmpty fresh then
                [ empty "All caught up. New ideas and bug reports from players show up here." ]

             else
                List.map noteView fresh
            )
        , if List.isEmpty done then
            text ""

          else
            card ("Done (" ++ String.fromInt (List.length done) ++ ")") (List.map noteView done)
        ]


levelBadge : Int -> Html msg
levelBadge lvl =
    if lvl >= 2 then
        span [ class "badge bad" ] [ text "Hard" ]

    else
        span [ class "badge warn" ] [ text "Shadow" ]


confirmSheet : Model -> Ask -> Html Msg
confirmSheet model ask =
    let
        ( title, body, yes ) =
            case ask of
                Rename name ->
                    ( "Rename " ++ name, "Their friends, scores, Jumpbux and sign-in come along. The old name becomes free to claim.", "Rename" )

                Delete name ->
                    ( "Delete " ++ name ++ "?", "Their scores, friends and Jumpbux go too, and anyone can claim the name again.", "Delete" )

                Ban name _ ->
                    ( "Hard ban " ++ name ++ "?", "They're signed out everywhere and can't sign in again until you lift it.", "Hard ban" )

                MarkNote _ _ ->
                    ( "", "", "" )

                DeleteNote _ ->
                    ( "Delete this note?", "It's gone for good. Mark it done instead to keep it.", "Delete" )

                BanNet net lvl ->
                    if lvl >= 2 then
                        ( "Hard ban this network?", "Nobody on " ++ net ++ " can use anything online.", "Hard ban" )

                    else
                        ( "Shadow ban this network?", "Everyone on " ++ net ++ " plays alone: no rooms, friends or leaderboards. That could be a whole home or school.", "Shadow ban" )
    in
    div [ class "overlay center shop-wrap", E.onClick Cancel ]
        [ div [ class "card sheet admin-confirm", E.stopPropagationOn "click" (D.succeed ( Cancel, False )) ]
            [ h2 [] [ text title ]
            , p [] [ text body ]
            , case ask of
                Rename _ ->
                    Html.form [ class "admin-rename", E.onSubmit Confirm ]
                        [ input [ A.value model.renameTo, E.onInput RenameTo, A.attribute "aria-label" "New name", A.maxlength 16, A.autocomplete False, A.spellcheck False, A.autofocus True ] [] ]

                _ ->
                    text ""
            , div [ class "actions row" ]
                [ button [ class "btn", E.onClick Cancel ] [ text "Cancel" ]
                , case ask of
                    Rename name ->
                        button [ class "btn primary", E.onClick Confirm, A.disabled (String.trim model.renameTo == "" || String.trim model.renameTo == name) ] [ text yes ]

                    _ ->
                        button [ class "btn danger-fill", E.onClick Confirm ] [ text yes ]
                ]
            ]
        ]



-- HELPERS


flag : String -> String
flag cc =
    case String.toList cc of
        [ a, b ] ->
            if Char.isUpper a && Char.isUpper b then
                String.fromList [ Char.fromCode (0x0001F1E6 + Char.toCode a - 65), Char.fromCode (0x0001F1E6 + Char.toCode b - 65) ]

            else
                "🏳️"

        _ ->
            "🏳️"


{-| "2026-12-09T16:18:03Z" as milliseconds since 1970 (0 when it isn't).
-}
toMs : String -> Float
toMs iso =
    let
        num from len =
            String.slice from (from + len) iso |> String.toInt |> Maybe.withDefault 0

        y =
            num 0 4

        m =
            num 5 2

        dd =
            num 8 2

        -- Days from civil (Howard Hinnant).
        yy =
            if m <= 2 then
                y - 1

            else
                y

        era =
            yy // 400

        yoe =
            yy - era * 400

        mp =
            modBy 12 (m + 9)

        doy =
            (153 * mp + 2) // 5 + dd - 1

        doe =
            yoe * 365 + yoe // 4 - yoe // 100 + doy

        days =
            era * 146097 + doe - 719468
    in
    if String.length iso < 19 then
        0

    else
        toFloat (((days * 24 + num 11 2) * 60 + num 14 2) * 60 + num 17 2) * 1000


ago : Float -> String -> String
ago now iso =
    let
        s =
            (now - toMs iso) / 1000

        n x unit =
            String.fromInt (round x) ++ " " ++ unit ++ " ago"
    in
    if s < 90 then
        "just now"

    else if s < 5400 then
        n (s / 60) "min"

    else if s < 129600 then
        n (s / 3600) "h"

    else if s < 86400 * 60 then
        n (s / 86400) "days"

    else
        String.left 10 iso
