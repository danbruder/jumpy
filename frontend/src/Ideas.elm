module Ideas exposing (Model, Msg, empty, load, update, view)

{-| Everyone's ideas and bugs (`/ideas`), for signed-in players: vote each
one up or down, and the most wanted rises to the top. Main draws the page
around it and asks guests to sign in first.
-}

import Html exposing (..)
import Html.Attributes as A exposing (class, classList)
import Html.Events as E
import Http
import Json.Decode as D
import Json.Encode as JE
import Set exposing (Set)



-- DATA


type alias Idea =
    { id : Int
    , kind : String
    , message : String
    , name : String
    , done : Bool
    , up : Int
    , down : Int
    , mine : Int
    }


ideaDecoder : D.Decoder Idea
ideaDecoder =
    let
        field name dec =
            D.map2 (|>) (D.field name dec)
    in
    D.succeed Idea
        |> field "id" D.int
        |> field "kind" D.string
        |> field "message" D.string
        |> field "name" D.string
        |> field "done" D.bool
        |> field "up" D.int
        |> field "down" D.int
        |> field "mine" D.int



-- MODEL


type alias Model =
    { ideas : List Idea
    , loading : Bool
    , error : Maybe String
    , show : String
    , open : Set Int
    }


empty : Model
empty =
    { ideas = [], loading = False, error = Nothing, show = "all", open = Set.empty }


{-| Fresh from the server, most wanted first.
-}
load : String -> ( Model, Cmd Msg )
load token =
    ( { empty | loading = True }
    , rpc "ideas" [ ( "token", JE.string token ) ] Got
    )


type Msg
    = Got (Result String (List Idea))
    | Voted (Result String (List Idea))
    | Vote Int Int
    | Show String
    | Toggle Int


update : String -> Msg -> Model -> ( Model, Cmd Msg )
update token msg model =
    case msg of
        Got (Ok ideas) ->
            ( { model | ideas = ideas, loading = False, error = Nothing }, Cmd.none )

        Got (Err e) ->
            ( { model | loading = False, error = Just e }, Cmd.none )

        Vote id v ->
            -- Counted right away, and nothing moves under your finger: the
            -- order only changes next time the page opens.
            ( { model
                | ideas =
                    List.map
                        (\i ->
                            if i.id == id then
                                revote v i

                            else
                                i
                        )
                        model.ideas
                , error = Nothing
              }
            , rpc "voteIdea" [ ( "token", JE.string token ), ( "id", JE.int id ), ( "vote", JE.int v ) ] Voted
            )

        Voted (Ok fresh) ->
            let
                counts i =
                    case List.filter (\f -> f.id == i.id) fresh of
                        f :: _ ->
                            Just f

                        [] ->
                            Nothing
            in
            ( { model | ideas = List.filterMap counts model.ideas }, Cmd.none )

        Voted (Err e) ->
            -- Put things back the way the server has them.
            ( { model | error = Just e }, rpc "ideas" [ ( "token", JE.string token ) ] Got )

        Show s ->
            ( { model | show = s }, Cmd.none )

        Toggle id ->
            ( { model
                | open =
                    if Set.member id model.open then
                        Set.remove id model.open

                    else
                        Set.insert id model.open
              }
            , Cmd.none
            )


{-| Your vote changes from `mine` to `v`; the counts follow.
-}
revote : Int -> Idea -> Idea
revote v i =
    let
        was =
            i.mine

        bump n which =
            n
                + (if v == which then
                    1

                   else
                    0
                  )
                - (if was == which then
                    1

                   else
                    0
                  )
    in
    { i | mine = v, up = bump i.up 1, down = bump i.down -1 }


rpc : String -> List ( String, JE.Value ) -> (Result String (List Idea) -> msg) -> Cmd msg
rpc method fields toMsg =
    Http.post
        { url = "/rpc/" ++ method
        , body = Http.jsonBody (JE.object fields)
        , expect =
            Http.expectStringResponse toMsg
                (\res ->
                    case res of
                        Http.GoodStatus_ _ body ->
                            D.decodeString (D.field "ideas" (D.list ideaDecoder)) body |> Result.mapError (\_ -> "Something went wrong.")

                        Http.BadStatus_ _ body ->
                            Err (D.decodeString (D.field "error" D.string) body |> Result.withDefault "Something went wrong.")

                        _ ->
                            Err "Couldn't reach the server."
                )
        }



-- VIEW


view : Model -> Html Msg
view model =
    let
        shown =
            List.filter
                (\i ->
                    case model.show of
                        "idea" ->
                            i.kind == "idea"

                        "bug" ->
                            i.kind == "bug"

                        _ ->
                            True
                )
                model.ideas

        tab key label =
            button [ classList [ ( "tab", True ), ( "on", model.show == key ) ], E.onClick (Show key) ] [ text label ]
    in
    div [ class "ideas" ]
        [ div [ class "tabs" ]
            [ tab "all" "Everything"
            , tab "idea" "💡 Ideas"
            , tab "bug" "🐞 Bugs"
            ]
        , case model.error of
            Just e ->
                p [ class "error" ] [ text e ]

            Nothing ->
                text ""
        , if model.loading then
            p [ class "muted center-text" ] [ text "Loading…" ]

          else if List.isEmpty shown then
            p [ class "muted center-text" ] [ text "Nothing here yet. Be the first!" ]

          else
            ul [ class "idea-list" ] (List.map (row model) shown)
        ]


row : Model -> Idea -> Html Msg
row model i =
    let
        score =
            i.up - i.down

        icon =
            case i.kind of
                "idea" ->
                    "💡"

                "bug" ->
                    "🐞"

                _ ->
                    "💬"

        voteBtn v label glyph =
            button
                [ classList [ ( "vote", True ), ( "up", v == 1 ), ( "down", v == -1 ), ( "on", i.mine == v ) ]
                , E.onClick
                    (Vote i.id
                        (if i.mine == v then
                            0

                         else
                            v
                        )
                    )
                , A.attribute "aria-label" label
                , A.attribute "aria-pressed"
                    (if i.mine == v then
                        "true"

                     else
                        "false"
                    )
                ]
                [ text glyph ]

        long =
            String.length i.message > 160 || List.length (String.lines i.message) > 3
    in
    li [ classList [ ( "idea-row", True ), ( "done", i.done ) ] ]
        [ div [ class "idea-votes" ]
            (if i.done then
                -- Done ideas are settled: the score shows, no voting.
                [ b [ class "idea-score", A.title (String.fromInt i.up ++ " up, " ++ String.fromInt i.down ++ " down") ] [ text (String.fromInt score) ] ]

             else
                [ voteBtn 1 "I want this" "▲"
                , b [ class "idea-score", A.title (String.fromInt i.up ++ " up, " ++ String.fromInt i.down ++ " down") ] [ text (String.fromInt score) ]
                , voteBtn -1 "I don't want this" "▼"
                ]
            )
        , div [ class "idea-body" ]
            [ p
                ([ classList [ ( "idea-text", True ), ( "clamped", long && not (Set.member i.id model.open) ) ] ]
                    ++ (if long then
                            [ E.onClick (Toggle i.id), A.title "Tap to read it all" ]

                        else
                            []
                       )
                )
                [ text i.message ]
            , span [ class "idea-meta" ]
                [ text (icon ++ " " ++ i.name)
                , if i.done then
                    span [ class "idea-done" ] [ text "✅ Done!" ]

                  else
                    text ""
                ]
            ]
        ]
