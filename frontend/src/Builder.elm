module Builder exposing (Model, Msg, Out(..), code, fromCode, init, update, view)

{-| The level builder (`/build`): pick a world and the kind of the next
row, add it, take rows out, then play it, save it or share its code. Each
row keeps the world it was added in, so a level can go meadow, then lava,
then city. Its own model/update/view, like the admin page.

The preview and the tools stay on screen together: side by side on wide
screens, the preview above a tool tray on phones.

-}

import Draw
import Html exposing (..)
import Html.Attributes as A exposing (class, classList)
import Html.Events as E
import Level
import Set
import World


type alias Model =
    { zone : Int
    , pick : Char
    , rows : List ( Char, Int )
    , at : Maybe Int
    , name : String
    , editing : Maybe String
    , copied : Bool
    , saved : Bool
    , world : World.World
    }


init : Model
init =
    rebuild
        { zone = 0
        , pick = 'r'
        , rows = List.map (\c -> ( c, 0 )) [ 'r', 'g', 'w', 'w', 'g' ]
        , at = Nothing
        , name = ""
        , editing = Nothing
        , copied = False
        , saved = False
        , world = World.init 1
        }


{-| The preview's world, built once per change (not every frame).
-}
rebuild : Model -> Model
rebuild model =
    { model | world = Level.world model.rows }


code : Model -> String
code model =
    Level.code model.rows


{-| Open a level to change it (`editing` is its code in your list).
-}
fromCode : String -> Maybe Level.Saved -> Maybe Model
fromCode c saved =
    Level.parse c
        |> Maybe.map
            (\rows ->
                rebuild
                    { init
                        | zone = List.reverse rows |> List.head |> Maybe.map Tuple.second |> Maybe.withDefault 0
                        , rows = rows
                        , name = saved |> Maybe.map .name |> Maybe.withDefault ""
                        , editing = Maybe.map .code saved
                        , saved = saved /= Nothing
                    }
            )


type Msg
    = PickWorld Int
    | PickPiece Char
    | Add
    | Select Int
    | Remove Int
    | Clear
    | Name String
    | Play
    | Save
    | Copy
    | Friends


{-| What the page around the builder has to do.
-}
type Out
    = PlayIt String
    | SaveIt { code : String, name : String, replaces : Maybe String }
    | CopyIt String
    | FriendsIt String


update : Msg -> Model -> ( Model, Maybe Out )
update msg model =
    let
        changed m =
            ( rebuild { m | copied = False, saved = False }, Nothing )
    in
    case msg of
        PickWorld z ->
            ( { model | zone = z }, Nothing )

        PickPiece c ->
            ( { model | pick = c }, Nothing )

        Add ->
            if List.length model.rows >= Level.maxRows then
                ( model, Nothing )

            else
                case model.at of
                    Just i ->
                        -- Goes in above the picked row, and the new row is
                        -- picked so you can keep stacking there.
                        changed { model | rows = List.take (i + 1) model.rows ++ ( model.pick, model.zone ) :: List.drop (i + 1) model.rows, at = Just (i + 1) }

                    Nothing ->
                        changed { model | rows = model.rows ++ [ ( model.pick, model.zone ) ] }

        Select i ->
            if model.at == Just i then
                ( { model | at = Nothing }, Nothing )

            else
                ( { model | at = Just i }, Nothing )

        Remove i ->
            changed
                { model
                    | rows = List.take i model.rows ++ List.drop (i + 1) model.rows
                    , at =
                        case model.at of
                            Just a ->
                                if a == i then
                                    if i == 0 then
                                        Nothing

                                    else
                                        Just (i - 1)

                                else if a > i then
                                    Just (a - 1)

                                else
                                    Just a

                            Nothing ->
                                Nothing
                }

        Clear ->
            changed { model | rows = [], editing = Nothing, name = "", at = Nothing }

        Name s ->
            ( { model | name = String.left 30 s, saved = False }, Nothing )

        Play ->
            if List.isEmpty model.rows then
                ( model, Nothing )

            else
                ( model, Just (PlayIt (code model)) )

        Save ->
            if List.isEmpty model.rows then
                ( model, Nothing )

            else
                ( { model | editing = Just (code model), saved = True }
                , Just (SaveIt { code = code model, name = nameOr model, replaces = model.editing })
                )

        Friends ->
            if List.isEmpty model.rows then
                ( model, Nothing )

            else
                ( model, Just (FriendsIt (code model)) )

        Copy ->
            if List.isEmpty model.rows then
                ( model, Nothing )

            else
                ( { model | copied = True }, Just (CopyIt (code model)) )


nameOr : Model -> String
nameOr model =
    if String.trim model.name == "" then
        "My level"

    else
        String.trim model.name



-- VIEW


worlds : List ( Int, String, String )
worlds =
    [ ( 0, "🌼", "Meadow" )
    , ( 9, "🏖️", "Beach" )
    , ( 10, "🏙️", "City" )
    , ( 2, "🌵", "Desert" )
    , ( 4, "🌋", "Volcano" )
    , ( 1, "❄️", "Winter" )
    , ( 3, "🌙", "Night" )
    , ( 6, "🌸", "Sakura" )
    , ( 11, "🍁", "Crimson" )
    , ( 7, "🎅", "North Pole" )
    , ( 12, "🚀", "Moon" )
    , ( 5, "🌈", "Rainbow" )
    ]


worldIcon : Int -> String
worldIcon z =
    worlds |> List.filter (\( k, _, _ ) -> k == z) |> List.head |> Maybe.map (\( _, i, _ ) -> i) |> Maybe.withDefault "🌼"


pieceOf : Char -> Level.Piece
pieceOf c =
    Level.pieces |> List.filter (\p -> p.letter == c) |> List.head |> Maybe.withDefault { letter = c, icon = "?", name = "?" }


view : Float -> (Msg -> msg) -> Html msg -> Model -> Html msg
view now wrap homeLink model =
    let
        n =
            List.length model.rows

        full =
            n >= Level.maxRows

        p =
            pieceOf model.pick
    in
    div [ class "builder-page" ]
        [ header [ class "builder-bar" ]
            [ homeLink
            , input
                [ class "builder-name"
                , A.value model.name
                , A.placeholder "Name your level"
                , A.maxlength 30
                , A.attribute "aria-label" "Level name"
                , E.onInput (wrap << Name)
                ]
                []
            , button [ class "btn primary small", E.onClick (wrap Play), A.disabled (n == 0) ] [ text "▶ Play" ]
            , button [ class "btn small", E.onClick (wrap Save), A.disabled (n == 0) ]
                [ text
                    (if model.saved then
                        "Saved ✓"

                     else
                        "Save"
                    )
                ]
            ]
        , div [ class "builder-main" ]
            [ preview now wrap model
            , div [ class "builder-tools" ]
                [ div [ class "builder-label" ] [ text "World" ]
                , div [ class "builder-scroll" ]
                    (List.map
                        (\( z, icon, name ) ->
                            button
                                [ classList [ ( "builder-chip", True ), ( "on", z == model.zone ) ]
                                , E.onClick (wrap (PickWorld z))
                                , A.attribute "aria-pressed" (boolAttr (z == model.zone))
                                ]
                                [ span [ class "bc-icon" ] [ text icon ], text name ]
                        )
                        worlds
                    )
                , div [ class "builder-label" ] [ text "Row" ]
                , div [ class "builder-scroll" ]
                    (List.map
                        (\piece ->
                            button
                                [ classList [ ( "builder-chip", True ), ( "on", piece.letter == model.pick ) ]
                                , E.onClick (wrap (PickPiece piece.letter))
                                , A.attribute "aria-pressed" (boolAttr (piece.letter == model.pick))
                                ]
                                [ span [ class "bc-icon" ] [ text piece.icon ], text piece.name ]
                        )
                        Level.pieces
                    )
                , button [ class "btn primary builder-add", E.onClick (wrap Add), A.disabled full ]
                    [ text
                        (if full then
                            "That's the most rows a level can have"

                         else
                            "+ Add "
                                ++ worldIcon model.zone
                                ++ p.icon
                                ++ " "
                                ++ String.toLower p.name
                                ++ (case model.at of
                                        Just i ->
                                            " above row " ++ String.fromInt (i + 1)

                                        Nothing ->
                                            " on top"
                                   )
                        )
                    ]
                , div [ class "builder-foot" ]
                    [ span [ class "builder-hint" ]
                        [ text
                            (case model.at of
                                Just _ ->
                                    "Tap the picked row again to add on top. "

                                Nothing ->
                                    "Tap a row to add above it. "
                            )
                        , text (String.fromInt n ++ (if n == 1 then " row" else " rows"))
                        , if n > 0 then
                            span [ class "builder-code" ] [ text (" · " ++ code model) ]

                          else
                            text ""
                        ]
                    , button [ class "link-btn", E.onClick (wrap Copy), A.disabled (n == 0) ]
                        [ text
                            (if model.copied then
                                "Copied!"

                             else
                                "Copy code"
                            )
                        ]
                    , button [ class "link-btn", E.onClick (wrap Friends), A.disabled (n == 0), A.title "Make a room where friends race you through this level" ] [ text "👯 With friends" ]
                    , button [ class "link-btn danger", E.onClick (wrap Clear), A.disabled (n == 0) ] [ text "Clear" ]
                    ]
                ]
            ]
        ]


boolAttr : Bool -> String
boolAttr b =
    if b then
        "true"

    else
        "false"


{-| The level as it'll look, top row first, each of your rows labelled
beside it: tap a label to add above that row, ✕ to take it out. The start
is at the bottom and the flag at the top.
-}
preview : Float -> (Msg -> msg) -> Model -> Html msg
preview now wrap model =
    let
        n =
            List.length model.rows

        world =
            model.world

        -- Rows 0 (start) to n + 1 (the flag), and a row of hedge above.
        h =
            toFloat (n + 3)

        label y =
            if y == n + 2 then
                li [ class "bl-row bl-edge" ] []

            else if y == n + 1 then
                li [ classList [ ( "bl-row bl-edge", True ), ( "bl-next", model.at == Nothing ) ] ] [ span [ class "bl-name" ] [ text "🏁 Finish" ] ]

            else if y == 0 then
                li [ class "bl-row bl-edge" ] [ span [ class "bl-name" ] [ text "🐣 Start" ] ]

            else
                let
                    ( c, z ) =
                        List.drop (y - 1) model.rows |> List.head |> Maybe.withDefault ( 'g', 0 )

                    p =
                        pieceOf c

                    picked =
                        model.at == Just (y - 1)
                in
                li [ classList [ ( "bl-row", True ), ( "picked", picked ) ] ]
                    [ button
                        [ class "bl-name"
                        , E.onClick (wrap (Select (y - 1)))
                        , A.attribute "aria-pressed" (boolAttr picked)
                        , A.title "Add the next row above this one"
                        ]
                        [ text (worldIcon z ++ p.icon ++ " " ++ p.name) ]
                    , button
                        [ class "bl-remove"
                        , E.onClick (wrap (Remove (y - 1)))
                        , A.attribute "aria-label" ("Remove row " ++ String.fromInt y ++ ", " ++ p.name)
                        , A.title "Remove this row"
                        ]
                        [ text "✕" ]
                    ]
    in
    div [ class "builder-preview" ]
        [ div [ class "bl-strip", A.attribute "style" ("--n:" ++ String.fromFloat h) ]
            [ div [ class "bl-scene" ]
                [ Draw.scene
                    { world = world
                    , t = now / 1000
                    , cam = toFloat (n + 2) - h * 0.62
                    , left = 0
                    , width = toFloat World.cols
                    , height = h
                    , pips = []
                    , fog = Nothing
                    , fx = []
                    , taken = Set.empty
                    , goal = World.planGoal world
                    }
                ]
            , ul [ class "bl-rows" ] (List.map label (List.range 0 (n + 2) |> List.reverse))
            ]
        ]
