module SequenceByType exposing (main)

-- Sequence by type: the number of SequenceByHand, made impossible to forget.
-- Version is an opaque type: only Version.track advances it, and it hands the
-- new version to the request at the same time.

import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick, onInput, onSubmit)
import Http
import Json.Decode as D
import Json.Encode as E
import Url.Builder
import Version exposing (Version)


api : String
api =
    "http://127.0.0.1:4400"


type alias User =
    { id : String, name : String }


type alias Model =
    { version : Version
    , search : String
    , users : List User
    , dialog : Maybe Dialog
    }


type alias Dialog =
    { name : String, saving : Bool }


type Msg
    = SearchChanged String
    | GotUsers Version (Result Http.Error (List User))
    | UserCreated Version (Result Http.Error (List User))
    | OpenDialog
    | CloseDialog
    | NameChanged String
    | Save


main : Program () Model Msg
main =
    Browser.element
        { init =
            \_ ->
                let
                    version =
                        Version.init
                in
                ( { version = version
                  , search = ""
                  , users = []
                  , dialog = Nothing
                  }
                , fetchUsers "" version
                )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }


fetchUsers : String -> Version -> Cmd Msg
fetchUsers search version =
    Http.get
        { url = Url.Builder.crossOrigin api [ "api", "users" ] [ Url.Builder.string "search" search ]
        , expect =
            Http.expectJson
                (GotUsers version)
                (D.field "users" (D.list userDecoder))
        }


createUser : String -> String -> Version -> Cmd Msg
createUser name search version =
    Http.post
        { url = api ++ "/api/users"
        , body = Http.jsonBody (E.object [ ( "name", E.string name ), ( "search", E.string search ) ])
        , expect =
            Http.expectJson
                (UserCreated version)
                (D.field "users" (D.list userDecoder))
        }


userDecoder : D.Decoder User
userDecoder =
    D.map2 User (D.field "id" D.string) (D.field "name" D.string)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        SearchChanged search ->
            let
                ( version, cmd ) =
                    Version.track (fetchUsers search) model.version
            in
            ( { model
                | version = version
                , search = search
              }
            , cmd
            )

        Save ->
            case model.dialog of
                Just d ->
                    let
                        ( version, cmd ) =
                            Version.track (createUser d.name model.search) model.version
                    in
                    ( { model
                        | version = version
                        , dialog = Just { d | saving = True }
                      }
                    , cmd
                    )

                Nothing ->
                    ( model, Cmd.none )

        GotUsers version result ->
            case result of
                Ok newUsers ->
                    ( { model
                        | users =
                            if Version.stale { latest = model.version, answer = version } then
                                model.users

                            else
                                newUsers
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( model
                    , Cmd.none
                    )

        UserCreated version result ->
            case result of
                Ok newUsers ->
                    ( { model
                        | users =
                            if Version.stale { latest = model.version, answer = version } then
                                model.users

                            else
                                newUsers
                        , dialog = Nothing
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( { model
                        | dialog =
                            Maybe.map
                                (\d -> { d | saving = False })
                                model.dialog
                      }
                    , Cmd.none
                    )

        OpenDialog ->
            ( { model | dialog = Just { name = "", saving = False } }, Cmd.none )

        CloseDialog ->
            ( { model | dialog = Nothing }, Cmd.none )

        NameChanged name ->
            ( { model
                | dialog =
                    Maybe.map
                        (\d -> { d | name = name })
                        model.dialog
              }
            , Cmd.none
            )


view : Model -> Html Msg
view model =
    div []
        [ h1 [] [ text "Users (Elm)" ]
        , header []
            [ input [ placeholder "Search", value model.search, onInput SearchChanged, autofocus True ] []
            , button [ onClick OpenDialog ] [ text "New user" ]
            ]
        , if List.isEmpty model.users then
            p [ class "empty" ] [ text "No users" ]

          else
            ul [ class "users" ] (List.map (\u -> li [] [ text u.name ]) model.users)
        , model.dialog |> Maybe.map viewDialog |> Maybe.withDefault (text "")
        ]


viewDialog : Dialog -> Html Msg
viewDialog d =
    div [ class "backdrop" ]
        [ Html.form [ class "dialog", onSubmit Save ]
            [ h2 [] [ text "New user" ]
            , input [ placeholder "Name", value d.name, onInput NameChanged, autofocus True ] []
            , div [ class "actions" ]
                [ button [ type_ "button", onClick CloseDialog, disabled d.saving ] [ text "Cancel" ]
                , button [ type_ "submit", disabled (d.saving || String.isEmpty d.name) ]
                    [ text
                        (if d.saving then
                            "Saving…"

                         else
                            "Save"
                        )
                    ]
                ]
            ]
        ]
