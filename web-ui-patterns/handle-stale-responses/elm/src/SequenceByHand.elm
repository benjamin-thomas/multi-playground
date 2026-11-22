module SequenceByHand exposing (main)

-- Sequence by hand: a number advanced at each departure (in update, not in
-- the function that builds the request), carried by the message, compared at
-- arrival: an answer older than the latest request sent is ignored.

import Browser
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick, onInput, onSubmit)
import Http
import Json.Decode as D
import Json.Encode as E
import Url.Builder


api : String
api =
    "http://127.0.0.1:4400"


type alias User =
    { id : String, name : String }


type alias Model =
    { version : Int
    , search : String
    , users : List User
    , dialog : Maybe Dialog
    }


type alias Dialog =
    { name : String, saving : Bool }


type Msg
    = SearchChanged String
    | GotUsers Int (Result Http.Error (List User))
    | OpenDialog
    | CloseDialog
    | NameChanged String
    | Save
    | UserCreated Int (Result Http.Error (List User))


main : Program () Model Msg
main =
    Browser.element
        { init =
            \_ ->
                let
                    version =
                        0
                in
                ( { version = version
                  , search = ""
                  , users = []
                  , dialog = Nothing
                  }
                , fetchUsers version ""
                )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }


fetchUsers : Int -> String -> Cmd Msg
fetchUsers version search =
    Http.get
        { url = Url.Builder.crossOrigin api [ "api", "users" ] [ Url.Builder.string "search" search ]
        , expect =
            Http.expectJson
                (GotUsers version)
                (D.field "users" (D.list userDecoder))
        }


createUser : Int -> String -> String -> Cmd Msg
createUser version name search =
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
                newVersion =
                    model.version + 1
            in
            ( { model
                | version = newVersion
                , search = search
              }
            , fetchUsers newVersion search
            )

        Save ->
            case model.dialog of
                Just d ->
                    let
                        newVersion =
                            model.version + 1
                    in
                    ( { model
                        | version = newVersion
                        , dialog = Just { d | saving = True }
                      }
                    , createUser newVersion d.name model.search
                    )

                Nothing ->
                    ( model, Cmd.none )

        GotUsers version result ->
            case result of
                Ok newUsers ->
                    ( { model
                        | users =
                            if version < model.version then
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
                            if version < model.version then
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
