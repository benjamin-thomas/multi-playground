module CancelRequest exposing (main)

-- Cancel request: each search gets its own tracker name (users-N), and each
-- departure cancels the previous one with Http.cancel. A cancelled request
-- produces no message at all. The number is back, but to name requests, not
-- to compare them. One shared name would not do: Cmd.batch does not order
-- its commands, so the cancel could also kill the new request.
--
-- The creation cancels the search in flight, but has no tracker of its own:
-- nothing needs to cancel it while the dialog stays modal.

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
    | GotUsers (Result Http.Error (List User))
    | OpenDialog
    | CloseDialog
    | NameChanged String
    | Save
    | UserCreated (Result Http.Error (List User))


main : Program () Model Msg
main =
    Browser.element
        { init =
            \_ ->
                ( { version = 0
                  , search = ""
                  , users = []
                  , dialog = Nothing
                  }
                , fetchUsers (fetchUsersName 0) ""
                )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }


fetchUsersName : Int -> String
fetchUsersName version =
    "users-" ++ String.fromInt version


fetchUsers : String -> String -> Cmd Msg
fetchUsers tracker search =
    Http.request
        { method = "GET"
        , headers = []
        , url = Url.Builder.crossOrigin api [ "api", "users" ] [ Url.Builder.string "search" search ]
        , body = Http.emptyBody
        , expect = Http.expectJson GotUsers (D.field "users" (D.list userDecoder))
        , timeout = Nothing
        , tracker = Just tracker
        }


createUser : String -> String -> Cmd Msg
createUser name search =
    Http.post
        { url = api ++ "/api/users"
        , body = Http.jsonBody (E.object [ ( "name", E.string name ), ( "search", E.string search ) ])
        , expect = Http.expectJson UserCreated (D.field "users" (D.list userDecoder))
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
                | search = search
                , version = newVersion
              }
            , Cmd.batch
                [ Http.cancel (fetchUsersName model.version)
                , fetchUsers (fetchUsersName newVersion) search
                ]
            )

        GotUsers (Ok users) ->
            ( { model | users = users }, Cmd.none )

        GotUsers (Err _) ->
            ( model, Cmd.none )

        OpenDialog ->
            ( { model | dialog = Just { name = "", saving = False } }, Cmd.none )

        CloseDialog ->
            ( { model | dialog = Nothing }, Cmd.none )

        NameChanged name ->
            ( { model | dialog = Maybe.map (\d -> { d | name = name }) model.dialog }, Cmd.none )

        Save ->
            case model.dialog of
                Just d ->
                    ( { model | dialog = Just { d | saving = True } }
                    , Cmd.batch
                        [ Http.cancel (fetchUsersName model.version)
                        , createUser d.name model.search
                        ]
                    )

                Nothing ->
                    ( model, Cmd.none )

        UserCreated (Ok users) ->
            ( { model | users = users, dialog = Nothing }, Cmd.none )

        UserCreated (Err _) ->
            ( { model | dialog = Maybe.map (\d -> { d | saving = False }) model.dialog }, Cmd.none )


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
