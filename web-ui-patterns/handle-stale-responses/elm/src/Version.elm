module Version exposing
    ( Version
    , init
    , stale
    , track
    )

{-| A sequence number that cannot be forgotten nor made up: the type is
opaque, and only `track` advances it, handing the new version to the request
at the same time.
-}


type Version
    = Version Int


init : Version
init =
    Version 0


track : (Version -> Cmd msg) -> Version -> ( Version, Cmd msg )
track f (Version version) =
    let
        newVersion =
            Version (version + 1)
    in
    ( newVersion
    , f newVersion
    )


{-| Is this answer older than the latest request sent? The fields name roles,
not ages: `latest` is the version in the model, `answer` the one the message
brings back.
-}
stale : { latest : Version, answer : Version } -> Bool
stale { latest, answer } =
    let
        (Version l) =
            latest

        (Version a) =
            answer
    in
    a < l
