module Demo.Hits exposing (Hits, count, empty, isHot, record)

{-| Collision events arrive on every tick while two elements overlap. This
module turns them into "is it touching right now" and "how many separate
impacts", based on the time of the last event for each element.
-}

import Dict exposing (Dict)


type alias Hits =
    { last : Dict String Float
    , counts : Dict String Int
    }


empty : Hits
empty =
    { last = Dict.empty
    , counts = Dict.empty
    }


{-| A gap longer than this between two events starts a new impact.
-}
impactGap : Float
impactGap =
    250


{-| An element stays lit for this long after its last event.
-}
hotWindow : Float
hotWindow =
    150


{-| Record an event for an element at time `now`. The `Bool` is `True` when
the event starts a new impact.
-}
record : Float -> String -> Hits -> ( Hits, Bool )
record now id hits =
    let
        isNew : Bool
        isNew =
            Dict.get id hits.last
                |> Maybe.map (\t -> now - t > impactGap)
                |> Maybe.withDefault True
    in
    ( { last = Dict.insert id now hits.last
      , counts =
            if isNew then
                Dict.update id (Maybe.withDefault 0 >> (+) 1 >> Just) hits.counts

            else
                hits.counts
      }
    , isNew
    )


isHot : Float -> String -> Hits -> Bool
isHot now id hits =
    Dict.get id hits.last
        |> Maybe.map (\t -> now - t < hotWindow)
        |> Maybe.withDefault False


count : String -> Hits -> Int
count id hits =
    Dict.get id hits.counts
        |> Maybe.withDefault 0
