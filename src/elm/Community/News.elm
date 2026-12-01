module Community.News exposing (Model, Reaction, Receipt, selectionSet)

import Cambiatus.Enum.ReactionEnum exposing (ReactionEnum)
import Cambiatus.Object
import Cambiatus.Object.News as News
import Cambiatus.Object.NewsReceipt as NewsReceipt
import Cambiatus.Object.ReactionType
import Cambiatus.Scalar
import Graphql.SelectionSet as SelectionSet exposing (SelectionSet)
import Iso8601
import Markdown exposing (Markdown)
import Profile
import Time



-- TYPES


type alias Model =
    { description : Markdown
    , id : Int
    , title : String
    , receipt : Maybe Receipt
    , reactions : List ReactionWithCount
    , scheduling : Maybe Time.Posix
    , insertedAt : Time.Posix
    , updatedAt : Time.Posix
    , creator : Profile.Minimal
    }


type alias Receipt =
    { reactions : List Reaction
    }


type alias Reaction =
    ReactionEnum


type alias ReactionWithCount =
    { count : Int, reaction : Reaction }



-- HELPERS
-- GRAPHQL


selectionSet : SelectionSet Model Cambiatus.Object.News
selectionSet =
    SelectionSet.succeed Model
        |> SelectionSet.with (Markdown.selectionSet News.description)
        |> SelectionSet.with News.id
        |> SelectionSet.with News.title
        |> SelectionSet.with (News.receipt receiptSelectionSet)
        |> SelectionSet.with (News.reactions reactionWithCountSelectionSet)
        |> SelectionSet.with
            (News.scheduling
                |> SelectionSet.map
                    (Maybe.andThen
                        (\(Cambiatus.Scalar.DateTime dateTime) ->
                            Iso8601.toTime dateTime
                                |> Result.toMaybe
                        )
                    )
            )
        |> SelectionSet.with (SelectionSet.map timeFromNaiveDateTime News.insertedAt)
        |> SelectionSet.with (SelectionSet.map timeFromNaiveDateTime News.updatedAt)
        |> SelectionSet.with (News.user Profile.minimalSelectionSet)


receiptSelectionSet : SelectionSet Receipt Cambiatus.Object.NewsReceipt
receiptSelectionSet =
    SelectionSet.succeed Receipt
        |> SelectionSet.with NewsReceipt.reactions


reactionWithCountSelectionSet : SelectionSet ReactionWithCount Cambiatus.Object.ReactionType
reactionWithCountSelectionSet =
    SelectionSet.succeed ReactionWithCount
        |> SelectionSet.with Cambiatus.Object.ReactionType.count
        |> SelectionSet.with Cambiatus.Object.ReactionType.reaction



-- GRAPHQL HELPERS


timeFromNaiveDateTime : Cambiatus.Scalar.NaiveDateTime -> Time.Posix
timeFromNaiveDateTime (Cambiatus.Scalar.NaiveDateTime dateTime) =
    Iso8601.toTime dateTime
        |> Result.withDefault (Time.millisToPosix 0)



-- VIEW
