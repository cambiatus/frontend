module Claim exposing
    ( Check
    , ClaimId
    , ClaimStatus(..)
    , Model
    , Paginated
    , claimPaginatedSelectionSet
    , hidesValidatorNames
    , isValidated
    , isVotable
    , paginatedPageInfo
    , paginatedToList
    , viewHiddenValidator
    )

import Action exposing (Action)
import Api.Relay as Relay
import Avatar
import Cambiatus.Enum.ClaimStatus as ClaimStatus
import Cambiatus.Enum.Permission as Permission exposing (Permission)
import Cambiatus.Object
import Cambiatus.Object.Check as Check
import Cambiatus.Object.Claim as Claim
import Cambiatus.Object.ClaimConnection
import Cambiatus.Object.ClaimEdge
import Cambiatus.Scalar exposing (DateTime)
import Eos.Account as Eos
import Graphql.OptionalArgument exposing (OptionalArgument(..))
import Graphql.SelectionSet as SelectionSet exposing (SelectionSet, with)
import Html exposing (Html, div, p, text)
import Html.Attributes exposing (class)
import Profile
import Time
import Translation
import Utils


type alias Model =
    { id : ClaimId
    , status : ClaimStatus
    , claimer : Profile.Minimal
    , action : Action
    , checks : List Check
    , createdAt : DateTime
    , proofPhoto : Maybe String
    , proofCode : Maybe String
    }


type ClaimStatus
    = Approved
    | Rejected
    | Pending
    | Cancelled


type alias ClaimId =
    Int


type alias Check =
    { isApproved : Bool
    , validator : Profile.Minimal
    }


isValidated : Model -> Eos.Name -> Bool
isValidated claim user =
    claim.status /= Pending || List.any (\c -> c.validator.account == user) claim.checks


isValidator : Eos.Name -> Model -> Bool
isValidator accountName claim =
    claim.action.validators
        |> List.any
            (\v -> v.account == accountName)


{-| Whether the user is authorized to vote on the claim. For actions with an
explicit validator list, only members of that list can vote. For role-based
actions (empty validator list), anyone holding the `Verify` permission can
vote — mirroring the contract's `has_permission(…, verify)` check.
-}
canVote : Eos.Name -> List Permission -> Model -> Bool
canVote accountName permissions claim =
    isValidator accountName claim
        || (List.isEmpty claim.action.validators
                && List.member Permission.Verify permissions
           )


{-| Whether the user can vote on the claim now. The claimer never can: the contract
refuses a vote on one's own claim.
-}
isVotable : Model -> Eos.Name -> List Permission -> Time.Posix -> Bool
isVotable claim accountName permissions now =
    canVote accountName permissions claim
        && (claim.claimer.account /= accountName)
        && not (isValidated claim accountName)
        && not (Action.isClosed claim.action now)
        && not claim.action.isCompleted



-- GraphQL


type alias Paginated =
    { edges : Maybe (List (Maybe (Relay.Edge Model)))
    , pageInfo : Relay.PageInfo
    , count : Maybe Int
    }


claimPaginatedSelectionSet : Time.Posix -> SelectionSet Paginated Cambiatus.Object.ClaimConnection
claimPaginatedSelectionSet now =
    SelectionSet.succeed Paginated
        |> with (Cambiatus.Object.ClaimConnection.edges (claimEdgeSelectionSet now))
        |> with (Cambiatus.Object.ClaimConnection.pageInfo Relay.pageInfoSelectionSet)
        |> with Cambiatus.Object.ClaimConnection.count


claimEdgeSelectionSet : Time.Posix -> SelectionSet (Relay.Edge Model) Cambiatus.Object.ClaimEdge
claimEdgeSelectionSet now =
    SelectionSet.succeed Relay.Edge
        |> with Cambiatus.Object.ClaimEdge.cursor
        |> with (Cambiatus.Object.ClaimEdge.node (selectionSet now))


selectionSet : Time.Posix -> SelectionSet Model Cambiatus.Object.Claim
selectionSet now =
    SelectionSet.succeed Model
        |> with Claim.id
        |> with (SelectionSet.map claimStatusMap Claim.status)
        |> with (Claim.claimer Profile.minimalSelectionSet)
        |> with (Claim.action Action.selectionSetWithoutEligibility)
        |> with (Claim.checks (\_ -> { input = Absent }) checkSelectionSet)
        |> with Claim.createdAt
        |> with (SelectionSet.map emptyStringToNothing Claim.proofPhoto)
        |> with (SelectionSet.map emptyStringToNothing Claim.proofCode)
        |> SelectionSet.map
            (\claim ->
                case claim.status of
                    Pending ->
                        if claim.action.isCompleted then
                            { claim | status = Cancelled }

                        else if claim.action.usagesLeft == 0 && claim.action.usages > 0 then
                            { claim | status = Cancelled }

                        else
                            case claim.action.deadline of
                                Nothing ->
                                    claim

                                Just deadline ->
                                    if Time.posixToMillis (Utils.fromDateTime deadline) < Time.posixToMillis now then
                                        { claim | status = Cancelled }

                                    else
                                        claim

                    _ ->
                        claim
            )


emptyStringToNothing : Maybe String -> Maybe String
emptyStringToNothing maybeString =
    maybeString
        |> Maybe.andThen
            (\s ->
                if String.isEmpty s then
                    Nothing

                else
                    Just s
            )


claimStatusMap : ClaimStatus.ClaimStatus -> ClaimStatus
claimStatusMap v =
    case v of
        ClaimStatus.Approved ->
            Approved

        ClaimStatus.Rejected ->
            Rejected

        ClaimStatus.Pending ->
            Pending


checkSelectionSet : SelectionSet Check Cambiatus.Object.Check
checkSelectionSet =
    SelectionSet.succeed Check
        |> with Check.isVerified
        |> with (Check.validator Profile.minimalSelectionSet)


paginatedToList : Maybe Paginated -> List Model
paginatedToList maybeObj =
    let
        toMaybeEdges : Maybe Paginated -> Maybe (List (Maybe (Relay.Edge Model)))
        toMaybeEdges maybeConn =
            Maybe.andThen
                (\a -> a.edges)
                maybeConn

        toEdges : Maybe (List (Maybe (Relay.Edge Model))) -> List (Maybe (Relay.Edge Model))
        toEdges maybeEdges =
            Maybe.withDefault
                []
                maybeEdges

        toMaybeNodes : List (Maybe (Relay.Edge Model)) -> List (Maybe Model)
        toMaybeNodes edges =
            List.map
                (\a ->
                    Maybe.andThen
                        (\b -> b.node)
                        a
                )
                edges

        toNodes : List (Maybe Model) -> List Model
        toNodes maybeNodes =
            List.filterMap identity maybeNodes
    in
    maybeObj
        |> toMaybeEdges
        |> toEdges
        |> toMaybeNodes
        |> toNodes


paginatedPageInfo : Maybe Paginated -> Maybe Relay.PageInfo
paginatedPageInfo maybePaginated =
    Maybe.map
        (\a -> a.pageInfo)
        maybePaginated


{-| Whether the viewer should see "A validator" instead of validator profiles:
the community asked to hide the names, and the viewer is the claimer.
-}
hidesValidatorNames : Bool -> Eos.Name -> Model -> Bool
hidesValidatorNames communityHidesNames viewer claim =
    communityHidesNames && claim.claimer.account == viewer


viewHiddenValidator : Translation.Translators -> Html msg
viewHiddenValidator { t } =
    div [ class "flex items-center" ]
        [ Avatar.view Avatar.empty "h-10 w-10"
        , p [ class "ml-2 text-gray-900" ] [ text (t "claim.a_validator") ]
        ]
