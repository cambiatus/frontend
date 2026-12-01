module Claim exposing
    ( Check
    , ClaimId
    , ClaimStatus(..)
    , Model
    , hidesValidatorNames
    , isValidated
    , isVotable
    , viewHiddenValidator
    )

import Action exposing (Action)
import Avatar
import Cambiatus.Enum.Permission as Permission exposing (Permission)
import Cambiatus.Scalar exposing (DateTime)
import Eos.Account as Eos
import Html exposing (Html, div, p, text)
import Html.Attributes exposing (class)
import Profile
import Time
import Translation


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
