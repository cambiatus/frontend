module Page.MovedToApp exposing (Screen(..), loggedInPage, view)

{-| The screens that live only in the new app (the LiveView app at /app) now. Each old Elm
address renders this one friendly page instead: a short note and a button that opens the
same screen in the new app.

The button goes through the backend's `/app/from-elm?path=` handoff (see `NewAppBanner`),
which maps the Elm address to its exact LiveView page, so a link to a claim or a transfer
lands on that claim or transfer. The mapping lives in the backend only.

The look is the new app's invitation (`NewAppCallout`), so every nudge reads as one voice.

-}

import Html exposing (Html, a, div, h1, p, section, text)
import Html.Attributes exposing (attribute, class, href, id, style, target)
import NewAppBanner
import NewAppCallout
import Page
import Route
import Session.LoggedIn as LoggedIn
import Url exposing (Url)


type Screen
    = Profile
    | ProfileEditor
    | Notifications
    | Wallet
    | TransferForm
    | TransferDetails
    | Claim
    | MyClaims
    | About
    | Objectives
    | Review


{-| The menu entry the page keeps highlighted, as the old screen did.
-}
loggedInPage : Screen -> LoggedIn.Page
loggedInPage screen =
    case screen of
        Profile ->
            LoggedIn.Profile

        ProfileEditor ->
            LoggedIn.ProfileEditor

        Notifications ->
            LoggedIn.Notification

        Wallet ->
            LoggedIn.PaymentHistory

        TransferForm ->
            LoggedIn.Transfer

        TransferDetails ->
            LoggedIn.ViewTransfer

        Claim ->
            LoggedIn.Claim

        MyClaims ->
            LoggedIn.ProfileClaims

        About ->
            LoggedIn.CommunityAbout

        Objectives ->
            LoggedIn.CommunityObjectives

        Review ->
            LoggedIn.Analysis


screenKey : Screen -> String
screenKey screen =
    case screen of
        Profile ->
            "profile"

        ProfileEditor ->
            "profile_editor"

        Notifications ->
            "notifications"

        Wallet ->
            "wallet"

        TransferForm ->
            "transfer_form"

        TransferDetails ->
            "transfer_details"

        Claim ->
            "claim"

        MyClaims ->
            "my_claims"

        About ->
            "about"

        Objectives ->
            "objectives"

        Review ->
            "review"


{-| `url` is the Elm address being shown: the button hands it to the backend as is.
-}
view : Page.Session -> Url -> Screen -> { title : String, content : Html msg }
view session url screen =
    let
        { t } =
            (Page.toShared session).translators

        key =
            screenKey screen

        title =
            t ("moved_to_app." ++ key ++ ".title")
    in
    { title = title
    , content =
        div [ class "container mx-auto px-4 py-10 md:py-20 flex flex-col items-center" ]
            [ section
                [ id "moved-to-app"
                , attribute "data-screen" key
                , class "relative overflow-hidden w-full max-w-lg rounded-large px-6 pt-8 pb-6 md:px-10 md:pt-10 md:pb-8 text-white text-center bg-gradient-to-br from-[#2E4A2C] to-[#3F6B3A] shadow-lg"
                ]
                [ NewAppCallout.viewSpark "left-[14%] top-6 text-[#FFE400]"
                , NewAppCallout.viewSpark "right-[12%] top-16 text-[#5AD1C9]"
                , NewAppCallout.viewDoggo "w-16 md:w-24 mx-auto"
                , div [ class "mt-4" ] [ NewAppCallout.viewEyebrow (t "moved_to_app.eyebrow") ]
                , h1 [ class "text-lg md:text-xl font-bold", style "text-wrap" "balance" ] [ text title ]
                , p [ class "mt-3 text-[#D7E6D2]" ] [ text (t ("moved_to_app." ++ key ++ ".body")) ]
                , p
                    [ id "moved-to-app-deadline"
                    , class "mt-5 rounded bg-black bg-opacity-25 border-l-4 border-[#FFE400] px-4 py-3 text-left text-white"
                    ]
                    (NewAppCallout.viewEmphasised (t "moved_to_app.deadline"))
                , p [ class "mt-3 text-sm text-[#D7E6D2]" ]
                    (NewAppCallout.viewEmphasised (t "moved_to_app.account"))

                -- target "_self" is required: without it Elm routes this same-host URL
                -- inside the SPA (Not Found), see `Page.AdminMoved`.
                , a
                    [ id "moved-to-app-go"
                    , href (NewAppBanner.handoffUrl url)
                    , target "_self"
                    , class ("mt-7 " ++ NewAppCallout.buttonClass)
                    ]
                    [ text (t "moved_to_app.go")
                    , NewAppCallout.viewArrowIcon
                    ]
                ]
            , p [ class "mt-6 text-gray-333 text-center" ]
                [ text (t "moved_to_app.shop_hint")
                , text " "
                , a
                    [ id "moved-to-app-shop"
                    , Route.href (Route.Shop { owner = Nothing, categories = [] })
                    , class "font-bold text-orange-300 underline"
                    ]
                    [ text (t "moved_to_app.shop_link") ]
                ]
            ]
    }
