module Shared exposing
    ( Flags, decoder
    , Model, Msg
    , init, update, subscriptions
    , contentId, attemptScrollToFootnote, createArticleDetailsEffect, createFollowersEffect, createNotificationsActivityEffect, createHighlightsActivityEffect, footnoteAnchorId, loggedIn
    )

{-|

@docs Flags, decoder
@docs Model, Msg
@docs init, update, subscriptions

-}

import Browser.Dom
import BrowserEnv
import Components.AlertTimerMessage as AlertTimerMessage
import Components.AudioPlayer as AudioPlayer
import Components.AuthDialog as AuthDialog
import Dict exposing (Dict)
import Effect exposing (Effect)
import Json.Decode
import Json.Decode.Pipeline as DecodePipeline
import Nostr
import Nostr.Model exposing (TestMode(..))
import Nostr.Article exposing (Article)
import Nostr.ConfigCheck as ConfigCheck
import Nostr.Event exposing (Kind(..), TagReference(..), emptyEventFilter)
import Nostr.External
import Nostr.Profile exposing (emptyProfile, eventFromProfile)
import Nostr.Relay as Relay
import Nostr.RelayListMetadata exposing (RelayMetadata, eventWithRelayList)
import Nostr.Request exposing (RequestData(..))
import Nostr.Send exposing (SendRequest(..))
import Nostr.Types exposing (IncomingMessage, LoginMethod(..), LoginStatus(..), PubKey, RelayRole(..), loggedInPubKey, loggedInSigningPubKey)
import Pareto
import Ports
import Process
import Route exposing (Route)
import Route.Path
import Shared.Model exposing (ClientRole(..))
import Shared.Msg exposing (Msg(..))
import Task exposing (Task)
import Time
import Ui.Styles exposing (Theme(..))
import Url


type alias Model =
    Shared.Model.Model


contentId : String
contentId =
    "content-container"


{-| Ids we emit for GFM footnotes (`fn-…`) and backlinks (`fnref-…`).
-}
footnoteAnchorId : Maybe String -> Maybe String
footnoteAnchorId maybeHash =
    maybeHash
        |> Maybe.andThen
            (\hash ->
                if String.startsWith "fn-" hash || String.startsWith "fnref-" hash then
                    Just hash

                else
                    Nothing
            )


scrollContentToElement : String -> Task Browser.Dom.Error ()
scrollContentToElement targetId =
    Task.map3
        (\container viewport target ->
            viewport.viewport.y + (target.element.y - container.element.y)
        )
        (Browser.Dom.getElement contentId)
        (Browser.Dom.getViewportOf contentId)
        (Browser.Dom.getElement targetId)
        |> Task.andThen (\y -> Browser.Dom.setViewportOf contentId 0 (max 0 y))


{-| Scroll the content pane to a footnote hash. Retries while the article mounts.
-}
attemptScrollToFootnote : (Result Browser.Dom.Error () -> msg) -> Maybe String -> Cmd msg
attemptScrollToFootnote toMsg maybeHash =
    case footnoteAnchorId maybeHash of
        Nothing ->
            Cmd.none

        Just id ->
            scrollContentToElement id
                |> Task.onError
                    (\_ ->
                        Process.sleep 400
                            |> Task.andThen (\_ -> scrollContentToElement id)
                    )
                |> Task.onError
                    (\_ ->
                        Process.sleep 1600
                            |> Task.andThen (\_ -> scrollContentToElement id)
                    )
                |> Task.attempt toMsg


-- FLAGS


type alias Flags =
    { darkMode : Bool
    , environment : Maybe String
    , imageCachingServer : String
    , imageCacheKey : String
    , locale : String
    , nativeSharingAvailable : Bool
    , testMode : Bool
    , authApiBaseUrl : String
    , contactDatabaseServerUrl : String
    , notificationsLastSeen : Dict String Int
    , localRelays : List String
    }


decoder : Json.Decode.Decoder Flags
decoder =
    Json.Decode.succeed Flags
        |> DecodePipeline.required "darkMode" Json.Decode.bool
        |> DecodePipeline.required "environment" (Json.Decode.maybe Json.Decode.string)
        |> DecodePipeline.required "imageCachingServer" Json.Decode.string
        |> DecodePipeline.optional "imageCacheKey" Json.Decode.string ""
        |> DecodePipeline.required "locale" Json.Decode.string
        |> DecodePipeline.required "nativeSharingAvailable" Json.Decode.bool
        |> DecodePipeline.required "testMode" Json.Decode.bool
        |> DecodePipeline.required "authApiBaseUrl" Json.Decode.string
        |> DecodePipeline.required "contactDatabaseServerUrl" Json.Decode.string
        |> DecodePipeline.optional "notificationsLastSeen" (Json.Decode.dict Json.Decode.int) Dict.empty
        |> DecodePipeline.optional "localRelays" (Json.Decode.list Json.Decode.string) []



-- INIT


init : Result Json.Decode.Error Flags -> Route () -> ( Model, Effect Msg )
init flagsResult route =
    case flagsResult of
        Ok flags ->
            let
                ( browserEnv, browserEnvCmd ) =
                    BrowserEnv.init
                        { authApiBaseUrl = flags.authApiBaseUrl
                        , contactDatabaseServerUrl = flags.contactDatabaseServerUrl
                        , backendUrl = ""
                        , darkMode = flags.darkMode
                        , environment = flags.environment
                        , frontendUrl = ""
                        , imageCachingServer = flags.imageCachingServer
                        , imageCacheKey = flags.imageCacheKey
                        , locale = flags.locale
                        , nativeSharingAvailable = flags.nativeSharingAvailable
                        , testMode = flags.testMode
                        }

                nostrTestMode =
                    if flags.testMode then
                        TestModeEnabled

                    else
                        TestModeOff

                ( nostrInit, nostrInitCmd ) =
                    Nostr.init portHooks
                        browserEnv.environment
                        nostrTestMode
                        Pareto.defaultRelays
                        (List.map Relay.fromString flags.localRelays)

                -- request bookmark list of Pareto creators
                -- as well as bookmark sets for different purposes
                ( nostr, nostrRequestCmd ) =
                    { emptyEventFilter | authors = Just [ Pareto.authorsKey, Pareto.rssAuthorsKey, Pareto.betaTestKey, Pareto.editorKey ], kinds = Just [ KindFollows, KindFollowSets, KindMuteList ] }
                        |> RequestFollowSets
                        |> Nostr.createRequest nostrInit "Follow list/sets of Pareto user" []
                        |> Nostr.doRequest nostrInit
            in
            ( { loginStatus = LoggedInUnknown
              , browserEnv = browserEnv
              , configCheck = ConfigCheck.init
              , nostr = nostr
              , role = ClientReader
              , theme = ParetoTheme
              , alertTimerMessage = AlertTimerMessage.init
              , authDialog = AuthDialog.init
              , notificationsLastSeen = flags.notificationsLastSeen
              , newVersionAvailable = False
              , audioPlayer = AudioPlayer.init
              }
            , Effect.batch
                [ Effect.sendCmd <| Cmd.map Shared.Msg.BrowserEnvMsg browserEnvCmd
                , Effect.sendCmd <| Cmd.map Shared.Msg.NostrMsg nostrInitCmd
                , Effect.sendCmd <| Cmd.map Shared.Msg.NostrMsg nostrRequestCmd
                , Effect.sendCmd <| attemptScrollToFootnote Shared.Msg.DomError route.hash
                ]
            )

        Err _ ->
            let
                ( browserEnv, _ ) =
                    BrowserEnv.init
                        { authApiBaseUrl = Pareto.authApiBaseUrl
                        , contactDatabaseServerUrl = Pareto.contactDatabaseServerUrl
                        , backendUrl = ""
                        , darkMode = False
                        , environment = Nothing
                        , frontendUrl = ""
                        , imageCachingServer = ""
                        , imageCacheKey = ""
                        , locale = ""
                        , nativeSharingAvailable = False
                        , testMode = False
                        }
            in
            ( { loginStatus = LoggedOut
              , browserEnv = browserEnv
              , configCheck = ConfigCheck.init
              , nostr = Nostr.empty
              , role = ClientReader
              , theme = ParetoTheme
              , alertTimerMessage = AlertTimerMessage.init
              , authDialog = AuthDialog.init
              , notificationsLastSeen = Dict.empty
              , newVersionAvailable = False
              , audioPlayer = AudioPlayer.init
              }
            , Effect.none
            )


portHooks : Nostr.External.Hooks msg
portHooks =
    { connect = Ports.connect
    , requestEvents = Ports.requestEvents
    , receiveMessage = Ports.receiveMessage
    , requestBlossomAuth = Ports.requestBlossomAuth
    , requestNip96Auth = Ports.requestNip96Auth
    , searchEvents = Ports.searchEvents
    , sendEvent = Ports.sendEvent
    , setBlockedRelays = Ports.setBlockedRelays
    }



-- UPDATE


type alias Msg =
    Shared.Msg.Msg


update : Route () -> Msg -> Model -> ( Model, Effect Msg )
update route msg model =
    case msg of
        TriggerLogin ->
            let
                ( authDialog, authCmd ) =
                    AuthDialog.open model.authDialog
            in
            ( { model | authDialog = authDialog }
            , Effect.batch
                [ Effect.sendCmd Ports.listIdentities
                , Effect.sendCmd (Cmd.map Shared.Msg.AuthDialogMsg authCmd)
                ]
            )

        TriggerEmailLogin ->
            let
                ( authDialog, authCmd ) =
                    AuthDialog.openEmailLogin model.authDialog
            in
            ( { model | authDialog = authDialog }
            , Effect.batch
                [ Effect.sendCmd Ports.listIdentities
                , Effect.sendCmd (Cmd.map Shared.Msg.AuthDialogMsg authCmd)
                ]
            )

        AuthDialogMsg authDialogMsg ->
            let
                ( authDialog, cmd ) =
                    AuthDialog.update model.browserEnv authDialogMsg model.authDialog
            in
            ( { model | authDialog = authDialog }
            , Effect.sendCmd (Cmd.map Shared.Msg.AuthDialogMsg cmd)
            )

        ReceivedPortMessage portMessage ->
            updateWithPortMessage route model portMessage

        BrowserEnvMsg browserEnvMsg ->
            let
                ( newBrowserEnv, browserEnvCmd ) =
                    BrowserEnv.update browserEnvMsg model.browserEnv
            in
            ( { model | browserEnv = newBrowserEnv }
            , Effect.sendCmd <| Cmd.map Shared.Msg.BrowserEnvMsg browserEnvCmd
            )

        NostrMsg nostrMsg ->
            let
                ( newNostr, nostrCmd ) =
                    Nostr.update nostrMsg model.nostr
            in
            ( { model | nostr = newNostr }
            , Effect.sendCmd <| Cmd.map Shared.Msg.NostrMsg nostrCmd
            )

        RequestNostrEvents request ->
            let
                ( newNostr, nostrCmd ) =
                    Nostr.doRequest model.nostr request
            in
            ( { model | nostr = newNostr }
            , Effect.sendCmd <| Cmd.map Shared.Msg.NostrMsg nostrCmd
            )

        ResetArticles ->
            let
                newNostr =
                    Nostr.resetArticles model.nostr
            in
            ( { model | nostr = newNostr }
            , Effect.none
            )

        SendNostrEvent sendRequest ->
            let
                ( newNostr, nostrCmd ) =
                    Nostr.send model.nostr model.browserEnv.now sendRequest
            in
            ( { model | nostr = newNostr }
            , Effect.sendCmd <| Cmd.map Shared.Msg.NostrMsg nostrCmd
            )

        SetClientRole changePath clientRole ->
            let
                newPath =
                    if model.role == ClientReader then
                        Route.Path.Posts

                    else
                        Route.Path.Read
            in
            ( { model | role = clientRole }
            , if changePath then
                Effect.pushRoutePath newPath

              else
                Effect.none
            )

        SetTestMode testMode ->
            let
                ( browserEnv, cmd ) =
                    BrowserEnv.setTestMode model.browserEnv testMode
            in
            ( { model | browserEnv = browserEnv }
            , cmd
                |> Effect.sendCmd
            )

        SetLocalRelays localRelays ->
            let
                ( nostr, nostrCmd ) =
                    Nostr.setLocalRelays model.nostr localRelays
            in
            ( { model | nostr = nostr }
            , Effect.batch
                [ Effect.sendCmd <| Cmd.map Shared.Msg.NostrMsg nostrCmd
                , Effect.sendCmd <| Ports.setLocalRelays (List.map Relay.toWire localRelays)
                ]
            )

        DelayedCheckConfiguration ->
            ( model
            , Process.sleep 1000.0
                |> Task.perform CheckConfiguration
                |> Effect.sendCmd
            )

        CheckConfiguration _ ->
            let
                ( configCheck, checkCmd ) =
                    loggedInSigningPubKey model.loginStatus
                        |> Maybe.map (ConfigCheck.performChecks model.nostr)
                        |> Maybe.withDefault ( model.configCheck, Cmd.none )
            in
            ( { model | configCheck = configCheck }
            , checkCmd
                |> Cmd.map ConfigCheckMsg
                |> Effect.sendCmd
            )

        ConfigCheckMsg configCheckMsg ->
            let
                ( configCheck, checkCmd ) =
                    ConfigCheck.update configCheckMsg model.configCheck
            in
            ( { model | configCheck = configCheck }
            , checkCmd
                |> Cmd.map ConfigCheckMsg
                |> Effect.sendCmd
            )

        LoadUserDataByPubKey pubKey ->
            ( model
            , Nostr.loadUserDataByPubKey model.nostr pubKey
                |> Cmd.map NostrMsg
                |> Effect.sendCmd
            )

        LoadUserDataByNip05 nip05 ->
            ( model
            , Nostr.loadUserDataByNip05 model.nostr nip05
                |> Cmd.map NostrMsg
                |> Effect.sendCmd
            )

        ShowAlert alert ->
            update route (AlertSent (AlertTimerMessage.AddMessage alert 2000)) model

        AlertSent innerMsg ->
            let
                ( newModel, alertTimerMessageCmd ) =
                    AlertTimerMessage.update
                        { msg = innerMsg
                        , model = model.alertTimerMessage
                        , toModel = \alertTimerMessage -> { model | alertTimerMessage = alertTimerMessage }
                        , toMsg = AlertSent
                        }
            in
            ( newModel
            , alertTimerMessageCmd
                |> Effect.sendCmd
            )

        ScrollContentToTop ->
            ( model, Effect.sendCmd <| Task.attempt DomError (Browser.Dom.setViewportOf contentId 0 0) )

        DomError _ ->
            ( model, Effect.none )

        ChangeLocale locale ->
            update route (BrowserEnvMsg (BrowserEnv.UpdateLocale locale)) model

        MarkNotificationsSeen pubKey ->
            let
                lastSeenMillis =
                    Time.posixToMillis model.browserEnv.now

                updated =
                    Dict.insert pubKey lastSeenMillis model.notificationsLastSeen
            in
            ( { model | notificationsLastSeen = updated }
            , Effect.sendCmd (Ports.setNotificationsLastSeen updated)
            )

        AddCashuBalance amount ->
            ( { model | nostr = Nostr.addCashuBalance model.nostr amount }
            , Effect.none
            )

        ReloadForNewVersion ->
            ( model, Effect.sendCmd Ports.reloadWindow )

        StartAudio track ->
            ( { model | audioPlayer = AudioPlayer.start { track | origin = Route.toString route } model.audioPlayer }
            , Effect.none
            )

        AudioPlayerMsg audioMsg ->
            ( { model | audioPlayer = AudioPlayer.update audioMsg model.audioPlayer }
            , Effect.none
            )

updateWithPortMessage : Route () -> Model -> IncomingMessage -> ( Model, Effect Msg )
updateWithPortMessage route model portMessage =
    let
        ( authDialog, authCmd ) =
            AuthDialog.update model.browserEnv (AuthDialog.PortMsg portMessage) model.authDialog

        modelWithAuth =
            { model | authDialog = authDialog }

        authEffect =
            Effect.sendCmd (Cmd.map Shared.Msg.AuthDialogMsg authCmd)
    in
    case portMessage.messageType of
        "user" ->
            let
                ( updatedModel, userEffect ) =
                    updateWithUserValue route modelWithAuth portMessage.value
            in
            ( updatedModel, Effect.batch [ authEffect, userEffect ] )

        "loggedOut" ->
            ( { modelWithAuth
                | loginStatus = LoggedOut
                , nostr = Nostr.clearUserSessionState modelWithAuth.nostr
                , configCheck = ConfigCheck.init
              }
            , Effect.batch
                [ authEffect
                , Effect.sendCmd Ports.disconnectNwc
                , Effect.sendCmd (Ports.setBlockedRelays Pareto.blockedRelays)
                ]
            )

        "newVersionAvailable" ->
            ( { modelWithAuth | newVersionAvailable = True }
            , authEffect
            )

        "identities" ->
            let
                pubKeys =
                    AuthDialog.identityPubKeys modelWithAuth.authDialog

                ( nostr, profileCmd ) =
                    if List.isEmpty pubKeys then
                        ( modelWithAuth.nostr, Cmd.none )

                    else
                        { emptyEventFilter
                            | authors = Just pubKeys
                            , kinds = Just [ KindUserMetadata ]
                        }
                            |> RequestProfile Nothing
                            |> Nostr.createRequest modelWithAuth.nostr "Auth dialog identity profiles" []
                            |> Nostr.doRequest modelWithAuth.nostr
            in
            ( { modelWithAuth | nostr = nostr }
            , Effect.batch
                [ authEffect
                , Effect.sendCmd (Cmd.map Shared.Msg.NostrMsg profileCmd)
                ]
            )

        _ ->
            ( modelWithAuth, authEffect )


updateWithUserValue : Route () -> Model -> Json.Decode.Value -> ( Model, Effect Msg )
updateWithUserValue route model value =
    case
        ( Json.Decode.decodeValue pubkeyDecoder value
        , Json.Decode.decodeValue loginMethodDecoder value
        , model.loginStatus
        )
    of
        ( Ok pubKeyNew, Ok loginMethod, LoggedIn pubKeyLoggedIn previousMethod ) ->
            if pubKeyNew == pubKeyLoggedIn then
                -- Same pubkey can switch method (extension ↔ bunker); keep loginMethod fresh.
                ( { model | loginStatus = LoggedIn pubKeyNew loginMethod }
                , if loginMethod == previousMethod then
                    Effect.none

                  else
                    Effect.sendCmd Ports.listIdentities
                )

            else
                let
                    ( nostr, cmdNostr ) =
                        Nostr.requestUserData model.nostr pubKeyNew

                    startConfigCheckCmd =
                        if Nostr.isEditor nostr pubKeyNew then
                            Process.sleep (5 * 1000.0)
                                |> Task.perform CheckConfiguration

                        else
                            Cmd.none

                    bootstrapEffect =
                        bootstrapEmailAccountEffect nostr pubKeyNew value

                    ( modelWithLastSeen, lastSeenEffect ) =
                        seedNotificationsLastSeenIfNeeded
                            { model
                                | loginStatus = LoggedIn pubKeyNew loginMethod
                                , nostr = nostr
                                , configCheck = ConfigCheck.init
                            }
                            pubKeyNew
                in
                ( modelWithLastSeen
                , Effect.batch
                    [ [ cmdNostr
                            |> Cmd.map Shared.Msg.NostrMsg
                      , Nostr.loadUserDataByPubKey nostr pubKeyNew
                            |> Cmd.map Shared.Msg.NostrMsg
                      , startConfigCheckCmd
                      ]
                        |> Cmd.batch
                        |> Effect.sendCmd
                    , bootstrapEffect
                    , lastSeenEffect
                    , createNotificationsActivityEffect modelWithLastSeen.nostr pubKeyNew
                    , Effect.sendCmd Ports.disconnectNwc
                    , if route.path == Route.Path.SignIn then
                        -- SignIn navigates to `from`. Reloading this URL cancels
                        -- that redirect and leaves the new session on /sign-in.
                        Effect.none

                      else
                        -- Remount auth pages so Write/Settings/Subscribers don't keep the previous user's model.
                        Effect.loadExternalUrl (Url.toString route.url)
                    ]
                )

        ( Ok pubKeyNew, Ok loginMethod, _ ) ->
            let
                ( nostr, cmd ) =
                    Nostr.requestUserData model.nostr pubKeyNew

                bootstrapEffect =
                    bootstrapEmailAccountEffect nostr pubKeyNew value

                ( modelWithLastSeen, lastSeenEffect ) =
                    seedNotificationsLastSeenIfNeeded
                        { model
                            | loginStatus = LoggedIn pubKeyNew loginMethod
                            , nostr = nostr
                            , configCheck = ConfigCheck.init
                        }
                        pubKeyNew
            in
            ( modelWithLastSeen
            , Effect.batch
                [ [ cmd
                  , Nostr.loadUserDataByPubKey nostr pubKeyNew
                  ]
                    |> Cmd.batch
                    |> Cmd.map Shared.Msg.NostrMsg
                    |> Effect.sendCmd
                , bootstrapEffect
                , lastSeenEffect
                , createNotificationsActivityEffect modelWithLastSeen.nostr pubKeyNew
                , Effect.sendCmd Ports.disconnectNwc
                ]
            )

        ( _, _, _ ) ->
            ( model, Effect.none )


seedNotificationsLastSeenIfNeeded : Model -> PubKey -> ( Model, Effect Msg )
seedNotificationsLastSeenIfNeeded model pubKey =
    case Dict.get pubKey model.notificationsLastSeen of
        Just _ ->
            ( model, Effect.none )

        Nothing ->
            let
                updated =
                    Dict.insert pubKey (Time.posixToMillis model.browserEnv.now) model.notificationsLastSeen
            in
            ( { model | notificationsLastSeen = updated }
            , Effect.sendCmd (Ports.setNotificationsLastSeen updated)
            )


bootstrapEmailAccountEffect : Nostr.Model -> PubKey -> Json.Decode.Value -> Effect Msg
bootstrapEmailAccountEffect nostr pubKey value =
    case Json.Decode.decodeValue bootstrapDecoder value of
        Ok { bootstrap, displayName } ->
            if not bootstrap then
                Effect.none

            else
                let
                    profile =
                        let
                            base =
                                emptyProfile pubKey
                        in
                        { base
                            | displayName = displayName
                            , name = displayName
                        }

                    relays : List RelayMetadata
                    relays =
                        List.map (\url -> { url = url, role = WriteRelay }) Pareto.recommendedOutboxRelays
                            ++ List.map (\url -> { url = url, role = ReadRelay }) Pareto.recommendedInboxRelays

                    writeRelayUrls =
                        relays
                            |> List.filterMap
                                (\relay ->
                                    if relay.role == WriteRelay || relay.role == ReadWriteRelay then
                                        Just relay.url

                                    else
                                        Nothing
                                )

                    profileRelays =
                        Nostr.getWriteRelayUrlsForPubKey nostr pubKey
                in
                Effect.batch
                    [ eventFromProfile pubKey profile
                        |> SendProfile profileRelays
                        |> Shared.Msg.SendNostrEvent
                        |> Effect.sendSharedMsg
                    , eventWithRelayList pubKey relays
                        |> SendRelayList writeRelayUrls
                        |> Shared.Msg.SendNostrEvent
                        |> Effect.sendSharedMsg
                    , SendFollowList pubKey Nostr.paretoAuthorsFollowList
                        |> Shared.Msg.SendNostrEvent
                        |> Effect.sendSharedMsg
                    , Effect.sendCmd (Ports.markBootstrapDone pubKey)
                    ]

        Err _ ->
            Effect.none


type alias BootstrapPayload =
    { bootstrap : Bool
    , displayName : Maybe String
    }


bootstrapDecoder : Json.Decode.Decoder BootstrapPayload
bootstrapDecoder =
    Json.Decode.map2 BootstrapPayload
        (Json.Decode.map (Maybe.withDefault False) (Json.Decode.maybe (Json.Decode.field "bootstrap" Json.Decode.bool)))
        (Json.Decode.maybe (Json.Decode.field "displayName" Json.Decode.string)
            |> Json.Decode.map (Maybe.andThen blankToNothing)
        )


blankToNothing : String -> Maybe String
blankToNothing value =
    case String.trim value of
        "" ->
            Nothing

        trimmed ->
            Just trimmed


createArticleDetailsEffect : Nostr.Model -> Maybe Article -> Effect msg
createArticleDetailsEffect nostr maybeArticle =
    maybeArticle
        |> Maybe.andThen (Nostr.requestArticleDetails nostr)
        |> Maybe.map
            (\request ->
                request
                    |> Shared.Msg.RequestNostrEvents
                    |> Effect.sendSharedMsg
            )
        |> Maybe.withDefault Effect.none


createNotificationsActivityEffect : Nostr.Model -> PubKey -> Effect msg
createNotificationsActivityEffect nostr pubKey =
    let
        articlesRequest =
            [ { emptyEventFilter
                | authors = Just [ pubKey ]
                , kinds = Just [ KindLongFormContent ]
                , limit = Just 50
              }
            ]
                |> RequestArticlesFeed False
                |> Nostr.createRequest nostr
                    "Notifications activity"
                    [ KindUserMetadata, KindReaction, KindComment, KindRepost, KindGenericRepost, KindZapReceipt, KindNutzap ]
                |> Shared.Msg.RequestNostrEvents
                |> Effect.sendSharedMsg

        detailsEffects =
            Nostr.getArticlesForAuthor nostr pubKey
                |> List.map (\article -> createArticleDetailsEffect nostr (Just article))
    in
    Effect.batch (articlesRequest :: detailsEffects)


createHighlightsActivityEffect : Nostr.Model -> PubKey -> Effect msg
createHighlightsActivityEffect nostr pubKey =
    let
        articlesRequest =
            [ { emptyEventFilter
                | authors = Just [ pubKey ]
                , kinds = Just [ KindLongFormContent ]
                , limit = Just 50
              }
            ]
                |> RequestArticlesFeed False
                |> Nostr.createRequest nostr
                    "Highlights activity"
                    [ KindUserMetadata, KindHighlights ]
                |> Shared.Msg.RequestNostrEvents
                |> Effect.sendSharedMsg

        detailsEffects =
            Nostr.getArticlesForAuthor nostr pubKey
                |> List.map (\article -> createArticleDetailsEffect nostr (Just article))
    in
    Effect.batch (articlesRequest :: detailsEffects)


createFollowersEffect : Nostr.Model -> Maybe PubKey -> Effect msg
createFollowersEffect nostr maybePubKey =
    let
        buildRequestEffect pk =
            { emptyEventFilter | kinds = Just [ KindFollows ], authors = Nothing, tagReferences = Just [ TagReferencePubKey pk ], limit = Nothing }
                |> RequestFollowSets
                |> Nostr.createRequest nostr "Followers of user" []
                |> Shared.Msg.RequestNostrEvents
                |> Effect.sendSharedMsg
    in
    maybePubKey
        |> Maybe.map buildRequestEffect
        |> Maybe.withDefault Effect.none


loggedIn : Model -> Bool
loggedIn model =
    loggedInPubKey model.loginStatus
    |> Maybe.map (\_ -> True)
    |> Maybe.withDefault False



pubkeyDecoder : Json.Decode.Decoder PubKey
pubkeyDecoder =
    Json.Decode.field "pubKey" Json.Decode.string


loginMethodDecoder : Json.Decode.Decoder LoginMethod
loginMethodDecoder =
    Json.Decode.field "method" Json.Decode.string
        |> Json.Decode.andThen
            (\method ->
                case String.toLower method of
                    "connect" ->
                        Json.Decode.succeed LoginMethodConnect

                    "extension" ->
                        Json.Decode.succeed LoginMethodExtension

                    "local" ->
                        Json.Decode.succeed LoginMethodLocal

                    "readonly" ->
                        Json.Decode.succeed LoginMethodReadOnly

                    other ->
                        Json.Decode.succeed (LoginMethodOther other)
            )



-- SUBSCRIPTIONS


subscriptions : Route () -> Model -> Sub Msg
subscriptions _ model =
    Sub.batch
        [ Ports.receiveMessage Shared.Msg.ReceivedPortMessage
        , Sub.map Shared.Msg.BrowserEnvMsg (BrowserEnv.subscriptions model.browserEnv)
        , Sub.map Shared.Msg.NostrMsg (Nostr.subscriptions model.nostr)
        ]
