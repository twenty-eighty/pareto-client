module Pages.E.Event_ exposing (..)

import Components.ArticleComments as ArticleComments
import Components.ArticleHighlights as ArticleHighlights
import Components.AudioPlayer
import Components.Interactions
import Dict
import Effect exposing (Effect)
import Html.Styled as Html exposing (Html, div, text)
import Html.Styled.Attributes exposing (css)
import Layouts
import Layouts.Sidebar
import LinkPreview exposing (LoadedContent)
import Nostr
import Nostr.Article exposing (Article)
import Nostr.Event exposing (AddressComponents, Kind(..), TagReference(..), eventFilterForNip19, informationForKind, kindFromNumber)
import Nostr.Nip19 as Nip19
import Nostr.Profile exposing (Author(..), profileDisplayName)
import Nostr.Query exposing (ContentQueryStatus(..))
import Nostr.Relay as Relay exposing (RelayUrl)
import Nostr.Request exposing (RequestData(..), RequestId)
import Nostr.Types exposing (IncomingMessage)
import Page exposing (Page)
import Ports
import Route exposing (Route)
import Shared
import Shared.Model
import Shared.Msg
import Tailwind.Breakpoints as Bp
import Tailwind.Utilities as Tw
import Translations.Sidebar as Translations
import Ui.ContentQuery
import Ui.PicturePost
import Ui.ShortNote
import Ui.Styles exposing (Theme)
import Ui.View
import Url
import View exposing (View)


page : Shared.Model -> Route { event : String } -> Page Model Msg
page shared route =
    Page.new
        { init = init shared route
        , update = update shared
        , subscriptions = subscriptions
        , view = view shared
        }
        |> Page.withLayout (toLayout shared.theme)


toLayout : Theme -> Model -> Layouts.Layout Msg
toLayout theme _ =
    Layouts.Sidebar.new
        { theme = theme
        }
        |> Layouts.Sidebar



-- INIT


type ContentToView
    = ShortNote String (Maybe (List RelayUrl))
    | Article AddressComponents (List RelayUrl)
    | NonSupportedNip19 String
    | NonSupportedKind Kind
    | DecodingError String


type alias Model =
    { contentToView : ContentToView
    , loadedContent : LoadedContent Msg
    , requestId : Maybe RequestId
    , articleHighlights : ArticleHighlights.Model
    }


init : Shared.Model -> Route { event : String } -> () -> ( Model, Effect Msg )
init shared route () =
    let
        decoded =
            Nip19.decode route.params.event

        contentToView =
            case decoded of
                Ok (Nip19.Note noteId) ->
                    ShortNote noteId Nothing

                Ok (Nip19.NEvent { id, relays }) ->
                    ShortNote id (Just (List.map Relay.fromString relays))

                Ok (Nip19.NAddr { identifier, pubKey, kind, relays }) ->
                    case kindFromNumber kind of
                        KindLongFormContent ->
                            Article ( kindFromNumber kind, pubKey, identifier ) (List.map Relay.fromString relays)

                        _ ->
                            NonSupportedKind (kindFromNumber kind)

                Ok _ ->
                    NonSupportedNip19 route.params.event

                Err error ->
                    DecodingError ("Error decoding " ++ route.params.event ++ "(" ++ error ++ ")")

        ( effect, requestId ) =
            case ( contentToView, Result.toMaybe decoded |> Maybe.andThen eventFilterForNip19 ) of
                ( ShortNote noteId relays, Just eventFilter ) ->
                    case ( Nostr.getShortNoteById shared.nostr noteId, Nostr.getPicturePostById shared.nostr noteId ) of
                        ( Nothing, Nothing ) ->
                            ( eventFilter
                                |> RequestShortNote relays
                                |> Nostr.createRequest shared.nostr ("NIP-19 note " ++ route.params.event) [ KindUserMetadata ]
                                |> Shared.Msg.RequestNostrEvents
                                |> Effect.sendSharedMsg
                            , Just <| Nostr.getLastRequestId shared.nostr
                            )

                        _ ->
                            ( Effect.none
                            , Nothing
                            )

                ( ShortNote _ _, Nothing ) ->
                    ( Effect.none
                    , Nothing
                    )

                ( Article addressComponents relays, Just eventFilter ) ->
                    case Nostr.getArticleForAddressComponents shared.nostr addressComponents of
                        Just article ->
                            ( Shared.createArticleDetailsEffect shared.nostr (Just article)
                            , Nothing
                            )

                        Nothing ->
                            ( eventFilter
                                |> RequestArticle (Just relays)
                                |> Nostr.createRequest shared.nostr ("NIP-19 article " ++ route.params.event) [ KindUserMetadata ]
                                |> Shared.Msg.RequestNostrEvents
                                |> Effect.sendSharedMsg
                            , Just <| Nostr.getLastRequestId shared.nostr
                            )

                ( Article addressComponents _, Nothing ) ->
                    ( Shared.createArticleDetailsEffect shared.nostr (Nostr.getArticleForAddressComponents shared.nostr addressComponents)
                    , Nothing
                    )

                ( NonSupportedNip19 _, Just eventFilter ) ->
                    -- request event so we can implement test with it
                    ( eventFilter
                        |> RequestArticle Nothing
                        |> Nostr.createRequest shared.nostr ("NIP-19 event " ++ route.params.event) [ KindUserMetadata ]
                        |> Shared.Msg.RequestNostrEvents
                        |> Effect.sendSharedMsg
                    , Just <| Nostr.getLastRequestId shared.nostr
                    )

                ( NonSupportedNip19 _, _ ) ->
                    ( Effect.none
                    , Nothing
                    )

                ( NonSupportedKind _, _ ) ->
                    ( Effect.none
                    , Nothing
                    )

                ( DecodingError _, _ ) ->
                    ( Effect.none, Nothing )
    in
    ( { contentToView = contentToView
      , loadedContent = LinkPreview.initLoadedContent AddLoadedContent
      , requestId = requestId
      , articleHighlights = ArticleHighlights.init
      }
    , effect
    )


tagReferencesForParam : String -> Maybe (List TagReference)
tagReferencesForParam tag =
    decodedTagParam tag
        |> Maybe.map TagReferenceEventId
        |> Maybe.map List.singleton


decodedTagParam : String -> Maybe String
decodedTagParam tag =
    Url.percentDecode tag



-- UPDATE


type Msg
    = AddLoadedContent String
    | StartAudio Components.AudioPlayer.Track
    | ReceivedMessage IncomingMessage
    | NostrMsg Nostr.Msg
    | HighlightsSent ArticleHighlights.Msg
    | NoOp


update : Shared.Model.Model -> Msg -> Model -> ( Model, Effect Msg )
update shared msg model =
    case msg of
        AddLoadedContent url ->
            ( { model | loadedContent = LinkPreview.addLoadedContent model.loadedContent url }, Effect.none )

        StartAudio track ->
            ( model, Effect.sendSharedMsg (Shared.Msg.StartAudio track) )

        ReceivedMessage _ ->
            ( model, Effect.none )

        NostrMsg _ ->
            ( model, Effect.none )

        HighlightsSent innerMsg ->
            updateHighlights shared model innerMsg

        NoOp ->
            ( model, Effect.none )


updateHighlights : Shared.Model.Model -> Model -> ArticleHighlights.Msg -> ( Model, Effect Msg )
updateHighlights shared model innerMsg =
    case model.contentToView of
        Article addressComponents _ ->
            case Nostr.getArticleForAddressComponents shared.nostr addressComponents of
                Just article ->
                    let
                        ( articleHighlights, effect ) =
                            ArticleHighlights.update
                                { browserEnv = shared.browserEnv
                                , msg = innerMsg
                                , model = model.articleHighlights
                                , article = article
                                , loginStatus = shared.loginStatus
                                , nostr = shared.nostr
                                , toModel = identity
                                , toMsg = HighlightsSent
                                }
                    in
                    ( { model | articleHighlights = articleHighlights }, effect )

                Nothing ->
                    ( model, Effect.none )

        _ ->
            ( model, Effect.none )


addArticle : List Article -> Article -> List Article
addArticle articleList newArticle =
    if List.any (isArticleWithIdAndAuthor newArticle.author newArticle.id) articleList then
        newArticle :: articleList

    else
        newArticle :: articleList


isArticleWithIdAndAuthor : String -> String -> Article -> Bool
isArticleWithIdAndAuthor author articleId article =
    article.author == author && article.id == articleId



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.receiveMessage ReceivedMessage
        , ArticleHighlights.subscriptions model.articleHighlights
            |> Sub.map HighlightsSent
        ]



-- VIEW


view : Shared.Model.Model -> Model -> View Msg
view shared model =
    { title = Translations.readMenuItemText [ shared.browserEnv.translations ]
    , body =
        [ div
            [ css
                [ Tw.flex
                , Tw.flex_col
                , Bp.lg [ Tw.m_16 ]
                , Bp.md [ Tw.m_8 ]
                , Bp.sm [ Tw.m_4 ]
                , Tw.m_2
                ]
            ]
            [ viewContent shared model
            ]
        ]
    }


viewContent : Shared.Model -> Model -> Html Msg
viewContent shared model =
    case model.contentToView of
        ShortNote noteId _ ->
            -- The event ID could be a note or a picture post
            case ( Nostr.getShortNoteById shared.nostr noteId, Nostr.getPicturePostById shared.nostr noteId ) of
                ( Just shortNote, _ ) ->
                    Ui.ShortNote.viewShortNote
                        { theme = shared.theme
                        , browserEnv = shared.browserEnv
                        , nostr = shared.nostr
                        , userPubKey = Nothing
                        }
                        { author = Nostr.getAuthor shared.nostr shortNote.pubKey
                        , interactions =
                            { zaps = Nothing
                            , articleComments = []
                            , articleCommentComments = Dict.empty
                            , highlights = Nothing
                            , reactions = Nothing
                            , reposts = Nothing
                            , notes = Nothing
                            , bookmarks = Nothing
                            , isBookmarked = False
                            , reaction = Nothing
                            , repost = Nothing
                            }
                        }
                        shortNote

                ( Nothing, Just picturePost ) ->
                    Ui.PicturePost.viewPicturePost
                        { browserEnv = shared.browserEnv
                        , nostr = shared.nostr
                        , interactions = Dict.empty
                        , loginStatus = shared.loginStatus
                        , theme = shared.theme
                        }
                        { author = Nostr.getAuthor shared.nostr picturePost.pubKey
                        , toInteractionsMsg = \_ -> NoOp
                        }
                        picturePost

                _ ->
                    Ui.ContentQuery.viewNoteStatus shared.theme
                        shared.browserEnv.translations
                        shared.nostr
                        (Nostr.articleQueryStatusFrom shared.nostr Nothing model.requestId)

        Article addressComponents _ ->
            let
                queryStatus =
                    Nostr.articleQueryStatusFrom shared.nostr
                        (Nostr.getArticleForAddressComponents shared.nostr addressComponents)
                        model.requestId
            in
            case queryStatus of
                ContentQueryReady article ->
                    Ui.View.viewArticle
                        { articleComments = ArticleComments.init
                        , articleHighlights = model.articleHighlights
                        , articleToInteractionsMsg = \_ _ -> NoOp
                        , bookmarkButtonMsg = \_ _ -> NoOp
                        , bookmarkButtons = Dict.empty
                        , browserEnv = shared.browserEnv
                        , commentsToMsg = \_ -> NoOp
                        , highlightsToMsg = HighlightsSent
                        , deleteButtonMsg = Nothing
                        , nostr = shared.nostr
                        , loginStatus = shared.loginStatus
                        , onLoadMore = Nothing
                        , sharing = Nothing
                        , theme = shared.theme
                        }
                        (Just
                            (LinkPreview.withAudioPlayer
                                { startAudio = StartAudio
                                , meta =
                                    { src = ""
                                    , mimeType = ""
                                    , title = Maybe.withDefault "" article.title
                                    , author = articleAuthorName shared article
                                    , image = Maybe.withDefault "" article.image
                                    , origin = ""
                                    }
                                , currentSrc = Components.AudioPlayer.currentSrc shared.audioPlayer
                                , playing = Components.AudioPlayer.isPlaying shared.audioPlayer
                                , translations = shared.browserEnv.translations
                                }
                                model.loadedContent
                            )
                        )
                        Components.Interactions.init
                        article

                _ ->
                    Ui.ContentQuery.viewStatus shared.theme shared.browserEnv.translations shared.nostr queryStatus

        NonSupportedNip19 parameter ->
            div
                []
                [ text <| "Non-supported NIP-19 parameter: " ++ parameter
                ]

        NonSupportedKind kind ->
            let
                info =
                    informationForKind kind
            in
            div
                []
                [ text <| "Non-supported kind: " ++ info.description
                ]

        DecodingError error ->
            div
                []
                [ text <| "Error decoding NIP-19 parameter " ++ error
                ]


articleAuthorName : Shared.Model -> Article -> String
articleAuthorName shared article =
    case Nostr.getAuthor shared.nostr article.author of
        AuthorProfile profile _ ->
            profileDisplayName profile.pubKey profile

        AuthorPubkey _ ->
            ""
