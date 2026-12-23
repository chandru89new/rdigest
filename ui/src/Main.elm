port module Main exposing (main)

import Browser
import Browser.Dom
import Browser.Navigation as Nav
import Date
import Dict exposing (Dict)
import File exposing (File)
import File.Select
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Http
import Json.Decode as Decode exposing (errorToString)
import Json.Encode as Encode
import String exposing (fromInt)
import Task
import Time
import Url exposing (Url)
import Url.Parser exposing ((</>), parse)



-- MAIN


main : Program () Model Msg
main =
    Browser.application
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        , onUrlRequest = UrlRequested
        , onUrlChange = UrlChanged
        }



-- TYPES
-- MODEL


type alias Model =
    { key : Nav.Key
    , url : Url
    , apiEndpoint : String
    , feeds : RemotePaginatedData String (List Feed)
    , digests : RemotePaginatedData String (List ( Date.Date, Int ))
    , currPage : Page
    , currDigest : RemoteData String Digest
    , digestSearchTerm : String
    , currFeed : RemoteData String Feed
    , feedLinks : RemotePaginatedData String (List FeedLink)
    , today : Maybe Date.Date -- if Nothing, date is not set.
    , adminMode : Bool
    , detailsOpen : Bool
    , hideSeen : Bool
    }


type alias PageParams =
    { limit : Int }



-- MSG


type Msg
    = UrlRequested Browser.UrlRequest
    | UrlChanged Url
    | ShowPrompt String Encode.Value
    | ShowConfirm String Encode.Value
    | ShowAlert String
    | GotFeedsList (Result String ( List Feed, PageParams, Int ))
    | GotDigest (Result String Digest)
    | GetDigests PageParams
    | GotDigests (Result String { digests : List ( Date.Date, Int ), pageParams : PageParams, total : Int })
    | GetFeeds PageParams
    | UpdateDigestSearchTerm String
    | RefreshFeed
    | TriggerFileUpload
    | UploadedOpmlFile File
    | ImportFeeds (Result String String)
    | ImportDone (Result String ())
    | AddFeedResult (Result String ())
    | GotPromptResponse ( String, String )
    | GotConfirmResponse ( String, Encode.Value )
    | GetLinks Int
    | GotLinks (Result String ( List FeedLink, PageParams ))
    | GotFeed (Result String Feed)
    | GetToday
    | GotToday Date.Date
    | ToggleAdminMode Bool
    | ToggleDetails Bool
    | ToggleSeenLinks Bool
    | GotMarkAsSeenResponse (Result String ())
    | NoOp


type alias Feed =
    { id : Int
    , url : String
    , title : Maybe String
    }


type RemoteData e a
    = Loading
    | Error e
    | Loaded a


type RemotePaginatedData e a
    = Loading_ PageParams
    | Error_ e PageParams
    | Loaded_ a PageParams Int -- Loaded_ (data) (pageparams like limit/offset) (total_count as int)


type alias Digest =
    { date : Date.Date
    , links : List LinkItem
    }


type alias LinkItem =
    { link : String
    , title : Maybe String
    , feedId : Int
    , feedTitle : Maybe String
    , feedUrl : String
    , updated : Maybe Date.Date
    , seen : Bool
    }


type Page
    = DashboardPage
    | FeedsPage (Maybe Int)
    | DigestsPage (Maybe String)


type alias FeedLink =
    { url : String
    , title : Maybe String
    , updated : Date.Date
    , seen : Bool
    }



-- INIT


init : () -> Url -> Nav.Key -> ( Model, Cmd Msg )
init () url key =
    let
        initModel =
            { apiEndpoint =
                (if url.protocol == Url.Https then
                    "https://"

                 else
                    "http://"
                )
                    ++ url.host
                    ++ Maybe.withDefault "" (Maybe.map (\p -> ":" ++ fromInt p) url.port_)
                    ++ "/api/v1"
            , key = key
            , url = url
            , digests = Loading_ { limit = 100 }
            , feeds = Loading_ { limit = 1000 }
            , currDigest = Loading
            , currPage = parseUrl url
            , digestSearchTerm = ""
            , feedLinks = Loading_ { limit = 1000 }
            , currFeed = Loading
            , today = Nothing
            , adminMode = False
            , detailsOpen = True
            , hideSeen = True
            }
    in
    ( initModel, Cmd.batch [ Task.perform (\_ -> GetToday) (Task.succeed 1), pageCmdsToRun initModel <| parseUrl url ] )



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NoOp ->
            ( model, Cmd.none )

        GotMarkAsSeenResponse res ->
            case res of
                Err str ->
                    ( model, showAlert str )

                Ok _ ->
                    ( model, Nav.reload )

        ToggleSeenLinks b ->
            ( { model | hideSeen = b }, Cmd.none )

        ToggleDetails b ->
            ( { model | detailsOpen = b }, Cmd.none )

        ToggleAdminMode b ->
            ( { model | adminMode = b }, Cmd.none )

        GetDigests p ->
            ( model, getDigests model p )

        GetToday ->
            ( model, Task.perform GotToday Date.today )

        GotToday d ->
            let
                newModel =
                    { model | today = Just d }
            in
            ( newModel, Cmd.none )

        -- ( newModel, getDigests newModel (getPageParams model.digests) )
        ImportDone res ->
            case res of
                Ok _ ->
                    ( model, showAlert "I'm starting to extract and add the feeds. Might take a while. Wait for a minute or two, then 'Refresh feed' to view your digests." )

                Err e ->
                    ( model, showAlert e )

        GotFeed res ->
            let
                currFeed =
                    case res of
                        Err e ->
                            Error e

                        Ok f ->
                            Loaded f
            in
            ( { model | currFeed = currFeed }, Cmd.none )

        GetLinks int ->
            ( { model | feedLinks = Loading_ (getPageParams model.feedLinks) }, getLinksForFeed model int )

        GotLinks res ->
            case res of
                Err e ->
                    ( { model | feedLinks = Error_ e (getPageParams model.feedLinks) }, Cmd.none )

                Ok ( ls, p ) ->
                    ( { model | feedLinks = Loaded_ ls p 0 }, Cmd.none )

        GotConfirmResponse ( key, value ) ->
            case ( key, value ) of
                ( "deleteFeed", url ) ->
                    let
                        id_ =
                            Decode.decodeValue Decode.string url
                    in
                    case id_ of
                        Ok v ->
                            ( model, deleteFeed model v )

                        Err _ ->
                            ( model, Cmd.none )

                ( "importFeeds", contents ) ->
                    ( model, addFeedsFromOpml model contents )

                ( "markAsSeen", listOfURLs ) ->
                    let
                        decodeResult =
                            Decode.decodeValue (Decode.list Decode.string) listOfURLs
                    in
                    case decodeResult of
                        Err e ->
                            ( model, showAlert ("Could not decode the date:" ++ errorToString e) )

                        Ok ds ->
                            ( model, markAsSeen model ds )

                _ ->
                    ( model, Cmd.none )

        GotPromptResponse ( key, value ) ->
            case key of
                "addFeed" ->
                    ( model, addFeed model value )

                _ ->
                    ( model, Cmd.none )

        AddFeedResult res ->
            case res of
                Ok _ ->
                    ( model, getFeedsList model (getPageParams model.feeds) )

                Err e ->
                    ( model, showAlert e )

        TriggerFileUpload ->
            ( model, triggerFileUpload )

        UploadedOpmlFile file ->
            ( model, File.toString file |> Task.attempt ImportFeeds )

        ImportFeeds opml ->
            case opml of
                Err e ->
                    ( model, showAlert e )

                Ok contents ->
                    ( model
                    , showConfirm
                        ( "Ok. Are you sure you want to import the feeds?"
                        , encodeKeyValue "importFeeds" (Encode.string contents) Nothing
                        )
                    )

        RefreshFeed ->
            ( model, Cmd.batch [ refreshFeed model, showAlert "Started refresh in the background. It may take several minutes. Check the terminal (where you started rdigest) for updates." ] )

        UrlRequested urlRequest ->
            case urlRequest of
                Browser.Internal url ->
                    ( model
                    , Cmd.batch
                        [ Nav.pushUrl model.key (Url.toString url)
                        ]
                    )

                Browser.External href ->
                    ( model, Nav.load href )

        UrlChanged url ->
            let
                page =
                    parseUrl url

                feeds =
                    case page of
                        FeedsPage Nothing ->
                            Loading_ (getPageParams model.feeds)

                        _ ->
                            model.feeds

                digests =
                    case page of
                        DigestsPage _ ->
                            Loading_ (getPageParams model.digests)

                        _ ->
                            model.digests

                newModel =
                    { model | url = url, feeds = feeds, digests = digests, currPage = parseUrl url }
            in
            ( newModel
            , Cmd.batch [ pageCmdsToRun newModel page, scrollTop, unsetDetailsOpenToggle ]
            )

        UpdateDigestSearchTerm str ->
            ( { model | digestSearchTerm = str }, Cmd.none )

        ShowPrompt prompt value ->
            ( model, showPrompt ( prompt, value ) )

        ShowConfirm prompt value ->
            ( model, showConfirm ( prompt, value ) )

        ShowAlert m ->
            ( model, showAlert m )

        GotFeedsList res ->
            case res of
                Err e ->
                    ( { model | feeds = Error_ e (getPageParams model.feeds) }, Cmd.none )

                Ok ( feeds, p, total ) ->
                    ( { model | feeds = Loaded_ feeds p total }, Cmd.none )

        GotDigests res ->
            case res of
                Err e ->
                    ( { model | digests = Error_ e (getPageParams model.digests) }
                    , Cmd.none
                    )

                Ok { digests, pageParams, total } ->
                    let
                        newModel =
                            { model | digests = Loaded_ digests pageParams total }
                    in
                    ( newModel
                    , Cmd.none
                    )

        GotDigest res ->
            ( { model | currDigest = resultToRemoteData res }, Cmd.none )

        GetFeeds pageParams ->
            ( model, getFeedsList model pageParams )



-- SUBS


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch [ getPromptResponse GotPromptResponse, getConfirmResponse GotConfirmResponse ]



-- VIEWS


viewFeedLinks : Model -> Html Msg
viewFeedLinks model =
    let
        feedTitle =
            case model.currFeed of
                Loaded feed ->
                    Maybe.withDefault feed.url feed.title

                _ ->
                    "Loading..."

        feedLinks =
            case model.feedLinks of
                Loaded_ fs _ _ ->
                    fs

                _ ->
                    []
    in
    div [ class "flex flex-col gap-y-6" ]
        [ div [ class "font-semibold" ] [ text feedTitle ]
        , div [] <|
            case model.feedLinks of
                Error_ e _ ->
                    [ text e ]

                Loading_ _ ->
                    [ text "Loading..." ]

                Loaded_ fs _ _ ->
                    let
                        noLinks =
                            List.length fs == 0
                    in
                    [ ul
                        [ class
                            (if noLinks then
                                "hidden"

                             else
                                "list-disc list-outside ml-4 space-y-4"
                            )
                        ]
                        (List.map
                            (\link ->
                                viewLink { link = link.url, title = link.title, updated = Just link.updated, seen = link.seen }
                            )
                            feedLinks
                        )
                    , div
                        [ class
                            ([ if noLinks then
                                ""

                               else
                                "hidden"
                             ]
                                |> String.join " "
                            )
                        ]
                        [ text "No links from this feed yet." ]
                    ]
        ]


viewLinkGroup : Bool -> ( ( String, String ), List LinkItem ) -> Html Msg
viewLinkGroup detailsToggle ( group, links ) =
    details [ class "p-4 border rounded-lg border-slate-200", property "open" (Encode.bool detailsToggle) ]
        [ summary [ class "cursor-pointer font-bold" ]
            [ text <| String.join "" [ Tuple.second group, " (", fromInt (List.length links), ")" ]
            ]
        , ul [ class "mt-3 space-y-4 list-disc list-outside ml-4" ] <| List.map viewLink links
        ]


viewLatestDigest : Model -> String -> RemoteData String Digest -> Html Msg
viewLatestDigest model searchTerm r =
    case r of
        Loading ->
            div [] [ text "Loading..." ]

        Error e ->
            if String.contains "nothing found." (String.toLower e) then
                div [ class "opacity-60" ] [ text "No digests yet. Ensure you have ", a [ href "/feeds" ] [ text "feeds" ], text " and try refreshing?" ]

            else
                div [] [ text e ]

        Loaded digest ->
            let
                digestFiltered =
                    Digest digest.date
                        (List.filter
                            (\item ->
                                if model.hideSeen && item.seen == True then
                                    False

                                else if String.length (String.trim <| String.toLower searchTerm) == 0 then
                                    True

                                else
                                    [ item.link
                                    , item.feedUrl
                                    , Maybe.withDefault item.link item.title
                                    , Maybe.withDefault item.feedUrl item.feedTitle
                                    ]
                                        |> List.map String.toLower
                                        |> List.any (\s -> String.contains (String.toLower searchTerm) s)
                            )
                            digest.links
                        )

                linkURLs =
                    List.filterMap
                        (\linkItem ->
                            if linkItem.seen then
                                Nothing

                            else
                                Just linkItem.link
                        )
                        digestFiltered.links
            in
            div [ class "flex flex-col gap-y-4" ]
                [ div [ class "flex flex-col gap-y-2.5" ] [ viewDigest model digestFiltered ]
                , div [ class "flex items-center justify-center" ]
                    [ button [ class "cursor-pointer", onClick (ShowConfirm "Mark all links in this digest as seen?" (encodeKeyValue "markAsSeen" (Encode.list Encode.string linkURLs) Nothing)) ] [ text "Mark as seen" ]
                    ]
                ]


viewLink : { a | link : String, title : Maybe String, updated : Maybe Date.Date, seen : Bool } -> Html Msg
viewLink { link, title, updated, seen } =
    let
        className =
            if updated == Nothing then
                "hidden"

            else
                ""

        opacityClass =
            if seen then
                "opacity-30"

            else
                ""
    in
    li [ class opacityClass ]
        [ span [ class "flex flex-col gap-y-0.5" ]
            [ a [ href link, target "_blank" ] [ text (Maybe.withDefault link title) ]
            , span [ class "text-xs opacity-70 flex items-center gap-x-2.5" ]
                [ a [ class className, href ("/digests/" ++ Maybe.withDefault "" (Maybe.map Date.toIsoString updated)) ] [ text (Maybe.withDefault "" (Maybe.map toFriendlyDate updated)) ]
                , span [ class className ] [ text "•" ]
                , span [ class "text-xs opacity-70 break-all" ]
                    [ text <| showUrl link
                    ]
                ]
            ]
        ]


viewDigestsList : Model -> Html Msg
viewDigestsList model =
    case model.digests of
        Loading_ _ ->
            div [] [ text "Loading..." ]

        Error_ e _ ->
            div [] [ text e ]

        Loaded_ ls { limit } total ->
            if List.length ls > 0 then
                div [ class "flex flex-col gap-y-3" ] <|
                    (List.indexedMap
                        (\i ( s, c ) ->
                            let
                                tag =
                                    Maybe.andThen
                                        (\today ->
                                            if i > 1 then
                                                Nothing

                                            else if Date.compare s today == EQ then
                                                Just "upcoming"

                                            else
                                                Just "latest"
                                        )
                                        model.today
                            in
                            a
                                [ class "border border-slate-200 rounded-lg p-3 flex justify-between items-center", href (String.join "/" [ "/digests", dateToString s ]) ]
                                [ text <| toFriendlyDate s ++ " (" ++ fromInt c ++ ")"
                                , span
                                    [ class
                                        ([ "text-xs uppercase rounded-md text-black"
                                         , Maybe.withDefault "hidden" tag
                                         ]
                                            |> String.join " "
                                        )
                                    ]
                                    [ text (Maybe.withDefault "" tag) ]
                                ]
                        )
                        ls
                        ++ [ span
                                [ class
                                    (String.join " "
                                        [ "text-blue-600 cursor-pointer"
                                        , if limit >= total then
                                            "hidden"

                                          else
                                            ""
                                        ]
                                    )
                                , onClick (GetDigests { limit = (getPageParams model.digests).limit + 100 })
                                ]
                                [ text "Load more..." ]
                           ]
                    )

            else
                div [ class "opacity-60" ]
                    [ text "No digests yet. Ensure you have "
                    , a [ href "/feeds", class "opacity-100" ] [ text "feeds" ]
                    , text " and then try "
                    , span [ onClick <| RefreshFeed, class "opacity-100 cursor-pointer" ] [ text "refreshing the feeds?" ]
                    ]


viewDigest : Model -> Digest -> Html Msg
viewDigest model { date, links } =
    let
        grouped =
            groupDigestLinksByFeedUrl links
    in
    div [ class "flex flex-col gap-y-4" ]
        [ div [ class "flex flex-col gap-y-3 md:flex-row md:items-center md:justify-between" ]
            [ h3 []
                [ text <| String.join "" [ toFriendlyDate date, " ", "(", fromInt <| List.length links, ")" ] ]
            , div [ class "flex items-center gap-x-3" ]
                [ span
                    [ class "flex items-center gap-x-2 cursor-pointer" ]
                    [ input [ id "seen-toggle", name "seen-toggle", type_ "checkbox", checked model.hideSeen, onCheck ToggleSeenLinks ] [], label [ for "seen-toggle" ] [ text "Hide seen" ] ]
                , span
                    [ class "cursor-pointer text-blue-600", onClick (ToggleDetails (not model.detailsOpen)) ]
                    [ text "Expand/collapse" ]
                ]
            ]
        , input [ class "p-2 text-sm border rounded-md border-slate-200 w-full", placeholder "Search in digest...", onInput UpdateDigestSearchTerm ] []
        , div [ class "grid grid-cols-1 lg:grid-cols-1 gap-4" ] <|
            List.map (viewLinkGroup model.detailsOpen) (List.reverse <| List.sortBy (\( _, ls ) -> List.length ls) <| Dict.toList grouped)
        ]


viewFeedsList : Model -> Html Msg
viewFeedsList model =
    case model.feeds of
        Loading_ _ ->
            div [] [ text "Loading feeds..." ]

        Error_ e _ ->
            div [] [ text e ]

        Loaded_ feeds p total ->
            let
                noFeeds =
                    List.length feeds == 0
            in
            div [ class "flex flex-col gap-y-2" ]
                [ div
                    [ class
                        ("flex gap-x-3 "
                            ++ (if model.adminMode then
                                    ""

                                else
                                    "hidden"
                               )
                        )
                    ]
                    [ button [ onClick (ShowPrompt "Enter feed URL:" (encodeKeyValue "addFeed" (Encode.string "") <| Just (Encode.string ""))), class "" ]
                        [ text "+ Add RSS feed" ]
                    , button [ onClick TriggerFileUpload, class "" ]
                        [ text "+ Import OPML" ]
                    , button [ class "" ]
                        [ a [ href "/export-opml", target "_blank" ] [ text "Export OPML" ] ]
                    ]
                , div
                    [ class
                        (if not model.adminMode then
                            ""

                         else
                            "hidden"
                        )
                    ]
                    [ a [ href "#", class "cursor-pointer", onClick (ToggleAdminMode True) ] [ text "Admin" ]
                    ]
                , div
                    [ class
                        ("opacity-60 mt-6 "
                            ++ (if noFeeds then
                                    "hidden"

                                else
                                    ""
                               )
                        )
                    ]
                    [ text <| String.join "" [ "Total: ", fromInt total, " feeds." ] ]
                , div
                    [ class
                        ("pt-6 flex flex-col gap-y-3 "
                            ++ (if noFeeds then
                                    "hidden"

                                else
                                    ""
                               )
                        )
                    ]
                  <|
                    List.map
                        (\f ->
                            div [ class "border rounded-lg border-slate-200 p-3 flex gap-x-4 items-center items-start justify-between" ]
                                [ a [ href (String.join "/" [ "/feeds", fromInt f.id ]), class "font-semibold" ] [ text (Maybe.withDefault f.url f.title) ]
                                , span [ class "flex items-center gap-x-2" ]
                                    [ span
                                        [ class "hidden cursor-pointer text-xs text-blue-600"
                                        , onClick
                                            (ShowPrompt "Change title to:"
                                                (encodeKeyValue "editTitle" (Encode.string "") <| (Just <| Encode.string <| Maybe.withDefault f.url f.title))
                                            )
                                        ]
                                        [ text "Edit name" ]
                                    , span [ class "hidden" ] [ text "•" ]
                                    , span
                                        [ class
                                            ("cursor-pointer text-xs text-red-500 "
                                                ++ (if model.adminMode then
                                                        ""

                                                    else
                                                        "hidden"
                                                   )
                                            )
                                        , onClick <| ShowConfirm "Sure? This will delete the feed and the links from it. You can't undo it." (encodeKeyValue "deleteFeed" (Encode.string f.url) Nothing)
                                        ]
                                        [ text "Delete" ]
                                    ]
                                ]
                        )
                        feeds
                , div
                    [ class
                        (if List.length feeds == 0 then
                            "opacity-60"

                         else
                            "hidden"
                        )
                    ]
                    [ div [] [ text "You don't have any feeds. Try adding a feed or importing from an OPML file?" ]
                    , div []
                        [ text "Or you can "
                        , span
                            [ class "cursor-pointer text-blue-600 opacity-100"
                            , onClick <|
                                ShowPrompt "Enter feed URL:"
                                    (encodeKeyValue "addFeed" (Encode.string "") (Just <| Encode.string "https://notes.druchan.com/feed.xml"))
                            ]
                            [ text "click here" ]
                        , text " to add a sample feed real quick."
                        ]
                    ]
                , span
                    [ class <|
                        String.join " "
                            [ "text-blue-600 cursor-pointer"
                            , if p.limit >= total then
                                "hidden"

                              else
                                ""
                            ]
                    , onClick <| GetFeeds { limit = p.limit + 100 }
                    ]
                    [ text "Load more..."
                    ]
                ]


view : Model -> Browser.Document Msg
view model =
    let
        title =
            case model.currPage of
                DashboardPage ->
                    "rdigest dashboard"

                FeedsPage _ ->
                    "rdigest feeds"

                DigestsPage _ ->
                    "rdigest digest"
    in
    { title = title
    , body =
        [ div [ id "app", class "flex flex-col gap-y-4 relative max-w-240 m-auto px-4 lg:px-0 pb-4" ]
            [ h1 [ class "sticky top-0 z-[100] py-4 bg-white border-b border-slate-300 flex flex-col gap-y-4" ]
                [ div [ class "flex items-center gap-x-4" ]
                    [ a [ href "/" ] [ text "rdigest — " ]
                    , div [ class "flex gap-x-3" ]
                        [ a [ href "/digests" ] [ text "(digests)" ]
                        , span [] [ text <| "•" ]
                        , a [ href "/feeds" ] [ text "(feeds)" ]
                        , span [] [ text <| "•" ]
                        , span [ onClick RefreshFeed, class "text-green-500 cursor-pointer" ] [ text "(refresh)" ]
                        ]
                    ]
                ]
            , div [ class "app-content" ]
                [ case model.currPage of
                    DashboardPage ->
                        viewLatestDigest model model.digestSearchTerm model.currDigest

                    FeedsPage Nothing ->
                        div [] [ viewFeedsList model ]

                    FeedsPage (Just _) ->
                        div [] [ viewFeedLinks model ]

                    DigestsPage d ->
                        case d of
                            Nothing ->
                                viewDigestsList model

                            Just _ ->
                                viewLatestDigest model model.digestSearchTerm model.currDigest
                ]
            ]
        ]
    }



-- HELPERS


encodeKeyValue : String -> Encode.Value -> Maybe Encode.Value -> Encode.Value
encodeKeyValue key value defaultValue =
    let
        base =
            [ ( "key", Encode.string key ), ( "value", value ) ]
    in
    case defaultValue of
        Nothing ->
            Encode.object base

        Just dv ->
            Encode.object (( "defaultValue", dv ) :: base)


unsetDetailsOpenToggle : Cmd Msg
unsetDetailsOpenToggle =
    Task.perform (\_ -> ToggleDetails True) (Task.succeed 1)


scrollTop : Cmd Msg
scrollTop =
    Task.perform (\_ -> NoOp) (Browser.Dom.setViewport 0 0)


resultToRemoteData : Result e a -> RemoteData e a
resultToRemoteData res =
    case res of
        Err e ->
            Error e

        Ok a ->
            Loaded a


toDateDefault : String -> Date.Date
toDateDefault d =
    case toDate d of
        Just v ->
            v

        Nothing ->
            Date.fromCalendarDate 2020 Time.Jan 1


toDate : String -> Maybe Date.Date
toDate str =
    Result.toMaybe <| Date.fromIsoString str


dateToString : Date.Date -> String
dateToString =
    Date.format "YYYY-MM-dd"


triggerFileUpload : Cmd Msg
triggerFileUpload =
    File.Select.file [] UploadedOpmlFile


encodePageParams : PageParams -> Encode.Value
encodePageParams { limit } =
    Encode.object [ ( "limit", Encode.int limit ) ]


getPageParams : RemotePaginatedData e a -> PageParams
getPageParams r =
    case r of
        Loading_ l ->
            l

        Error_ _ a ->
            a

        Loaded_ _ a _ ->
            a


pageCmdsToRun : Model -> Page -> Cmd Msg
pageCmdsToRun model page =
    let
        resetAdminMode =
            Task.perform (\_ -> ToggleAdminMode False) (Task.succeed 1)
    in
    case page of
        DashboardPage ->
            Task.attempt GotDigest (getLatestDigestTask model)

        FeedsPage Nothing ->
            Cmd.batch [ getFeedsList model { limit = Basics.clamp 100 10000 (getPageParams model.digests).limit }, resetAdminMode ]

        FeedsPage (Just id) ->
            Cmd.batch
                [ getLinksForFeed model id
                , getFeed model id
                , resetAdminMode
                ]

        DigestsPage d ->
            let
                date =
                    Maybe.map toDateDefault d

                mainCmd =
                    case date of
                        Nothing ->
                            getDigests model { limit = Basics.clamp 10 10000 (getPageParams model.digests).limit }

                        Just d_ ->
                            getDigestForDate model d_
            in
            Cmd.batch
                [ mainCmd
                , resetAdminMode
                ]


parseUrl : Url -> Page
parseUrl url =
    case
        parse
            (Url.Parser.oneOf
                [ Url.Parser.map DashboardPage Url.Parser.top
                , Url.Parser.map (FeedsPage Nothing) (Url.Parser.s "feeds")
                , Url.Parser.map (FeedsPage << Just) (Url.Parser.s "feeds" </> Url.Parser.int)
                , Url.Parser.map (DigestsPage Nothing) (Url.Parser.s "digests")
                , Url.Parser.map (\p -> DigestsPage (Just p)) (Url.Parser.s "digests" </> Url.Parser.string)
                ]
            )
            url
    of
        Just p ->
            p

        Nothing ->
            DashboardPage


toFriendlyDate : Date.Date -> String
toFriendlyDate =
    Date.format "MMM dd, YYYY"


groupDigestLinksByFeedUrl : List LinkItem -> Dict ( String, String ) (List LinkItem)
groupDigestLinksByFeedUrl =
    let
        go : Dict ( String, String ) (List LinkItem) -> List LinkItem -> Dict ( String, String ) (List LinkItem)
        go dict links =
            case links of
                [] ->
                    dict

                h :: rest ->
                    go
                        (Dict.update ( h.feedUrl, Maybe.withDefault h.feedUrl h.feedTitle )
                            (\v ->
                                case v of
                                    Nothing ->
                                        Just [ h ]

                                    Just v_ ->
                                        Just <| (v_ ++ [ h ])
                            )
                            dict
                        )
                        rest
    in
    go Dict.empty


showUrl : String -> String
showUrl url =
    let
        parsed =
            Url.fromString url
    in
    case parsed of
        Nothing ->
            url

        Just u ->
            u.host ++ u.path ++ Maybe.withDefault "" (Maybe.map ((++) "?") u.query) ++ Maybe.withDefault "" (Maybe.map ((++) "#") u.fragment)


httpErrorToString : Http.Error -> String
httpErrorToString err =
    case err of
        Http.BadBody str ->
            str

        Http.BadStatus int ->
            case int of
                404 ->
                    "Nothing found."

                _ ->
                    "Error: " ++ fromInt int

        Http.NetworkError ->
            "Network error."

        Http.BadUrl url ->
            "Invalid URL: " ++ url

        _ ->
            "Unknown error."


makePostBody : String -> String -> Maybe Encode.Value -> Encode.Value
makePostBody resource action requestData =
    let
        initial =
            [ ( "resource", Encode.string resource )
            , ( "action", Encode.string action )
            ]
    in
    case requestData of
        Nothing ->
            Encode.object initial

        Just v ->
            Encode.object <| initial ++ [ ( "request", v ) ]



-- DECODERS


digestDateCountDecoder : Decode.Decoder ( Date.Date, Int )
digestDateCountDecoder =
    Decode.map2
        Tuple.pair
        (Decode.map toDateDefault (Decode.index 0 Decode.string))
        (Decode.index 1 Decode.int)


feedLinkDecoder : Decode.Decoder FeedLink
feedLinkDecoder =
    let
        urlDecoder =
            Decode.field "url" Decode.string

        titleDecoder =
            Decode.field "title" (Decode.maybe Decode.string)

        updatedDecoder =
            Decode.field "updated" Decode.string |> Decode.map toDateDefault
    in
    Decode.map4 FeedLink urlDecoder titleDecoder updatedDecoder (Decode.field "seen" Decode.bool)


feedDecoder : Decode.Decoder Feed
feedDecoder =
    let
        id =
            Decode.field "id" Decode.int

        url =
            Decode.field "url" Decode.string

        title =
            Decode.field "title" (Decode.maybe Decode.string)
    in
    Decode.map3 Feed id url title


feedListDecoder : Decode.Decoder (List Feed)
feedListDecoder =
    Decode.list feedDecoder


paramsDecoder : Decode.Decoder { limit : Int }
paramsDecoder =
    let
        limit =
            Decode.field "limit" (Decode.maybe Decode.int)
                |> Decode.andThen
                    (\v ->
                        case v of
                            Nothing ->
                                Decode.succeed 10

                            Just a ->
                                Decode.succeed a
                    )

        -- offset : Decode.Decoder Int
        -- offset =
        --     Decode.field "offset" (Decode.maybe Decode.int)
        --         |> Decode.andThen
        --             (\v ->
        --                 case v of
        --                     Nothing ->
        --                         Decode.succeed 0
        --                     Just a ->
        --                         Decode.succeed a
        --             )
    in
    Decode.map (\l -> { limit = l }) limit


digestDecoder : Decode.Decoder Digest
digestDecoder =
    let
        date =
            Decode.field "date" Decode.string
                |> Decode.map
                    (\d ->
                        case toDate d of
                            Just v ->
                                v

                            Nothing ->
                                Date.fromCalendarDate 2020 Time.Jan 1
                    )

        links =
            Decode.field "links" (Decode.list linkDecoder)

        linkDecoder =
            Decode.map6 (\l t fId fTitle fUrl seen -> { link = l, title = t, feedId = fId, feedTitle = fTitle, feedUrl = fUrl, updated = Nothing, seen = seen })
                (Decode.field "link" Decode.string)
                (Decode.field "title" (Decode.maybe Decode.string))
                (Decode.field "feed_id" Decode.int)
                (Decode.field "feed_title" (Decode.maybe Decode.string))
                (Decode.field "feed_url" Decode.string)
                (Decode.field "seen" Decode.bool)
    in
    Decode.map2 (\d ls -> { date = d, links = ls }) date links



-- API CALLS


markAsSeen : Model -> List String -> Cmd Msg
markAsSeen model listOfURLs =
    Http.post
        { url = model.apiEndpoint
        , body = Http.jsonBody (makePostBody "links" "seen" (Just <| Encode.list Encode.string listOfURLs))
        , expect = Http.expectWhatever (Result.mapError httpErrorToString >> GotMarkAsSeenResponse)
        }


addFeedsFromOpml : Model -> Encode.Value -> Cmd Msg
addFeedsFromOpml model contents =
    Http.post
        { url = model.apiEndpoint
        , body = Http.jsonBody (makePostBody "feeds" "import" (Just contents))
        , expect = Http.expectWhatever (ImportDone << Result.mapError httpErrorToString)
        }


getFeed : Model -> Int -> Cmd Msg
getFeed model feedId =
    Http.post
        { url = model.apiEndpoint
        , body =
            Http.jsonBody
                (makePostBody "feeds"
                    "get"
                    (Encode.object
                        [ ( "id", Encode.int feedId )
                        ]
                        |> Just
                    )
                )
        , expect =
            Http.expectJson
                (\res -> GotFeed (Result.mapError httpErrorToString res))
                (Decode.map3
                    Feed
                    (Decode.field "id" Decode.int)
                    (Decode.field "url" Decode.string)
                    (Decode.field "title" <| Decode.maybe Decode.string)
                )
        }


getLinksForFeed : Model -> Int -> Cmd Msg
getLinksForFeed model feedId =
    Http.post
        { url = model.apiEndpoint
        , body =
            Http.jsonBody
                (makePostBody "links"
                    "list"
                    (Encode.object
                        [ ( "limit", Encode.int 1000 )
                        , ( "feed_id", Encode.int feedId )
                        ]
                        |> Just
                    )
                )
        , expect =
            Http.expectJson
                (\res -> GotLinks (Result.mapError httpErrorToString res))
                (Decode.map2
                    (\a b -> ( a, b ))
                    (Decode.field "links" (Decode.list feedLinkDecoder))
                    (Decode.field "params" paramsDecoder)
                )
        }


deleteFeed : Model -> String -> Cmd Msg
deleteFeed model feedUrl =
    Http.post
        { url = model.apiEndpoint
        , body = Http.jsonBody (makePostBody "feeds" "remove" (Encode.string feedUrl |> Just))
        , expect =
            Http.expectStringResponse
                (\res ->
                    case res of
                        Err e ->
                            ShowAlert e

                        Ok _ ->
                            GetFeeds (getPageParams model.feeds)
                )
                (handleRawHttpResponse (Decode.succeed ()))
        }


handleRawHttpResponse : Decode.Decoder a -> Http.Response String -> Result String a
handleRawHttpResponse decoder response =
    let
        errBodyDecoder =
            Decode.map2 (\a b -> ( a, b )) (Decode.at [ "error", "type" ] Decode.string) (Decode.at [ "error", "message" ] Decode.string)
    in
    case response of
        Http.GoodStatus_ _ body ->
            let
                b =
                    if String.trim body == "" then
                        "{}"

                    else
                        body
            in
            case Decode.decodeString decoder b of
                Ok v ->
                    Ok v

                Err e ->
                    Err (Decode.errorToString e)

        Http.BadStatus_ metadata body ->
            if metadata.statusCode >= 400 && metadata.statusCode < 500 then
                case Decode.decodeString errBodyDecoder body of
                    Ok ( type_, msg_ ) ->
                        Err <| ([ type_, msg_ ] |> String.join ": ")

                    Err _ ->
                        Err ([ "I got an error status for that:", fromInt metadata.statusCode, metadata.statusText ] |> String.join " ")

            else
                Err ([ "I got an error status for that:", fromInt metadata.statusCode, metadata.statusText ] |> String.join " ")

        Http.BadUrl_ string ->
            Err ([ "I think the requested URI is invalid or malformed.", "We tried to call:", string ] |> String.join " ")

        Http.NetworkError_ ->
            Err "Uh oh, there was some network issue. Try again?"

        Http.Timeout_ ->
            Err "The server has taken too long to process this."


addFeed : Model -> String -> Cmd Msg
addFeed model url =
    Http.post
        { url = model.apiEndpoint
        , body = Http.jsonBody (makePostBody "feeds" "add" (Encode.object [ ( "urls", Encode.list Encode.string [ url ] ) ] |> Just))
        , expect = Http.expectStringResponse AddFeedResult (handleRawHttpResponse (Decode.succeed ()))
        }


refreshFeed : Model -> Cmd Msg
refreshFeed model =
    Http.post
        { url = model.apiEndpoint
        , body = Http.jsonBody (makePostBody "feeds" "refresh" Nothing)
        , expect = Http.expectWhatever (\_ -> NoOp)
        }


getFeedsList : Model -> PageParams -> Cmd Msg
getFeedsList model p =
    Http.post
        { url = model.apiEndpoint
        , body = Http.jsonBody (makePostBody "feeds" "list" <| Just (encodePageParams p))
        , expect =
            Http.expectJson
                (\res ->
                    case res of
                        Err e ->
                            GotFeedsList (Err <| httpErrorToString e)

                        Ok f ->
                            GotFeedsList (Ok f)
                )
                (Decode.map3
                    (\a b c -> ( a, b, c ))
                    (Decode.field "feeds" feedListDecoder)
                    (Decode.succeed p)
                    (Decode.field "total" Decode.int)
                )
        }


getDigestForDate : Model -> Date.Date -> Cmd Msg
getDigestForDate model date =
    Task.attempt GotDigest (getDigestTask model date)


getDigests : Model -> PageParams -> Cmd Msg
getDigests model pageParams =
    Task.attempt GotDigests (getDigestsTask model pageParams)


getDigestTask : Model -> Date.Date -> Task.Task String Digest
getDigestTask model date =
    Http.task
        { method = "post"
        , headers = []
        , url = model.apiEndpoint
        , body = Http.jsonBody (makePostBody "digests" "get" (Just <| Encode.string (dateToString date)))
        , timeout = Nothing
        , resolver =
            Http.stringResolver
                (handleRawHttpResponse digestDecoder)
        }


getLatestDigestTask : Model -> Task.Task String Digest
getLatestDigestTask model =
    let
        latestDate =
            Task.map2
                (\today { digests } ->
                    let
                        latestDigestDate =
                            Maybe.withDefault today <|
                                Maybe.map Tuple.first <|
                                    List.head <|
                                        List.filter (\( d, _ ) -> Date.compare d today == LT) digests
                    in
                    latestDigestDate
                )
                Date.today
                (getDigestsTask model { limit = 10 })
    in
    Task.andThen (getDigestTask model) latestDate


getDigestsTask : Model -> PageParams -> Task.Task String { digests : List ( Date.Date, Int ), pageParams : PageParams, total : Int }
getDigestsTask model pageParams =
    Http.task
        { method = "post"
        , headers = []
        , url = model.apiEndpoint
        , body = Http.jsonBody (makePostBody "digests" "list" (Just (encodePageParams pageParams)))
        , timeout = Nothing
        , resolver =
            Http.stringResolver
                (\res ->
                    case res of
                        Http.GoodStatus_ _ body ->
                            let
                                decoder =
                                    Decode.map2 (\digests total -> { digests = digests, pageParams = pageParams, total = total })
                                        (Decode.field "digests" <|
                                            Decode.list digestDateCountDecoder
                                        )
                                        (Decode.field "total" Decode.int)
                            in
                            case Decode.decodeString decoder body of
                                Ok d ->
                                    Ok d

                                Err e ->
                                    Err (errorToString e)

                        _ ->
                            Err "Error getting digests."
                )
        }



-- PORTS


port showAlert : String -> Cmd msg


port showPrompt : ( String, Encode.Value ) -> Cmd msg


port showConfirm : ( String, Encode.Value ) -> Cmd msg


port getPromptResponse : (( String, String ) -> msg) -> Sub msg


port getConfirmResponse : (( String, Encode.Value ) -> msg) -> Sub msg


port toggleDetails : () -> Cmd msg



-- TEST
