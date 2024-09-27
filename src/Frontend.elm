module Frontend exposing (Model, app)

import Browser.Dom as Dom
import Browser.Navigation exposing (pushUrl)
import Html exposing (Html, button, div, h2, img, p, pre, text)
import Html.Attributes as SvgA exposing (src, style, width)
import Html.Events exposing (keyCode, on, onClick)
import Json.Decode as D
import Lamdera exposing (sendToBackend)
import QRCode
import RemoteData exposing (RemoteData(..))
import Set
import Task
import Types exposing (..)
import Url exposing (Url)
import Url.Parser as Parser exposing ((</>), Parser)


{-| Lamdera applications define 'app' instead of 'main'.

Lamdera.frontend is the same as Browser.application with the
additional update function; updateFromBackend.

-}
app =
    Lamdera.frontend
        { init = init
        , update = update
        , updateFromBackend = updateFromBackend
        , view =
            \model ->
                { title = "Lamdera bonsai - Soreto"
                , body = [ view model, pre [] [ text <| Debug.toString model ] ]
                }
        , subscriptions = \m -> Sub.none
        , onUrlChange = \_ -> Noop
        , onUrlRequest = \_ -> Noop
        }


type alias Model =
    FrontendModel


type Route
    = IndexRoute
    | AdminRoute Int
    | ParticipanteRoute Int
    | NotFound


urlParser : Parser (Route -> a) a
urlParser =
    Parser.oneOf
        [ Parser.top |> Parser.map IndexRoute
        , Parser.map AdminRoute (Parser.int </> Parser.s "admin")
        , Parser.map ParticipanteRoute (Parser.int </> Parser.s "participante")
        ]


parseUrl : Url -> Route
parseUrl url =
    case Parser.parse urlParser url of
        Just route ->
            route

        Nothing ->
            NotFound


init : Url -> Browser.Navigation.Key -> ( Model, Cmd FrontendMsg )
init url key =
    let
        currentRoute =
            parseUrl url

        ( appState, cmd ) =
            case currentRoute of
                IndexRoute ->
                    ( IndexState, Cmd.none )

                AdminRoute sorteoId ->
                    ( AdminState
                        { sorteoId = sorteoId
                        , sorteo = Loading
                        }
                    , sendToBackend (GetSorteo sorteoId)
                    )

                ParticipanteRoute sorteoId ->
                    ( ParticipantState
                        { sorteoId = sorteoId
                        , esGanador = Nothing
                        }
                    , sendToBackend (JoinParticipante sorteoId)
                    )

                NotFound ->
                    ( NotFoundState, Cmd.none )
    in
    ( { appState = appState
      , navigationKey = key
      }
    , cmd
    )


{-| This is the normal frontend update function. It handles all messages that can occur on the frontend.
-}
update : FrontendMsg -> Model -> ( Model, Cmd FrontendMsg )
update msg model =
    case msg of
        -- Empty msg that does no operations
        Noop ->
            ( model, Cmd.none )

        IniciarSorteoClickeado ->
            ( model, Lamdera.sendToBackend IniciarSorteo )

        Sortear sorteoId ->
            ( model, Lamdera.sendToBackend (ElegirGanador sorteoId) )


{-| This is the added update function. It handles all messages that can arrive from the backend.
-}
updateFromBackend : ToFrontend -> Model -> ( Model, Cmd FrontendMsg )
updateFromBackend msg model =
    case msg of
        SorteoIniciado sorteoId sorteo ->
            ( { model
                | appState =
                    AdminState
                        { sorteoId = sorteoId
                        , sorteo = Success sorteo
                        }
              }
            , pushUrl model.navigationKey ("/" ++ String.fromInt sorteoId ++ "/admin")
            )

        SorteoUpdated sorteoId sorteo ->
            ( { model
                | appState =
                    case model.appState of
                        AdminState adminState ->
                            AdminState
                                { adminState
                                    | sorteo = Success sorteo
                                }

                        _ ->
                            model.appState
              }
            , Cmd.none
            )

        GanadorElegido sorteoId ->
            ( { model
                | appState =
                    case model.appState of
                        ParticipantState participantState ->
                            ParticipantState
                                { participantState
                                    | esGanador = Just True
                                }

                        _ ->
                            model.appState
              }
            , Cmd.none
            )

        SorteoFetched sorteoId maybeSorteo ->
            ( { model
                | appState =
                    case model.appState of
                        AdminState adminState ->
                            AdminState
                                { adminState
                                    | sorteo =
                                        case maybeSorteo of
                                            Just sorteo ->
                                                Success sorteo

                                            Nothing ->
                                                Failure "No existe el sorteo"
                                }

                        _ ->
                            model.appState
              }
            , Cmd.none
            )


view : Model -> Html FrontendMsg
view model =
    case model.appState of
        IndexState ->
            div (style "padding" "10px" :: fontStyles)
                [ button [ onClick IniciarSorteoClickeado ] [ text "Iniciar sorteo" ]
                ]

        ParticipantState participantState ->
            div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                [ p []
                    [ text "Estas en el sorteo: "
                    , text <| String.fromInt participantState.sorteoId
                    ]
                , div [ style "position" "relative" ]
                    [ img [ src "/public/ticket.png" ] []
                    , p
                        [ style "position" "absolute"
                        , style "top" "50%"
                        , style "left" "50%"
                        , style "transform" "translate(-50%, -50%)"
                        , style "font-size" "5rem"
                        , style "color" "#4C4C4C"
                        , style "font-weight" "bold"
                        , style "margin" "20px 0 0"
                        ]
                        [ text "42" ]
                    ]
                , case participantState.esGanador of
                    Just True ->
                        p [] [ text "Ganaste wachin :)" ]

                    Just False ->
                        p [] [ text "Perdiste wachin :(" ]

                    Nothing ->
                        text ""
                ]

        AdminState adminState ->
            div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                [ case adminState.sorteo of
                    Success sorteo ->
                        div []
                            [ h2 []
                                [ text
                                    ("Hay "
                                        ++ (sorteo.participantes
                                                |> Set.size
                                                |> String.fromInt
                                           )
                                        ++ " participantes"
                                    )
                                ]
                            , qrView adminState.sorteoId
                            , button (buttonStyles ++ [ onClick (Sortear adminState.sorteoId) ]) [ text "Sortear" ]
                            ]

                    Loading ->
                        text "Cargando sorteo..."

                    Failure error ->
                        text error

                    NotAsked ->
                        text "Me morí xP"
                ]

        NotFoundState ->
            div (style "padding" "10px" :: fontStyles)
                [ p [] [ text "404 xd" ]
                ]


qrView : SorteoId -> Html msg
qrView sorteoId =
    QRCode.fromString ("http://localhost:8000/" ++ String.fromInt sorteoId ++ "/participante")
        |> Result.map
            (QRCode.toSvg
                [ SvgA.width 500
                , SvgA.height 500
                ]
            )
        |> Result.withDefault
            (Html.text "Error al generar el código QR")


fontStyles : List (Html.Attribute msg)
fontStyles =
    [ style "font-family" "Helvetica", style "font-size" "14px", style "line-height" "1.5" ]


centeredContainerStyles : List (Html.Attribute msg)
centeredContainerStyles =
    [ style "padding" "10px", style "margin" "0 auto", style "max-width" "800px" ]


centeredContentStyles : List (Html.Attribute msg)
centeredContentStyles =
    [ style "display" "flex"
    , style "justify-content" "center"
    , style "text-align" "center"
    , style "align-items" "center"
    , style "flex-direction" "column"
    ]


buttonStyles : List (Html.Attribute msg)
buttonStyles =
    [ style "display" "block"
    , style "border-radius" "16px"
    , style "width" "100%"
    , style "max-width" "150px"
    , style "margin" "0 auto"
    , style "padding" "8px 16px"
    ]


scrollChatToBottom : Cmd FrontendMsg
scrollChatToBottom =
    Dom.getViewportOf "message-box"
        |> Task.andThen (\info -> Dom.setViewportOf "message-box" 0 info.scene.height)
        |> Task.attempt (\_ -> Noop)


onEnter : FrontendMsg -> Html.Attribute FrontendMsg
onEnter msg =
    let
        isEnter code =
            if code == 13 then
                D.succeed msg

            else
                D.fail "not ENTER"
    in
    on "keydown" (keyCode |> D.andThen isEnter)
