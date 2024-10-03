module Frontend exposing (Model, app)

import Browser.Dom as Dom
import Browser.Navigation exposing (pushUrl)
import Env
import Html exposing (Html, button, div, h2, img, node, p, pre, text)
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

                --, body = [ view model, pre [] [ text <| Debug.toString model ] ]
                , body =
                    node "style"
                        []
                        [ text """
                             html, body {
                                 height: 100%;
                             }

                             @keyframes sway  {
                                 0% { transform: rotate(5deg); }
                                 50% { transform: rotate(-4deg); }
                                 100% { transform: rotate(5deg); }
                             }
                         """ ]
                        :: [ view model ]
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
                        , estado = Loading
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

        ReiniciarSorteoClieckeado sorteoId ->
            ( model, Lamdera.sendToBackend (ReiniciarSorteo sorteoId) )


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

        GanadorElegido sorteoId numeroGanador ->
            ( { model
                | appState =
                    case model.appState of
                        ParticipantState participantState ->
                            ParticipantState
                                { participantState
                                    | estado = RemoteData.map (\estado -> { estado | ganador = Just numeroGanador }) participantState.estado
                                }

                        IndexState ->
                            IndexState

                        AdminState adminState ->
                            AdminState
                                { adminState
                                    | sorteo =
                                        adminState.sorteo |> RemoteData.map (\sorteo -> { sorteo | ganador = Just numeroGanador })
                                }

                        NotFoundState ->
                            NotFoundState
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

        SorteoJoinResponse sorteoId remoteNumero ->
            ( { model
                | appState =
                    case model.appState of
                        ParticipantState participantState ->
                            ParticipantState
                                { participantState
                                    | estado = remoteNumero
                                }

                        _ ->
                            model.appState
              }
            , Cmd.none
            )

        SorteoReiniciado sorteoId estadoParticipante ->
            ( { model
                | appState =
                    case model.appState of
                        ParticipantState participantState ->
                            ParticipantState
                                { participantState
                                    | estado = Success estadoParticipante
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
            div backgroundStyles
                [ div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                    [ img
                        [ src "/regalo.png"
                        , style "width" "100%"
                        , style "max-width" "280px"
                        , style "margin" "8rem 0 5rem"
                        , style "animation" "sway 2.4s infinite"
                        , style "animation-timing-function" "ease-in-out"
                        ]
                        []
                    , button (buttonStyles ++ [ onClick IniciarSorteoClickeado ]) [ p [ style "color" "indigo", style "margin" "0" ] [ text "Iniciar sorteo" ] ]
                    ]
                ]

        ParticipantState participantState ->
            div backgroundStyles
                [ case participantState.estado of
                    Loading ->
                        div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                            [ p [] [ text "Cargando..." ]
                            ]

                    NotAsked ->
                        div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                            [ p [] [ text "Cargando..." ]
                            ]

                    Failure e ->
                        p [] [ text <| "algo fallo: " ++ e ]

                    Success estadoParticipante ->
                        case estadoParticipante.ganador of
                            Just numeroGanador ->
                                if estadoParticipante.numero == numeroGanador then
                                    div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                                        [ p [ style "font-size" "32px" ] [ text "🥳" ]
                                        , p
                                            [ style "font-size" "32px"
                                            , style "font-weight" "bold"
                                            ]
                                            [ p [ style "color" "firebrick" ] [ text "¡Ganaste!" ] ]
                                        , img
                                            [ src "/trofeo.webp"
                                            , style "width" "100%"
                                            , style "max-width" "300px"
                                            ]
                                            []
                                        , img
                                            [ src "/confetti.gif"
                                            , style "height" "100%"
                                            , style "min-width" "100%"
                                            , style "position" "absolute"
                                            , style "top" "0"
                                            , style "left" "0"
                                            ]
                                            []
                                        ]

                                else
                                    div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                                        [ p
                                            [ style "font-size" "32px"
                                            , style "line-height" "1.1"
                                            , style "margin" "6rem 0 1rem"
                                            , style "font-weight" "bold"
                                            , style "max-width" "18rem"
                                            ]
                                            [ text "¡Más suerte para la próxima!" ]
                                        , img
                                            [ src "/llorando.gif"
                                            , style "width" "100%"
                                            , style "max-width" "300px"
                                            , style "filter" "hue-rotate(50deg)"
                                            ]
                                            []
                                        ]

                            Nothing ->
                                div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                                    [ p [ style "font-size" "32px", style "margin" "3rem 0 1rem" ] [ text "🎉" ]
                                    , p
                                        [ style "font-size" "32px"
                                        , style "margin" "1rem 0 3rem"
                                        , style "line-height" "1.1"
                                        , style "font-weight" "bold"
                                        ]
                                        [ text "¡Ya estás participando!" ]
                                    , div
                                        [ style "position" "relative"
                                        , style "animation" "sway 2.4s infinite"
                                        , style "animation-timing-function" "ease-in-out"
                                        ]
                                        [ img
                                            [ src "/ticket.png"
                                            , style "filter" "drop-shadow(2px 4px 6px #c4c4c4)"
                                            ]
                                            []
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
                                            [ text <| String.fromInt <| estadoParticipante.numero
                                            ]
                                        ]
                                    ]
                ]

        AdminState adminState ->
            div backgroundStyles
                [ div (centeredContainerStyles ++ centeredContentStyles ++ fontStyles)
                    [ case adminState.sorteo of
                        Success sorteo ->
                            case sorteo.ganador of
                                Nothing ->
                                    div []
                                        [ h2 [ style "margin-bottom" "0" ]
                                            [ p [ style "margin" "5rem 0 1rem" ]
                                                [ text
                                                    ("Hay "
                                                        ++ (sorteo.participantes
                                                                |> List.length
                                                                |> String.fromInt
                                                           )
                                                        ++ " participantes"
                                                    )
                                                ]
                                            ]
                                        , qrView adminState.sorteoId
                                        , button
                                            (buttonStyles ++ [ onClick (Sortear adminState.sorteoId) ])
                                            [ p [ style "color" "indigo", style "margin" "0" ] [ text "Sortear" ] ]
                                        ]

                                Just ganador ->
                                    div [ style "margin-top" "6rem" ]
                                        [ p [ style "font-size" "32px" ] [ text "El ganador es..." ]
                                        , div [ style "position" "relative", style "z-index" "1" ]
                                            [ img
                                                [ src "/trofeo.webp"
                                                , style "width" "100%"
                                                , style "max-width" "300px"
                                                , style "margin-bottom" "4rem"
                                                ]
                                                []
                                            , p
                                                [ style "position" "absolute"
                                                , style "margin" "0"
                                                , style "top" "160px"
                                                , style "left" "50%"
                                                , style "transform" "translate(-50%, -50%)"
                                                , style "font-size" "3rem"
                                                , style "font-weight" "bold"
                                                ]
                                                [ text <| String.fromInt ganador ]
                                            , button
                                                (buttonStyles ++ [ onClick (ReiniciarSorteoClieckeado adminState.sorteoId) ])
                                                [ p [ style "color" "indigo", style "margin" "0" ] [ text "Reiniciar sorteo" ] ]
                                            ]
                                        , img
                                            [ src "/confetti.gif"
                                            , style "position" "absolute"
                                            , style "top" "0"
                                            , style "left" "0"
                                            , style "width" "45%"
                                            ]
                                            []
                                        , img
                                            [ src "/confetti.gif"
                                            , style "position" "absolute"
                                            , style "top" "0"
                                            , style "right" "0"
                                            , style "width" "45%"
                                            ]
                                            []
                                        ]

                        Loading ->
                            text "Cargando sorteo..."

                        Failure error ->
                            text error

                        NotAsked ->
                            text "Me morí xP"
                    ]
                ]

        NotFoundState ->
            div backgroundStyles
                [ div (style "padding" "10px" :: fontStyles)
                    [ p [] [ text "404 xD" ]
                    ]
                ]


qrView : SorteoId -> Html msg
qrView sorteoId =
    QRCode.fromString (Env.host ++ String.fromInt sorteoId ++ "/participante")
        |> Result.map
            (QRCode.toSvg
                [ SvgA.width 500
                , style "width" "100%"
                , style "stroke" "indigo"
                , style "margin" "0 0 2rem"
                ]
            )
        |> Result.withDefault
            (Html.text "Error al generar el código QR")


fontStyles : List (Html.Attribute msg)
fontStyles =
    [ style "font-family" "Helvetica"
    , style "font-size" "18px"
    , style "line-height" "1.5"
    , style "color" "indigo"
    ]


backgroundStyles : List (Html.Attribute msg)
backgroundStyles =
    [ style "background-color" "ivory"
    , style "background" "linear-gradient(135deg, rgb(150 208 139) 0%, rgb(255, 255, 240) 35%, rgb(195, 173, 227) 100%)"
    , style "height" "100%"
    ]


centeredContainerStyles : List (Html.Attribute msg)
centeredContainerStyles =
    [ style "padding" "24px"
    , style "margin" "0 auto"
    , style "max-width" "800px"
    ]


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
    , style "border-radius" "24px"
    , style "width" "100%"
    , style "max-width" "250px"
    , style "margin" "0 auto 24px"
    , style "padding" "14px 20px"
    , style "border-color" "transparent"
    , style "background-color" "rgb(156 226 141)"
    , style "font-weight" "bold"
    , style "font-size" "16px"
    , style "text-transform" "uppercase"
    , style "letter-spacing" "1.1px"
    , style "cursor" "pointer"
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
