module Backend exposing (Model, app)

import Dict
import Lamdera exposing (ClientId, SessionId, sendToFrontend)
import List.Extra as List
import Random
import RemoteData exposing (RemoteData(..))
import Set
import Types exposing (..)


app =
    Lamdera.backend
        { init = init
        , update = update
        , subscriptions = subscriptions
        , updateFromFrontend = updateFromFrontend
        }


type alias Model =
    BackendModel


init : ( Model, Cmd BackendMsg )
init =
    ( { sorteos = Dict.empty
      }
    , Cmd.none
    )


update : BackendMsg -> Model -> ( Model, Cmd BackendMsg )
update msg model =
    case msg of
        -- A new client has joined! Send them history, and let everyone know
        ClientConnected sessionId clientId ->
            ( model
            , Cmd.none
            )

        BNoop ->
            ( model, Cmd.none )

        IniciarSorteoConIdNuevo adminSessionId nuevoSorteoId ->
            let
                nuevoSorteo =
                    { admin = adminSessionId
                    , participantes = []
                    , ganador = Nothing
                    }
            in
            ( { model
                | sorteos =
                    model.sorteos
                        |> Dict.insert nuevoSorteoId
                            nuevoSorteo
              }
            , sendToFrontend adminSessionId (SorteoIniciado nuevoSorteoId nuevoSorteo)
            )

        ElegirGanadorBack sorteoId numeroGanador ->
            case model.sorteos |> Dict.get sorteoId of
                Just sorteo ->
                    ( { model | sorteos = model.sorteos |> Dict.insert sorteoId { sorteo | ganador = Just numeroGanador } }
                    , case sorteo.participantes of
                        ganador :: perdedores ->
                            Cmd.batch
                                [ sendToFrontend sorteo.admin (GanadorElegido sorteoId numeroGanador)
                                , sendToFrontend ganador (GanadorElegido sorteoId numeroGanador)
                                , perdedores
                                    |> List.map (\perdedorSessionId -> sendToFrontend perdedorSessionId <| GanadorElegido sorteoId numeroGanador)
                                    |> Cmd.batch
                                ]

                        _ ->
                            Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )


updateFromFrontend : SessionId -> ClientId -> ToBackend -> Model -> ( Model, Cmd BackendMsg )
updateFromFrontend sessionId clientId msg model =
    case msg of
        IniciarSorteo ->
            ( model
            , Random.generate
                (\numeroRandom ->
                    IniciarSorteoConIdNuevo sessionId numeroRandom
                )
                (Random.int 0 Random.maxInt)
            )

        JoinParticipante sorteoId ->
            case model.sorteos |> Dict.get sorteoId of
                Just sorteo ->
                    case List.elemIndex sessionId sorteo.participantes of
                        Just posicionAnterior ->
                            ( model
                            , sendToFrontend sessionId (SorteoJoinResponse sorteoId <| Success { numero = posicionAnterior + 1, ganador = sorteo.ganador })
                            )

                        Nothing ->
                            let
                                numero =
                                    List.length sorteo.participantes + 1

                                nuevoSorteo =
                                    { sorteo
                                        | participantes = sorteo.participantes |> List.append [ sessionId ]
                                    }
                            in
                            ( { model
                                | sorteos =
                                    model.sorteos |> Dict.insert sorteoId nuevoSorteo
                              }
                            , Cmd.batch
                                [ sendToFrontend sorteo.admin (SorteoUpdated sorteoId nuevoSorteo)
                                , sendToFrontend sessionId (SorteoJoinResponse sorteoId <| Success { numero = numero, ganador = sorteo.ganador })
                                ]
                            )

                Nothing ->
                    ( model, sendToFrontend sessionId (SorteoJoinResponse sorteoId <| RemoteData.Failure "El sorteo no existe") )

        ElegirGanador sorteoId ->
            case model.sorteos |> Dict.get sorteoId of
                Just sorteo ->
                    ( model
                    , Random.generate
                        (\numeroRandom ->
                            ElegirGanadorBack sorteoId numeroRandom
                        )
                        (Random.int 1 (List.length sorteo.participantes))
                    )

                Nothing ->
                    ( model, Cmd.none )

        GetSorteo sorteoId ->
            let
                sorteoActual =
                    Dict.get sorteoId model.sorteos
            in
            ( model, sendToFrontend clientId (SorteoFetched sorteoId sorteoActual) )

        ReiniciarSorteo sorteoId ->
            case model.sorteos |> Dict.get sorteoId of
                Just sorteo ->
                    let
                        nuevoSorteo =
                            { sorteo | ganador = Nothing }
                    in
                    ( { model | sorteos = model.sorteos |> Dict.insert sorteoId nuevoSorteo }
                    , Cmd.batch
                        [ sendToFrontend sorteo.admin <| SorteoUpdated sorteoId nuevoSorteo
                        , sorteo.participantes
                            |> List.indexedMap (\numero participante -> sendToFrontend participante <| SorteoReiniciado sorteoId { numero = numero + 1, ganador = Nothing })
                            |> Cmd.batch
                        ]
                    )

                Nothing ->
                    ( model, Cmd.none )


subscriptions model =
    Sub.batch
        []
