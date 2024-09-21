module Backend exposing (Model, app)

import Dict
import Lamdera exposing (ClientId, SessionId, sendToFrontend)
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


updateFromFrontend : SessionId -> ClientId -> ToBackend -> Model -> ( Model, Cmd BackendMsg )
updateFromFrontend sessionId clientId msg model =
    case msg of
        IniciarSorteo ->
            let
                nuevoSorteo =
                    { admin = sessionId
                    , participantes = Set.empty
                    }
            in
            ( { model
                | sorteos =
                    model.sorteos
                        |> Dict.insert 1
                            nuevoSorteo
              }
            , sendToFrontend clientId (SorteoIniciado 1 nuevoSorteo)
            )

        JoinParticipante sorteoId ->
            case model.sorteos |> Dict.get sorteoId of
                Just sorteo ->
                    let
                        nuevoSorteo =
                            { sorteo
                                | participantes = sorteo.participantes |> Set.insert sessionId
                            }
                    in
                    ( { model
                        | sorteos =
                            model.sorteos |> Dict.insert sorteoId nuevoSorteo
                      }
                    , sendToFrontend sorteo.admin (SorteoUpdated sorteoId nuevoSorteo)
                    )

                Nothing ->
                    ( model, Cmd.none )

        ElegirGanador sorteoId ->
            case model.sorteos |> Dict.get sorteoId of
                Just sorteo ->
                    ( model
                    , case Set.toList sorteo.participantes of
                        ganador :: _ ->
                            sendToFrontend ganador (GanadorElegido sorteoId)

                        _ ->
                            Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        GetSorteo sorteoId ->
            let
                sorteoActual =
                    Dict.get sorteoId model.sorteos
            in
            ( model, sendToFrontend clientId (SorteoFetched sorteoId sorteoActual) )


subscriptions model =
    Sub.batch
        []
