module Evergreen.V3.Types exposing (..)

import Browser.Navigation
import Dict
import Lamdera
import RemoteData


type alias EstadoParticipante =
    { numero : Int
    , ganador : Maybe Int
    }


type alias Participante =
    Lamdera.SessionId


type alias Sorteo =
    { admin : Lamdera.SessionId
    , participantes : List Participante
    , ganador : Maybe Int
    }


type AppState
    = IndexState
    | ParticipantState
        { sorteoId : Int
        , estado : RemoteData.RemoteData String EstadoParticipante
        }
    | AdminState
        { sorteoId : Int
        , sorteo : RemoteData.RemoteData String Sorteo
        }
    | NotFoundState


type alias FrontendModel =
    { appState : AppState
    , navigationKey : Browser.Navigation.Key
    }


type alias SorteoId =
    Int


type alias BackendModel =
    { sorteos : Dict.Dict SorteoId Sorteo
    }


type FrontendMsg
    = IniciarSorteoClickeado
    | ReiniciarSorteoClieckeado SorteoId
    | Sortear SorteoId
    | Noop


type ToBackend
    = IniciarSorteo
    | JoinParticipante SorteoId
    | ElegirGanador SorteoId
    | ReiniciarSorteo SorteoId
    | GetSorteo SorteoId


type BackendMsg
    = ClientConnected Participante Lamdera.ClientId
    | IniciarSorteoConIdNuevo Lamdera.SessionId Int
    | ElegirGanadorBack SorteoId Int
    | BNoop


type ToFrontend
    = SorteoIniciado SorteoId Sorteo
    | SorteoUpdated SorteoId Sorteo
    | SorteoReiniciado SorteoId EstadoParticipante
    | SorteoJoinResponse SorteoId (RemoteData.RemoteData String EstadoParticipante)
    | GanadorElegido SorteoId Int
    | SorteoFetched SorteoId (Maybe Sorteo)
