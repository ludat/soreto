module Types exposing (..)

import Browser.Navigation
import Dict exposing (Dict)
import Lamdera exposing (ClientId, SessionId)
import RemoteData exposing (RemoteData)
import Set exposing (Set)


type alias FrontendModel =
    { appState : AppState
    , navigationKey : Browser.Navigation.Key
    }


type AppState
    = IndexState
    | ParticipantState { sorteoId : Int, numero : RemoteData String Int, ganador : Maybe Int }
    | AdminState { sorteoId : Int, sorteo : RemoteData String Sorteo }
    | NotFoundState


type alias BackendModel =
    { sorteos : Dict SorteoId Sorteo
    }


type alias Sorteo =
    { admin : SessionId
    , participantes : List Participante
    , ganador : Maybe Int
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
    = ClientConnected Participante ClientId
    | IniciarSorteoConIdNuevo SessionId Int
    | ElegirGanadorBack SorteoId Int
    | BNoop


type alias SorteoId =
    Int


type alias Participante =
    SessionId


type ToFrontend
    = SorteoIniciado SorteoId Sorteo
    | SorteoUpdated SorteoId Sorteo
    | SorteoReiniciado SorteoId
    | SorteoJoinedResponse SorteoId (RemoteData String Int)
    | GanadorElegido SorteoId Int
    | SorteoFetched SorteoId (Maybe Sorteo)
