module Evergreen.V1.Types exposing (..)

import Browser.Navigation
import Dict
import Lamdera
import RemoteData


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
        , numero : RemoteData.RemoteData String Int
        , ganador : Maybe Int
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
    | SorteoReiniciado SorteoId
    | SorteoJoinedResponse SorteoId (RemoteData.RemoteData String Int)
    | GanadorElegido SorteoId Int
    | SorteoFetched SorteoId (Maybe Sorteo)
