module Types exposing (..)

import Browser.Navigation
import Dict exposing (Dict)
import Lamdera exposing (ClientId, SessionId)
import Set exposing (Set)


type alias FrontendModel =
    { messages : List ChatMsg
    , messageFieldContent : String
    , appState : AppState
    , navigationKey : Browser.Navigation.Key
    }


type AppState
    = IndexState
    | ParticipantState { sorteoId : Int }
    | AdminState { sorteoId : Int, sorteo : Maybe Sorteo }
    | NotFoundState


type alias BackendModel =
    { sorteos : Dict SorteoId Sorteo
    }


type alias Sorteo =
    { admin : SessionId
    , participantes : Set SessionId
    }


type FrontendMsg
    = IniciarSorteoClickeado
    | Noop


type ToBackend
    = IniciarSorteo
    | JoinParticipante SorteoId


type BackendMsg
    = ClientConnected SessionId ClientId
    | BNoop


type alias SorteoId =
    Int


type ToFrontend
    = HistoryReceived (List ChatMsg)
    | MessageReceived ChatMsg
    | SorteoIniciado SorteoId Sorteo
    | SorteoUpdated SorteoId Sorteo


type ChatMsg
    = Joined ClientId
    | Left ClientId
    | Message ClientId String
