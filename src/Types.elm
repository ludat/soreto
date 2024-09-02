module Types exposing (..)

import Browser.Navigation
import Lamdera exposing (ClientId, SessionId)


type alias FrontendModel =
    { messages : List ChatMsg
    , messageFieldContent : String
    , appState : AppState
    , navigationKey : Browser.Navigation.Key
    }


type AppState
    = IndexState
    | ParticipantState { currentSorteo : Int }
    | AdminState { currentSorteo : Int }
    | NotFoundState


type alias BackendModel =
    { messages : List ChatMsg }


type FrontendMsg
    = MessageFieldChanged String
    | MessageSubmitted
    | IniciarSorteoClickeado
    | Noop


type ToBackend
    = MsgSubmitted String
    | IniciarSorteo


type BackendMsg
    = ClientConnected SessionId ClientId
    | ClientDisconnected SessionId ClientId
    | BNoop


type ToFrontend
    = HistoryReceived (List ChatMsg)
    | MessageReceived ChatMsg
    | SorteoIniciado Int


type ChatMsg
    = Joined ClientId
    | Left ClientId
    | Message ClientId String
