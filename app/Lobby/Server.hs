{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Lobby.Server where

import Control.Concurrent.STM
import Control.Monad (forM, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.UUID.V4 (nextRandom)
import Data.Unique (hashUnique, newUnique)
import Game.Types
import Lobby.API
import Network.Wai.Application.Static (StaticSettings, defaultWebAppSettings, ssIndices, ssRedirectToIndex)
import Network.Wai.Middleware.Cors (simpleCors)
import Room.Runtime
import Servant
import WaiAppStatic.Types (unsafeToPiece)

lobbyApi :: Proxy LobbyAPI
lobbyApi = Proxy

staticSettings :: StaticSettings
staticSettings =
  (defaultWebAppSettings "static")
    { ssIndices = [unsafeToPiece "index.html"]
    , ssRedirectToIndex = False
    }

server :: LobbyState -> Server LobbyAPI
server st = createRoomH st :<|> listRoomsH st :<|> joinRoomH st :<|> readyH st :<|> deleteH st :<|> serveDirectoryWith staticSettings

mkApp :: LobbyState -> Application
mkApp st = simpleCors $ serve lobbyApi (server st)

createRoomH :: LobbyState -> CreateRoomReq -> Handler CreateRoomRes
createRoomH st@LobbyState{..} CreateRoomReq{name = requested} = do
  rid <- RoomId <$> liftIO nextRandom
  let trimmed = T.take 40 (T.strip requested)
      roomName = if T.null trimmed then "Room" else trimmed
  rg0 <- liftIO (startRoomGame rid roomName)
  rg <- liftIO (launchTick st rg0 60 (closeRoom st rid))
  liftIO . atomically $ do
    modifyTVar' lsRooms (M.insert rid rg)
    writeTChan lsLobbyEvents (LobbyRoomUpsert rid roomName 0 Waiting)
  pure CreateRoomRes{roomId = rid, wsUrl = "/ws/" <> toUrlPiece rid}

-- | Forget a room and its join tokens. Its clock has already stopped.
closeRoom :: LobbyState -> RoomId -> IO ()
closeRoom LobbyState{..} rid = atomically $ do
  modifyTVar' lsRooms (M.delete rid)
  modifyTVar' lsTokens (M.filter (\(r, _, _) -> r /= rid))
  writeTChan lsLobbyEvents (LobbyRoomRemoved rid)

listRoomsH :: LobbyState -> Handler [RoomMeta]
listRoomsH LobbyState{..} = do
  rms <- liftIO $ readTVarIO lsRooms
  liftIO $ forM (M.toList rms) $ \(rid, rg) -> atomically $ do
    clients <- readTVar (rgClients rg)
    ph <- readTVar (rgPhase rg)
    let names = map cName (M.elems clients)
    pure
      RoomMeta
        { roomId = rid
        , name = rgName rg
        , maxPlayers = maxPlayersPerRoom
        , isPrivate = False
        , status = phaseName ph
        , players = names
        }

joinRoomH :: LobbyState -> RoomId -> JoinReq -> Handler JoinRes
joinRoomH LobbyState{..} rid JoinReq{..} = do
  rms <- liftIO $ readTVarIO lsRooms
  case M.lookup rid rms of
    Nothing -> throwError err404
    Just rg -> do
      n <- liftIO $ M.size <$> readTVarIO (rgClients rg)
      when (n >= maxPlayersPerRoom) $ throwError err409{errBody = "room is full"}
      tok <- JoinToken <$> liftIO nextRandom
      pid <- hashUnique <$> liftIO newUnique
      let trimmed = T.take 20 (T.strip displayName)
          nm = if T.null trimmed then "Guest" else trimmed
      liftIO . atomically $ modifyTVar' lsTokens (M.insert tok (rid, PlayerId pid, nm))
      pure JoinRes{token = tok, pid = pid, wsUrl = "/ws/" <> toUrlPiece rid <> "/" <> toUrlPiece tok}

readyH :: LobbyState -> RoomId -> ReadyReq -> Handler NoContent
readyH st@LobbyState{..} rid ReadyReq{..} = do
  rms <- liftIO $ readTVarIO lsRooms
  case M.lookup rid rms of
    Nothing -> throwError err404
    Just rg -> do
      mt <- liftIO . atomically $ do
        m <- readTVar lsTokens
        pure (M.lookup token m)
      case mt of
        Just (rid', pid, _nm) | rid' == rid -> do
          liftIO . atomically $ do
            cs <- readTVar (rgClients rg)
            when (M.member pid cs) $ do
              modifyTVar' (rgReady rg) (M.insert pid ready)
              writeTChan (rgEvents rg) (ReadyChanged pid ready)
              go <- canStart rg
              ph <- readTVar (rgPhase rg)
              when (go && ph == Waiting) $ startMatch st rg
          pure NoContent
        _ -> throwError err403

deleteH :: LobbyState -> RoomId -> Handler NoContent
deleteH st@LobbyState{..} rid = do
  mrt <- liftIO $ M.lookup rid <$> readTVarIO lsRooms
  case mrt of
    Nothing -> pure NoContent
    Just rg -> liftIO (stopRoom rg >> closeRoom st rid) >> pure NoContent
