{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Room.Runtime where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel)
import Control.Concurrent.STM
import Control.Monad (forM_, unless, void, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.UUID as UUID
import Game.Engine
import Game.Match
import Game.Types
import Servant.API
import Unsafe.Coerce (unsafeCoerce)

-- Phases & events

{- | A room waits for everyone to be ready, then plays a match: rounds of
countdown, play and a pause on the final board, until someone wins.
Phases that end carry the tick they end at.
-}
data Phase = Waiting | Countdown Time | Playing | BetweenRounds Time | Finished Time deriving (Show, Eq)

phaseName :: Phase -> Text
phaseName = \case
  Waiting -> "Waiting"
  Countdown _ -> "Countdown"
  Playing -> "Playing"
  BetweenRounds _ -> "BetweenRounds"
  Finished _ -> "Finished"

phaseEndsAt :: Phase -> Maybe Time
phaseEndsAt = \case
  Countdown t -> Just t
  BetweenRounds t -> Just t
  Finished t -> Just t
  _ -> Nothing

data RoomEvent
  = PlayerJoined PlayerId Text Int
  | PlayerLeft PlayerId
  | ReadyChanged PlayerId Bool
  | PhaseChanged Phase
  | RoundStart Int
  | RoundOver Int [PlayerId]
  | ScoreUpdate [(PlayerId, Int)]
  | MatchOver PlayerId
  deriving (Show)

-- Timings, in ticks at 60Hz

ticksPerSecond, countdownTicks, betweenRoundsTicks, matchOverTicks, emptyRoomTicks, shortHandedTicks :: Time
ticksPerSecond = 60
countdownTicks = 3 * ticksPerSecond

-- | Long enough to see how the round ended.
betweenRoundsTicks = 3 * ticksPerSecond

matchOverTicks = 6 * ticksPerSecond

-- | An empty room is closed after this long.
emptyRoomTicks = 30 * ticksPerSecond

{- | A match with fewer than two players connected ends after this long, which
leaves time to reconnect.
-}
shortHandedTicks = 5 * ticksPerSecond

maxPlayersPerRoom :: Int
maxPlayersPerRoom = length (startPositions 1 1)

-- Client and runtime

-- | A connected player. The slot (0-7) picks their colour.
data Client = Client {cPid :: !PlayerId, cName :: !Text, cSlot :: !Int, cOut :: TBQueue BL, cConnAlive :: TVar Bool}

type BL = LBS.ByteString

-- RoomGame holds game state and plumbing

data RoomGame = RoomGame
  { rgId :: RoomId
  , rgName :: Text
  , rgWorld :: TVar World
  , rgPhase :: TVar Phase
  , rgRound :: TVar Int
  , rgRoundStart :: TVar Time
  , rgScore :: TVar (M.Map PlayerId Int)
  -- ^ The match's players and their points.
  , rgTarget :: TVar Int
  , rgWinner :: TVar (Maybe PlayerId)
  , rgTurns :: TVar (M.Map PlayerId Turn)
  -- ^ Each player's latest input.
  , rgClients :: TVar (M.Map PlayerId Client)
  , rgReady :: TVar (M.Map PlayerId Bool)
  , rgEvents :: TChan RoomEvent
  , rgEmptySince :: TVar (Maybe Time)
  , rgShortSince :: TVar (Maybe Time)
  , rgTickThr :: Async ()
  }

newtype RoomId = RoomId UUID.UUID deriving (Eq, Ord, Show)

instance A.ToJSON RoomId where toJSON (RoomId u) = A.toJSON (UUID.toText u)

instance A.FromJSON RoomId where parseJSON = A.withText "RoomId" $ \t -> maybe (fail "bad room id") (pure . RoomId) (UUID.fromText t)

instance FromHttpApiData RoomId where
  parseUrlPiece t =
    maybe (Left "bad room id") (Right . RoomId) (UUID.fromText t)

instance ToHttpApiData RoomId where
  toUrlPiece (RoomId u) = UUID.toText u

newtype JoinToken = JoinToken UUID.UUID deriving (Eq, Ord, Show)

instance A.ToJSON JoinToken where toJSON (JoinToken u) = A.toJSON (UUID.toText u)

instance A.FromJSON JoinToken where parseJSON = A.withText "JoinToken" $ \t -> maybe (fail "bad join token") (pure . JoinToken) (UUID.fromText t)

instance FromHttpApiData JoinToken where
  parseUrlPiece t =
    maybe (Left "bad token") (Right . JoinToken) (UUID.fromText t)

instance ToHttpApiData JoinToken where
  toUrlPiece (JoinToken u) = UUID.toText u

data LobbyEvent
  = LobbyRoomUpsert {leRoom :: RoomId, leName :: Text, lePlayers :: Int, lePhase :: Phase}
  | LobbyRoomRemoved {leRoom :: RoomId}

data LobbyState = LobbyState
  { lsRooms :: TVar (M.Map RoomId RoomGame)
  , lsTokens :: TVar (M.Map JoinToken (RoomId, PlayerId, Text))
  , lsLobbyEvents :: TChan LobbyEvent
  }

-- Event channels are broadcast channels: only the copies each stream takes
-- with dupTChan are read, so nothing piles up in the original.
newLobbyState :: IO LobbyState
newLobbyState = atomically $ LobbyState <$> newTVar M.empty <*> newTVar M.empty <*> newBroadcastTChan

startRoomGame :: RoomId -> Text -> IO RoomGame
startRoomGame rid name = do
  w <- initialWorld
  atomically $ do
    rgWorld <- newTVar w
    rgPhase <- newTVar Waiting
    rgRound <- newTVar 0
    rgRoundStart <- newTVar 0
    rgScore <- newTVar M.empty
    rgTarget <- newTVar 0
    rgWinner <- newTVar Nothing
    rgTurns <- newTVar M.empty
    rgClients <- newTVar M.empty
    rgReady <- newTVar M.empty
    rgEvents <- newBroadcastTChan
    rgEmptySince <- newTVar Nothing
    rgShortSince <- newTVar Nothing
    pure RoomGame{rgId = rid, rgName = name, rgWorld, rgPhase, rgRound, rgRoundStart, rgScore, rgTarget, rgWinner, rgTurns, rgClients, rgReady, rgEvents, rgEmptySince, rgShortSince, rgTickThr = unsafeCoerce ()}

{- | Run the room's clock. @onEmpty@ runs once the room has been empty for
'emptyRoomTicks', and the clock stops.
-}
launchTick :: LobbyState -> RoomGame -> Int -> IO () -> IO RoomGame
launchTick st rg hz onEmpty = do
  thr <- async (tickLoop st rg hz onEmpty)
  pure rg{rgTickThr = thr}

stopRoom :: RoomGame -> IO ()
stopRoom RoomGame{..} = cancel rgTickThr

lobbyUpsert :: LobbyState -> RoomGame -> STM ()
lobbyUpsert st RoomGame{..} = do
  cs <- readTVar rgClients
  ph <- readTVar rgPhase
  writeTChan (lsLobbyEvents st) (LobbyRoomUpsert rgId rgName (M.size cs) ph)

-- Attach/detach clients: EMIT EVENTS

-- | Register a connection, giving the player the lowest free colour slot.
addClient :: LobbyState -> RoomGame -> PlayerId -> Text -> TBQueue BL -> TVar Bool -> STM Client
addClient st rg@RoomGame{..} p name out connAlive = do
  cs <- readTVar rgClients
  let taken = [cSlot other | other <- M.elems cs, cPid other /= p]
      slot = length (takeWhile (`elem` taken) [0 ..])
      c = Client p name slot out connAlive
  modifyTVar' rgClients (M.insert p c)
  modifyTVar' rgReady (M.insert p False)
  writeTChan rgEvents (PlayerJoined p name slot)
  lobbyUpsert st rg
  pure c

{- | Unregister a connection, unless the player has already reconnected on
another one.
-}
removeClient :: LobbyState -> RoomGame -> Client -> STM ()
removeClient st rg@RoomGame{..} c = do
  cs <- readTVar rgClients
  when (fmap cConnAlive (M.lookup (cPid c) cs) == Just (cConnAlive c)) $ do
    modifyTVar' rgClients (M.delete (cPid c))
    modifyTVar' rgReady (M.delete (cPid c))
    writeTChan rgEvents (PlayerLeft (cPid c))
    lobbyUpsert st rg

-- Utility

clientsSnapshot :: RoomGame -> STM [Client]
clientsSnapshot RoomGame{..} = M.elems <$> readTVar rgClients

readyCount :: RoomGame -> STM (Int, Int) -- (ready, totalConnected)
readyCount RoomGame{..} = do
  cs <- readTVar rgClients
  rmap <- readTVar rgReady
  let total = M.size cs
      ready = length [() | (pid, True) <- M.toList rmap, M.member pid cs]
  pure (ready, total)

-- | A match starts once at least two players are in and all of them are ready.
canStart :: RoomGame -> STM Bool
canStart rg = do
  (r, t) <- readyCount rg
  pure (t >= 2 && r == t)

-- | Start a match with everyone in the room.
startMatch :: LobbyState -> RoomGame -> STM ()
startMatch st rg@RoomGame{..} = do
  cs <- readTVar rgClients
  w <- readTVar rgWorld
  let ps = M.keys cs
      start = tick w + countdownTicks
      scores = M.fromList [(p, 0) | p <- ps]
  writeTVar rgScore scores
  writeTVar rgTarget (targetScore (length ps))
  writeTVar rgWinner Nothing
  writeTVar rgShortSince Nothing
  writeTVar rgRound 1
  writeTVar rgTurns M.empty
  writeTVar rgWorld (resetWorld 1 start ps w)
  writeTVar rgPhase (Countdown start)
  writeTChan rgEvents (ScoreUpdate (M.toList scores))
  writeTChan rgEvents (RoundStart 1)
  writeTChan rgEvents (PhaseChanged (Countdown start))
  lobbyUpsert st rg

setPhase :: LobbyState -> RoomGame -> Phase -> STM ()
setPhase st rg ph = do
  writeTVar (rgPhase rg) ph
  writeTChan (rgEvents rg) (PhaseChanged ph)
  lobbyUpsert st rg

{- | What changed on the board this tick: whether it was cleared, then the
cells painted.
-}
data TrailUpdate = TrailUpdate {tuClear :: Bool, tuAdded :: Trail}

noTrailUpdate :: TrailUpdate
noTrailUpdate = TrailUpdate False M.empty

-- Tick loop with simple phase machine
tickLoop :: LobbyState -> RoomGame -> Int -> IO () -> IO ()
tickLoop st rg@RoomGame{..} hz onEmpty = go
 where
  us = 1000000 `div` hz
  go = do
    -- advance a wall-clock-ish tick every loop so phases with deadlines elapse
    now <- atomically $ stateTVar rgWorld (\w -> (tick w + 1, w{tick = tick w + 1}))
    closing <- atomically $ do
      cs <- readTVar rgClients
      since <- readTVar rgEmptySince
      if M.null cs
        then do
          when (since == Nothing) $ writeTVar rgEmptySince (Just now)
          pure (now - fromMaybe now since >= emptyRoomTicks)
        else writeTVar rgEmptySince Nothing >> pure False
    if closing
      then onEmpty
      else do
        update <- atomically (step now)
        broadcastState rg update
        threadDelay us
        go

  step :: Time -> STM TrailUpdate
  step now = do
    ph <- readTVar rgPhase
    abandoned <- if inMatch ph then endIfShortHanded now else pure False
    if abandoned
      then pure noTrailUpdate
      else case ph of
        Waiting -> pure noTrailUpdate
        Finished endT -> do
          when (now >= endT) $ do
            -- Back to the room: everyone readies up for the next match.
            cs <- readTVar rgClients
            writeTVar rgReady (M.map (const False) cs)
            forM_ (M.keys cs) $ \p -> writeTChan rgEvents (ReadyChanged p False)
            setPhase st rg Waiting
          pure noTrailUpdate
        Countdown endT -> do
          when (now >= endT) $ do
            writeTVar rgRoundStart now
            setPhase st rg Playing
          pure noTrailUpdate
        Playing -> playTick now
        BetweenRounds endT ->
          if now < endT
            then pure noTrailUpdate
            else do
              rn <- stateTVar rgRound (\n -> (n + 1, n + 1))
              ps <- participants
              let start = now + countdownTicks
              modifyTVar' rgWorld (resetWorld rn start ps)
              writeTVar rgTurns M.empty
              writeTChan rgEvents (RoundStart rn)
              setPhase st rg (Countdown start)
              pure (TrailUpdate True M.empty)

  inMatch = \case
    Waiting -> False
    Finished _ -> False
    _ -> True

  -- The match's players who are still connected.
  participants = do
    sc <- readTVar rgScore
    cs <- readTVar rgClients
    pure (M.keys (M.intersection sc cs))

  -- With fewer than two players left for a while, the one left (if any)
  -- wins.
  endIfShortHanded now = do
    ps <- participants
    if length ps >= 2
      then writeTVar rgShortSince Nothing >> pure False
      else do
        since <- readTVar rgShortSince
        case since of
          Nothing -> writeTVar rgShortSince (Just now) >> pure False
          Just t
            | now - t < shortHandedTicks -> pure False
            | otherwise -> do
                writeTVar rgShortSince Nothing
                case ps of
                  [p] -> finishMatch now p
                  _ -> setPhase st rg Waiting
                pure True

  finishMatch now p = do
    writeTVar rgWinner (Just p)
    writeTChan rgEvents (MatchOver p)
    setPhase st rg (Finished (now + matchOverTicks))

  playTick now = do
    w0 <- readTVar rgWorld
    startAt <- readTVar rgRoundStart
    cs <- readTVar rgClients
    turns <- readTVar rgTurns
    let graceTicks = 10 -- ticks at the start of a round with no collisions
        aliveBefore = alivePlayers w0
        -- Players who left mid-round crash.
        gone = [p | p <- aliveBefore, not (M.member p cs)]
        (w1, painted, survivors) =
          stepWorld now (startAt + graceTicks) (M.toList turns) (crashPlayers gone w0)
    writeTVar rgWorld w1
    sc <- readTVar rgScore
    let sc' = awardCrashes aliveBefore survivors sc
    when (sc' /= sc) $ do
      writeTVar rgScore sc'
      writeTChan rgEvents (ScoreUpdate (M.toList sc'))
    when (length survivors <= 1) $ do
      rn <- readTVar rgRound
      writeTChan rgEvents (RoundOver rn survivors)
      target <- readTVar rgTarget
      case matchWinner target sc' of
        Just p -> finishMatch now p
        Nothing -> setPhase st rg (BetweenRounds (now + betweenRoundsTicks))
    pure (TrailUpdate False painted)

-- | Record a player's latest input; it holds until they send another.
setTurn :: RoomGame -> PlayerId -> Turn -> STM ()
setTurn RoomGame{..} p t = modifyTVar' rgTurns (M.insert p t)

-- Broadcast current state to all WS clients. The board goes out whole only
-- when a player connects (see 'worldObj'); each tick sends just what changed.
broadcastState :: RoomGame -> TrailUpdate -> IO ()
broadcastState rg@RoomGame{..} TrailUpdate{..} = do
  payload <- atomically $ do
    w <- readTVar rgWorld
    sc <- readTVar rgScore
    ph <- readTVar rgPhase
    rn <- readTVar rgRound
    target <- readTVar rgTarget
    winner <- readTVar rgWinner
    rmap <- readTVar rgReady
    cls <- clientsSnapshot rg
    pure $
      A.encode
        [ A.String "state"
        , A.toJSON (tick w)
        , A.object
            [ "players" .= players w
            , "clear" .= tuClear
            , "trailsAdd" .= trailCells tuAdded
            , "score" .= [[A.toJSON (unPid p), A.toJSON s] | (p, s) <- M.toList sc]
            , "target" .= target
            , "winner" .= fmap unPid winner
            , "phase" .= phaseName ph
            , "secondsLeft" .= fmap (\t -> max 0 ((t - tick w + ticksPerSecond - 1) `div` ticksPerSecond)) (phaseEndsAt ph)
            , "round" .= rn
            , "clients" .= map (clientObj rmap) cls
            ]
        ]
  cs <- readTVarIO rgClients
  atomically $ forM_ (M.elems cs) $ \c -> do
    -- Drop the update for a client that has fallen behind, rather than block
    -- the room. It catches up from the full board when it reconnects.
    full <- isFullTBQueue (cOut c)
    unless full $ void (writeTBQueue (cOut c) payload)

clientObj :: M.Map PlayerId Bool -> Client -> A.Value
clientObj rmap c =
  A.object
    [ "pid" .= unPid (cPid c)
    , "name" .= cName c
    , "slot" .= cSlot c
    , "ready" .= M.findWithDefault False (cPid c) rmap
    ]

trailCells :: Trail -> [A.Value]
trailCells t = [A.toJSON [x, y, unPid p] | ((x, y), (p, _)) <- M.toList t]

-- | The whole world, board included, for a player who has just connected.
worldObj :: World -> A.Value
worldObj w =
  A.object
    [ "tick" .= tick w
    , "width" .= width w
    , "height" .= height w
    , "speed" .= speed w
    , "turnRate" .= turnRate w
    , "headRadiusPx" .= headRadiusPx w
    , "tailRadiusPx" .= tailRadiusPx w
    , "players" .= players w
    , "trails" .= trailCells (trails w)
    ]
