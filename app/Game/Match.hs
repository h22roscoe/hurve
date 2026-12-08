{- | Scoring for a match of rounds, as in Achtung, die Kurve!: each crash is a
point for everyone still alive, and the first to the target with a lead of
two wins.
-}
module Game.Match (
  targetScore,
  awardCrashes,
  matchWinner,
) where

import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import Game.Types (PlayerId)

-- | Ten points for each opponent.
targetScore :: Int -> Int
targetScore players = 10 * max 1 (players - 1)

{- | Everyone alive after a tick scores a point for each player who crashed
during it.
-}
awardCrashes :: [PlayerId] -> [PlayerId] -> M.Map PlayerId Int -> M.Map PlayerId Int
awardCrashes aliveBefore aliveAfter scores
  | crashed <= 0 = scores
  | otherwise = foldr (\p -> M.insertWith (+) p crashed) scores aliveAfter
 where
  crashed = length aliveBefore - length aliveAfter

-- | The leader wins once they reach the target at least two points clear.
matchWinner :: Int -> M.Map PlayerId Int -> Maybe PlayerId
matchWinner target scores =
  case sortOn (Down . snd) (M.toList scores) of
    (p, top) : rest
      | top >= target
      , all (\(_, s) -> top - s >= 2) rest ->
          Just p
    _ -> Nothing
