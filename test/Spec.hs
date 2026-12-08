module Main (main) where

import qualified Data.Map.Strict as M
import Game.Engine
import Game.Match
import Game.Types
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "targetScore" $ do
    it "is ten points per opponent" $ do
      targetScore 2 `shouldBe` 10
      targetScore 4 `shouldBe` 30

  describe "awardCrashes" $ do
    let (a, b, c, d) = (PlayerId 1, PlayerId 2, PlayerId 3, PlayerId 4)
        zero = M.fromList [(p, 0) | p <- [a, b, c, d]]
    it "gives everyone still alive a point per crash" $
      awardCrashes [a, b, c, d] [a, b] zero
        `shouldBe` M.fromList [(a, 2), (b, 2), (c, 0), (d, 0)]
    it "leaves scores alone when nobody crashed" $
      awardCrashes [a, b] [a, b] zero `shouldBe` zero
    it "gives nothing when everyone left crashes at once" $
      awardCrashes [a, b] [] zero `shouldBe` zero

  describe "matchWinner" $ do
    let (a, b) = (PlayerId 1, PlayerId 2)
    it "has no winner below the target" $
      matchWinner 10 (M.fromList [(a, 9), (b, 0)]) `shouldBe` Nothing
    it "is the leader at the target and two clear" $
      matchWinner 10 (M.fromList [(a, 10), (b, 8)]) `shouldBe` Just a
    it "plays on while the lead is under two" $
      matchWinner 10 (M.fromList [(a, 11), (b, 10)]) `shouldBe` Nothing

  describe "a round" $ do
    let (a, b) = (PlayerId 1, PlayerId 2)
        play w = iterate (\w' -> let (w'', _, _) = stepWorld (tick w') 0 [] w' in w'') w
    it "ends with one player left: going straight, someone hits a wall" $ do
      w0 <- resetWorld 1 0 [a, b] <$> initialWorld
      let rounds = takeWhile ((> 1) . length . alivePlayers) (play w0)
      length rounds `shouldSatisfy` (< 1000)
    it "crashes players who leave" $ do
      w0 <- resetWorld 1 0 [a, b] <$> initialWorld
      alivePlayers (crashPlayers [b] w0) `shouldBe` [a]
    it "paints the cells each player moves through" $ do
      w0 <- resetWorld 1 0 [a, b] <$> initialWorld
      let (_, painted, survivors) = stepWorld 1 0 [] w0
      survivors `shouldBe` [a, b]
      M.size painted `shouldSatisfy` (> 0)
      all (\(p, _) -> p `elem` [a, b]) (M.elems painted) `shouldBe` True
    it "starts each round from different positions" $ do
      w <- initialWorld
      let starts n = map pos (players (resetWorld n 0 [a, b] w))
      map starts [2 .. 5] `shouldSatisfy` any (/= starts 1)
