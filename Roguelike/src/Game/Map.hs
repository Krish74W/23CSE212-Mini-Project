module Game.Map 
  ( generateMap
  , emptyGameState
  ) where

import Game.Types
import System.Random
import qualified Data.Map as M

generateMap :: Int -> Int -> StdGen -> (GameMap, Position, StdGen)
generateMap width height gen =
    let positions = [ (x, y) | x <- [0..width-1], y <- [0..height-1] ]
        (tiles, gen') = foldr genTile ([], gen) positions
        
        genTile pos (acc, g) =
            let (r, g') = randomR (0 :: Int, 100) g
                isWall = r > 85
                tile = if isEdge pos width height || isWall then Wall else Floor
            in ((pos, tile) : acc, g')
            
        isEdge (x,y) w h = x == 0 || y == 0 || x == w - 1 || y == h - 1
        
        m = M.fromList tiles
        
        -- find a floor tile for player
        playerPos = head [p | (p, t) <- M.toList m, t == Floor]
        
    in (m, playerPos, gen')

emptyGameState :: Int -> Int -> StdGen -> GameState
emptyGameState w h gen =
    let (m, pPos, g') = generateMap w h gen
        pl = Entity 0 Player pPos 20 20 5
        -- Generate monsters
        (monstersList, _) = generateMonsters g' 5 m
    in GameState m pl monstersList w h 1 []

generateMonsters :: StdGen -> Int -> GameMap -> ([Entity], StdGen)
generateMonsters gen count m =
    let floors = [ p | (p, t) <- M.toList m, t == Floor ]
        (indices, gen') = generateNRandoms count (0, length floors - 1) gen
        monsterPositions = map (floors !!) indices
        monstersList = zipWith (\eid pos -> Entity eid Monster pos 10 10 2) [1..count] monsterPositions
    in (monstersList, gen')

generateNRandoms :: Int -> (Int, Int) -> StdGen -> ([Int], StdGen)
generateNRandoms 0 _ g = ([], g)
generateNRandoms n bounds g = 
    let (v, g') = randomR bounds g
        (vs, g'') = generateNRandoms (n-1) bounds g'
    in (v:vs, g'')
