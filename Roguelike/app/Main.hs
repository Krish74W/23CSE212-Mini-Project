module Main where

import Game.Types
import Game.Map
import Game.Logic
import System.Random
import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import qualified Data.Map as M

tileSize :: Float
tileSize = 20.0

windowWidth :: Float
windowWidth = 80 * tileSize

windowHeight :: Float
windowHeight = 20 * tileSize

main :: IO ()
main = do
    gen <- getStdGen
    let gs = emptyGameState 80 20 gen
    
    let window = InWindow "Haskell Roguelike" (round windowWidth, round windowHeight) (100, 100)
        bgColor = black
        fps = 30
    
    play window bgColor fps gs drawWorld handleEvent stepWorld

-- Rendering
drawWorld :: GameState -> Picture
drawWorld gs = 
    let w = fromIntegral $ mapWidth gs
        h = fromIntegral $ mapHeight gs
        m = gameMap gs
        p = player gs
        ms = monsters gs
        
        -- Center offset so (0,0) map is top-left
        offX = - (windowWidth / 2) + (tileSize / 2)
        offY =   (windowHeight / 2) - (tileSize / 2)
        
        toScreen :: Position -> (Float, Float)
        toScreen (x, y) = (offX + fromIntegral x * tileSize, offY - fromIntegral y * tileSize)
        
        drawCell :: Position -> Picture
        drawCell pos = 
            let (sx, sy) = toScreen pos
                rect = Polygon [(-ts2, -ts2), (ts2, -ts2), (ts2, ts2), (-ts2, ts2)]
                ts2 = tileSize / 2
                
                content = 
                    if position p == pos 
                    then color green $ Circle (tileSize * 0.4)
                    else case filter (\mon -> position mon == pos) ms of
                            (_:_) -> color red $ Circle (tileSize * 0.4)
                            [] -> case M.lookup pos m of
                                    Just Wall -> color (greyN 0.3) rect
                                    Just Floor -> color (greyN 0.1) rect
                                    Nothing -> blank
            in translate sx sy content
            
        cells = [ drawCell (x,y) | x <- [0 .. mapWidth gs - 1], y <- [0 .. mapHeight gs - 1] ]
        
        statsText = translate (- (windowWidth / 2) + 10) (- (windowHeight / 2) + 10) 
                  $ scale 0.15 0.15 
                  $ color white 
                  $ Text $ "HP: " ++ show (hp p) ++ " / " ++ show (maxHp p) ++ " (W/A/S/D to move)"
                  
        messagesText = take 3 $ messages gs
        msgsPictures = zipWith (\idx msg -> 
            translate (- (windowWidth / 2) + 10) (- (windowHeight / 2) + 35 + fromIntegral idx * 20) 
            $ scale 0.12 0.12 $ color yellow $ Text msg
            ) [0..] (reverse messagesText)
            
        gameOverPic = if hp p <= 0 
                      then translate (-200) 0 $ scale 0.4 0.4 $ color red $ Text "GAME OVER!"
                      else blank
        
    in pictures $ cells ++ [statsText] ++ msgsPictures ++ [gameOverPic]

-- Input Handling
handleEvent :: Event -> GameState -> GameState
handleEvent (EventKey (Char 'w') Down _ _) gs = stepIfAlive (Move 0 (-1)) gs
handleEvent (EventKey (Char 's') Down _ _) gs = stepIfAlive (Move 0 1) gs
handleEvent (EventKey (Char 'a') Down _ _) gs = stepIfAlive (Move (-1) 0) gs
handleEvent (EventKey (Char 'd') Down _ _) gs = stepIfAlive (Move 1 0) gs
handleEvent _ gs = gs

stepIfAlive :: Action -> GameState -> GameState
stepIfAlive action gs = 
    if hp (player gs) <= 0 
    then gs 
    else stepGame action gs

-- Time step is ignored (turn-based game)
stepWorld :: Float -> GameState -> GameState
stepWorld _ gs = gs
