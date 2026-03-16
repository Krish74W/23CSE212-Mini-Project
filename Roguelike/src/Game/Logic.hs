module Game.Logic where

import Game.Types
import Game.AI
import Control.Monad.State
import qualified Data.Map as M

processPlayerAction :: Action -> StateT GameState Maybe ()
processPlayerAction Quit = return ()
processPlayerAction Wait = return ()
processPlayerAction (Move dx dy) = do
    gs <- get
    let p = player gs
        (px, py) = position p
        newPos = (px + dx, py + dy)
    
    case M.lookup newPos (gameMap gs) of
        Just Floor -> do
            let mPos = filter (\m -> position m == newPos) (monsters gs)
            case mPos of
                (m:_) -> combat p m
                [] -> do
                    let p' = p { position = newPos }
                    put gs { player = p' }
        _ -> lift Nothing

combat :: Entity -> Entity -> StateT GameState Maybe ()
combat attacker defender = do
    gs <- get
    let dmg = attack attacker
        def' = defender { hp = hp defender - dmg }
        msg = "Player hits Monster for " ++ show dmg ++ " dmg."
    
    if hp def' <= 0
        then do
            let msg' = msg ++ " Monster dies!"
            put gs { monsters = filter (\m -> entityId m /= entityId defender) (monsters gs)
                   , messages = msg' : messages gs }
        else do
            put gs { monsters = map (\m -> if entityId m == entityId def' then def' else m) (monsters gs)
                   , messages = msg : messages gs }

stepGame :: Action -> GameState -> GameState
stepGame Quit gs = gs
stepGame action gs = 
    case runStateT (processPlayerAction action) gs of
        Nothing -> gs { messages = "Invalid move!" : messages gs }
        Just (_, gs') -> processAITurn gs'
