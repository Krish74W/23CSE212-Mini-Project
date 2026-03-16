module Game.AI where

import Game.Types
import qualified Data.Map as M

processAITurn :: GameState -> GameState
processAITurn gs = foldl moveMonster gs (monsters gs)

moveMonster :: GameState -> Entity -> GameState
moveMonster gs m = 
    if not (any (\x -> entityId x == entityId m) (monsters gs)) then gs
    else
        let pPos = position (player gs)
            mPos = position m
            dx = signum (fst pPos - fst mPos)
            dy = signum (snd pPos - snd mPos)
            newPos = (fst mPos + dx, snd mPos + dy)
        in if newPos == pPos 
           then executeMonsterAttack gs m (player gs)
           else 
               case M.lookup newPos (gameMap gs) of
                   Just Floor -> 
                       if any (\x -> position x == newPos) (monsters gs) || position (player gs) == newPos
                       then gs
                       else 
                           let m' = m { position = newPos }
                               monsters' = map (\x -> if entityId x == entityId m then m' else x) (monsters gs)
                           in gs { monsters = monsters' }
                   _ -> gs

executeMonsterAttack :: GameState -> Entity -> Entity -> GameState
executeMonsterAttack gs attacker defender =
    let dmg = attack attacker
        def' = defender { hp = hp defender - dmg }
        msg = "Monster hits Player for " ++ show dmg ++ " dmg."
    in gs { player = def', messages = msg : messages gs }
