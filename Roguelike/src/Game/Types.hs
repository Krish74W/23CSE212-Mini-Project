module Game.Types where

import Data.Map (Map)

type Position = (Int, Int)

data Tile = Wall | Floor deriving (Show, Eq)

data EntityType = Player | Monster deriving (Show, Eq)

data Entity = Entity
    { entityId   :: Int
    , entityType :: EntityType
    , position   :: Position
    , hp         :: Int
    , maxHp      :: Int
    , attack     :: Int
    } deriving (Show, Eq)

type GameMap = Map Position Tile

data GameState = GameState
    { gameMap      :: GameMap
    , player       :: Entity
    , monsters     :: [Entity]
    , mapWidth     :: Int
    , mapHeight    :: Int
    , nextEntityId :: Int
    , messages     :: [String]
    } deriving (Show, Eq)

data Action = Move Int Int
            | Quit
            | Wait
            deriving (Show, Eq)
