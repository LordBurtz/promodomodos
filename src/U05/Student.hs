module U05.Student where

-- Übungsblatt 5: Typen

type Name  = String
type Team  = String
type Shirt = Int

data Foot     = LeftF | RightF                               deriving (Show, Eq)
data Position = Goalkeeper | Defender | Midfielder | Forward deriving (Show, Eq)
data Player   = Player Name Team Shirt Foot Position         deriving (Show, Eq)

sameTeam :: [Player] -> Bool
sameTeam ps = undefined

uniqueNumbers :: [Player] -> Bool
uniqueNumbers ps = undefined

coverPositions :: [Player] -> Bool
coverPositions ps = undefined
