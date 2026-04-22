module U05.Solution where

type Name  = String
type Team  = String
type Shirt = Int

data Foot     = LeftF | RightF                                   deriving (Show, Eq)
data Position = Goalkeeper | Defender | Midfielder | Forward     deriving (Show, Eq)
data Player   = Player Name Team Shirt Foot Position             deriving (Show, Eq)

team :: Player -> Team
team (Player _ t _ _ _) = t

number :: Player -> Shirt
number (Player _ _ s _ _) = s

position :: Player -> Position
position (Player _ _ _ _ p) = p

sameTeam :: [Player] -> Bool
sameTeam []         = True
sameTeam [_]        = True
sameTeam (p1:p2:ps) = team p1 == team p2 && sameTeam (p2:ps)

uniqueNumbers :: [Player] -> Bool
uniqueNumbers []     = True
uniqueNumbers (p:ps) = availableNumber (number p) ps && uniqueNumbers ps
  where availableNumber _ []     = True
        availableNumber n (q:qs) = n /= number q && availableNumber n qs

coverPositions :: [Player] -> Bool
coverPositions ps = isCovered Goalkeeper ps
                 && isCovered Defender   ps
                 && isCovered Midfielder ps
                 && isCovered Forward    ps
  where isCovered _   []     = False
        isCovered pos (p:qs) = pos == position p || isCovered pos qs
