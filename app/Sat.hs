module Sat where

import Prelude hiding (filter, foldr)
import Data.List hiding (insert, foldr)
import Data.Map hiding (map)
import Data.Maybe (fromJust, isJust)

-- Types

data Sat = Satisfiable | NotSatisfiable deriving (Show, Eq)
data BoolA = T | F | U deriving (Show, Eq)
data Literal = P String | N String deriving (Eq)

type PartialAssignment = Map String BoolA
type CNF = [Clause]
type Clause = [Literal]

-- Utilities

instance Show Literal where
  show (P x) = show x
  show (N x) = show ('!' : x)

isNegative :: Literal -> Bool
isNegative (P _) = False
isNegative (N _) = True

scrubSign :: Literal -> String
scrubSign (P a) = a
scrubSign (N a) = a

scrapeLiterals :: CNF -> [String]
scrapeLiterals cnf = nub $ map scrubSign $ concat cnf

toBoolA :: Bool -> BoolA
toBoolA True = T
toBoolA _ = F

getAssignment :: PartialAssignment -> Literal -> BoolA
getAssignment m a = m ! (scrubSign a)

-- Main Functions

sat :: CNF -> Sat
sat f = dpll f (fromList $ zip (scrapeLiterals f) (repeat U))

dpll :: CNF -> PartialAssignment -> Sat
dpll f m | resolve f m == T = Satisfiable
         | resolve f m == F = NotSatisfiable
         | or $ map (isUnitLiteral m) f = dpll f (setFirstUnitLiteral f m)
         | dpll f (insert (getUnassigned m) F m) == Satisfiable = Satisfiable
         | otherwise = dpll f (insert (getUnassigned m) T m)

getUnassigned :: PartialAssignment -> String
getUnassigned m = fst $ elemAt 0 $ Data.Map.filter (==U) m

isUnitLiteral :: PartialAssignment -> Clause -> Bool
isUnitLiteral m c = (and $ map (\a -> getAssignment m a == U || getAssignment m a == (toBoolA $ isNegative a)) c)
                     && length (Data.List.filter (\a -> U == getAssignment m a) c) == 1


setFirstUnitLiteral :: CNF -> PartialAssignment -> PartialAssignment
setFirstUnitLiteral f m = insert (scrubSign x) (toBoolA $ not $ isNegative x) m
                          where x = fromJust $ find (\a -> m ! (scrubSign a) == U) (fromJust $ find (isUnitLiteral m) f)

resolve :: CNF -> PartialAssignment -> BoolA
resolve f m | or $ map (==U) clauseAssignment = U
            | or $ map (==F) clauseAssignment = F
            | otherwise = T
              where clauseAssignment = map (resolveClause m) f

resolveClause :: PartialAssignment -> Clause -> BoolA
resolveClause m c = if (or $ map ((==U) . getAssignment m) c) then U 
                    else toBoolA $ isJust $ find (\a -> if isNegative a then (getAssignment m a) == F else (getAssignment m a) == T) c



