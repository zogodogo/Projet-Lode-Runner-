module InstanceTest where

import Test.Hspec
import Test.QuickCheck

import qualified Data.Map as Map

import Garde
import Ecran
import Environnement
import Deplacement
import Moteur

instance Arbitrary TypePersonnage where
  arbitrary = oneof [return J, G <$> choose (0, 10)]

instance Show TypePersonnage where
  show J = "J"
  show (G n) = "G " ++ show n


instance Show Personnage where
  show (Personnage t (C x y)) = "Personnage " ++ show t ++ " (" ++ show x ++ ", " ++ show y ++ ")"

instance Show Ecran where
  show (Ecran h l m) = "Ecran (" ++ show h ++ "x" ++ show l ++ ") " ++ show (Map.toList m)

instance Show Coord where
  show (C x y) = "(" ++ show x ++ ", " ++ show y ++ ")"


instance Arbitrary Personnage where
  arbitrary = do
    t <- arbitrary
    x <- choose (0, 10)
    y <- choose (0, 10)
    return $ Personnage t (C x y)

instance Show Environnement where
  show (Env ecran _ _) = "Environnement " ++ show ecran

instance Show Objet where
  show (Perso (Personnage t (C x y))) = 
    case t of
      J     -> "Personnage J à (" ++ show x ++ ", " ++ show y ++ ")"
      G n   -> "Garde " ++ show n ++ " à (" ++ show x ++ ", " ++ show y ++ ")"
  show Tresor = "Trésor"

