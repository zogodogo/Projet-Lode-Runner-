module GardeSpec where

import Test.Hspec
import Test.QuickCheck

import qualified Data.Map as Map

import Garde
import Ecran
import Environnement
import Deplacement

import InstanceTest

-- Générateur d’environnement valide
genEnv :: Gen Environnement
genEnv = do
  let h = 10
      l = 10
      coords = [C x y | x <- [0..h-1], y <- [0..l-1]]
      caseMap = Map.fromList [(c, Vide) | c <- coords]
      Just ecran = initEcran2 h l caseMap
  return $ Env ecran 0 Map.empty Map.empty

-- Générateur de coordonnées valides
genCoord :: Gen Coord
genCoord = do
  x <- choose (0, 9)
  y <- choose (0, 9)
  return (C x y)

-- Générateur de personnage
genPersonnage :: Gen Personnage
genPersonnage = do
  coord <- genCoord
  t <- arbitrary :: Gen Integer
  return $ Personnage (G t) coord

-- Générateur de personnage + cible
genPersoCibleEnv :: Gen (Personnage, Coord, Environnement)
genPersoCibleEnv = do
  p <- genPersonnage
  c <- genCoord
  env <- genEnv
  return (p, c, env)

-- Générateur de Ecran à base d’Ecran de base
genEcran :: Gen Ecran
genEcran = do
  let h = 10
      l = 10
      caseMap = Map.fromList [((C x y), Vide) | x <- [0..h-1], y <- [0..l-1]]
  return $ Ecran h l caseMap


------------------------------------------------------------------------------------------------
-- Début des tests
------------------------------------------------------------------------------------------------

gardeSpec :: Spec
gardeSpec = describe "Propriétés du module Garde" $ do

  it "prop_pre_depGardes valide les entrées pour depGardes" $
    forAll genPersoCibleEnv $ \(p, cible, env) ->
      prop_pre_depGardes p cible env

  it "prop_post_depGardes garantit que les coordonnées restent valides" $
    forAll genPersoCibleEnv $ \(p, cible, env) ->
      prop_post_depGardes p cible env

  it "prop_pre_depEchelle nécessite que le garde soit sur une Echelle" $
    forAll genEcran $ \e -> 
      let coord = C 5 5
          p = Personnage (G 0) coord
          e' = modifierCase coord Echelle e
      in prop_pre_depEchelle p (C 5 6) e' `shouldBe` True

  it "prop_post_depEchelle garantit que le déplacement est local" $
    forAll genEcran $ \e -> 
      let coord = C 5 5
          cible = C 5 6
          p = Personnage (G 0) coord
          e' = modifierCase coord Echelle e
      in prop_post_depEchelle p cible e'

  it "prop_post_depHorizontal garantit un déplacement horizontal de 1 case max" $
    forAll genEcran $ \e -> 
      let coord = C 5 5
          cible = C 7 5
          p = Personnage (G 0) coord
          e' = modifierCase coord Rail e
      in prop_post_depHorizontal p cible e'

  it "prop_post_depDiagonal garantit un déplacement horizontal ou vertical uniquement" $ do
    let coord = C 5 5
        cible = C 6 6
        p = Personnage (G 0) coord
        e = Ecran 10 10 (Map.fromList [
                (coord, Echelle),
                (C 5 4, Plateforme),  -- utile pour le cas où le garde doit décider
                (C 5 6, Vide),
                (C 6 5, Vide),
                (C 6 6, Vide)
                ])
        Personnage _ (C x2 y2) = depDiagonal p cible e
        dx = abs (x2 - 5)
        dy = abs (y2 - 5)
    (dx == 0 && dy <= 1 || dy == 0 && dx <= 1) `shouldBe` True



  it "prop_pre_depInTrou garantit que la position du garde est valide" $
    forAll genEcran $ \e ->
      let coord = C 5 5
          p = Personnage (G 2) coord
          e' = modifierCase coord (Trou 2) e
      in prop_pre_depInTrou p e'

  it "prop_post_depInTrou retourne toujours une position valide" $
    forAll genEcran $ \e ->
      let coord = C 5 5
          cible = C 5 6
          p = Personnage (G 1) coord
          e' = modifierCase coord (Trou 1) e
      in prop_post_depInTrou p cible e'

  it "prop_post_depSortTrou : sortie toujours vers le haut" $
    forAll genCoord $ \cible ->
      let p = Personnage (G 0) (C 5 5)
      in prop_post_depSortTrou p cible
