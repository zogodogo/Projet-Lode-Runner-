module DeplacementSpec where

import Test.Hspec
import Test.QuickCheck
import Deplacement
import Ecran
import qualified Data.Map as Map

import InstanceTest

genEcran :: Gen Ecran
genEcran = do
  let coords = [C x y | x <- [0..2], y <- [0..2]]
  casesList <- mapM (\c -> (,) c <$> elements [Vide, Plateforme, Echelle, Metal]) coords
  return $ Ecran 3 3 (Map.fromList casesList)


-- Génère des coordonnées valides
genCoord :: Gen Coord
genCoord = do
  x <- choose (0, 10)
  y <- choose (0, 10)
  return (C x y)

-- Génère un personnage valide
genPersonnage :: Gen Personnage
genPersonnage = do
  t <- arbitrary
  c <- genCoord
  return (Personnage t c)

genPersonnageValide :: Ecran -> Gen Personnage
genPersonnageValide e@(Ecran h l cases) = do
  let coordValides = Map.keys (Map.filter (\c -> c /= Plateforme && c /= Metal) cases)
  if null coordValides
    then return (Personnage (G 0) (C 0 0))  -- fallback
    else do
      c <- elements coordValides
      return (Personnage (G 0) c)


-- Génère une case aléatoire (sans Trou, pour simplifier ici)
genCase :: Gen Case
genCase = elements [Vide, Plateforme, Echelle, Rail, Metal]


specInitPers :: Spec
specInitPers = do 
    describe "initPersonnage" $ do
        it "initialise un personnage avec des coordonnées valides" $ do
            forAll genPersonnage $ \p -> prop_inv_personnage p

specChangeCoord :: Spec
specChangeCoord = do
    describe "changeCoord" $ do
        it "change les coordonnées du personnage" $ do
            forAll genPersonnage $ \p@(Personnage t (C x y)) -> do
                let newCoord = C 5 5
                let p' = changeCoord newCoord p
                p' `shouldBe` (Personnage t newCoord)

    describe "changeCoord" $ do
        it "garde les coordonées dans la map " $ do
            forAll genPersonnage $ \p -> do
                forAll genCoord $ \c -> do
                    prop_pre_changeCoord1 c p

--Comment faire les tests de déplacements? car si on fait aléatoirement on se retrouve avec 
--des joueurs dans des plateformes ou autres situations normalement impossibles                   

specAGauche = describe "aGauche" $ do
  it "déplace le personnage à gauche (si possible)" $
    forAll genEcran $ \e ->
      forAll (genPersonnageValide e) $ \p@(Personnage t (C x y)) ->
        let e' = modifierCase (C (x-1) y) Vide e
            p'@(Personnage _ (C x1 y1)) = aGauche p e'
        in (C x1 y1) `shouldSatisfy` (\(C x' y') -> x' <= x && y' == y)

  it "vérifie prop_pre_aGauche" $
    forAll genEcran $ \e ->
      forAll (genPersonnageValide e) $ \p ->
        prop_pre_aGauche p e `shouldBe` True

specADroite = describe "aDroite" $ do
  it "déplace le personnage à droite (si possible)" $
    forAll genEcran $ \e ->
      forAll (genPersonnageValide e) $ \p@(Personnage t (C x y)) ->
        let e' = modifierCase (C (x+1) y) Vide e
            p'@(Personnage _ (C x1 y1)) = aDroite p e'
        in (C x1 y1) `shouldSatisfy` (\(C x' y') -> x' >= x && y' == y)

  it "vérifie prop_pre_aDroite" $
    forAll genEcran $ \e ->
      forAll (genPersonnageValide e) $ \p ->
        prop_pre_aDroite p e `shouldBe` True


deplacementSpec =  do
    specInitPers
    specChangeCoord
    specAGauche
    specADroite