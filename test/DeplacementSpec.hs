module DeplacementSpec where

import Test.Hspec
import Test.QuickCheck
import Deplacement
import Ecran
import qualified Data.Map as Map

instance Arbitrary TypePersonnage where
  arbitrary = elements [J, G]

instance Show TypePersonnage where
  show J = "J"
  show G = "G"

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
  t <- elements [J, G]
  c <- genCoord
  return (Personnage t c)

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
{-
specAGauche = do
    describe "aGauche" $ do
        it "déplace le personnage à gauche" $ do
            forAll genPersonnage $ \p@(Personnage t (C x y)) -> do
                let e = Ecran 3 3 (Map.fromList [(C x y, Vide), (C (x-1) y, Plateforme)])
                let p' = aGauche p e
                p' `shouldBe` (Personnage t (C (x-1) y))
    
    describe "aGauche" $ do 
        it "vérifie la propriété de pré-condition" $ do
            forAll genPersonnage $ \p@(Personnage t (C x y)) -> do
                forAll genEcran $ \e@(Ecran h l m) -> do
                    prop_pre_aGauche p e `shouldBe` True
                

specADroite = do
    describe "aDroite" $ do
        it "déplace le personnage à droite" $ do
            forAll genPersonnage $ \p@(Personnage t (C x y)) -> do
                let e = Ecran 2 1 (Map.fromList [(C x y, Vide), (C (x+1) y, Plateforme)])
                let p' = aDroite p e
                p' `shouldBe` (Personnage t (C (x+1) y))

    describe "aDroite" $ do
        it "vérifie la propriété de pré-condition" $ do
            forAll genPersonnage $ \p@(Personnage t (C x y)) -> do
                forAll genEcran $ \e@(Ecran h l m) -> do
                    prop_pre_aDroite p e `shouldBe` True-}

deplacementSpec =  do
    specInitPers
    specChangeCoord
    --specAGauche
    --specADroite