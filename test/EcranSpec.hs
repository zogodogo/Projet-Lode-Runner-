module EcranSpec where

import Ecran

import Test.Hspec
import Test.QuickCheck
import Data.Maybe(fromJust)
import Environnement 
import InstanceTest
import Data.Map
import qualified Data.Map as Map

-- Génère uniquement des cases valides pour tester updateTrou
genCase :: Gen Case
genCase = oneof [
    return Vide,
    return Plateforme,
    return Echelle,
    return Rail,
    return Metal,
    Trou <$> choose (1, 10) -- n toujours >= 1
  ]

--gènere une coordonnée de l'écran donné
genCoord ::Ecran -> Gen Coord
genCoord e = elements (Map.keys (cases e))

--génère des cases de Ecran
genMapValide :: Integer -> Integer -> Gen (Map.Map Coord Case)
genMapValide h l = do
  let coords = [C x y | x <- [0..h-1], y <- [0..l-1]]
  casesList <- mapM (\c -> (,) c <$> genCase) coords
  return $ Map.fromList casesList

--Génère un écran aléatoirement qui respecte l'invariant
genEcran :: Gen Ecran
genEcran = do
  let h = 32 
  let l = 18  
  m <- genMapValide h l
  return $ Ecran h l m

--propriété QuickCheck qui vérifie les 2 initEcran
property_pre_initEcran :: Integer -> Integer -> Property
property_pre_initEcran h l =
  (prop_pre_initEcran h l) ==> forAll (genMapValide h l) $ \m ->
    prop_pre_initEcran2 h l m ==> case initEcran2 h l m of
      Just e -> property $ prop_inv_final_ecran4 e
      Nothing -> property False

--propriété QuickCheck qui vérifie le post-condition des initEcran
property_post_initEcran :: Integer -> Integer -> Property
property_post_initEcran h l =
  (prop_pre_initEcran h l) ==> prop_post_initEcran h l

--propriété QuickCheck qui vérifie la fonction modifierCase
property_modifierCase :: Property
property_modifierCase = forAll genEcran $ \e ->
                   forAll (genCoord e) $ \c ->
                   forAll genCase $ \t ->
                    prop_pre_modifierCase1 c t e ==> prop_post_modifierCase c t e

--propriété qui teste creuse en respectant la pré-condition
property_creuse ::Ecran->Coord->Property
property_creuse e c= 
    prop_pre_creuse1 e c ==> prop_post_creuse1 e c

--propriété qui teste rebouche en respectant la pré-condition
property_rebouche :: Ecran->Coord->Property
property_rebouche e c= 
    prop_pre_rebouche1 e c ==> prop_post_rebouche1 e c


--propriété qui teste updateTrou en respectant la pré-condition
property_updateTrou_final :: Property
property_updateTrou_final = forAll genCase $ \c -> prop_pre_updateTrou c ==>
  prop_post_updateTrou_final c

--propriété qui teste updateTrousEcran en respectant la pré-condition
property_updateTrousEcran :: Property
property_updateTrousEcran =
  forAll genEcran $ \e ->
    prop_pre_updateTrousEcran e ==> prop_post_updateTrousEcran e

ecranSpecInit = do
  describe "initEcran" $ do
    it "la pré-condition est vérifiée" $ property $ \h l -> property_pre_initEcran h l
  describe "initEcran" $ do
    it "la post-condition est vérifiée" $ property $ \h l -> property_post_initEcran h l

ecranSpecModifierCase = do
  describe "modifierCase" $ 
    it "la fonction est valide" $ property property_modifierCase
  describe "creuse" $ 
    it "la fonction est valide" $ 
    forAll genEcran $ \e -> 
    forAll (genCoord e) $ \c -> 
      property (property_creuse e c)
  describe "rebouche" $ 
    it "la fonction est valide" $ 
    forAll genEcran $ \e -> 
    forAll (genCoord e) $ \c -> 
      property (property_rebouche e c)

  describe "creuse/rebouche" $
    it "creuse puis rebouche laisse l'écran inchangé si les préconditions sont valides" $
    forAll genEcran $ \e ->
      forAll (genCoord e) $ \c ->
        prop_pre_creuse1 e c && prop_pre_rebouche1 (creuse e c) c ==>
          e==(rebouche (creuse e c) c)


ecranSpecUpdateTrou :: Spec
ecranSpecUpdateTrou = describe "updateTrou" $ do
  it "ne donne jamais Trou avec n <= 0" $
    forAll genCase prop_post_updateTrou1
  it "laisse inchangé les cases qui ne sont pas des trous" $
    forAll (elements [Vide, Plateforme, Echelle, Rail, Metal]) prop_post_updateTrou2
  it "diminue le compteur si n > 1 ou devient Plateforme si n == 1" $
    forAll (choose (1, 10)) $ \n -> prop_post_updateTrou3 (Trou n)
  it "met Plateforme si n == 1" $
    updateTrou (Trou 1) `shouldBe` Plateforme
  it "respecte toutes les post-conditions" $ property_updateTrou_final
  
  describe "updateTrousEcran" $ do
   it "fonction valide" $ property_updateTrousEcran

ecranSpec = do
  ecranSpecInit
  ecranSpecModifierCase
  ecranSpecUpdateTrou