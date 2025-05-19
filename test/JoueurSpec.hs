module JoueurSpec where

import Test.Hspec
import Test.QuickCheck
import qualified Data.Map as Map

import Joueur
import Environnement
import Ecran
import Deplacement
import EcranSpec
import InstanceTest

-- génère un environnement qui contient seulement un joueur
genEnvironnement :: Gen Environnement
genEnvironnement = do
  e <- genEcran 
  let coords = Map.keys (cases e)
  coordPerso <- elements coords  -- choisir une coordonnée au hasard dans l'écran
  let oid = OID 1
      perso = Perso (Personnage J coordPerso)
      objets = Map.singleton oid perso
      empl = Map.singleton coordPerso oid
  return $ Env e objets empl

-- génère une action
genAction :: Gen Action
genAction = oneof [
    Mouvement <$> Move <$> elements [aGauche,aDroite,enBas,enHaut],
    Creuse <$> elements [Gauche, Droite],
    return Rien
  ]


-- propriété qui test la fonction creuseAGaucheEnv
property_creuseAGaucheEnv :: Property
property_creuseAGaucheEnv =
  forAll genEnvironnement $ \env ->
    prop_pre_creuseAGauche (OID 1) env ==>
      prop_post_creuseAGaucheEnv (OID 1) env

-- propriété qui test la fonction creuseADroiteEnv
property_creuseADroiteEnv :: Property
property_creuseADroiteEnv = 
  forAll genEnvironnement $ \env ->
    prop_pre_creuseADroite (OID 1) env ==>
      prop_post_creuseADroiteEnv (OID 1) env

-- propriété qui test la fonction tombeJoueurEnv
property_tombeJoueurEnv :: Property
property_tombeJoueurEnv =
  forAll genEnvironnement $ \env ->
    prop_pre_tombeJoueurEnv (OID 1) env ==>
      prop_post_tombeJoueurEnv (OID 1) env

-- propriété qui test la fonction comportementJoueur
property_comportementJoueur :: Property
property_comportementJoueur = forAll genAction $ \action ->
  forAll genEnvironnement $ \env ->
    prop_pre_comportementJoueur action (OID 1) env ==>
      prop_post_comportementJoueur action (OID 1) env


joueurSpec :: Spec
joueurSpec = do
  describe "creuseAGaucheEnv" $ do
    it "respecte les pré/post conditions" $ property property_creuseAGaucheEnv

  describe "creuseADroiteEnv" $ do
    it "respecte les pré/post conditions" $ property property_creuseADroiteEnv

  describe "tombeJoueurEnv" $ do
    it "respecte les pré/post conditions" $ property property_tombeJoueurEnv

  describe "comportementJoueur" $ do
    it "respecte les pré/post conditions" $ property property_comportementJoueur
