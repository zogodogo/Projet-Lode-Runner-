module EnvironnementSpec where
import Test.Hspec
import Test.QuickCheck
import Environnement
import Ecran
import EcranSpec(genMapValide)
import Deplacement

genMove::Gen Move
genMove = elements [Move aGauche,Move aDroite,Move enBas,Move enHaut]

genTypePersonnage :: Gen TypePersonnage
genTypePersonnage = oneof [return J, G <$> choose (2, 10)]

genPersonnage :: Gen Personnage
genPersonnage = Personnage <$> genTypePersonnage <*> (C <$> choose (1, 50) <*> choose (1, 50))

-- Générateur pour Objet
genObjet :: Gen Objet
genObjet = oneof [Perso <$> genPersonnage, return Tresor]

-- Générateur pour Maybe Objet
genMaybeObjet :: Gen (Maybe Objet)
genMaybeObjet = frequency
  [ (3, Just <$> genObjet)
  , (1, return Nothing)
  ]

--générateur d'une liste de coordonnées
genCoordList :: Gen [Coord]
genCoordList = listOf1 $ C <$> choose (0, 100) <*> choose (0, 100)

--génère un environnement
genEnv::Gen(Maybe Environnement)
genEnv = do
    h<-choose(1,50)
    l<-choose(1,50)
    cP<-(C <$> choose (1, 50) <*> choose (1, 50))
    cG<-genCoordList
    cT<-genCoordList
    m<-genMapValide h l
    return (initEnv2 h l cP cG cT m)

-- propriété qui teste initEnv
property_initEnv :: Property
property_initEnv = 
  forAll (choose (-20, 50)) $ \h ->
  forAll (choose (-20, 50)) $ \l ->
    prop_pre_initEnv h l ==> prop_post_initEnv h l

-- propriété qui teste initEnv2
property_initEnv2 :: Property
property_initEnv2 = 
  forAll (choose (1, 50)) $ \h ->
  forAll (choose (1, 50)) $ \l ->
  forAll(C <$> choose (1, 50) <*> choose (1, 50)) $ \coordPerso->
  forAll (genCoordList) $ \coordGardes->
  forAll (genCoordList) $ \coordTresors->
  forAll (genMapValide h l) $ \m->
    (prop_pre_initEnv2 h l coordPerso coordGardes coordTresors m ==> prop_post_initEnv2 h l coordPerso coordGardes coordTresors m)

-- propriété pour la fonction modifierCaseEnv
property_modifierCaseEnv :: Property
property_modifierCaseEnv = 
  forAll (C <$> choose (1, 50) <*> choose (1, 50)) $ \coord ->
  forAll genEnv $ \env ->
    case env of
      Nothing -> property False
      Just e  ->
        forAll genMaybeObjet $ \obj ->
          prop_pre_modifierCaseEnv coord e ==> prop_post_modifierCaseEnv coord obj e

--propriété pour la fonction ajouterObjet
property_ajouterObjet::Property
property_ajouterObjet = 
    forAll (C <$> choose (1, 50) <*> choose (1, 50)) $ \coord ->
  forAll genEnv $ \env ->
    case env of
      Nothing -> property False
      Just e  ->
        forAll genObjet $ \obj ->
          prop_pre_ajouterObjet1 coord obj e&&prop_pre_ajouterObjet2 coord obj e==> prop_post_ajouterObjet coord obj e

--propriété pour la fonction supprimerObjet
property_supprimerObjet::Property
property_supprimerObjet = 
    forAll (C <$> choose (1, 50) <*> choose (1, 50)) $ \coord ->
  forAll genEnv $ \env ->
    case env of
      Nothing -> property False
      Just e  ->
          prop_pre_supprimerObjet1 coord e&&prop_pre_supprimerObjet2 coord e&&prop_pre_supprimerObjet3 coord e==> prop_post_supprimerObjet coord e                   

--propriété pour la fonction deplEnv
property_deplEnv::Property
property_deplEnv = 
  forAll (genMove) $ \move ->
  forAll genEnv $ \env ->
    case env of
      Nothing -> property False
      Just e  ->
          prop_pre_deplEnv move (OID 1) e ==> prop_post_deplEnv move (OID 1) e

environnementSpec::Spec 
environnementSpec = do
    describe "initEnv" $ do
        it "vérifie initEnv" $ do
            property $ property_initEnv
    describe "initEnv2" $ do
        it "vérifie initEnv2 " $ do
            property $ property_initEnv2
    describe "invariant Env" $ do
        it "vérifie l'invariant" $ do
            forAll genEnv $ \env-> case env of
                                Nothing-> property False
                                Just(e)-> property $ prop_inv_final_env7 e

modificationCaseSpec::Spec
modificationCaseSpec = do 
    describe "modifierCaseEnv" $ do
        it "vérifie modifierCaseEnv" $ do
            property $ property_modifierCaseEnv
    describe "ajouterObjet" $ do
        it "ajouterObjet" $ do
            property $ property_ajouterObjet
    describe "supprimerObjet" $ do
        it "supprimerObjet" $ do
            property $ property_supprimerObjet

deplacementSpec::Spec
deplacementSpec = do
    describe "deplEnvt" $ do
        it "vérifie deplEnv" $ do
            property $ property_deplEnv

envSpec::Spec
envSpec = do 
    environnementSpec
    modificationCaseSpec
    deplacementSpec