module EcranSpec where

-- import Ecran

-- import Test.Hspec
-- import Test.QuickCheck
-- import Data.Maybe(fromJust)
-- import Environnement (Environnement(ecran))
-- import InstanceTest

-- -- Génère uniquement des cases valides pour tester updateCase
-- genCase :: Gen Case
-- genCase = oneof [
--     return Vide,
--     return Plateforme,
--     return Echelle,
--     return Rail,
--     return Metal,
--     Trou <$> choose (1, 10) -- n toujours >= 1
--   ]

-- ecranSpecUpdateCase :: Spec
-- ecranSpecUpdateCase = describe "updateCase" $ do
--   it "ne donne jamais Trou avec n <= 0" $
--     forAll genCase prop_post_updateCase1

--   it "laisse inchangé les cases non-Trou" $
--     forAll (elements [Vide, Plateforme, Echelle, Rail, Metal]) prop_post_updateCase2

--   it "diminue le compteur si n > 1 ou devient Plateforme si n == 1" $
--     forAll (choose (1, 10)) $ \n -> prop_post_updateCase3 (Trou n)

--   it "met Plateforme si n == 1" $
--     updateCase (Trou 1) `shouldBe` Plateforme


-- property_inv_initEcran::Integer->Integer->Property
-- property_inv_initEcran h l = (prop_pre_initEcran h l) ==> case (initEcran h l) of
--                                                       Just(e)->property $ prop_inv_final_ecran4 e
--                                                       Nothing-> property False

-- ecranSpecInit = do
--   describe "initEcran" $ do
--     it "l'invariant est vérifié" $ property $ \h l -> property_inv_initEcran h l

-- --ModifierCase, creuse, Rebouche

-- {-https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/BridgeSpec.hs?ref_type=heads
-- https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/RevrevSpec.hs?ref_type=heads
-- https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/SplitSpec.hs?ref_type=heads
-- https://hspec.github.io/
-- -}



-- --A reimplenter dans les tests
-- inv_rebouche_creuse::Ecran->Coord->Bool
-- inv_rebouche_creuse e c = e == rebouche (creuse e c) c

-- ecranSpec = do
--   ecranSpecInit
--   ecranSpecUpdateCase