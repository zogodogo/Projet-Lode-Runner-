module EcranSpec where

import Ecran

import Test.Hspec
import Test.QuickCheck
import Data.Maybe(fromJust)
import Environnement (Environnement(ecran))


property_inv_initEcran::Integer->Integer->Property
property_inv_initEcran h l = (prop_pre_initEcran) ==> case (initEcran h l) of
                                                      Just(e)->property $ prop_inv_final_ecran4 ecran
                                                      Nothing-> property False

ecranSpecInit = do
  describe "initEcran" $ do
    it "l'invariant est vérifié" $ property $ \h l -> property_inv_initEcran lim

--ModifierCase, creuse, Rebouche

{-https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/BridgeSpec.hs?ref_type=heads
https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/RevrevSpec.hs?ref_type=heads
https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/SplitSpec.hs?ref_type=heads
https://hspec.github.io/
-}



--A reimplenter dans les tests
inv_rebouche_creuse::Ecran->Coord->Bool
inv_rebouche_creuse e c = e == rebouche (creuse e c) c

ecranSpec = do