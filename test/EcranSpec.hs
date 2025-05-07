module EcranSpec where

import Ecran

import Test.Hspec
import Test.QuickCheck



{-
property_inv_initBridge :: Int -> Property
property_inv_initBridge lim =
  (prop_pre_initBridge lim) ==> property $ prop_inv_IslandBridge (initBridge lim)

property_inv_initEcran :: Integer->Integer->Property
property_inv_initEcran h l = 
    ()



ecranSpecInit = do
  describe "initEcran" $ do
    it "l'invariant est vérifié" $ property $ \lim -> property_inv_initBridge lim
-}

{-https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/BridgeSpec.hs?ref_type=heads
https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/RevrevSpec.hs?ref_type=heads
https://gitlab.com/paf-public/paf-2021/paf-tme4-quickcheck/-/blob/master/test/SplitSpec.hs?ref_type=heads
https://hspec.github.io/
-}



--A reimplenter dans les tests
inv_rebouche_creuse::Ecran->Coord->Bool
inv_rebouche_creuse e c = e == rebouche (creuse e c) c

ecranSpec = do