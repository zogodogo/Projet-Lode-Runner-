module Ecran where

import Data.Map(Map)
import qualified Data.Map as Map

data Case = Vide | Plateforme | Trou Int | Echelle | Rail | Metal deriving (Eq, Show)
data Coord = C Integer Integer deriving (Eq)

instance Ord Coord where
    (C x1 y1) <= (C x2 y2) = (x1 < x2) || (x1 == x2 && y1 < y2)

data Ecran = Ecran {
                    hauteur :: Integer,
                    largeur :: Integer,
                    cases :: Map Coord Case
                    }deriving (Eq)

--vérifie que l'écran peut être initialisé avec la hauteur et la largeur données
prop_pre_initEcran::Integer->Integer->Bool
prop_pre_initEcran h l = h>0&&l>0

--vérifie que l'écran peut être initialisé avec la hauteur et la largeur données ainsi qu'avec l'ensemble des cases données
prop_pre_initEcran2 :: Integer -> Integer -> Map Coord Case -> Bool
prop_pre_initEcran2 h l m =
  prop_pre_initEcran h l && prop_inv_coord_ecran3 (Ecran h l m)

--initialise un écran à partir d'une longueur et d'une largeur ainsi que d'une dictionnaire représentant les cases
initEcran2::Integer->Integer->(Map Coord Case)->Maybe Ecran
initEcran2 h l m | prop_pre_initEcran h l = let reponse = (Ecran h l m) in if prop_inv_final_ecran4 reponse then (Just reponse) else Nothing
                | otherwise = Nothing

--initialise un écran vide de hauteur et de largeur données
initEcran::Integer->Integer->Maybe Ecran
initEcran h l |prop_pre_initEcran h l = Just(Ecran h l (Map.fromList [(C abs ord,Vide)|abs<-[0..(h-1)],ord<-[0..(l-1)]]))
              |otherwise = Nothing

--post-condition de initEcran et de initEcran2
prop_post_initEcran::Integer->Integer->Bool
prop_post_initEcran h l = case (initEcran h l) of
                          Just(Ecran h' l' _)->h'==h&&l'==l
                          Nothing->True

--Invariant vérifiant que la hauteur et la largeur sont plus grandes que 0.
prop_inv_ecran1::Ecran->Bool
prop_inv_ecran1 e = (hauteur e)>0&&(largeur e)>0

--Invariant vérifiant que toutes les coordonnées C(i j) telles que 0<=i<hauteurEcran et 0<=j<largeurEcran sont bien dans la table d'association.
prop_inv_coord_ecran2::Ecran->Bool
prop_inv_coord_ecran2 (Ecran h l c)= Map.keys c == [(C abs ord)|abs<-[0..(h-1)],ord<-[0..(l-1)]]

--Invariant vérifiant si toutes les coordonnées de la forme C(x y) ont bien 0<=x<hauteurEcran et 0<=y<largeurEcran
prop_inv_coord_ecran3::Ecran->Bool
prop_inv_coord_ecran3 e = Map.foldrWithKey step True (cases e) where
                                step (C abs ord) _ True = (abs>=0) && (abs<(hauteur e))&&(ord>=0)&&(ord<(largeur e))
                                step _ _ False = False 

--Invariant final pour un écran
prop_inv_final_ecran4::Ecran->Bool
prop_inv_final_ecran4 e = (prop_inv_ecran1 e)&&(prop_inv_coord_ecran2 e)&&(prop_inv_coord_ecran3 e) 

--Vérifie que la coordonnée est bien une clé de la table d'association et que l'écran donné est bien initialisé
prop_pre_modifierCase1::Coord->Case->Ecran->Bool
prop_pre_modifierCase1 c _ e = case(Map.lookup c (cases e)) of
                                Nothing-> False
                                _-> prop_inv_final_ecran4 e  

--fonction qui modifie la case donné dans l'écran donné si possible, sinon on renvoit l'écran initial
modifierCase::Coord->Case->Ecran->Ecran
modifierCase coord typecase ecran@(Ecran h l cases) |prop_pre_modifierCase1 coord typecase ecran = let rep = Map.insert coord typecase cases in (Ecran h l rep)
                                                    |otherwise = ecran

--post-condition de la fonction modifierCase
prop_post_modifierCase::Coord->Case->Ecran->Bool
prop_post_modifierCase c typecase ecran = case (Map.lookup c (cases ecran)) of
                                          Nothing->True
                                          Just(_)-> (Map.lookup c (cases (modifierCase c typecase ecran)))==Just(typecase)

--Vérifie que la coordonnée est bien une clé de la table d'association et que l'écran donné est bien initialisé
prop_pre_creuse1 :: Ecran -> Coord -> Bool
prop_pre_creuse1 e c = Map.member c (cases e) && prop_inv_final_ecran4 e

--fonction qui à partir d'un écran et d'une coordonnée c, renvoit ce même écran dans lequel la case c devient un trou si possible.
creuse :: Ecran -> Coord -> Ecran
creuse e c
  | prop_pre_creuse1 e c =
      case Map.lookup c (cases e) of
        Just Plateforme -> modifierCase c (Trou 50) e --Le trou dure 50 unités de temps
        _               -> e
  | otherwise = e

--Post-condition de la fonction creuse
prop_post_creuse1 :: Ecran -> Coord -> Bool
prop_post_creuse1 e c = case Map.lookup c (cases e) of
  Just Plateforme -> case Map.lookup c (cases (creuse e c)) of
                       Just (Trou _) -> True
                       _             -> False
  _ -> True

--Vérifie que la coordonnée est bien une clé de la table d'association et que l'écran donné respecte bien son invariant.
prop_pre_rebouche1 :: Ecran -> Coord -> Bool
prop_pre_rebouche1 e c =
  case Map.lookup c (cases e) of
    Just (Trou _) -> prop_inv_final_ecran4 e
    _             -> False

--fonction qui à partir d'un écran et d'une coordonnée, renvoit ce même écran avec la case donnée rebouchée.
rebouche :: Ecran -> Coord -> Ecran
rebouche e c
  | prop_pre_rebouche1 e c = case (Map.lookup c (cases e)) of
      Just (Trou _) ->  modifierCase c Plateforme e
  | otherwise = e

--Post-condition de la fonction creuse
prop_post_rebouche1 :: Ecran -> Coord -> Bool
prop_post_rebouche1 e c = case Map.lookup c (cases e) of
  Just (Trou _) -> Map.lookup c (cases (rebouche e c)) == Just Plateforme
  _             -> True

--vérifie que l'écran donné vérifie bien son invariant
prop_pre_updateTrousEcran::Ecran->Bool
prop_pre_updateTrousEcran e = prop_inv_final_ecran4 e

--fonction qui met à jour les trous dans l'écran
updateTrousEcran :: Ecran -> Ecran
updateTrousEcran (Ecran h l cases) =
  let newCases = Map.map updateTrou cases
  in Ecran h l newCases

--post-condition pour la fonction updateTrousEcran
prop_post_updateTrousEcran::Ecran->Bool
prop_post_updateTrousEcran e = let nvecran = updateTrousEcran e in 
                              (hauteur nvecran)==(hauteur e)&&
                              (largeur nvecran)==(largeur e)&&
                              Map.foldl' aux True (cases nvecran)
                                where aux True c = prop_post_updateTrou_final c
                                      aux False _ = False

--vérifie que si la case est un trou, alors son temps restant est bien positif.
prop_pre_updateTrou :: Case -> Bool
prop_pre_updateTrou (Trou n) = n > 0
prop_pre_updateTrou _ = True

--fonction qui décrémente le temps restant d'un trou, qui le rebouche s'i le compteur est à 0, sinon ne modifie pas la case.
updateTrou :: Case -> Case
updateTrou (Trou n)
      | n <= 1    = Plateforme  -- rebouché
      | otherwise = Trou (n - 1)
updateTrou autre = autre  -- inchangé

--vérifie que le compteur n'est jamais négatif
prop_post_updateTrou1 :: Case -> Bool
prop_post_updateTrou1 c =
  case updateTrou c of
    Trou n -> n > 0
    _      -> True

-- vérifie que les cases qui ne sont pas des trous ne changent pas
prop_post_updateTrou2 :: Case -> Bool
prop_post_updateTrou2 c =
  case c of
    Trou _ -> True
    _      -> updateTrou c == c

-- vérifie que le compteur est toujours décrémenté
prop_post_updateTrou3 :: Case -> Bool
prop_post_updateTrou3 (Trou n)
  | n > 1 = updateTrou(Trou n) == Trou (n - 1)
  | n == 1 = updateTrou (Trou 1) == Plateforme
  | otherwise = True 
prop_post_updateTrou3 _ = True

--post-condition final de updateTrou
prop_post_updateTrou_final::Case->Bool
prop_post_updateTrou_final c = prop_post_updateTrou1 c && prop_post_updateTrou2 c && prop_post_updateTrou3 c