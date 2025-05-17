module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Interact 
import Graphics.Gloss.Interface.Environment

import Graphics.Gloss.Data.Color

import Ecran
import Moteur
import Environnement
import Deplacement
import Garde

import Data.Map(Map)
import qualified Data.Map as Map

import Data.Maybe (fromJust)


render :: (Int, Int) -> Picture -> Picture -> Picture -> Moteur -> Picture
render (_, _) _ _ _ (Moteur _ Defaite _) = Pictures [Translate (-100) 0 (Scale 0.5 0.5 (Text "Game Over"))]
render (_, _) _ _ _ (Moteur _ Victoire _) = Pictures [Translate (-100) 0 (Scale 0.5 0.5 (Text "You Win!"))]
render (longueurEcran', hauteurEcran') perso garde tresor (Moteur (Just (Env ecran@(Ecran h l cases) _ objets emplacements)) _ _) =
  let longueurEcran = fromIntegral longueurEcran'
      hauteurEcran = fromIntegral hauteurEcran'
      hauteurcase = 45
      longueurcase = 45

      -- Positionne une Picture au bon endroit selon Coord
      placeAt :: Coord -> Picture -> Picture
      placeAt (C abs ord) pic =

        let x = fromIntegral abs * longueurcase - (longueurEcran / 2) + 20--hauteurcase - (longueurEcran / 2)
            y = fromIntegral ord * hauteurcase - (hauteurEcran / 2) + 50--longueurcase - (hauteurEcran / 2)
        in Translate x y pic

      -- Affiche les cases de la carte
      drawCases :: Picture
      drawCases = Map.foldrWithKey (drawCase hauteurcase longueurcase hauteurEcran longueurEcran) Blank cases

      drawCase :: Float -> Float -> Float -> Float -> Coord -> Case -> Picture -> Picture
      drawCase hCase lCase lEcran hEcran (C abs ord) caseType acc =

        let x = fromIntegral abs * hCase - (hEcran / 2) + 20--hCase et hEcran
            y = fromIntegral ord * lCase - (lEcran / 2) + 50--lCase et lEcran
            pic = case caseType of
              Vide -> color black $ rectangleSolid hCase lCase
              Plateforme -> color white $ rectangleSolid hCase lCase
              (Trou _) -> color blue $ rectangleSolid hCase lCase
              Echelle -> color red $ rectangleSolid hCase lCase
              Rail -> color yellow $ rectangleSolid hCase lCase
              Metal -> color (greyN 0.5) $ rectangleSolid hCase lCase
        in acc <> Translate x y pic

      -- Affiche tous les personnages (joueur + gardes)
      drawPersos :: Picture
      drawPersos = Map.foldrWithKey drawPerso Blank emplacements

      drawPerso :: Coord -> ObjetID -> Picture -> Picture
      drawPerso coord oid acc =
        case Map.lookup oid objets of
          Just (Perso (Personnage typeP _)) ->
            let pic = case typeP of
                        J -> perso
                        G _ -> garde
            in acc <> placeAt coord pic
          Just Tresor -> let pic = tresor
            in acc <> placeAt coord pic

  in drawCases <> drawPersos


main :: IO ()
main = do
  perso <- loadBMP "./Images/perso.bmp"
  garde <- loadBMP "./Images/virus.bmp"
  tresor <- loadBMP "./Images/tresor.bmp"
  tailleEcran<-getScreenSize
  initGame <- initMoteur 
  play (InWindow "Ecran" (640, 480) (50, 10))
       white
       5
       initGame
       (render {-(640,480)-} tailleEcran perso garde tresor) handleEvents update
