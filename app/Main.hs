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



-- render :: (Int,Int) -> Picture -> Picture -> Moteur -> Picture
-- render (longueurEcran',largeurEcran') perso gardes m@(Moteur (Just (Env ecran@(Ecran h l cases) _ _ _)) _) =
--   let longueurEcran = fromIntegral(longueurEcran') in
--   let largeurEcran = fromIntegral(largeurEcran') in
--   let hauteurcase = 60 in
--   let longueurcase = 60 in
--   Map.foldrWithKey (drawPicture hauteurcase longueurcase largeurEcran longueurEcran) Blank cases
--   where
--     drawPicture :: Float -> Float -> Float -> Float -> Coord -> Case -> Picture -> Picture
--     drawPicture hauteurcase longueurcase largeurEcran longueurEcran (C abs ord) caseType acc =
--       let x = ((fromIntegral abs) * hauteurcase) - (longueurEcran / 2)
--           y = ((fromIntegral ord) * longueurcase) - (largeurEcran / 2)
--           picture = case caseType of
--             Vide -> color black $ rectangleSolid hauteurcase longueurcase
--             Plateforme -> color green $ rectangleSolid hauteurcase longueurcase
--             Trou -> color blue $ rectangleSolid hauteurcase longueurcase
--             Echelle -> color red $ rectangleSolid hauteurcase longueurcase
--             Rail -> color yellow $ rectangleSolid hauteurcase longueurcase
--             Metal -> color rose $ rectangleSolid hauteurcase longueurcase
--       in acc <> Translate x y picture

render :: (Int, Int) -> Picture -> Picture -> Picture -> Moteur -> Picture
render (longueurEcran', largeurEcran') perso garde tresor (Moteur (Just (Env ecran@(Ecran h l cases) _ objets emplacements)) _ _) =
  let longueurEcran = fromIntegral longueurEcran'
      largeurEcran = fromIntegral largeurEcran'
      hauteurcase = 60
      longueurcase = 60

      -- Positionne une Picture au bon endroit selon Coord
      placeAt :: Coord -> Picture -> Picture
      placeAt (C abs ord) pic =
        let x = fromIntegral abs * hauteurcase - (longueurEcran / 2)
            y = fromIntegral ord * longueurcase - (largeurEcran / 2)
        in Translate x y pic

      -- Affiche les cases de la carte
      drawCases :: Picture
      drawCases = Map.foldrWithKey (drawCase hauteurcase longueurcase largeurEcran longueurEcran) Blank cases

      drawCase :: Float -> Float -> Float -> Float -> Coord -> Case -> Picture -> Picture
      drawCase hCase lCase lEcran hEcran (C abs ord) caseType acc =
        let x = fromIntegral abs * hCase - (hEcran / 2)
            y = fromIntegral ord * lCase - (lEcran / 2)
            pic = case caseType of
              Vide -> color black $ rectangleSolid hCase lCase
              Plateforme -> color green $ rectangleSolid hCase lCase
              (Trou _) -> color blue $ rectangleSolid hCase lCase
              Echelle -> color red $ rectangleSolid hCase lCase
              Rail -> color yellow $ rectangleSolid hCase lCase
              Metal -> color rose $ rectangleSolid hCase lCase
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
                        G -> garde
            in acc <> placeAt coord pic
          Just Tresor -> let pic = tresor
            in acc <> placeAt coord pic

  in drawCases <> drawPersos


main :: IO ()
main = do
  perso <- loadBMP "./Images/perso.bmp"
  garde <- loadBMP "./Images/virus.bmp"
  tresor <- loadBMP "./Images/tresor.bmp"

  initGame <- initMoteur --tailleEcran--initEcran 10 10
  play (InWindow "Ecran" (640, 480) (50, 10))
       white
       2 
       initGame
       (render (640,480) perso garde tresor) handleEvents update
