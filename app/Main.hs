module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Interact 
import Graphics.Gloss.Interface.Environment

import Graphics.Gloss.Data.Color

import Ecran
import Moteur
import Environnement

import Data.Map(Map)
import qualified Data.Map as Map

import Data.Maybe (fromJust)
import Keyboard (Keyboard, initKeyboard, handleKeyEvent, isKeyDown)



render :: (Int,Int)->Picture -> Moteur -> Picture
render (longueurEcran',largeurEcran') bloc m@(Moteur (Just (Env ecran@(Ecran h l cases) _ _ _)) _) =
  let longueurEcran = fromIntegral(longueurEcran') in
  let largeurEcran = fromIntegral(largeurEcran') in 
  let hauteurcase = 60 in          --1920/fromIntegral(h) in     40
  let longueurcase = 60 in         --1080/fromIntegral(l) in     40
  Map.foldrWithKey (drawPicture hauteurcase longueurcase largeurEcran longueurEcran) Blank cases
  where
    drawPicture :: Float -> Float -> Float -> Float -> Coord -> Case -> Picture -> Picture
    drawPicture hauteurcase longueurcase largeurEcran longueurEcran (C abs ord) caseType acc =
      let x = ((fromIntegral abs) * hauteurcase) - (longueurEcran / 2)
          y = ((fromIntegral ord) * longueurcase) - (largeurEcran / 2)
          picture = case caseType of
            Vide -> color black $ rectangleSolid hauteurcase longueurcase
            Plateforme -> color green $ rectangleSolid hauteurcase longueurcase
            Trou -> color blue $ rectangleSolid hauteurcase longueurcase
            Echelle -> color red $ rectangleSolid hauteurcase longueurcase
            Rail -> color yellow $ rectangleSolid hauteurcase longueurcase
            Metal -> color rose $ rectangleSolid hauteurcase longueurcase
      in acc <> Translate x y picture



main :: IO ()
main = do
  bgnd <- loadBMP "./Images/yellow-blue.bmp"
  perso <- loadBMP "./Images/yellow-blue.bmp"
  --tailleEcran<-getScreenSize --(1536,864) -> ça nous donne la taille de la fenêtre
  --putStrLn  (show tailleEcran)

  {-
  initGame <- moteurInitial --tailleEcran--initEcran 10 10
  play (FullScreen)
       white
       10
       initGame
       (render tailleEcran perso) handleEvents update
  -}   

  initGame <- initMoteur --tailleEcran--initEcran 10 10
  play (InWindow "Ecran" (640, 480) (50, 10))
       white
       60 
       initGame
       (render (640,480){-tailleEcran-} perso) handleEvents update
