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
render (longueurEcran',largeurEcran') bloc m@(Moteur _ _ _ (Just (Env ecran@(Ecran h l cases) _ _ _))) =
  let longueurEcran = fromIntegral(longueurEcran') in
  let largeurEcran = fromIntegral(largeurEcran') in 
  let hauteurcase = 200 in
  let longueurcase = 200 in
  Map.foldrWithKey (drawPicture hauteurcase longueurcase largeurEcran longueurEcran) bloc cases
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
  
  --(Translate ((-1920 /2)+ 51)  ((-1200/2)+51)(rectangleWire 100 100) )

-- handleEvents :: Event -> GameControl -> GameControl
-- handleEvents ev gc = gc

-- update :: Float -> GameControl -> GameControl
-- update f gc = gc



main :: IO ()
main = do
  bgnd <- loadBMP "./Images/yellow-blue.bmp"
  perso <- loadBMP "./Images/yellow-blue.bmp"
  tailleEcran<-getScreenSize --1920 1080
  putStrLn  (show tailleEcran)

  initGame <- initMoteur --tailleEcran--initEcran 10 10
  play (InWindow "Ecran" (640,400) (0,0))
       white
       60 
       initGame
       (render tailleEcran perso) handleEvents update



                                                                      