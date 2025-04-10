module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Interact 
import Graphics.Gloss.Interface.Environment

import Graphics.Gloss.Data.Color

import Ecran

import Data.Maybe (fromJust)
import Keyboard (Keyboard, initKeyboard, handleKeyEvent, isKeyDown)

--Faire invariants ??
--Le Game control va être créer dans le sujet d'ER1
data GameControl = GameControl { 
    keyboard :: Keyboard, 
    state :: Ecran
  }

initGame :: GameControl
initGame = GameControl {
                  keyboard = initKeyboard,
                  state = fromJust (initEcran 6 6)
}

--Pour le rendu graphique
{-
render :: (Int,Int)->Picture -> GameControl -> Picture
render (longueurEcran,largeurEcran) bloc (GameControl _ (Ecran h l cases)) = 
  let h'=(fromIntegral h) in 
  let l'=(fromIntegral l) in
  let ratioLongueurCase =fromIntegral(longueurEcran `div`(h'*200)) in 
  let ratioLargeurCase = fromIntegral(largeurEcran `div`(l'*200)) in
  Pictures [(Translate (fromIntegral(a*(longueurEcran `div` h')-(longueurEcran `div` 2))+100*ratioLongueurCase) (100*ratioLargeurCase+fromIntegral(b*(largeurEcran `div` l')-(largeurEcran `div` 2))) (Scale ratioLongueurCase ratioLargeurCase bloc))|a<-[0..(h'-1)],b<-[0..(l'-1)]]
  --(Translate ((-1920 /2)+ 51)  ((-1200/2)+51)(rectangleWire 100 100) )
-}


render :: (Int,Int)->Picture -> GameControl -> Picture
render (longueurEcran',largeurEcran') bloc (GameControl _ (Ecran h l cases)) =
  let longueurEcran = fromIntegral(longueurEcran') in
  let largeurEcran = fromIntegral(largeurEcran') in 
  let hauteurcase = 200 in
  let longueurcase = 200 in
  Pictures [ polygon [((-1*longueurEcran /2),(-1*largeurEcran /2)), 
                      (((-1*longueurEcran /2)+(hauteurcase)),(-1*largeurEcran /2)),
                      ((-1*longueurEcran /2),((-1*largeurEcran /2)+longueurcase)),
                      (((-1*longueurEcran /2)+hauteurcase),((-1*largeurEcran /2)+longueurcase))
                      ]|a<-[0..(h-1)],b<-[0..(l-1)]]
  --(Translate ((-1920 /2)+ 51)  ((-1200/2)+51)(rectangleWire 100 100) )



handleEvents :: Event -> GameControl -> GameControl
handleEvents ev gc = gc

update :: Float -> GameControl -> GameControl
update f gc = gc

main :: IO ()
main = do
  bgnd <- loadBMP "./Images/yellow-blue.bmp"
  perso <- loadBMP "./Images/yellow-blue.bmp"
  tailleEcran<-getScreenSize --1920 1080
  putStrLn  (show tailleEcran)

  play (InWindow "Ecran" (640,400) (0,0))
       white
       60 
       initGame
       (render tailleEcran perso) handleEvents update



                                                                      