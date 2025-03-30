module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Interact 
import Graphics.Gloss.Interface.Environment

import Graphics.Gloss.Data.Color

import Ecran

import Data.Maybe (fromJust)
import Keyboard (Keyboard, initKeyboard, handleKeyEvent, isKeyDown)

--Faire invariants ??
data GameControl = GameControl { 
    keyboard :: Keyboard, 
    state :: Ecran
  }
  deriving Show

initGame :: GameControl
initGame = GameControl {
                  keyboard = initKeyboard,
                  state = fromJust (initEcran 20 20)
}

--Pour le rendu graphique
render :: (Int,Int)->Picture -> GameControl -> Picture
render (longueur,largeur) bloc (GameControl _ (Ecran h l cases)) = let h'=(fromIntegral h) in 
                                                                   let l'=(fromIntegral l) in 
                                                                   Pictures [(Translate (fromIntegral(a*(longueur `div` 20)-(longueur `div` 2))) (fromIntegral(b*(largeur `div` 20)-(largeur `div` 2))) bloc)|a<-[0..(h'-1)],b<-[0..(l'-1)]]


handleEvents :: Event -> GameControl -> GameControl
handleEvents ev gc = gc

update :: Float -> GameControl -> GameControl
update f gc = gc

main :: IO ()
main = do
  bgnd <- loadBMP "./Images/yellow-blue.bmp"
  perso <- loadBMP "./Images/purple-shades.bmp"
  tailleEcran<-getScreenSize
  
  play FullScreen
       (makeColor 1 1 1 1)
       60 
       initGame
       (render tailleEcran perso) handleEvents update



                                                                      