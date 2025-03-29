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


--Pour récupérer les évènements d'entrée 
-- handleEvents :: Event -> GameControl -> GameControl
-- handleEvents ev (GameControl kbd ecran) = 
--     case ev of
--         EventKey (MouseButton LeftButton) Up _ (x, y) -> 
--             -- On détecte un clic gauche et on vérifie si c'est sur le personnage
--             let newState = mouseClick x y gs
--             in GameControl (handleKeyEvent ev kbd) newState
--         _ -> GameControl (handleKeyEvent ev kbd) gs


--Pour avancer le GameControl, donc le monde
-- update :: Float -> GameControl -> GameControl
-- update _ (GameControl kbd gs) =
--   GameControl kbd (if isKeyDown (SpecialKey KeyLeft) kbd then moveLeft gs 
--   else if isKeyDown (SpecialKey KeyRight) kbd then moveRight gs
--   else if isKeyDown (SpecialKey KeyUp) kbd then moveUp gs 
--   else if isKeyDown (SpecialKey KeyDown) kbd then moveDown gs else gs)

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



                                                                      