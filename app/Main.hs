module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Interact 

import Debug.Trace (trace)
import Ecran

import Data.Maybe (fromJust)
import Keyboard (Keyboard, initKeyboard, handleKeyEvent, isKeyDown)


data GameControl = GameControl { 
    keyboard :: Keyboard, 
    state :: Ecran
  }
  deriving Show

initGame :: GameControl
initGame = GameControl {
                  keyboard = initKeyboard,
                  state = fromJust (initEcran 2 2)
}


--Pour le rendu graphique
render :: Picture -> Picture -> GameControl -> Picture
render bgnd perso (GameControl _ (Ecran h l cases)) = Pictures [bgnd, (Translate 0 0 perso)]


-- handleEvents :: Event -> GameControl -> GameControl
-- handleEvents ev (GameControl kbd ecran) = 
--     case ev of
--         EventKey (MouseButton LeftButton) Up _ (x, y) -> 
--             -- On détecte un clic gauche et on vérifie si c'est sur le personnage
--             let newState = mouseClick x y gs
--             in GameControl (handleKeyEvent ev kbd) newState
--         _ -> GameControl (handleKeyEvent ev kbd) gs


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
  
  play (InWindow "Minijeu" (640, 480) (50, 10)) 
       black 
       60  -- update per/s  (~fps ?)
       initGame
       (render bgnd perso) handleEvents update
                                                                        