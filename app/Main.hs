module Main where

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Interact 
import Graphics.Gloss.Interface.Environment
import System.Environment (getArgs)


import Moteur
import Moteur (update2Joueurs)

main :: IO ()
main = do
  perso <- loadBMP "./Images/perso.bmp"
  perso2 <- loadBMP "./Images/perso.bmp"
  garde <- loadBMP "./Images/virus.bmp"
  tresor <- loadBMP "./Images/tresor.bmp"
   
   
  tailleEcran<-getScreenSize
  args<-getArgs
  let updateFunc = if null args then update else update2Joueurs
  initGame <- if null args then initMoteur else initMoteur2Joueurs

  
  --initGame <- initMoteur 
  play (InWindow "Ecran" (640, 480) (50, 10))
       white
       5
       initGame
       (render tailleEcran perso perso2 garde tresor) handleEvents updateFunc
