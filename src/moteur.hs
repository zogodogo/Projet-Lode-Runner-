module Moteur where

import Environnement
import Garde
import Ecran
import Deplacement
import Data.Map(Map)
import qualified Data.Map as Map

import Graphics.Gloss.Interface.IO.Interact

data Moteur = Moteur { 
    perso :: Coord, -- Coordonnées du personnage principal,
    gardes :: [Coord],
    tresors :: [Coord],
    environnement :: Maybe Environnement
}

initMoteur :: IO Moteur
initMoteur = do
  let initPerso = (C 0 0) -- Coordonnées initiales du personnage principal
  let initGardes = [] -- Liste vide de gardes au départ
  let initTresors = [] -- Liste vide de trésors au départ
  let env1 = initEnv (toInteger 50) (toInteger 20) --(Ecran 6 6 []) Map.empty Map.empty -- Environnement initial
  return $ Moteur {perso = initPerso, gardes = initGardes, tresors = initTresors, environnement = env1}--environnement = (Just initEnv)}


update :: Float -> Moteur -> Moteur
update _ m@(Moteur p g t e) = m -- Met à jour le moteur sans rien faire pour l'instant

handleEvents :: Event -> Moteur -> Moteur
handleEvents _ m = m


endGame :: Moteur -> Moteur
endGame m@(Moteur perso _ tresors _)
    |length tresors == 0 = m {environnement = Nothing}  -- Si tous les trésors sont ramassés, on termine le jeu
    |otherwise = m -- Sinon, on continue le jeu
--Il faut ajouter la gestion de la defaite
--Les prints se feront dans la fonction render en fct de Nothing ou Just

updateAllGardes :: Moteur -> Moteur
updateAllGardes moteur@(Moteur _ _ _ Nothing) = moteur  -- Aucun environnement
updateAllGardes moteur@(Moteur p g t (Just env@(Env ecran nbObjets objets emp))) =
  case Map.lookup (OID 1) objets of
    Just (Perso (Personnage _ cibleCoord)) ->
      let -- Mise à jour des objets
          (newObjets, newEmp) = Map.foldrWithKey
            (\oid obj (accObj, accEmp) -> case obj of
                Perso pers@(Personnage G _) ->
                  let newPers@(Personnage _ newCoord) = depGardes pers cibleCoord env
                      accObj' = Map.insert oid (Perso newPers) accObj
                      oldCoord = getCoordPerso pers
                      accEmp' = Map.insert newCoord oid (Map.delete oldCoord accEmp)
                  in (accObj', accEmp')
                _ -> (Map.insert oid obj accObj, accEmp)  -- On copie tel quel les autres objets
            ) --fct anonyme qui s'applique à chaque objets
            (Map.empty, Map.empty) --valeur de depart pour accumulateur
            objets -- On applique la fonction à chaque objet de la map objets

            --newEnv = env { objets = newObjets, emplacements = newEmp }
      in let newEnv = env { objets = newObjets, emplacements = newEmp }
      in moteur { environnement = Just newEnv }

    _ -> moteur  -- Joueur introuvable

-- Fonction utilitaire pour extraire la coordonnée d’un personnage
getCoordPerso :: Personnage -> Coord
getCoordPerso (Personnage _ c) = c
