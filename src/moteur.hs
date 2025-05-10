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
createBase :: Map Coord Case
createCarte = (Map.fromList ((++) [(C abs ord,Vide)|abs<-[0..(h-1)],ord<-[0..(l-1)]] [(C abs ord,Plateforme)|abs<-[0..(h-1)],ord<-[0]] ))
    where h = 20
          l = 50

createPlateforme :: Integer -> Integer -> Map Coord Case
createPlateforme x y = Map.fromList [(C abs ord,Plateforme)|abs<-[x..(x+4)],ord<-[y]]




initMoteur :: IO Moteur
initMoteur = do
  --let carte = Map.fromList (zip [(C 0 0), (C 11 10), (C 12 10),(C 13 10),(C 12 11)] [Plateforme, Plateforme, Echelle, Vide, Echelle]) -- Exemple de carte
  let carte1 = Map.insert (C 15 0) Echelle createBase -- Exemple de carte
  let carte2 = Map.insert (C 15 1) Echelle (createPlateforme 3 5) -- Exemple de carte
  let carte3 = Map.insert (C 15 2) Echelle (createPlateforme 10 3)
  let carte4 = Map.insert (C 15 3) Echelle (createPlateforme 2 10)
  let carte = Map.union (Map.union (Map.union carte4 carte3) carte2) carte1
  let initPerso = (C 10 11) -- Coordonnées initiales du personnage principal
  let initGardes = [] -- Liste vide de gardes au départ
  let initTresors = [] -- Liste vide de trésors au départ
  --let env1 = initEnv (toInteger 50) (toInteger 20) 
  let env1 = initEnv (toInteger 50) (toInteger 20) initPerso initGardes initTresors carte -- Environnement initial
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
