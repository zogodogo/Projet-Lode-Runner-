module Moteur where

import Environnement
import Garde
import Ecran
import Deplacement
import Data.Map(Map)
import qualified Data.Map as Map

import Graphics.Gloss.Interface.IO.Interact

data Etat = Victoire|Defaite|EnCours

data Moteur = Moteur {
  env::Maybe Environnement,
  etat::Etat
}

{-
moteurInitial::Coord->[Coord]->[Coord]->IO Moteur
moteurInitial cperso cgardes ctresors = do
    let cperso = [] in
    let carte1 = Map.insert (C 15 0) Echelle createBase -- Exemple de carte
    let carte2 = Map.insert (C 15 1) Echelle (createPlateforme 3 5) -- Exemple de carte
    let carte3 = Map.insert (C 15 2) Echelle (createPlateforme 10 3)
    let carte4 = Map.insert (C 15 3) Echelle (createPlateforme 2 10)
    let carte = Map.union (Map.union (Map.union carte4 carte3) carte2) carte1
    let environnement = initEnv2 32 18 cperso cgardes ctresors carte
    return (Moteur environnement EnCours)
-}

--fonction créant une matrice ayant en bas une plateforme.
createBase :: Map Coord Case
createBase = (Map.fromList ((++) [(C abs ord,Vide)|abs<-[0..(h-1)],ord<-[0..(l-1)]] [(C abs ord,Plateforme)|abs<-[0..(h-1)],ord<-[0]] ))
    where h = 32 --50
          l = 18 --20 ou 10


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
  let cperso = (C 10 11) -- Coordonnées initiales du personnage principal
  let cgardes = [] -- Liste vide de gardes au départ
  let ctresors = [] -- Liste vide de trésors au départ
  --let env1 = initEnv (toInteger 50) (toInteger 20) 
  let environnement = initEnv2 32 18 cperso cgardes ctresors carte
  return (Moteur environnement EnCours)


handleEvents :: Event -> Moteur -> Moteur
handleEvents _ m = m

update :: Float -> Moteur -> Moteur
update _ m = m -- Met à jour le moteur sans rien faire pour l'instant


endGame :: Moteur -> Moteur
endGame m = m
--Il faut ajouter la gestion de la defaite
--Les prints se feront dans la fonction render en fct de Nothing ou Just

updateAllGardes :: Moteur -> Moteur
updateAllGardes moteur@(Moteur Nothing _) = moteur  -- Aucun environnement
updateAllGardes moteur@(Moteur (Just env@(Env ecran nbObjets objets emp)) _) =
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
      in moteur { env = Just newEnv }

    _ -> moteur  -- Joueur introuvable

-- Fonction utilitaire pour extraire la coordonnée d’un personnage
getCoordPerso :: Personnage -> Coord
getCoordPerso (Personnage _ c) = c
