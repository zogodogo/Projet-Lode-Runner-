module Moteur where

import Environnement
import Garde
import Ecran
import Deplacement
import Joueur
import Data.Map(Map)
import Keyboard
import qualified Data.Map as Map
import Data.Set
import Data.Set as Set
import Data.Maybe(fromJust)

import Graphics.Gloss.Interface.IO.Interact

data Etat = Victoire|Defaite|EnCours

data Moteur = Moteur {
  env::Maybe Environnement,
  etat::Etat,
  clavier::Keyboard
}

--fonction créant une matrice ayant en bas une plateforme.
createBase :: Map Coord Case
createBase = (Map.fromList ((++) [(C abs ord,Vide)|abs<-[0..(h-1)],ord<-[0..(l-1)]] [(C abs ord,Plateforme)|abs<-[0..(h-1)],ord<-[0]] ))
    where h = 32 --50
          l = 18 --20 ou 10


createPlateforme :: Integer -> Integer -> Map Coord Case
createPlateforme x y = Map.fromList [(C abs ord,Plateforme)|abs<-[x..(x+4)],ord<-[y]]

createRail :: Integer -> Integer -> Map Coord Case
createRail x y = Map.fromList [(C abs ord,Rail)|abs<-[x..(x+7)],ord<-[y]]

createGrandeEchelle :: Integer -> Map Coord Case
createGrandeEchelle x = Map.fromList [(C abs ord,Echelle)|abs<-[x],ord<-[0..(17)]]

createMetal :: Integer -> Integer -> Map Coord Case
createMetal x y = Map.fromList [(C abs ord,Metal)|abs<-[x..(x+4)],ord<-[y]]

initMoteur :: IO Moteur
initMoteur = do
  let clavier = initKeyboard
  --let carte = Map.fromList (zip [(C 0 0), (C 11 10), (C 12 10),(C 13 10),(C 12 11)] [Plateforme, Plateforme, Echelle, Vide, Echelle]) -- Exemple de carte
  let carte1 = Map.insert (C 15 0) Echelle createBase -- Exemple de carte
  let carte2 = Map.insert (C 15 1) Echelle (createPlateforme 3 5) -- Exemple de carte
  let carte3 = Map.insert (C 15 2) Echelle (createPlateforme 10 3)
  let carte4 = Map.insert (C 15 3) Echelle (createPlateforme 2 10)
  let carte5 = Map.union (Map.union (Map.union carte4 carte3) carte2) carte1
  let carteRail = Map.union (createRail 4 7) carte5  -- Exemple de carte
  let carte = Map.union (createGrandeEchelle 3) carteRail 
  let carteBis = Map.union (createGrandeEchelle 18) (createMetal 19 5)
  let carteBis2 = Map.union (createPlateforme 12 6) carteBis
  let carteFinale = Map.union carteBis2 carte
  let cperso = (C 1 1) -- Coordonnées initiales du personnage principal
  let cgardes = [(C 2 11), (C 13 4)] -- Liste vide de gardes au départ
  let ctresors = [(C 5 1)] -- Liste vide de trésors au départ
  --let env1 = initEnv (toInteger 50) (toInteger 20) 
  let environnement = initEnv2 32 18 cperso cgardes ctresors carteFinale
  return (Moteur environnement EnCours clavier)


handleEvents :: Event -> Moteur -> Moteur
handleEvents (EventKey (Char 'q') Down _ _) m@(Moteur (Just env) etat clavier) = m { env = Just (comportementJoueur (Creuse Gauche) (OID 1) env) }
handleEvents (EventKey (Char 'd') Down _ _) m@(Moteur (Just env) etat clavier) = m { env = Just (comportementJoueur (Creuse Droite) (OID 1) env) }
handleEvents (EventKey touche Down _ _) m@(Moteur (Just env) etat clavier) = m{clavier = Set.insert touche clavier}
handleEvents (EventKey touche Up _ _) m@(Moteur (Just env) etat clavier) = m{clavier = Set.delete touche clavier}
handleEvents _ m = m


updateClavier :: Moteur -> Moteur
updateClavier m@(Moteur env etat clavier) = let toucheAppuie = foldl' aux (Char 'p') (Set.fromList [SpecialKey KeyLeft, SpecialKey KeyRight, SpecialKey KeyUp, SpecialKey KeyDown, Char 'q',Char 'd'])
                                                          where aux rep touche = if(isKeyDown touche clavier) then touche else rep 
                                                          in let nvEnv = case toucheAppuie of
                                                                        SpecialKey KeyLeft  -> comportementJoueur (Mouvement (Move aGauche)) (OID 1) (fromJust env)
                                                                        SpecialKey KeyRight -> comportementJoueur (Mouvement (Move aDroite)) (OID 1) (fromJust env)
                                                                        SpecialKey KeyUp    -> comportementJoueur (Mouvement (Move enHaut)) (OID 1) (fromJust env)
                                                                        SpecialKey KeyDown  -> comportementJoueur (Mouvement (Move enBas)) (OID 1) (fromJust env)
                                                                        _ -> comportementJoueur (Rien) (OID 1) (fromJust env)
                                      in (Moteur (Just nvEnv) etat clavier)

--fonction mettant à jour le moteur donné
update::Float->Moteur->Moteur
update _ m@(Moteur _ etat _) = case etat of
                                      Defaite -> m --Afficher "Défaite"
                                      Victoire -> m --Afficher "Victoire"
                                      EnCours -> let nvmoteur = (updateAllGardes(updateClavier m)) in 
                                        (Moteur (env nvmoteur) (modifEtat nvmoteur) (clavier nvmoteur))
                                                 
modifEtat :: Moteur -> Etat
modifEtat (Moteur env EnCours _) = case env of
  Nothing -> Defaite
  Just envi ->
    if countTresor envi == 0 then Victoire
    else case Map.lookup (OID 1) (objets envi) of
      Nothing -> Defaite  -- Joueur disparu
      Just (Perso (Personnage _ (C _ 0))) -> Defaite  -- Joueur bloqué en bas
      Just _ -> if gardeMangeJoueur envi then Defaite else EnCours
modifEtat (Moteur _ etat _) = etat

--Les prints se feront dans la fonction render en fct de Nothing ou Just


gardeMangeJoueur::Environnement->Bool
gardeMangeJoueur env =  Map.foldrWithKey aux False (listePersonnage env) 
                        where aux oid  (Perso (Personnage _ coord)) False = let Just(Perso (Personnage _ coordJoueur)) = (Map.lookup (OID 1) (objets env)) in if (oid/=(OID 1)&&(coord==coordJoueur)) then True else False
                              aux _ _ False = False
                              aux _ _ True = True  
                       


updateAllGardes :: Moteur -> Moteur
updateAllGardes moteur@(Moteur Nothing _ _) = moteur
updateAllGardes moteur@(Moteur (Just env@(Env ecran nbObjets objets emp)) _ _) =
  let ecran' = updateTrous ecran
  in case Map.lookup (OID 1) objets of
    Just (Perso (Personnage _ cibleCoord)) ->
      let env' = env { ecran = ecran' }
      -- Mise à jour des objets
          (newObjets, newEmp) = Map.foldrWithKey
            (\oid obj (accObj, accEmp) -> case obj of
                Perso pers@(Personnage G _) ->
                  let newPers@(Personnage _ newCoord) = depGardes pers cibleCoord env
                      accObj' = Map.insert oid (Perso newPers) accObj
                      oldCoord = getCoordPerso pers
                      accEmp' = Map.insert newCoord oid (Map.delete oldCoord accEmp)
                  in (accObj', accEmp')
                Perso pers ->
                  let coord = getCoordPerso pers
                  in (Map.insert oid obj accObj, Map.insert coord oid accEmp)  -- On copie tel quel les autres objets
                Tresor -> case Map.foldrWithKey
                  (\coord oid' acc -> if oid == oid' then Just coord else acc) Nothing emp of
                    Just coord -> (Map.insert oid obj accObj, Map.insert coord oid accEmp)
                    Nothing -> (Map.insert oid obj accObj, accEmp) -- On copie tel quel les autres objets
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
