import Deplacement
import Environnement
import Moteur 

import Data.Map(Map)
import qualified Data.Map as Map


getCoordJoueur :: Moteur -> Maybe Coord
getCoordJoueur moteur = do
    env <- environnement moteur
    let objetsMap = objets env
    case Map.lookup (OID 1) objetsMap of
        Just (Perso (Personnage _ coord)) -> Just coord
        _ -> Nothing

depGardes::Personnage->Coord->Environnement->Environnement
depGardes (Personnage _ (C abs ord)) cible env@(Env ecran@(Ecran _ _ cases) _ emp) = 
    case (Map.lookup (C abs ord) cases) of
        Just x -> case x of
            Echelle -> case (Map.lookup (C abs ord-1) cases) of
                Nothing -> env
                Just y -> if (y==Plateforme||y==Metal)  then depDiagonal (Personnage _ (C abs ord)) cible env 
                            else depEchelle (Personnage _ (C abs ord)) cible env
            Trou -> depSortTrou (Personnage _ (C abs ord)) cible env
            Rail -> depHorizontal (Personnage _ (C abs ord)) cible env
            _ -> case (Map.lookup (C abs ord-1) cases) of
                Nothing -> env
                Just y -> if (y==Plateforme||y==Metal) then depHorizontal (Personnage _ (C abs ord)) cible env
                            else let p@(Personnage _ updatedCoord) = (enBas (Personnage _ (C abs ord)) env) 
                            in let tmp =  delete (C abs ord) (emplacements env) 
                            in env {emplacements = Map.insert updatedCoord (OID 100) tmp} 
                            --on doit trouver un moyen de gerer les IDs des objets
        Nothing -> env


--Quand dans une echelle si perso principal en haut alors monter sinon descendre
depEchelle::Personnage->Coord->Environment->Environnement
depEchelle (Personnage _ (C abs ord)) (Env ecran@(_ _ cases) _ emp) = 


--Quand garde dans rail ou sur non libre alors aller en direction de perso
depHorizontal::Personnage->Coord->Environnement->Environnement

--Quand garde dans echelle et au dessus de case non libre alors direction perso 
-- si dist x plus petite alors dep horizontal sinon depVertical
depDiagonal::Personnage->Coord->Environnement->Environnement

--Quand garde dans un trou depuis assez longtemps il sort en direction du perso
depSortTrou::Personnage->Coord->Environnement->Environnement


















