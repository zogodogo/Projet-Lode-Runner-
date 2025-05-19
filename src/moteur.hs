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

data Etat = Victoire|Defaite|EnCours deriving Eq

data Moteur = Moteur {
  env::Maybe Environnement,
  etat::Etat,
  clavier::Keyboard
}

instance Eq Moteur where
  (==) (Moteur maybeEnv1 etat1 clavier1) (Moteur maybeEnv2 etat2 clavier2) =
    maybeEnv1 == maybeEnv2 &&
    etat1     == etat2     &&
    clavier1  == clavier2

--invariant pour un moteur
prop_inv_moteur::Moteur->Bool
prop_inv_moteur (Moteur maybeEnv _ _) = 
  case maybeEnv of
    Just(env)->prop_inv_final_env7 env
    Nothing->False

--fonction créant une matrice ayant en bas une plateforme.
createBase :: Map Coord Case
createBase = (Map.fromList ((++) [(C abs ord,Vide)|abs<-[0..(h-1)],ord<-[0..(l-1)]] [(C abs ord,Plateforme)|abs<-[0..(h-1)],ord<-[0]] ))
    where h = 32
          l = 18

createPlateformeDef :: Integer -> Integer -> Map Coord Case
createPlateformeDef x y = Map.fromList [(C abs ord,Plateforme)|abs<-[x..(x+4)],ord<-[y]]

createPlateformeT :: Integer -> Integer -> Integer -> Map Coord Case
createPlateformeT x y t = Map.fromList [(C abs ord,Plateforme)|abs<-[x..(x+t)],ord<-[y]]

createRailT :: Integer -> Integer -> Integer -> Map Coord Case
createRailT x y t = Map.fromList [(C abs ord,Rail)|abs<-[x..(x+t)],ord<-[y]]

createGrandeEchelle :: Integer -> Map Coord Case
createGrandeEchelle x = Map.fromList [(C abs ord,Echelle)|abs<-[x],ord<-[1..(17)]]

createEchelleT :: Integer -> Integer -> Integer -> Map Coord Case
createEchelleT x y t = Map.fromList [(C abs ord,Echelle)|abs<-[x],ord<-[y..(y+t)]]

createMetalVertical :: Integer -> Integer -> Map Coord Case
createMetalVertical x y = Map.fromList [(C abs ord,Metal)|abs<-[x],ord<-[y..(y+1)]]

--initialisation de la map de notre jeu
initCarte :: Map Coord Case
initCarte = 
  let base = createBase

  in let grandesEchelles = Map.union (createGrandeEchelle 17) (createGrandeEchelle 3)
  in let echellesCoté = Map.union (createEchelleT 0 0 6) (createEchelleT 31 0 4)
  in let echellesMoyennes = Map.union (Map.union (createEchelleT 7 10 5) (createEchelleT 13 10 5)) (Map.union (createEchelleT 28 10 6) (createEchelleT 29 6 3))
  in let echellesPetites = Map.union (Map.union (createEchelleT 6 6 1) (createEchelleT 9 10 0)) (createEchelleT 12 7 0) 
  in let lastEchelles = Map.union (Map.union (createEchelleT 27 4 1) (createEchelleT 28 5 1)) (Map.union (createEchelleT 13 0 3) (createEchelleT 26 1 3))

  in let plateformesUnique = Map.union (createPlateformeT 1 6 1) (createPlateformeT 1 16 1)
  in let plateformesUnique2 = Map.union (Map.union (createPlateformeT 23 15 0) (createPlateformeT 24 14 0))(createPlateformeT 25 13 0) 
  in let plateformesTop = Map.union (createPlateformeT 14 16 2) (createPlateformeDef 18 16)
  in let plateformesCentre = Map.union (Map.union (createPlateformeDef 8 3) (createPlateformeDef 10 5)) (Map.union (createPlateformeDef 21 7) (createPlateformeT 4 14 2)) 
  in let lastPlateformes = Map.union (Map.union (createPlateformeT 8 14 0) (createPlateformeT 29 16 1)) (Map.union (createPlateformeT 9 9 2) (createPlateformeT 8 11 0)) 

  in let railGauche = Map.union (Map.union (createRailT 4 4 3) (createRailT 7 6 2)) (createRailT 13 7 3)
  in let railDroite = Map.union (createRailT 18 10 9) (Map.union (createRailT 26 13 1) (createRailT 30 6 0))

  in let metal = createMetalVertical 29 1

  in let railEchelle = Map.union (Map.union railGauche railDroite) lastEchelles
  in let echelles = Map.union (Map.union grandesEchelles echellesCoté) (Map.union echellesMoyennes echellesPetites)
  in let plateformes = Map.union (Map.union plateformesUnique plateformesUnique2) (Map.union plateformesTop (Map.union plateformesCentre lastPlateformes))
  in let carte1 = Map.union (Map.union plateformes echelles) (Map.union railEchelle base)
  in let carte = Map.union metal carte1 
  in carte


--initialisation de notre moteur pour la fonction play de Gloss
initMoteur :: IO Moteur
initMoteur = do
  let clavier = initKeyboard
  let carte = initCarte -- Exemple de carte
  let cperso = (C 1 1) -- Coordonnées initiales du personnage principal
  let cgardes = [ (C 2 11), (C 30 15)] -- Coordonnées initiales des gardes
  let ctresors = [(C 30 1), (C 30 17), (C 2 17), (C 21 8), (C 10 6)] -- Coordonnées initiales des trésors

  let environnement = initEnv2 32 18 cperso cgardes ctresors carte
  return (Moteur environnement EnCours clavier)

initMoteur2Joueurs :: IO Moteur
initMoteur2Joueurs = do
  let clavier = initKeyboard
  let carte = initCarte -- Exemple de carte
  let cperso = (C 1 1) -- Coordonnées initiales du personnage principal
  let cgardes = [ (C 2 11), (C 30 15)] -- Coordonnées initiales des gardes
  let ctresors = [(C 5 1), (C 30 17)] -- Coordonnées initiales des trésors

  let environnement = initEnv3 32 18 cperso cgardes ctresors carte
  return (Moteur environnement EnCours clavier)

--fonction qui permet de gérer les entrées clavier
handleEvents :: Event -> Moteur -> Moteur
handleEvents (EventKey (Char 'o') Down _ _) m@(Moteur (Just env) _ _) = m { env = Just (comportementJoueur (Creuse Gauche) (OID 1) env) }
handleEvents (EventKey (Char 'p') Down _ _) m@(Moteur (Just env) _ _) = m { env = Just (comportementJoueur (Creuse Droite) (OID 1) env) }
handleEvents (EventKey (Char 'v') Down _ _) m@(Moteur (Just env) _ _) = m { env = Just (comportementJoueur (Creuse Gauche) (OID 2) env) }
handleEvents (EventKey (Char 'n') Down _ _) m@(Moteur (Just env) _ _) = m { env = Just (comportementJoueur (Creuse Droite) (OID 2) env) }
handleEvents (EventKey touche Down _ _) m@(Moteur (Just _) _ clavier) = m{clavier = Set.insert touche clavier}
handleEvents (EventKey touche Up _ _) m@(Moteur (Just _) _ clavier) = m{clavier = Set.delete touche clavier}
handleEvents _ m = m

--post-condition de la fonction handleEvents
prop_post_handleEvents :: Event -> Moteur -> Bool
prop_post_handleEvents evt m@(Moteur maybeEnv _ clavier) =
  let m'@(Moteur maybeEnv' _ clavier') = handleEvents evt m
  in case evt of
    EventKey (Char 'q') Down _ _ ->
      case maybeEnv of
        Just env -> maybeEnv' == Just (comportementJoueur (Creuse Gauche) (OID 1) env)
        Nothing  -> m' == m

    EventKey (Char 'd') Down _ _ ->
      case maybeEnv of
        Just env -> maybeEnv' == Just (comportementJoueur (Creuse Droite) (OID 1) env)
        Nothing  -> m' == m

    EventKey touche Down _ _ ->
      maybeEnv /= Nothing && clavier' == Set.insert touche clavier

    EventKey touche Up _ _ ->
      maybeEnv /= Nothing && clavier' == Set.delete touche clavier

    _ -> m' == m

--pre-condition de la fonction updateClavier
prop_pre_updateClavier::Moteur->Bool
prop_pre_updateClavier m = prop_inv_moteur m

--fonction mettant à jour le moteur, surtout son environnement, en fonction des touches du clavier actionnées
updateClavier :: Moteur -> Moteur
updateClavier (Moteur env etat clavier) = let toucheAppuie = foldl' aux (Char 'y') (Set.fromList [SpecialKey KeyLeft, SpecialKey KeyRight, SpecialKey KeyUp, SpecialKey KeyDown, Char 'o',Char 'p'])
                                                          where aux rep touche = if(isKeyDown touche clavier) then touche else rep 
                                                          in let nvEnv = case toucheAppuie of
                                                                        SpecialKey KeyLeft  -> comportementJoueur (Mouvement (Move aGauche)) (OID 1) (fromJust env)
                                                                        SpecialKey KeyRight -> comportementJoueur (Mouvement (Move aDroite)) (OID 1) (fromJust env)
                                                                        SpecialKey KeyUp    -> comportementJoueur (Mouvement (Move enHaut)) (OID 1) (fromJust env)
                                                                        SpecialKey KeyDown  -> comportementJoueur (Mouvement (Move enBas)) (OID 1) (fromJust env)
                                                                        _ -> comportementJoueur (Rien) (OID 1) (fromJust env)
                                      in (Moteur (Just nvEnv) etat clavier)

--fonction mettant à jour le moteur, surtout son environnement, en fonction des touches du clavier actionnées
updateClavier2 :: Moteur -> Moteur
updateClavier2 (Moteur env etat clavier) = let toucheAppuie = foldl' aux (Char 'y') (Set.fromList [Char 'q',Char 'd',Char 'z',Char 's',Char 'v',Char 'n'])
                                                          where aux rep touche = if(isKeyDown touche clavier) then touche else rep 
                                                          in let nvEnv = case toucheAppuie of
                                                                        Char 'q'  -> comportementJoueur (Mouvement (Move aGauche)) (OID 2) (fromJust env)
                                                                        Char 'd' -> comportementJoueur (Mouvement (Move aDroite)) (OID 2) (fromJust env)
                                                                        Char 'z'    -> comportementJoueur (Mouvement (Move enHaut)) (OID 2) (fromJust env)
                                                                        Char 's'  -> comportementJoueur (Mouvement (Move enBas)) (OID 2) (fromJust env)
                                                                        _ -> comportementJoueur (Rien) (OID 1) (fromJust env)
                                      in (Moteur (Just nvEnv) etat clavier)


--fonction mettant à jour le clavier:2 joueurs
updateClavier2joueurs::Moteur->Moteur
updateClavier2joueurs m = updateClavier2 (updateClavier m)

--fonction mettant à jour le moteur donné
update::Float->Moteur->Moteur
update _ m@(Moteur _ etat _) = case etat of
                                      Defaite -> m --Afficher "Défaite"
                                      Victoire -> m --Afficher "Victoire"
                                      EnCours -> let nvmoteur =updateAllGardes(updateTrous(updateClavier m)) in
                                                --let (etat',oid) = modifEtat nvmoteur in
                                        (Moteur (env nvmoteur) (modifEtat nvmoteur) (clavier nvmoteur))

--fonction mettant à jour le moteur pour 2 joueurs
update2Joueurs::Float->Moteur->Moteur
update2Joueurs _ m@(Moteur _ etat _) = case etat of
                                      Defaite -> m --Afficher "Défaite"
                                      Victoire -> m --Afficher "Victoire"
                                      EnCours -> let nvmoteur =updateAllGardes2(updateTrous(updateClavier2joueurs m)) in
                                                let (etat',oid) = modifEtat2 nvmoteur in 

                                        (Moteur (Just(supprimeJoueur oid (fromJust(env nvmoteur)))) (etat') (clavier nvmoteur))


modifEtat :: Moteur -> Etat
modifEtat (Moteur env EnCours _) = case env of
  Nothing -> Defaite
  Just envi ->
    if countTresor envi == 0 then Victoire
    else case Map.lookup (OID 1) (objets envi) of
      Nothing -> Defaite  -- Joueur disparu
      Just (Perso (Personnage _ (C _ 0))) -> Defaite  -- Joueur bloqué en bas
      --Just _ -> EnCours
      Just _ -> if gardeMangeJoueur envi then Defaite else EnCours
modifEtat (Moteur _ etat _) = etat

-- Retourne l'état de la partie en fonction de ce qu'il se passe dans le moteur et surtout dans l'environnement
modifEtat2 :: Moteur -> (Etat, Maybe ObjetID)
modifEtat2 (Moteur env EnCours _) = case env of
  Nothing -> (Defaite, Nothing)

  Just envi ->
    if countTresor envi == 0
      then (Victoire, Nothing)
      else case Map.lookup (OID 1) (objets envi) of
        Nothing -> case Map.lookup (OID 2) (objets envi) of
          Just (Perso (Personnage _ (C _ 0))) -> (Defaite, Nothing)
          Just _                              -> (EnCours, Just (OID 1))
          Nothing                             -> (Defaite, Nothing)

        Just (Perso (Personnage _ (C _ 0))) -> case Map.lookup (OID 2) (objets envi) of
          Just (Perso (Personnage _ (C _ 0))) -> (Defaite, Nothing)
          Just _                              -> (EnCours, Just (OID 1))
          Nothing                             -> (Defaite, Nothing)

        Just _ ->
          if gardeMangeJoueur envi
            then case Map.lookup (OID 2) (objets envi) of
              Just (Perso (Personnage _ (C _ 0))) -> (Defaite, Nothing)
              Just _                              -> (EnCours, Just (OID 1))
              Nothing                             -> (Defaite, Nothing)
            else case Map.lookup (OID 2) (objets envi) of
              Just (Perso (Personnage _ (C _ 0))) -> (EnCours, Just (OID 2))
              Just _ ->
                if gardeMangeJoueur2 envi
                  then (Defaite, Nothing)
                  else (EnCours, Nothing)
              Nothing -> (EnCours, Just (OID 2))

modifEtat2 (Moteur _ etat _) = (etat, Nothing)





--met à jour le temps restant des trous de la map                       
updateTrous::Moteur->Moteur
updateTrous (Moteur env etat clavier) = Moteur (Just(Env (updateTrousEcran (ecran (fromJust env))) (objets (fromJust env)) (emplacements (fromJust env))))  etat clavier

--met à jour, pour une unité de temps, les gardes
updateAllGardes2 :: Moteur -> Moteur
updateAllGardes2 moteur@(Moteur Nothing _ _) = moteur
updateAllGardes2 moteur@(Moteur (Just env@(Env _ objets emp)) _ _) =
  case Map.lookup (OID 1) objets of
    Just (Perso (Personnage _ cibleCoord)) ->
      let
        -- 1. Extraire les positions d'origine de tous les objets
        coordIndex :: Map ObjetID Coord
        coordIndex = Map.fromList [ (oid, coord) | (coord, oid) <- Map.toList emp ]

        -- 2. Met à jour objets et emplacements
        (objetsTmp, empTmp) = Map.foldrWithKey
          (\oid obj (accObj, accEmp) -> case obj of
              -- Garde : mise à jour coordonnée
              Perso pers@(Personnage (G _) _) ->
                let newPers@(Personnage _ newCoord) = depGardes pers cibleCoord env
                    accObj' = Map.insert oid (Perso newPers) accObj
                    oldCoord = getCoordPerso pers
                    accEmp' = Map.insert newCoord oid (Map.delete oldCoord accEmp)
                in (accObj', accEmp')

              -- Joueur (ou autre personnage)
              Perso pers ->
                let coord = getCoordPerso pers
                in (Map.insert oid obj accObj, Map.insert coord oid accEmp)

              -- On ignore temporairement les trésors ici (les rajoute ensuite)
              Tresor -> (Map.insert oid obj accObj, accEmp)
          )
          (Map.empty, Map.empty)
          objets

        -- 3. Réinsérer tous les trésors à leur coordonnée d'origine
        empFinal = Map.foldrWithKey
          (\oid obj accEmp -> case obj of
              Tresor ->
                case Map.lookup oid coordIndex of
                  Just coord -> Map.insert coord oid accEmp
                  Nothing    -> accEmp
              _ -> accEmp
          )
          empTmp
          objetsTmp

        -- 4. Construction nouvel environnement
        newEnv = env { objets = objetsTmp, emplacements = empFinal }

      in moteur { env = Just newEnv }

    _ -> case Map.lookup (OID 2) objets of
      Just (Perso (Personnage _ cibleCoord)) ->
        let
          -- 1. Extraire les positions d'origine de tous les objets
          coordIndex :: Map ObjetID Coord
          coordIndex = Map.fromList [ (oid, coord) | (coord, oid) <- Map.toList emp ]

          -- 2. Met à jour objets et emplacements
          (objetsTmp, empTmp) = Map.foldrWithKey
            (\oid obj (accObj, accEmp) -> case obj of
                -- Garde : mise à jour coordonnée
                Perso pers@(Personnage (G _) _) ->
                  let newPers@(Personnage _ newCoord) = depGardes pers cibleCoord env
                      accObj' = Map.insert oid (Perso newPers) accObj
                      oldCoord = getCoordPerso pers
                      accEmp' = Map.insert newCoord oid (Map.delete oldCoord accEmp)
                  in (accObj', accEmp')

                -- Joueur (ou autre personnage)
                Perso pers ->
                  let coord = getCoordPerso pers
                  in (Map.insert oid obj accObj, Map.insert coord oid accEmp)

                -- On ignore temporairement les trésors ici (les rajoute ensuite)
                Tresor -> (Map.insert oid obj accObj, accEmp)
            )
            (Map.empty, Map.empty)
            objets

          -- 3. Réinsérer tous les trésors à leur coordonnée d'origine
          empFinal = Map.foldrWithKey
            (\oid obj accEmp -> case obj of
                Tresor ->
                  case Map.lookup oid coordIndex of
                    Just coord -> Map.insert coord oid accEmp
                    Nothing    -> accEmp
                _ -> accEmp
            )
            empTmp
            objetsTmp

          -- 4. Construction nouvel environnement
          newEnv = env { objets = objetsTmp, emplacements = empFinal }

        in moteur { env = Just newEnv }  -- Joueur introuvable

--fonction qui permet de gérer l'affichage de notre jeu
render :: (Int, Int) -> Picture -> Picture -> Picture -> Picture -> Moteur -> Picture
render (_, _) _ _ _ _ (Moteur _ Defaite _) = Pictures [Translate (-100) 0 (Scale 0.5 0.5 (Text "Game Over"))]
render (_, _) _ _ _ _ (Moteur _ Victoire _) = Pictures [Translate (-100) 0 (Scale 0.5 0.5 (Text "You Win!"))]
render (longueurEcran', hauteurEcran') perso perso2 garde tresor (Moteur (Just (Env ecran@(Ecran h l cases) objets emplacements)) _ _) =
  let longueurEcran = fromIntegral longueurEcran'
      hauteurEcran = fromIntegral hauteurEcran'
      hauteurcase = 45
      longueurcase = 45

      -- Positionne une Picture au bon endroit selon Coord
      placeAt :: Coord -> Picture -> Picture
      placeAt (C abs ord) pic =

        let x = fromIntegral abs * longueurcase - (longueurEcran / 2) + 20--hauteurcase - (longueurEcran / 2)
            y = fromIntegral ord * hauteurcase - (hauteurEcran / 2) + 50--longueurcase - (hauteurEcran / 2)
        in Translate x y pic

      -- Affiche les cases de la carte
      drawCases :: Picture
      drawCases = Map.foldrWithKey (drawCase hauteurcase longueurcase hauteurEcran longueurEcran) Blank cases

      drawCase :: Float -> Float -> Float -> Float -> Coord -> Case -> Picture -> Picture
      drawCase hCase lCase lEcran hEcran (C abs ord) caseType acc =

        let x = fromIntegral abs * hCase - (hEcran / 2) + 20--hCase et hEcran
            y = fromIntegral ord * lCase - (lEcran / 2) + 50--lCase et lEcran
            pic = case caseType of
              Vide -> color black $ rectangleSolid hCase lCase
              Plateforme -> color white $ rectangleSolid hCase lCase
              (Trou _) -> color blue $ rectangleSolid hCase lCase
              Echelle -> color red $ rectangleSolid hCase lCase
              Rail -> color yellow $ rectangleSolid hCase lCase
              Metal -> color (greyN 0.5) $ rectangleSolid hCase lCase
        in acc <> Translate x y pic

      -- Affiche tous les personnages (joueur + gardes)
      drawPersos :: Picture
      drawPersos = Map.foldrWithKey drawPerso Blank emplacements

      drawPerso :: Coord -> ObjetID -> Picture -> Picture
      drawPerso coord oid acc =
        case Map.lookup oid objets of
          Just (Perso (Personnage typeP _)) ->
            let pic = case typeP of
                        J -> perso
                        G _ -> garde
            in acc <> placeAt coord pic
          Just Tresor -> let pic = tresor
            in acc <> placeAt coord pic

  in drawCases <> drawPersos

-- Fonction utilitaire pour extraire la coordonnée d’un personnage
getCoordPerso :: Personnage -> Coord
getCoordPerso (Personnage _ c) = c


updateAllGardes :: Moteur -> Moteur
updateAllGardes moteur@(Moteur Nothing _ _) = moteur
updateAllGardes moteur@(Moteur (Just env@(Env _ objets emp)) _ _) =
  case Map.lookup (OID 1) objets of
    Just (Perso (Personnage _ cibleCoord)) ->
      let
        -- 1. Extraire les positions d'origine de tous les objets
        coordIndex :: Map ObjetID Coord
        coordIndex = Map.fromList [ (oid, coord) | (coord, oid) <- Map.toList emp ]

        -- 2. Met à jour objets et emplacements
        (objetsTmp, empTmp) = Map.foldrWithKey
          (\oid obj (accObj, accEmp) -> case obj of
              -- Garde : mise à jour coordonnée
              Perso pers@(Personnage (G _) _) ->
                let newPers@(Personnage _ newCoord) = depGardes pers cibleCoord env
                    accObj' = Map.insert oid (Perso newPers) accObj
                    oldCoord = getCoordPerso pers
                    accEmp' = Map.insert newCoord oid (Map.delete oldCoord accEmp)
                in (accObj', accEmp')

              -- Joueur (ou autre personnage)
              Perso pers ->
                let coord = getCoordPerso pers
                in (Map.insert oid obj accObj, Map.insert coord oid accEmp)

              -- On ignore temporairement les trésors ici (les rajoute ensuite)
              Tresor -> (Map.insert oid obj accObj, accEmp)
          )
          (Map.empty, Map.empty)
          objets

        -- 3. Réinsérer tous les trésors à leur coordonnée d'origine
        empFinal = Map.foldrWithKey
          (\oid obj accEmp -> case obj of
              Tresor ->
                case Map.lookup oid coordIndex of
                  Just coord -> Map.insert coord oid accEmp
                  Nothing    -> accEmp
              _ -> accEmp
          )
          empTmp
          objetsTmp

        -- 4. Construction nouvel environnement
        newEnv = env { objets = objetsTmp, emplacements = empFinal }

      in moteur { env = Just newEnv }

    _ -> moteur  -- Joueur introuvable
