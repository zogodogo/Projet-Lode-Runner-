import Environnement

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
  let initEnv = Env (Ecran 6 6 []) Map.empty Map.empty -- Environnement initial
  return $ Moteur {perso = initPerso, gardes = initGardes, tresors = initTresors, environnement = (Just initEnv)}


update :: Float -> Moteur -> Moteur
update _ m@(Moteur p g t e) = m -- Met à jour le moteur sans rien faire pour l'instant

handleEvents :: Event -> Moteur -> Moteur
handleEvents


endGame :: Moteur -> Moteur
endGame m@(Moteur perso _ tresors _)
    |length tresors == 0 = m {environnement = Nothing}  -- Si tous les trésors sont ramassés, on termine le jeu
    |otherwise = m -- Sinon, on continue le jeu
--Il faut ajouter la gestion de la defaite
--Les prints se feront dans la fonction render en fct de Nothing ou Just
