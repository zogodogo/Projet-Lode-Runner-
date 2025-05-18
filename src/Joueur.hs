module Joueur where
import Environnement
import Deplacement
import qualified Data.Map as Map
import Ecran

instance Show Move where
  show _ = "Move <function>"

data Action = Mouvement Move | Creuse Direction|Rien deriving(Show)
data Direction = Gauche | Droite deriving(Show)

--vérifie que l'invariant de la fonction creuse est bien respecté
prop_pre_creuseAGauche::ObjetID->Environnement->Bool
prop_pre_creuseAGauche oid env = case (Map.lookup oid (objets env)) of
                                    Just(Perso(Personnage _ (C abs ord)))-> prop_pre_creuse1 (ecran env) (C (abs-1) (ord-1))
                                    Nothing-> False

--Creuse à la gauche du personnage donné si possible
creuseAGaucheEnv::ObjetID->Environnement->Environnement
creuseAGaucheEnv oid env@(Env ecran nb objets empl) |prop_pre_creuseAGauche oid env = case (Map.lookup oid objets) of
                                                Just (Perso(Personnage _ (C abs ord)))->case (Map.lookup (C (abs-1) ord) (cases ecran)) of
                                                                                            Just(case1)-> if case1==Plateforme||case1==Metal then env 
                                                                                            else 
                                                                                                let reponse = (Env (creuse ecran (C (abs-1) (ord-1))) nb objets empl) in 
                                                                                                case (Map.lookup (C (abs) (ord-1)) (cases ecran)) of
                                                                                                Just(c) -> if c==Plateforme||c==Metal then reponse else case (Map.lookup (C (abs) (ord-1)) empl) of
                                                                                                                                                    Just(oid2)-> if (boolPersonnage oid2 env) then reponse else env
                                                                                                                                                    Nothing-> env 
                                                    |otherwise = env  

-- Post-condition générique de creuseAGaucheEnv
prop_post_creuseAGaucheEnv :: ObjetID -> Environnement -> Bool
prop_post_creuseAGaucheEnv oid env@(Env ecran _ objets _)
  | prop_inv_final_env7 (creuseAGaucheEnv oid env) =
      let Env ecran2 _ _ _ = creuseAGaucheEnv oid env
      in case Map.lookup oid objets of
           Just (Perso (Personnage _ (C abs ord))) ->
             let posCreuse = C (abs-1) (ord-1)
                 caseAvant = Map.lookup posCreuse (cases ecran)
                 caseApres = Map.lookup posCreuse (cases ecran2)
             in  caseApres == (Just (Trou 50) )  || caseApres == caseAvant
           _ -> True 
  | otherwise = False

                                                                                                        
                   
--vérifie que l'invariant de la fonction creuse est bien respecté
prop_pre_creuseADroite::ObjetID->Environnement->Bool
prop_pre_creuseADroite oid env = case (Map.lookup oid (objets env)) of
                                    Just(Perso(Personnage _ (C abs ord)))-> prop_pre_creuse1 (ecran env) (C (abs+1) (ord-1))
                                    Nothing-> False

--Creuse à la droite du personnage donné si possible
creuseADroiteEnv::ObjetID->Environnement->Environnement
creuseADroiteEnv oid env@(Env ecran nb objets empl) = case (Map.lookup oid objets) of
                                                Just (Perso(Personnage _ (C abs ord)))->case (Map.lookup (C (abs+1) ord) (cases ecran)) of
                                                                                            Just(case1)-> if case1==Plateforme||case1==Metal then env 
                                                                                            else 
                                                                                                let reponse = (Env (creuse ecran (C (abs+1) (ord-1))) nb objets empl) in 
                                                                                                case (Map.lookup (C (abs) (ord-1)) (cases ecran)) of
                                                                                                Just(c) -> if c==Plateforme||c==Metal then reponse else case (Map.lookup (C (abs) (ord-1)) empl) of
                                                                                                                                                    Just(oid2)-> if (boolPersonnage oid2 env) then reponse else env
                                                                                                                                                    Nothing-> env 

-- Post-condition générique de creuseADroiteEnv
prop_post_creuseADroiteEnv :: ObjetID -> Environnement -> Bool
prop_post_creuseADroiteEnv oid env@(Env ecran _ objets _)
  | prop_inv_final_env7 (creuseADroiteEnv oid env) =
      let Env ecran2 _ _ _ = creuseADroiteEnv oid env
      in case Map.lookup oid objets of
           Just (Perso (Personnage _ (C abs ord))) ->
             let posCreuse = C (abs+1) (ord-1)
                 caseAvant = Map.lookup posCreuse (cases ecran)
                 caseApres = Map.lookup posCreuse (cases ecran2)
             in  caseApres == Just (Trou 50) || caseApres == caseAvant
           _ -> True
  | otherwise = False

--pre-condition de tombeJoueurEnv
prop_pre_tombeJoueurEnv::ObjetID->Environnement->Bool
prop_pre_tombeJoueurEnv oid env = case (Map.lookup oid (objets env)) of
                                  Just(Perso(Personnage _ (C abs ord)))-> (prop_pre_creuse1 (ecran env) (C abs (ord-1)))&&prop_inv_final_env7 env
                                  Nothing->False

--fonction faisant descendre le joueur d'une case s'il est dans une chute.
tombeJoueurEnv::ObjetID->Environnement->(Environnement,Bool)
tombeJoueurEnv oid env@(Env ecran nb objets empl) = case (Map.lookup oid objets) of
                                                    Just(Perso p@(Personnage _ coord@(C abs ord)))-> case (Map.lookup coord (cases ecran)) of
                                                                                                Just(case1)->if case1==Echelle||case1==Rail then (env,False)
                                                                                                else
                                                                                                    case (Map.lookup (C abs (ord-1)) (cases ecran)) of
                                                                                                    Just(case2)-> if case2==Plateforme||case2==Metal||case2==Echelle then (env,False) 
                                                                                                    else
                                                                                                         let reponse = let modifEmpl = (Map.delete coord (Map.insert (C abs (ord-1)) oid empl)) in let modifObjets = (Map.insert oid (Perso (enBas p ecran)) objets) in (Env ecran nb modifObjets modifEmpl) in
                                                                                                        case (Map.lookup (C (abs) (ord-1)) empl) of
                                                                                                        Just(oid2)-> if (boolPersonnage oid2 env) then (env,False) else (reponse,True)
                                                                                                        Nothing-> (reponse,True)

-- post-condition pour tombeJoueurEnv
prop_post_tombeJoueurEnv :: ObjetID -> Environnement -> Bool
prop_post_tombeJoueurEnv oid env =
  let (env', estTombe) = tombeJoueurEnv oid env in prop_inv_final_env7 env' &&
   case (Map.lookup oid (objets env), Map.lookup oid (objets env')) of
       (Just (Perso (Personnage _ (C abs ord))),
        Just (Perso (Personnage _ (C abs' ord')))) ->
            if estTombe
            then abs == abs' && ord' == ord - 1 
            else abs == abs' && ord' == ord      
       _ -> True  

--pré-condition de la fonction comportementJoueur
prop_pre_comportementJoueur :: Action -> ObjetID -> Environnement -> Bool
prop_pre_comportementJoueur _ oid env =
  case Map.lookup oid (objets env) of
    Just (Perso (Personnage J _)) -> True
    _              -> False

-- Fonction donnant un tour du joueur
comportementJoueur :: Action -> ObjetID -> Environnement -> Environnement
comportementJoueur action oid env =
  let (apresTombe, tomber) = tombeJoueurEnv oid env
      nvEnv = if tomber
              then apresTombe
              else case action of
                     Mouvement move -> deplEnv move oid env
                     Creuse dir     -> case dir of
                                         Gauche -> creuseAGaucheEnv oid env
                                         Droite -> creuseADroiteEnv oid env
                     Rien           -> env
  in nvEnv

--post-condition de la fonction comportementJoueur
prop_post_comportementJoueur :: Action -> ObjetID -> Environnement -> Bool
prop_post_comportementJoueur action oid env =
  let env' = comportementJoueur action oid env
  in case (Map.lookup oid (objets env), Map.lookup oid (objets env')) of
       (Just (Perso (Personnage _ (C abs ord))),
        Just (Perso (Personnage _ (C abs' ord')))) ->
         (abs' == abs && (ord' == ord || ord' == ord - 1)) ||
         (ord' == ord && abs' `elem` [abs - 1, abs, abs + 1]) 
       _ -> True  
