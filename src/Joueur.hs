module Joueur where
import Environnement
import Deplacement
import qualified Data.Map as Map
import Ecran

data Action = Mouvement Move | Creuse Direction|Rien
data Direction = Gauche | Droite

--vérifie que l'invariant de la fonction creuse est bien respecté
prop_pre_creuseAGauche1::ObjetID->Environnement->Bool
prop_pre_creuseAGauche1 oid env = case (Map.lookup oid (objets env)) of
                                    Just(Perso(Personnage _ (C abs ord)))-> prop_pre_creuse1 (ecran env) (C (abs-1) (ord-1))
                                    Nothing-> False

--Creuse à la gauche du personnage donné si possible
creuseAGaucheEnv::ObjetID->Environnement->Environnement
creuseAGaucheEnv oid env@(Env ecran nb objets empl) |prop_pre_creuseAGauche1 oid env = case (Map.lookup oid objets) of
                                                Just (Perso(Personnage _ (C abs ord)))->case (Map.lookup (C (abs-1) ord) (cases ecran)) of
                                                                                            Just(case1)-> if case1==Plateforme||case1==Metal then env 
                                                                                            else 
                                                                                                let reponse = (Env (creuse ecran (C (abs-1) (ord-1))) nb objets empl) in 
                                                                                                case (Map.lookup (C (abs) (ord-1)) (cases ecran)) of
                                                                                                Just(c) -> if c==Plateforme||c==Metal then reponse else case (Map.lookup (C (abs) (ord-1)) empl) of
                                                                                                                                                    Just(oid2)-> if (boolPersonnage oid2 env) then reponse else env
                                                                                                                                                    Nothing-> env 
                                                    |otherwise = env                                                                               

--vérifie que l'invariant de la fonction creuse est bien respecté
prop_pre_creuseADroite1::ObjetID->Environnement->Bool
prop_pre_creuseADroite1 oid env = case (Map.lookup oid (objets env)) of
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


--fonction donnant un tour du joueur
comportementJoueur::Action->ObjetID->Environnement->Environnement
comportementJoueur action oid env =  let (apresTombe,tomber) = tombeJoueurEnv oid env in
                                     let nvEnv = if tomber then apresTombe else 
                                                                            case action of
                                                                                Mouvement(move)-> deplEnv move oid env 
                                                                                Creuse(dir)->case dir of
                                                                                            Gauche-> creuseAGaucheEnv oid env
                                                                                            Droite-> creuseADroiteEnv oid env
                                                                                Rien->env
                                    in nvEnv

