module Environnement where

import Data.Map
import qualified Data.Map as Map
import Deplacement
import Ecran

data Objet = Perso Personnage | Tresor

newtype ObjetID = OID Integer

data Environnement = Env {
                    ecran::Ecran,
                    objets:: Map ObjetID Objet,
                    emplacements::Map Coord ObjetID 
                    }





