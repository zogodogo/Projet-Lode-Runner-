module Deplacement where

data Personnage = Joueur Coord| Garde

changeCoord::Coord->Personnage->Personnage
changeCoord c p = Personnage c

