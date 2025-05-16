module Keyboard where
import Graphics.Gloss.Interface.IO.Interact

import Data.Set (Set)
import qualified Data.Set as S

type Keyboard = Set Key

-- création de la structure d'état de clavier (vide)
initKeyboard :: Keyboard
initKeyboard = S.empty

-- Fonction principale pour savoir si une touche ou un bouton de souris est actuellement appuyée
isKeyDown :: Key -> Keyboard -> Bool
isKeyDown key kbd = S.member key kbd
