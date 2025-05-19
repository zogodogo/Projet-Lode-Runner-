import Test.Hspec
import EcranSpec as ES 
import qualified DeplacementSpec as DS
import qualified GardeSpec as GS
import EnvironnementSpec as ENVS
import JoueurSpec
import qualified JoueurSpec as JS
import qualified EnvironnementSpec as ENVS

main::IO()
main = hspec $ do
    ES.ecranSpec
    DS.deplacementSpec
    GS.gardeSpec
    JS.joueurSpec
    ENVS.envSpec
