import Test.Hspec
import EcranSpec as ES 
import qualified DeplacementSpec as DS
import qualified GardeSpec as GS

main::IO()
main = hspec $ do
    --ES.ecranSpec
    --DS.deplacementSpec
    GS.gardeSpec
