import Test.Hspec
import EcranSpec as ES 
import qualified DeplacementSpec as DS

main::IO()
main = hpsec $ do
    ES.ecranSpec
    DS.deplacementSpec
