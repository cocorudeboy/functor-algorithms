{ mkDerivation, base, lib, tasty, tasty-hunit }:
mkDerivation {
  pname = "functor-algorithms";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [ base ];
  testHaskellDepends = [ base tasty tasty-hunit ];
  description = "Computer science algorithms implemented using functor algebras";
  license = "unknown";
}
