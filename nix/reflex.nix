# Reflex 0.10 supports GHC 9.14; the pinned Hackage snapshot predates it.
builtins.fetchTarball {
  url = "https://hackage.haskell.org/package/reflex-0.10.0.0/reflex-0.10.0.0.tar.gz";
  sha256 = "0k4cib4a9w6pk5x97ga7msr3llb2j9j1wwc9z2gnc59hjmx73d04";
}
