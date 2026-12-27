let github = owner: repo: rev: sha256: builtins.fetchTarball {
      url = "https://github.com/${owner}/${repo}/archive/${rev}.tar.gz";
      inherit sha256;
    };

    ghcjs-dom = github "ghcjs" "ghcjs-dom" "6524425e63300fbe86453b0153e007ad07e9787e"
      "1hf0mz4vnhl1kpm976mj0l9pxviyg6bi95iy7cgw1fir40pwizis";
    jsaddle = github "ghcjs" "jsaddle" "0d92ead3b39059ee8d2ee8730b29099e73701b6f"
      "1hkskkk5hzvdzz9yk831426b2xppcc05dc5ly08s9rhpff3f9x0m";

in {
  # Waiting for the 0.11.0.0 Hackage release
  reflex = github "reflex-frp" "reflex" "e58274c5cf0738d51da69e5394762790d6351078"
    "0dm1cxkacvfsajlpv198b5xaywww9m9pb22zbgrsks2f1qgndy48";

  # Waiting for the 0.10.0.1 Hackage releases
  # https://github.com/ghcjs/jsaddle-dom/pull/27
  jsaddle-dom = github "ghcjs" "jsaddle-dom" "37a990f15ce15c7b19a4fb9f2d30e5508215f155"
    "1r5xrb6ngz9lahlcffyas1v7zya1j4igdnprbpgzfw0sd2vnbxf3";
  ghcjs-dom-javascript = {
    src = ghcjs-dom + "/ghcjs-dom-javascript";
    condition = "arch(javascript)";
  };

  # These are on Hackage, but the nixpkgs driver would take the versions of
  # nixpkgs, which are too old for reflex-dom-core 0.9.
  ghcjs-dom = ghcjs-dom + "/ghcjs-dom";
  ghcjs-dom-jsaddle = ghcjs-dom + "/ghcjs-dom-jsaddle";
  jsaddle = jsaddle + "/jsaddle";
  jsaddle-warp = {
    src = jsaddle + "/jsaddle-warp";
    condition = "!(arch(javascript) || arch(wasm32))";
  };
  ghcjs-base = {
    src = github "ghcjs" "ghcjs-base" "d011bf93e1609af70c7182054fc3d1f6900e0db4"
      "00kmlaj37apayywrn0pvb59bfh9q1w221vij7fil3483jlqbjnyk";
    condition = "arch(javascript)";
  };
}
