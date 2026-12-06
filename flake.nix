{
  inputs = {
    flake-utils.url = "github:numtide/flake-utils";
    IParse.url      = "github:indypaige/IParse";
    qik.url         = "github:indypaige/qik";
  };

  outputs        = { flake-utils, IParse, qik, ... }:
    flake-utils.lib.eachDefaultSystem (system: {
      packages.default = qik.lib.${system}.haskell.mk {
        sourceOverrides = {
          IParse = IParse.packages.${system}.default;
        };

        name            = "mime";
        root            = ./.;
      };
    });
}
