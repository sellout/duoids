### This is a complicated flake. Here’s the rundown:
###
### overlays.default – includes all of the packages from cabal.project
### packages = {
###   default = points to `packages.${defaultGhcVersion}`
###   <ghcVersion>-<cabal-package> = an individual package compiled for one
###                                  GHC version
###   <ghcVersion>-all = all of the packages in cabal.project compiled for one
###                      GHC version
### };
### devShells = {
###   default = points to `devShells.${defaultGhcVersion}`
###   <ghcVersion> = a shell providing all of the dependencies for all
###                  packages in cabal.project compiled for one GHC version
### };
### checks.format = verify that code matches Ormolu expectations
{
  flake-utils,
  flaky,
  flaky-haskell,
  nixpkgs,
  self,
  systems,
}: let
  pname = "duoids";

  supportedSystems = import systems;

  cabalPackages = pkgs: hpkgs:
    flaky-haskell.lib.cabalProject2nix
    ../../cabal.project
    pkgs
    hpkgs
    (old: {
      ## These should match `program-options` in ../../cabal.project.
      configureFlags =
        old.configureFlags
        ++ [
          "--ghc-options=-Werror"
          "--ghc-options=-Wall-missed-specialisations"
          "--ghc-options=-Wmissed-specialisations"
          "--ghc-options=-Wwarn=all-missed-specialisations"
          "--ghc-options=-Wwarn=missed-specialisations"
        ];
    });
in
  {
    schemas = {
      inherit
        (flaky.schemas)
        overlays
        homeConfigurations
        packages
        devShells
        projectConfigurations
        checks
        formatter
        ;
    };

    # see these issues and discussions:
    # - NixOS/nixpkgs#16394
    # - NixOS/nixpkgs#25887
    # - NixOS/nixpkgs#26561
    # - https://discourse.nixos.org/t/nix-haskell-development-2020/6170
    overlays = {
      default = final:
        nixpkgs.lib.composeManyExtensions [
          flaky.overlays.default
          (flaky-haskell.lib.overlayHaskellPackages
            (map self.lib.nixifyGhcVersion
              (self.lib.supportedGhcVersions final.stdenv.hostPlatform.system))
            (final: prev:
              nixpkgs.lib.composeManyExtensions [
                (flaky.overlays.haskellDependencies final prev)
                (self.overlays.haskell final prev)
                (self.overlays.haskellDependencies final prev)
              ]))
        ]
        final;

      haskell = flaky-haskell.lib.haskellOverlay cabalPackages;

      ## NOTE: Dependencies that are overridden because they are broken in
      ##       Nixpkgs should be pushed upstream to Flaky. This is for
      ##       dependencies that we override for reasons local to the project.
      haskellDependencies = final: prev: hfinal: hprev: {};
    };

    homeConfigurations =
      builtins.listToAttrs
      (builtins.map
        (flaky.lib.homeConfigurations.example self [
          ({pkgs, ...}: {
            home.packages = [
              (pkgs.haskell.packages.${
                  self.lib.nixifyGhcVersion
                  (self.lib.systemDefaultGhcVersion pkgs.stdenv.hostPlatform.system)
                }
                .ghcWithPackages (hpkgs: [
                  hpkgs.${pname}
                  hpkgs.algebraic-graph-duoids
                  hpkgs.duoidal-transformers
                ]))
            ];
          })
        ])
        supportedSystems);

    lib = {
      nixifyGhcVersion = version:
        "ghc" + nixpkgs.lib.replaceStrings ["."] [""] version;

      ## TODO: Extract this automatically from `pkgs.haskellPackages`.
      defaultGhcVersion = "9.12.5";

      ## GHC 9.12 and later fail to build on i686-linux (`ld.gold` runs out of
      ## address space linking the compiler).
      systemDefaultGhcVersion = system:
        if system == "i686-linux"
        then "9.10.3"
        else self.lib.defaultGhcVersion;

      ## Test the oldest revision possible for each minor release. If it’s not
      ## available in nixpkgs, test the oldest available, then try an older
      ## one via GitHub workflow. Additionally, check any revisions that have
      ## explicit conditionalization. And check whatever version `pkgs.ghc`
      ## maps to in the nixpkgs we depend on.
      testedGhcVersions = system:
        [
          "9.6.7"
          "9.8.4"
          "9.10.3"
        ]
        ## See `systemDefaultGhcVersion`.
        ++ nixpkgs.lib.optionals (system != "i686-linux") [
          "9.12.3"
          self.lib.defaultGhcVersion
          "9.14.1"
          # "ghcHEAD" # doctest doesn’t work on current HEAD
        ];

      ## The versions that are older than those supported by Nix that we
      ## prefer to test against.
      nonNixTestedGhcVersions = [
        "9.6.1"
        "9.8.1"
        "9.10.1"
        "9.12.1"
        "9.14.1"
      ];

      ## However, provide packages in the default overlay for _every_
      ## supported version.
      supportedGhcVersions = system:
        self.lib.testedGhcVersions system
        ++ nixpkgs.lib.optionals (system != "i686-linux") [
          "9.12.4"
        ];
    };
  }
  // flake-utils.lib.eachSystem supportedSystems
  (system: let
    pkgs = nixpkgs.legacyPackages.${system}.appendOverlays [
      ## NOTE: This uses `self.overlays.default` because packages need to be
      ##       able to find other packages in this flake as dependencies.
      self.overlays.default
    ];
  in {
    packages =
      {
        default =
          self.packages.${system}."${self.lib.nixifyGhcVersion (self.lib.systemDefaultGhcVersion system)}_all";
      }
      // flaky-haskell.lib.mkPackages
      pkgs
      (map self.lib.nixifyGhcVersion (self.lib.supportedGhcVersions system))
      cabalPackages;

    devShells =
      {
        default =
          self.devShells.${system}.${self.lib.nixifyGhcVersion (self.lib.systemDefaultGhcVersion system)};
      }
      // self.projectConfigurations.${system}.devShells
      // flaky-haskell.lib.mkDevShells
      pkgs
      (map self.lib.nixifyGhcVersion (self.lib.supportedGhcVersions system))
      cabalPackages
      (hpkgs:
        [self.projectConfigurations.${system}.packages.path]
        ## NOTE: Haskell Language Server no longer supports GHC <9.6.
        ++ nixpkgs.lib.optional
        (nixpkgs.lib.versionAtLeast hpkgs.ghc.version "9.6"
          ## TODO: With Nixpkgs 25.11, HLS complains about conflicting package
          ##       versions in these combinations, so skip it.
          && !(pkgs.stdenv.hostPlatform.isLinux
            && nixpkgs.lib.versionAtLeast hpkgs.ghc.version "9.8"
            && nixpkgs.lib.versionOlder hpkgs.ghc.version "9.10"))
        hpkgs.haskell-language-server);

    projectConfigurations =
      flaky.lib.projectConfigurations.haskell {inherit pkgs self;};

    checks = self.projectConfigurations.${system}.checks;
    formatter = self.projectConfigurations.${system}.formatter;
  })
