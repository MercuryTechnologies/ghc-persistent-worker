# Cabal configuration for local packages
{

  packages = {

    ghc-worker = {
      src = ../ghc-worker;
      cabal = {
        meta.synopsis = "Buck2 GHC persistent worker";
        default-extensions = ["NoFieldSelectors"];
      };
      cabal.ghc-options-exe = [
        "-O2"
        "-threaded"
        "-rtsopts"
        ''"-with-rtsopts=-K512M -I5 -A128M -T -N"''
      ];

      library = {
        enable = true;
        dependencies = [
          "async"
          "aeson"
          "binary"
          "bytestring"
          "buck-worker-grpc"
          "buck-worker-internal"
          "buck-worker-proto"
          "buck-worker-types"
          "containers"
          "deepseq"
          "directory"
          "file-io"
          "ghc"
          "ghc-debug-stub"
          "grapesy"
          "optparse-applicative"
          "os-string"
          "process"
          "stm"
          "text"
          "time"
        ];
      };

      executables.ghc-worker = {
        source-dirs = "app/ghc-worker";
      };

      tests.ghc-worker-test = {
        enable = true;
        dependencies = [
          "aeson"
          "buck-worker-internal"
          "buck-worker-types"
          "bytestring"
          "containers"
          "directory"
          "exceptions"
          "extra"
          "filepath"
          "ghc"
          "ghc-boot"
          "ghc-paths"
          "ghc-worker-test-common"
          "hedgehog"
          "process"
          "stm"
          "tasty"
          "tasty-hedgehog"
          "tasty-hunit"
          "text"
        ];
        source-dirs = "test";
        component = {
          default-extensions = ["NoFieldSelectors"];
          ghc-options = [
            "-threaded"
            "-rtsopts"
            ''"-with-rtsopts=-K512M -I5 -A128M -T -N"''
          ];
        };
      };

    };

    ghc-proxy = {
      src = ../ghc-proxy;
      cabal = {
        meta.synopsis = "Buck2 GHC proxy";
        default-extensions = ["NoFieldSelectors"];
      };
      cabal.ghc-options-exe = [
        "-O2"
        "-threaded"
        "-rtsopts"
        ''"-with-rtsopts=-K512M -I5 -A128M -T -N"''
      ];
      library.enable = false;

      executables.ghc-proxy = {
        source-dirs = "app/ghc-proxy";
        dependencies = [
          "buck-worker-internal"
          "buck-worker-types"
        ];
      };
    };

    buck-proxy = {
      src = ../buck-proxy;
      cabal.meta.synopsis = "Buck2 GHC persistent worker";
      library = {
        enable = true;
        dependencies = [
          "buck-worker-grpc"
          "buck-worker-proto"
          "buck-worker-types"
          "containers"
          "directory"
          "grapesy"
          "optparse-applicative"
          "process"
          "text"
          "unix"
        ];
      };
      executables.buck-proxy = {
        dependencies = [
          "buck-worker-types"
          "optparse-applicative"
          "unix"
        ];
        ghc-options-exe = [
          "-O2"
          "-threaded"
          "-rtsopts"
          ''"-with-rtsopts=-K512M -H -I5 -T -N"''
        ];
        source-dirs = "app/buck-proxy";
      };
    };

    ghc-ui = {
      src = ../ui;
      cabal = {
        meta.synopsis = "Terminal UI for ghc-server";
        default-extensions = ["NoFieldSelectors"];
      };
      library = {
        enable = true;
        dependencies = [
          "aeson"
          "binary"
          "brick"
          "buck-worker-internal"
          "buck-worker-proto"
          "buck-worker-types"
          "bytestring"
          "containers"
          "generic-lens"
          "ghc-debug-brick"
          "directory"
          "filepath"
          "fsnotify"
          "grapesy"
          "lens"
          "microlens-platform"
          "text"
          "time"
          "vty"
        ];
      };
      executable.enable = true;
    };

    buck-worker-internal = {
      src = ../internal;
      cabal.default-extensions = ["NoFieldSelectors"];
      library = {
        enable = true;
        dependencies = [
          "aeson"
          "array"
          "async"
          "buck-worker-types"
          "bytestring"
          "containers"
          "directory"
          "exceptions"
          "extra"
          "flatparse"
          "filepath"
          "file-io"
          "fsnotify"
          "generic-lens"
          "ghc"
          "ghc-boot"
          "ghci"
          "hashable"
          "lens"
          "stm"
          "temporary"
          "text"
          "time"
          "transformers"
          "typed-process"
        ];
        source-dirs = "src";
        ghc-options = ["-O2"];
      };


    };

    buck-worker-proto = {
      src = ../proto;
      library = {
        enable = true;
        dependencies = [
          "bytestring"
          "containers"
          "deepseq"
          "grapesy"
          "lens-family"
          "proto-lens"
          "text"
          "vector"
        ];
        source-dirs = "src";
        ghc-options = ["-O2"];
      };
    };

    buck-worker-types = {
      src = ../types;
      library = {
        enable = true;
        dependencies = [
          "aeson"
          "binary"
          "bytestring"
          "containers"
          "exceptions"
          "extra"
          "filepath"
          "ghc"
          "ghc-paths"
          "os-string"
          "split"
          "text"
        ];
        source-dirs = "src";
        ghc-options = ["-O2"];
      };
    };

    buck-worker-grpc = {
      src = ../grpc;
      library = {
        enable = true;
        dependencies = [
          "aeson"
          "buck-worker-types"
          "buck-worker-proto"
          "bytestring"
          "containers"
          "extra"
          "grapesy"
          "text"
        ];
        source-dirs = "src";
        ghc-options = ["-O2"];
      };
    };

    ghc-worker-test-common = {
      src = ../test-common;
      cabal.default-extensions = ["NoFieldSelectors"];
      library = {
        enable = true;
        dependencies = [
          "aeson"
          "async"
          "buck-worker-internal"
          "buck-worker-types"
          "bytestring"
          "containers"
          "directory"
          "extra"
          "exceptions"
          "file-io"
          "filepath"
          "generic-lens"
          "ghc"
          "ghc-paths"
          "hedgehog"
          "lens"
          "monad-control"
          "mtl"
          "stm"
          "tasty"
          "tasty-hedgehog"
          "temporary"
          "text"
          "time"
          "transformers"
          "typed-process"
        ];
        source-dirs = "lib";
      };
    };

    ghc-server = {
      src = ../ghc-server;
      cabal = {
        meta.synopsis = "Standalone GHC build server and client";
        default-extensions = ["NoFieldSelectors"];
      };
      cabal.ghc-options-exe = [
        "-O2"
        "-threaded"
        "-rtsopts"
        ''"-with-rtsopts=-K512M -I5 -A128M -T -N"''
      ];

      library = {
        enable = true;
        dependencies = [
          "Cabal"
          "Cabal-syntax"
          "aeson"
          "async"
          "binary"
          "buck-worker-grpc"
          "buck-worker-internal"
          "binary"
          "buck-worker-proto"
          "ghc-worker-test-common"
          "buck-worker-types"
          "cabal-install"
          "bytestring"
          "cabal-install"
          "containers"
          "directory"
          "extra"
          "file-io"
          "filepath"
          "ghc"
          "ghc-compact"
          "ghc-paths"
          "ghc-worker"
          "ghc-worker-test-common"
          "ghci"
          "grapesy"
          "lens"
          "mmap"
          "optparse-applicative"
          "parsec"
          "process"
          "silently"
          "stm"
          "text"
          "time"
          "transformers"
          "typed-process"
          "unix"
        ];
      };

      executables.ghc-server = {
        source-dirs = "app/ghc-server";
      };

      executables.ghc-client = {
        source-dirs = "app/ghc-client";
      };

      tests.ghc-server-test = {
        dependencies = [
          "aeson"
          "async"
          "buck-worker-internal"
          "buck-worker-types"
          "bytestring"
          "containers"
          "directory"
          "filepath"
          "ghc"
          "ghc-compact"
          "ghc-server"
          "ghc-worker"
          "ghc-worker-test-common"
          "hedgehog"
          "process"
          "tasty"
          "tasty-hedgehog"
          "temporary"
          "text"
          "typed-process"
          "unix"
        ];
        source-dirs = "test";
        component = {
          default-extensions = ["NoFieldSelectors"];
          ghc-options = [
            "-threaded"
            "-rtsopts"
            ''"-with-rtsopts=-K512M -I5 -A128M -T -N"''
          ];
        };
      };

    };

  };

  cabal = {
    author = "Ian-Woo Kim";
    license = "MIT";
    license-file = "LICENSE";
    meta.maintainer = "ianwookim@gmail.com";
    language = "GHC2021";

    default-extensions = [
      "BlockArguments"
      "DeriveAnyClass"
      "DerivingStrategies"
      "DuplicateRecordFields"
      "LambdaCase"
      "OverloadedLabels"
      "OverloadedLists"
      "NamedFieldPuns"
      "OverloadedRecordDot"
      "OverloadedStrings"
      "QuasiQuotes"
      "RecordWildCards"
      "StrictData"
      "TemplateHaskell"
      "TypeFamilies"
      "DataKinds"
    ];

    ghc-options = [
      "-Wall"
      "-Widentities"
      "-Wincomplete-uni-patterns"
      "-Wmissing-deriving-strategies"
      "-Wredundant-constraints"
      "-Wunused-type-patterns"
      "-Wunused-packages"
    ];

    meta = {

      flags = {

        mwb = {
          description = "Use mwb-customized GHC from January 2026";
          manual = true;
          default = false;
        };

        downsweep-cache = {
          description = "GHC contains the patch for using an old module graph as a cache for downsweep";
          manual = true;
          default = false;
        };

        unit-index = {
          description = "GHC contains the patch for the abstraction of parts of the unit state";
          manual = true;
          default = false;
        };

        linkables = {
          description = "GHC contains the patch for abstract getLinkDeps";
          manual = true;
          default = false;
        };

        ghc-debug = {
          description = "Enable ghc-debug integration";
          manual = true;
          default = false;
        };

        gbc = {
          description = "GHC contains the bytecode artifacts (.gbc) backport";
          manual = true;
          default = false;
        };

      };

      when = [
        {
          condition = "flag(mwb)";
          cpp-options = ["-DMWB" "-DUNIT_INDEX" "-DDOWNSWEEP_CACHE" "-DOSPATH_PKGDB"];
        }
        {
          condition = "flag(downsweep-cache)";
          cpp-options = ["-DDOWNSWEEP_CACHE"];
        }
        {
          condition = "flag(unit-index)";
          cpp-options = ["-DUNIT_INDEX"];
        }
        {
          condition = "flag(linkables)";
          cpp-options = ["-DLINKABLES"];
        }
        {
          condition = "flag(ghc-debug)";
          cpp-options = ["-DGHC_DEBUG"];
        }
        {
          condition = "flag(gbc)";
          cpp-options = ["-DGBC" "-DLINKABLES" "-DOSPATH_PKGDB"];
        }
      ];

    };

  };

}
