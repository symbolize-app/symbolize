import Control.Monad.IO.Unlift (MonadUnliftIO)
import Dev.Gen (gen)
import Dev.Gen.ExecSpec qualified as ExecSpec
import Dev.Gen.FileFormat qualified as FileFormat
import Dev.Gen.InterpretSpec qualified as InterpretSpec
import Relude.Function (($), (.))
import Relude.Monad (liftIO)
import Test.Hspec (Spec, context, hspec, specify)

main :: (MonadUnliftIO m) => m ()
main = liftIO . hspec $ do
  spec

spec :: Spec
spec = context "Gen" $ do
  context "gen" $ do
    specify "emits the build graph and Procfile" $
      InterpretSpec.interpret
        gen
        [ ExecSpec.readLines
            ".buckconfig.in"
            [ "[cells]",
              "  root = ."
            ],
          ExecSpec.readTOML
            "workspace.bzl"
            ( FileFormat.Workspace
                { rustMembers = ["lib-foo", "svc-bar"]
                }
            ),
          ExecSpec.readLines
            ".gitignore"
            ["build", "tmp"],
          ExecSpec.readLines
            "Procfile.in"
            ["watchman__server: watchman"],
          ExecSpec.readVendorTargets
            [("foo-bar", "//foo-bar-1.0.0:foo-bar")],
          ExecSpec.readGleamPackages
            [],
          ExecSpec.writeLines
            ".buckconfig"
            [ "[cells]",
              "  root = .",
              "",
              "[project]",
              "  ignore = \\",
              "    .git, \\",
              "    build, \\",
              "    tmp"
            ],
          ExecSpec.writeLines
            "Procfile"
            [ "watchman__server: watchman",
              "lib-foo__test: buck2 run -m $ZERO_WATCHMAN_CLIENT_MODE //dev-watchman-client -- --target //lib-foo:test",
              "svc-bar__test: buck2 run -m $ZERO_WATCHMAN_CLIENT_MODE //dev-watchman-client -- --target //svc-bar:test",
              "svc-bar__run: buck2 run -m $ZERO_WATCHMAN_CLIENT_MODE //dev-watchman-client -- --target //svc-bar --restart"
            ],
          ExecSpec.writeLines
            ".sqlfluffignore"
            ["build", "tmp", "vendor"],
          ExecSpec.writeLines
            "vendor/BUCK"
            [ "load(\"//:rules.bzl\", \"alias\")",
              "",
              "alias(",
              "    name = \"foo-bar\",",
              "    actual = \"//foo-bar-1.0.0:foo-bar\",",
              ")",
              "",
              "alias(",
              "    name = \"foo_bar\",",
              "    actual = \"//foo-bar-1.0.0:foo-bar\",",
              ")"
            ],
          ExecSpec.writeJSON
            ".watchmanconfig"
            ( FileFormat.WatchmanConfig
                { ignoreDirs = ["build", "tmp"]
                }
            )
        ]
        ()
