module Dev.Gen
  ( gen,
  )
where

import Control.Applicative ((*>))
import Data.Foldable (foldMap')
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Dev.Gen.Exec qualified as Exec
import Dev.Gen.FileFormat qualified as FileFormat
import Dev.Gen.FilePath (FilePath (FilePath))
import Dev.Gen.Package qualified as Package
import Dev.Gen.Vendor.Target qualified as Target
import Relude.Applicative (pass, (<*>))
import Relude.Base (Type, (/=), (==))
import Relude.Bool (Bool (False, True), not, otherwise, (&&))
import Relude.Container (fromList)
import Relude.Foldable (Foldable, for_, null, toList)
import Relude.Function (const, ($), (.))
import Relude.Functor ((<$>))
import Relude.Monad (Maybe (Just, Nothing), fromMaybe, (=<<))
import Relude.Monoid ((<>))
import Relude.Numeric ((-))
import Relude.String (Text)

type Input :: Type
data Input = Input
  { buckConfigInput :: Vector Text,
    workspace :: FileFormat.Workspace,
    gitIgnore :: Vector Text,
    procfileInput :: Vector Text,
    vendorTargets :: Vector (Text, Text),
    gleamPackages :: Vector FileFormat.GleamPackage
  }

type Output :: Type
data Output = Output
  { buckConfig :: Vector Text,
    gleamBuckFiles :: Vector (FilePath, Vector Text),
    procfile :: Vector Text,
    sqlFluffIgnore :: Vector Text,
    vendorBuck :: Vector Text,
    watchmanConfig :: FileFormat.WatchmanConfig
  }

gen :: Exec.Exec ()
gen = Exec.await . writeFiles . genFiles =<< Exec.await asyncReadFiles

asyncReadFiles :: Exec.ExecConcurrently Input
asyncReadFiles =
  Input
    <$> Exec.async (Exec.readLines ".buckconfig.in")
    <*> Exec.async (Exec.readTOML "workspace.bzl")
    <*> Exec.async (Exec.readLines ".gitignore")
    <*> Exec.async (Exec.readLines "Procfile.in")
    <*> Exec.async Exec.readVendorTargets
    <*> Exec.async Exec.readGleamPackages

genFiles :: Input -> Output
genFiles i =
  Output
    { buckConfig = genBuckConfig i.buckConfigInput i.gitIgnore,
      gleamBuckFiles = genGleamBuckFiles i.gleamPackages,
      procfile = genProcfile i.workspace i.procfileInput,
      sqlFluffIgnore = genSqlFluffIgnore i.gitIgnore,
      vendorBuck = Target.genVendorBuck i.vendorTargets,
      watchmanConfig = genWatchmanConfig i.gitIgnore
    }

writeFiles :: Output -> Exec.ExecConcurrently ()
writeFiles o =
  pass
    *> Exec.async (Exec.writeLines ".buckconfig" o.buckConfig)
    *> asyncWriteAll Exec.writeLines o.gleamBuckFiles
    *> Exec.async (Exec.writeLines "Procfile" o.procfile)
    *> Exec.async (Exec.writeLines ".sqlfluffignore" o.sqlFluffIgnore)
    *> Exec.async (Exec.writeLines "vendor/BUCK" o.vendorBuck)
    *> Exec.async (Exec.writeJSON ".watchmanconfig" o.watchmanConfig)

genGleamBuckFiles ::
  Vector FileFormat.GleamPackage ->
  Vector (FilePath, Vector Text)
genGleamBuckFiles pkgs =
  genGleamBuckFile <$> pkgs

genGleamBuckFile :: FileFormat.GleamPackage -> (FilePath, Vector Text)
genGleamBuckFile pkg =
  ( FilePath (pkg.dir <> "/BUCK"),
    genGleamBuck pkg
  )

genGleamBuck :: FileFormat.GleamPackage -> Vector Text
genGleamBuck pkg =
  let header =
        [ "load(\"@dev_buck//:gleam.bzl\", \"gleam_package\")",
          "",
          "gleam_package(",
          "    name = \"" <> pkg.dir <> "\",",
          "    package_name = \"" <> pkg.name <> "\","
        ]
      depsSection =
        if null pkg.deps
          then []
          else
            ["    deps = ["]
              <> ["        \"" <> d <> "\"," | d <- toList pkg.deps]
              <> ["    ],"]
      footer =
        [ ")",
          ""
        ]
      extra
        | pkg.dir == "svc-gateway-guest-run" =
            [ "load(\"@dev_buck//:esbuild.bzl\", \"esbuild_manifest\")",
              "",
              "esbuild_manifest(",
              "    name = \"manifest\",",
              "    mode = \"development\",",
              ")",
              "",
              "esbuild_manifest(",
              "    name = \"manifest-release\",",
              "    mode = \"production\",",
              ")",
              ""
            ]
        | pkg.dir == "dev-esbuild" =
            [ "load(\"@prelude//rules.bzl\", \"export_file\")",
              "",
              "[",
              "    export_file(",
              "        name = f,",
              "        src = f,",
              "        visibility = [\"PUBLIC\"],",
              "    )",
              "    for f in native.glob([\"query/*.sql\"])",
              "]",
              ""
            ]
        | otherwise = []
   in fromList (header <> depsSection <> footer <> extra)

genProcfile ::
  FileFormat.Workspace ->
  Vector Text ->
  Vector Text
genProcfile workspace procfileInput =
  procfileInput
    <> foldMap'
      ( \member ->
          Vector.catMaybes
            [ Just $
                member
                  <> "__test: buck2 run -m $ZERO_WATCHMAN_CLIENT_MODE //dev-watchman-client -- --target //"
                  <> member
                  <> ":test",
              whenTrue
                (Package.isRustService member)
                $ member
                  <> "__run: buck2 run -m $ZERO_WATCHMAN_CLIENT_MODE //dev-watchman-client -- --target //"
                  <> member
                  <> " --restart"
            ]
      )
      workspace.rustMembers

genSqlFluffIgnore :: Vector Text -> Vector Text
genSqlFluffIgnore gitIgnore = Vector.snoc gitIgnore "vendor"

genWatchmanConfig :: Vector Text -> FileFormat.WatchmanConfig
genWatchmanConfig gitIgnore =
  FileFormat.WatchmanConfig
    { ignoreDirs = gitIgnore
    }

asyncWriteAll ::
  (Foldable t) =>
  (FilePath -> a -> Exec.Exec ()) ->
  t (FilePath, a) ->
  Exec.ExecConcurrently ()
asyncWriteAll write filePairs =
  for_
    filePairs
    ( \(filePath, file) ->
        Exec.async (write filePath file)
    )

whenTrue :: Bool -> a -> Maybe a
whenTrue True = Just
whenTrue False = const Nothing

genBuckConfig :: Vector Text -> Vector Text -> Vector Text
genBuckConfig buckConfigInput gitIgnore =
  buckConfigInput
    <> [ "",
         "[project]",
         "  ignore = \\"
       ]
    <> genIgnores
  where
    normalize t = fromMaybe t (Text.stripPrefix "/" t)
    cleanGit =
      Vector.cons
        ".git"
        ( Vector.map
            normalize
            ( Vector.filter
                (\t -> not (Text.null t) && not (Text.isPrefixOf "#" t) && t /= ".git" && t /= "/.git")
                gitIgnore
            )
        )
    len = Vector.length cleanGit
    genIgnores =
      Vector.imap
        ( \i item ->
            "    " <> item <> if i == (len - 1) then "" else ", \\"
        )
        cleanGit
