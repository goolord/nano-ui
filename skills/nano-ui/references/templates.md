# Starter templates and skeletons

Copy-ready Cabal files, `Main.hs` entry points, app skeletons, component templates, and headless test setups. Every template targets `default-language: GHC2024` and `default-extensions: OverloadedStrings` without imposing extra language extensions.

The repository also ships standalone starter directories under `templates/sdl`, `templates/rgfw`, and `templates/web`, available via Nix flakes:

```sh
nix flake init -t github:goolord/nano-ui#sdl
nix flake init -t github:goolord/nano-ui#rgfw
nix flake init -t github:goolord/nano-ui#web
```

## Desktop SDL3 starter (`nano-ui-sdl`)

### `my-app.cabal`

```cabal
cabal-version:      3.4
name:               my-app
version:            0.1.0.0
license:            MIT
build-type:         Simple

executable my-app
    main-is:            Main.hs
    hs-source-dirs:     app
    default-language:   GHC2024
    default-extensions: OverloadedStrings
    ghc-options:
        -Wall
        -threaded
        -rtsopts
        "-with-rtsopts=-N1 -A64m -I0"
    build-depends:
        base >=4.20 && <4.23,
        nano-ui ^>=0.2,
        nano-ui-sdl ^>=0.2,
        text ^>=2.1
```

Why those GHC/RTS options matter:

- `-threaded`: SDL's event wait is a blocking foreign call. Without `-threaded`, `Task` and `Stream` worker threads stall while the window sits idle.
- `-N1`: Keeps the threaded runtime on one OS capability for the display loop and avoids cross-capability migration overhead.
- `-A64m`: Gives the young generation a 64 MB nursery so ordinary frames do not trigger minor GC pauses.
- `-I0`: Disables GHC's idle GC timer so an idle window wakes zero times and uses 0% CPU.
- Windows release executables can add `if os(windows)` with `ghc-options: -optl-mwindows` to hide the console window, or `-optl-mconsole` when CLI output and `--help` matter.

### `app/Main.hs`

```haskell
module Main (main) where

import Data.Text qualified as T
import NanoUI
import NanoUI.Backend.Sdl (SdlOptions (..), defaultSdlOptions, runSdlApp)

main :: IO ()
main =
  runSdlApp
    defaultSdlOptions
      { sdlWindowSettings =
          defaultWindowSettings
            { wsTitle = "my-app"
            , wsSize = Size 480 280
            }
      }
    appView

appView :: NanoUI ()
appView = columnWith (grow . padAll 24 . gap 16) $ do
  name <- useVar ("world" :: T.Text)
  count <- useVar (0 :: Int)

  heading "Hello, nano-ui"
  textInput name

  rowWith (tight . gap 8 . itemsCenter) $ do
    whenM (button "-") (modifyVar count (subtract 1))
    whenM (styled primary (button "+")) (modifyVar count (+ 1))
    n <- readVar count
    who <- readVar name
    let greeting = if T.null (T.strip who) then "world" else who
    label ("Hello, " <> greeting <> " (" <> T.pack (show n) <> ")")
```

## Zero-SDL RGFW starter (`nano-ui-rgfw`)

Use RGFW when SDL3 and `pkg-config` are unavailable or you want a small standalone OpenGL 3.2 binary with the bundled Cozette bitmap font.

Swap `nano-ui-sdl ^>=0.2` for `nano-ui-rgfw ^>=0.2` in `.cabal`, then:

```haskell
module Main (main) where

import Data.Text qualified as T
import NanoUI
import NanoUI.Backend.Rgfw (RgfwOptions (..), defaultRgfwOptions, runRgfwApp)

main :: IO ()
main =
  runRgfwApp
    defaultRgfwOptions
      { optScale = 2
      , optWindow =
          defaultWindowSettings
            { wsTitle = "my-app"
            , wsSize = Size 480 280
            }
      }
    appView

appView :: NanoUI ()
appView = columnWith (grow . padAll 24 . gap 16) $ do
  count <- useVar (0 :: Int)
  heading "Hello, nano-ui"
  rowWith (tight . gap 8 . itemsCenter) $ do
    whenM (button "-") (modifyVar count (subtract 1))
    whenM (styled primary (button "+")) (modifyVar count (+ 1))
    label . T.pack . show =<< readVar count
```

## Browser WebAssembly starter (`nano-ui-sdl-web`)

### `my-app.cabal`

```cabal
cabal-version:      3.4
name:               my-app
version:            0.1.0.0
license:            MIT
build-type:         Simple

executable my-app
    main-is:            Main.hs
    hs-source-dirs:     app
    default-language:   GHC2024
    default-extensions: OverloadedStrings
    ghc-options:        -Wall
    build-depends:
        base >=4.20 && <4.23,
        nano-ui ^>=0.2,
        nano-ui-sdl-web ^>=0.2,
        text ^>=2.1
    if arch(wasm32)
        default-extensions: JavaScriptFFI
        ghc-options:
            -no-hs-main
            -optl-mexec-model=reactor
            "-optl-Wl,--export=hs_init,--export=nanoMain"
```

### `cabal.project`

```cabal
packages: .

-- Strip unreachable bindings from the linked .wasm module.
package *
  split-sections: True
```

### `app/Main.hs`

```haskell
{-# LANGUAGE CPP #-}

module Main (main) where

import NanoUI
import NanoUI.Backend.SdlWeb (SdlWebOptions (..), defaultSdlWebOptions, runSdlWebApp)

main :: IO ()
main =
  runSdlWebApp
    defaultSdlWebOptions
      { webWindowSettings = defaultWindowSettings {wsTitle = "my-app"}
      }
    appView

#if defined(wasm32_HOST_ARCH)
foreign export javascript "nanoMain" main :: IO ()
#endif

appView :: NanoUI ()
appView = columnWith (grow . padAll 24 . gap 16) (heading "Hello, WebAssembly")
```

To target both desktop SDL3 and browser WebAssembly from one codebase, put the backend-independent view in an internal library depending only on `nano-ui`, pass backend differences (file dialogs, fonts, asset loading) through a plain `Platform` record, and keep two thin `Main.hs` entry points (one importing `NanoUI.Backend.Sdl`, one importing `NanoUI.Backend.SdlWeb`). See `packages/nano-ui-demo/lib/DemoBackend.hs` for this layout.

## Pinning git `main` in `cabal.project`

Released `^>=0.2` packages live on Hackage. To track unreleased commits from git `main`, list the core and any backend or companion subdirs explicitly:

```cabal
packages: .

source-repository-package
  type: git
  location: https://github.com/goolord/nano-ui
  tag: <commit-sha>
  subdir:
    packages/nano-ui
    packages/nano-ui-emit
    packages/nano-ui-ttf
    packages/nano-ui-sdl
```

Backend subdir requirements:

- `nano-ui-sdl` requires `packages/nano-ui`, `packages/nano-ui-emit`, and `packages/nano-ui-ttf` (its `+sdl` flag defaults to `True`).
- `nano-ui-rgfw` requires `packages/nano-ui`, `packages/nano-ui-emit`, and `packages/nano-ui-rgfw-bindings`.
- `nano-ui-sdl-web` requires `packages/nano-ui`, `packages/nano-ui-emit`, and `packages/nano-ui-ttf`.
- Add optional companion packages as needed: `packages/nano-ui-diagrams`, `packages/nano-ui-form`, `packages/nano-ui-markdown`, `packages/nano-ui-shader`, `packages/nano-ui-svg`.
- If `cabal.project` enables `tests: True` globally, also include `packages/nano-ui-shader` (or add `package nano-ui-sdl` with `tests: False`).

## Desktop application skeleton

Structured template for a real multi-pane desktop app: named state record construction without extra extensions, top-level theme, shell layout, unconditional close-confirmation modal, background task, and focus-safe shortcuts at the end of the view.

```haskell
module Main (main) where

import Control.Monad (when)
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import NanoUI
import NanoUI.Backend.Sdl (SdlOptions (..), defaultSdlOptions, runSdlApp)
import NanoUI.Shortcut

data Item = Item
  { itemId :: !Int
  , itemTitle :: !Text
  , itemDetail :: !Text
  }
  deriving (Eq)

data App = App
  { appQuery :: !(Var Text)
  , appCommittedQuery :: !(Var Text)
  , appSelected :: !(Var (Maybe Int))
  , appDirty :: !(Var Bool)
  , appConfirmQuit :: !(Var Bool)
  , appSearchTask :: !(Task Text [Item])
  }

newApp :: IO App
newApp = do
  query <- newVar ""
  committed <- newVar ""
  selected <- newVar Nothing
  dirty <- newVar False
  confirmQuit <- newVar False
  searchTask <- newTask
  pure
    App
      { appQuery = query
      , appCommittedQuery = committed
      , appSelected = selected
      , appDirty = dirty
      , appConfirmQuit = confirmQuit
      , appSearchTask = searchTask
      }

appTheme :: Theme
appTheme =
  (accentColor (colorHex 0x38bdf8) . rounded 4)
    defaultTheme

main :: IO ()
main = do
  app <- newApp
  runSdlApp
    defaultSdlOptions
      { sdlWindowSettings =
          defaultWindowSettings
            { wsTitle = "Workspace"
            , wsSize = Size 1040 680
            , wsMinSize = Just (Size 640 420)
            , wsExitOnCloseRequest = False
            }
      , sdlAppTheme = Just appTheme
      }
    (appView app)

appView :: App -> NanoUI ()
appView app = do
  -- Handle window close requests (true on one frame only).
  closeReq <- winCloseRequested <$> askWindow
  dirty <- readVar (appDirty app)
  when closeReq $
    if dirty then writeVar (appConfirmQuit app) True else quit

  -- Keep background tasks outside conditional tabs or branches.
  committed <- readVar (appCommittedQuery app)
  status <- useTaskStatus (appSearchTask app) committed (runSearch committed)
  let (items, loading) = case status of
        TaskRunning prev -> (fromMaybe [] prev, True)
        TaskDone xs -> (xs, False)
        TaskFailed _ prev -> (fromMaybe [] prev, False)

  -- Main shell: toolbar, split body, status bar.
  searchResp <- columnWith (grow . tight . gap 0) $ do
    sr <- rowWith (fillW . padXY 12 8 . gap 8 . itemsCenter) $ do
      heading "Workspace"
      spacer (Grow 1) Fit
      r <-
        searchInputConfigured'
          defaultSearchInputConfig
            { sicPlaceholder = "Filter items..."
            , sicLayout = fixedW 260
            }
          (appQuery app)
      when (respChanged r) (writeVar (appCommittedQuery app) =<< readVar (appQuery app))
      whenM (styled primary (button "Save")) (writeVar (appDirty app) False)
      pure r
    separator

    rowWith (grow . tight . gap 0) $ do
      -- Sidebar list
      scrollConfigured defaultScrollConfig {scrollBare = True} (fixedW 260 . fillH) $
        columnWith (fillW . padAll 8 . gap 4) $ do
          sel <- readVar (appSelected app)
          for_ items $ \it -> withKey (itemId it) $ do
            let isSel = sel == Just (itemId it)
            whenM (selectableRow isSel (labelWith (fillW . singleLine) (itemTitle it))) $
              writeVar (appSelected app) (Just (itemId it))
      separator

      -- Detail pane
      scrollWith grow $
        columnWith (fillW . padAll 16 . gap 10) $ do
          sel <- readVar (appSelected app)
          case filter (\it -> Just (itemId it) == sel) items of
            (it : _) -> do
              heading (itemTitle it)
              labelWith fillW (itemDetail it)
            [] -> muted "Select an item from the sidebar."

    separator
    rowWith (fillW . padXY 12 6 . gap 8 . itemsCenter) $ do
      scope (when loading spinner)
      muted (T.pack (show (length items)) <> " items")
      spacer (Grow 1) Fit
      muted (if dirty then "Unsaved changes" else "Saved")
    pure sr

  -- Call overlays unconditionally every frame.
  modal (appConfirmQuit app) "Discard unsaved changes?" $ do
    label "Your edits have not been saved."
    rowWith (tight . gap 8 . justifyEnd . fillW) $ do
      whenM (button "Cancel") (writeVar (appConfirmQuit app) False)
      whenM (styled destructive (button "Quit")) quit

  -- Focus-dependent shortcuts run at the end of the view.
  whenM (shortcutOnce (cmdOrCtrl <> key 'f')) (requestFocus (respId searchResp))
  whenM (shortcutOnce (cmdOrCtrl <> key 's')) (writeVar (appDirty app) False)

runSearch :: Text -> IO [Item]
runSearch q =
  let sample =
        [ Item 1 "Alpha" "First item details."
        , Item 2 "Beta" "Second item details."
        ]
      needle = T.toLower (T.strip q)
      hits = filter (\it -> T.null needle || needle `T.isInfixOf` T.toLower (itemTitle it)) sample
   in length hits `seq` pure hits
```

## Elm-style reducer template (`nano-ui-emit`)

Add `nano-ui-emit ^>=0.2` to `build-depends`. `NanoUI.Emit` re-exports all of `NanoUI`.

```haskell
module Main (main) where

import Data.Text (Text)
import Data.Text qualified as T
import NanoUI.Backend.Sdl (SdlOptions (..), defaultSdlOptions, runSdlAppReduce)
import NanoUI.Emit

data Model = Model
  { modelCount :: !Int
  , modelName :: !Text
  }
  deriving (Eq)

data Msg
  = Increment
  | Decrement
  | SetName !Text

update :: Msg -> Model -> Model
update Increment m = m {modelCount = modelCount m + 1}
update Decrement m = m {modelCount = modelCount m - 1}
update (SetName txt) m = m {modelName = txt}

-- Always give emitting views an explicit NanoUIE signature.
view :: Model -> NanoUIE Msg ()
view m = columnWith (grow . padAll 20 . gap 12) $ do
  heading "Profile"
  rowWith (tight . gap 8 . itemsCenter) $ do
    emitWhen (button "-") Decrement
    labelWith (fixedW 48 . alignCenter . fontTabular) (T.pack (show (modelCount m)))
    emitWhen (styled primary (button "+")) Increment
  emitEdited textInput' (modelName m) SetName

main :: IO ()
main =
  runSdlAppReduce
    defaultSdlOptions
      { sdlWindowSettings = defaultWindowSettings {wsTitle = "Elm counter", wsSize = Size 420 220}
      }
    update
    Model {modelCount = 0, modelName = "Ada"}
    view
```

## Reusable component template

Wrap composite controls in one container so they consume a single widget ID in their caller, match the base/primed/`With` naming family, and place the caller's `LayoutModifier` on the left of defaults so caller overrides win:

```haskell
module Components
  ( sectionCard
  , sectionCardWith
  , labeledSlider
  , labeledSlider'
  ) where

import Control.Monad (void)
import Data.Text (Text)
import Data.Text qualified as T
import NanoUI

sectionCard :: Text -> NanoUI a -> NanoUI a
sectionCard = sectionCardWith id

sectionCardWith :: LayoutModifier -> Text -> NanoUI a -> NanoUI a
sectionCardWith mods title body =
  panelWith (mods . fillW . padAll 12 . gap 8) $ do
    heading title
    body

labeledSlider :: Text -> Float -> Float -> Var Float -> NanoUI ()
labeledSlider caption lo hi var = void (labeledSlider' caption lo hi var)

labeledSlider' :: Text -> Float -> Float -> Var Float -> NanoUI Response
labeledSlider' caption lo hi var =
  columnWith (tight . gap 4 . fillW) $ do
    -- Reading after the slider keeps drags to a single pass.
    resp <- slider' lo hi var
    val <- readVar var
    kv caption (T.pack (show (round val :: Int)))
    pure resp
```

## Headless test suite template (`NanoUI.Testing.Sim`)

Zero extra test dependencies: `NanoUI.Testing.Runner` runs named specs with CLI prefix filtering and `--list`.

### `.cabal` test stanza

```cabal
test-suite my-app-test
    type:               exitcode-stdio-1.0
    main-is:            Spec.hs
    hs-source-dirs:     test
    default-language:   GHC2024
    default-extensions: OverloadedStrings
    ghc-options:        -Wall -threaded
    build-depends:
        base >=4.20 && <4.23,
        nano-ui ^>=0.2,
        text ^>=2.1
```

### `test/Spec.hs`

```haskell
module Main (main) where

import Data.IORef (IORef)
import Data.Text qualified as T
import NanoUI
import NanoUI.Testing (Context, newContext)
import NanoUI.Testing.Assert (withInput)
import NanoUI.Testing.Runner (runTests)
import NanoUI.Testing.Sim qualified as Sim

main :: IO ()
main =
  runTests
    [ ("counter-increments", newContext, counterSpec)
    ]

counterView :: NanoUI ()
counterView = rowWith (padAll 8 . gap 8 . itemsCenter) $ do
  n <- useVar (0 :: Int)
  whenM (button "-") (modifyVar n (subtract 1))
  whenM (button "+") (modifyVar n (+ 1))
  label . T.pack . show =<< readVar n

counterSpec :: Context -> IORef Int -> IO ()
counterSpec ctx failed =
  Sim.runSim ctx failed (withInput 320 120) counterView $ do
    Sim.expect "0"
    Sim.click "+"
    Sim.click "+"
    Sim.expect "2"
    Sim.click "-"
    Sim.expect "1"
```

Run a single spec by prefix with `cabal run -v0 my-app-test -- counter-`, or list matching specs with `--list`.
