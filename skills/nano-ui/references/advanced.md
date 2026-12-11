# Advanced subsystems and companion packages

## Custom drawing

Use `customWidget` (from `NanoUI.Widgets.Custom`) with a `CustomWidgetSpec` (`widgetLayout`, `widgetDraw`, `widgetCursor`, `widgetContent`) for full control, `canvas` / `canvasConfigured` for most drawings, or `drawing` for a pure `DrawOp` list. Inside `widgetDraw`, call `runCanvasFor dc` so curve tessellation adapts to display scale; `drawContext` supplies the active theme, font metrics, and hover/press state. The six built-in controls (`knob`, `toggleSwitch`, `progressBar`, `circularProgress`, `spinner`, `sparkline`) serve as reference implementations.

Build vector paths with `NanoUI.Path` (imported qualified as `P`): `P.moveTo`, `P.lineTo`, `P.cubicTo`, `P.arc`, `P.circle`. Fill with `drawPath` / `drawPathWith` (`P.NonZero` or `P.EvenOdd`, painted with `P.Solid` or `P.Linear` gradients) and stroke with `drawStrokePathWith` (`P.Stroke` record for width, caps, joins, and dash patterns). Apply `withTransform` (translate, rotate, scale) and `withClip` to scope transforms and clips. Draw text with `drawText pos alignX alignY txt color`, measuring runs in the view with `lineWidthUi` and `uiFontMetrics` (pure `lineWidth` is only exact for text already shaped). Basic shape helpers include `drawRect`, `drawRoundedRect`, and `drawStrokeRoundedRect` (whose stroke is inset inside the bounds, unlike a centered path stroke).

**Content keys.** Without `widgetContent`, custom widgets rebuild and diff their draw ops every frame. Adding a key skips both rebuild and repaint on unchanged frames, provided the key includes **everything the drawing reads**. Hash numbers with `contentKey [xs]` and arbitrary `Hashable` values with `contentKeyOf [keyPart a, keyPart b]`, folding in colors, text, animation progress, and scroll viewport widths.

**Moving overlays.** A drawing whose layout rectangle stays fixed (such as a drag ghost moved with `pinAt`) receives no layout diff when it moves. Version it explicitly with `drawingVersioned (contentKey [mx, my]) ...` so it does not stay stuck on frame 1.

Custom widgets that accept keyboard input declare their claimed keys via `widgetKeys`, read them with `focusedKeyPressed` or `useKeyNav`, and call `useInputMethod` on every focused frame if they read `inputChars`.

## Tables with Colonnade

`simpleTable headers rows` renders plain text tables. For sortable, virtualized, resizable tables, build columns with `Colonnade` (`headed`, `textCell`, `cellSortNum`, `cellSortInt`, `cellWidget`, `cellWidthText`) and back sort state with a `Var SortCol`:

```haskell
processTable :: [Process] -> Var SortCol -> NanoUI ()
processTable procs sortVar =
  tableConfigured
    defaultTableConfig {tableBare = True}
    (fillW . fixedH 320)
    "procs"
    cols
    procs
    sortVar
  where
    cols =
      mconcat
        [ headed "PID" (\p -> cellSortInt (procPid p) (textCell (T.pack (show (procPid p)))))
        , headed "Name" (textCell . procName)
        , headed "CPU %" (\p -> cellSortNum (procCpu p) (textCell (T.pack (show (procCpu p)))))
        ]
```

Use `table'` / `tableConfigured'` when you need `TableResponse` (column reorder, hidden indices, row click). Attach `cellWidthText` on `cellWidget` cells so double-click auto-fit measures their column width accurately. Set `tableBare = True` when embedding a table inside a panel or pane to avoid double borders.

## Split workspaces (`NanoUI.Widgets.PaneGrid`)

`paneGrid` manages resizable, splittable, dockable pane trees (`GridNode`). Pass `InitialTree (Just root)` for widget-owned layout or `ControlledTree treeVar` to control and persist the tree from a `Var (Maybe GridNode)`:

- Wrap each pane's title bar in `paneDragHandle` so users can drag panes onto other panes (center swaps with `CenterSwap` or merges into native `PaneTabs` with `CenterTab`; edges split; outer margin creates a top-level split).
- Pin sidebars with `pgFixedPanes` so resizing the window adjusts only the main pane.
- Pair `useDrag` with `pgrDropTarget` and call `commitPaneDrop target` on `DragReleased` to dock external tabs or tools into the grid.
- Turn `pgFocusable = False` if pane content needs arrow keys, `m`, `x`, or Escape without the grid intercepting them.

## Drag and drop

- **List reordering:** Render each row's primed `Response` and pass pairs to `useReorder`:

  ```haskell
  chips :: Var [Int] -> NanoUI ()
  chips orderVar = rowWith (gap 6) $ do
    order <- readVar orderVar
    drawn <- forM order $ \i -> (i,) <$> button' (T.pack (show i))
    r <- useReorder order drawn
    writeVar orderVar (reorderOrder r)
  ```

  Check `reorderMoved r` to suppress clicks during a drag, and render from `reorderPreview r` for live shifting.
- **Custom gestures:** Allocate `dragHandle <- newDrag` at setup, call `useDrag dragHandle targets`, and map cursor position to a slot with `insertionIndex`. Commit only on `dragPhase d == DragReleased` (`DragCancelled` fires on Escape or lost capture).
- **OS file/text drops (SDL):** Wrap a target area in `dropZone mods body` (or call `useDrop rect` on a custom region) and inspect `dropHovered` and `dropReceived` / `dropFiles`.

## Images and SVG

- **Scoped lifetimes (preferred):** Allocate `owner <- newImageHandle` during setup and call `useImageRgba owner key w h pixels` inside the view. The atlas slot frees automatically when the key changes or a frame completes without calling `useImageRgba`.
- **Session-wide images:** Allocate an ID with `freshImageId`, upload once via `registerImageRgba iid w h bytes`, and free manually with `releaseImageRgba`.
- **Layout and fitting:** `image mods iid` stretches to its bounds. `imageConfigured` supports CSS-style `ContentFit` (`FitContain`, `FitCover`, `FitFill`, `FitScaleDown`, `FitNone`), alignment, sub-rectangle crop, zoom, opacity, and rotation.
- **SVG icons:** Parse once at setup with `parseSvg :: ByteString -> Either Text Svg` (UTF-8 bytes, not `Text`) or `loadSvg` and render via `svgIcon` / `svgIconConfigured`. Single-color SVGs using `stroke="currentColor"` or `fill="currentColor"` inherit the current text color, so one 24 px icon adapts to any theme or tone.
- **Lazy loading:** Wrap thumbnails in `sensorConfigured` with `sensorAnticipate` to load images shortly before they scroll into view.

## Multi-line text editing

`textArea` edits a `Var Text` by rejoining lines on every edit (fine for short text). For files and code buffers, use `textAreaDocument` with a `Var TextDocument` (from `NanoUI.Widgets.TextDocument`), which shares unchanged lines across edits; flatten to `Text` with `documentText` only when saving. Keyboard edits, right-click menus, and programmatic `runTextCommand wid cmd` calls (`Undo`, `InsertText`, and so on) all share a single undo stack, and `textCanUndo (respId resp)` drives Edit menu state. Overwriting the `Var` directly clears the undo history.

## Window management

- Configure initial windows with `WindowSettings` (`wsTitle`, logical `wsSize`, `wsMinSize`, window mode, transparency).
- Inside a view, `askWindow` reads live `WindowState` and triggers redraws whenever window metadata changes. Declarative setters (`setWindowTitle`, `setWindowMode`, and so on) are no-ops when unchanged and safe to call every frame; imperative commands (`resizeWindow`, `maximizeWindow`, and so on) run every time and belong behind events.
- **Close confirmation:** Set `wsExitOnCloseRequest = False`, watch `winCloseRequested <$> askWindow` (true for one frame only), copy it into a `Var` to open a confirmation `modal`, and call `quit` once confirmed.
- **Multiple windows:** Call `nativeWindow openVar settings body` unconditionally every frame like `modal`. Each window has independent focus and widget state, re-evaluates its `body` after `Var` changes and parent frames (so closures over parent bindings stay fresh), and closes only itself on `quit`. Supported on SDL and RGFW (ignored on headless `NanoUI.Testing` and unavailable in browser builds).
- **Screenshots:** `requestScreenshot` (callback after present), `askScreenshot` (blocking `IO` trigger for worker threads, never call on the display thread), and `useScreenshot` (keyed `Task` hook).
- **Custom title bars (SDL):** Set `sdlWindowDecorations = DecorationsNone` or `DecorationsFrame`, and pair with `windowCaption` (pass `[respRect ...]` of every interactive control in the title bar) and optionally `windowFrame` from `NanoUI.Chrome`.

## SDL and WebAssembly backend specifics

### SDL3 (`nano-ui-sdl`)

- **Non-blocking native file dialogs:** `askOpenFileDialog`, `askSaveFileDialog`, and `askOpenFolderDialog` return a `FileDialogId` immediately. Keep it in a `Var (Maybe FileDialogId)` allocated at setup, and poll it with `useFileDialog dialogVar onPaths` (which delivers results once and restores focus):

  ```haskell
  useFileDialog openDlg (traverse_ openFile . listToMaybe)
  whenM (button "Open...") $
    writeVar openDlg . Just =<< askOpenFileDialog defaultFileDialogOptions
  ```

- **External links:** `openUrl` opens a URL or path via the OS default handler (in `IO`). Always validate the URL scheme when opening untrusted content.
- **Low-level session access:** `askSdlEnv` returns the `SdlEnv` needed for direct `IO` operations (always call on the display thread). Most apps never need it because `setSdlUiScale`, `setSdlUiFont`, `setSdlMonoFont`, `setSdlUiFontSize`, and `windowCaption` work directly as view actions.

### WebAssembly (`nano-ui-sdl-web`)

- Configure with `SdlWebOptions` (`webWindowSettings`, `webTheme`, `webThemeFor`, `webFont`, `webMonoFont`, `webFontService`, `webFontSize`, `webUiScale`). Canvas size tracks the HTML page automatically.
- Browsers expose no font directories: use `WebFontInter` (bundled), `WebFontBytes`, `WebFontUrl` (CORS-enabled), `WebFontInstalled` (Chromium Local Font Access), or set `webFontService = Just Fontsource` so Firefox and Safari can load families by name.
- Browser file pickers use `openWebFiles`, `openWebFolder`, and `saveWebFile` (returning `WebFile` bytes in memory rather than OS paths).
- Add `split-sections: True` in `cabal.project` and export `foreign export javascript "nanoMain" main :: IO ()` under `#if defined(wasm32_HOST_ARCH)`. See `references/templates.md`.

## Fragment shaders (`nano-ui-shader`)

Use `shaderBox` / `shaderConfigured` (from `NanoUI`) for Tier 1 leaf surface fills (zero offscreen targets) and `withShader` for Tier 2 subtree effects (pooled offscreen targets, interactive children preserved). Define custom shaders at top level using `nano-ui-shader` (`import NanoUI.Shader`) so compilation happens once:

- **Uniforms:** Derive `Generic` and `Uniforms` (with `DeriveAnyClass`) on a product record (`Float`, `Int32`, `Word32`, `Bool`, `V2`, `V3`, `V4`, `Color`, `Rect`, `Size`, tuples). Packing uses std140 alignment and drives damage diffing automatically (unchanged uniforms produce zero damage).
- **EDSL authoring:** Enable `OverloadedRecordDot` (`DataKinds` is included in `GHC2024`) to write `surfaceShader`, `colorEffect`, `distortionEffect`, or `layerEffect` (and `*M` variants with `bind`, `selectE`, and bounded `forRange` loops). Project uniform fields (`u.color.rgb`) and vector swizzles (`ctx.uv.yx`) directly with dot syntax; vector-scalar operators are `(*^)`, `(^*)`, `(/^)`, `(+^)`, `(-^)`.
- **Composition:** Fuse compatible effects into one GPU pass with `composeColor`, `composeDistort`, and `distortThenColor`, or chain multi-pass effects with `chainLayer`.
- **Built-in library:** `meshGradient4`, `radialGlow`, `sdfRoundedBox`, `colorWheelHsv`, `noiseGrain`, `checkerboard`, `groupOpacity` (also exports SVG `<g opacity="...">`), `grayscale`, `tint`, `brightnessContrast`, `colorMatrix`, `vignette`, `scanlines`, `waveDistort`, `rippleDistort`, `pixelate`, `boxBlur`, `gaussianBlur`, `dropShadow`, `outerGlow`, `chromaticAberration`.
- **Fallback:** Query live support via `askShaderCapabilities`. Without GPU shader support (such as SDL's software renderer), `shaderConfigured` draws `scFallback` and `withShader` renders its children directly. Under `RenderDriverAuto`, Windows uses native Direct3D 11 + DirectComposition (HLSL shaders and jump-free live resizing, falling back to `"opengl"` GLSL 150 when unavailable), while macOS and Linux prefer SDL 3.4's `"gpu"` driver when available.

## Companion packages

All companion packages version in lockstep at `^>=0.2` and follow the same setup rule: allocate caches and state owners once in `IO` during setup, never inside the view.

### Charts and diagrams (`nano-ui-diagrams`)

Import `NanoUI.Diagrams` (re-exports `NanoUI.Plot`), allocate `cache <- newPlotCache` once at setup, and draw declarative `Chart` values with `plot`:

```haskell
cpuChart :: PlotCache -> [(Double, Double)] -> NanoUI ()
cpuChart cache samples =
  void $ plot cache (fillW . fixedH 220) $
    withGrid GridBoth
      . withXAxis "time (s)"
      . withYAxis "CPU %"
      . withLegend LegendNone
      $ chart [line "cpu" samples]
```

Series constructors: `line`, `scatter`, `area`, `step` (over `[(Double, Double)]`) and `bar` (over `[(Text, Double)]`), modified with `withColor`, `withStrokeWidth`, `withMarker`, and `withBaseline`. Inspect the nearest point under the pointer via `plotHover` on the returned `PlotResponse`. Embed arbitrary `diagrams-lib` values with `diagram` (or `diagramWithKeyAndEnvelope` when content changes dynamically); convert theme colors with `colourOf`.

### Validated forms (`nano-ui-form`)

Import `NanoUI.Form`, allocate `formOwner <- newFormState` once at setup, and build applicative `Form Text a` values:

```haskell
data Signup = Signup !Text !Text

signupForm :: Form Text Signup
signupForm =
  Signup
    <$> withFieldErrors (inputText "Name" "" `prove` notEmpty "Name is required")
    <*> withFieldErrors (inputText "Email" "" `prove` validEmail (const "Enter a valid email"))

signupView :: FormState -> NanoUI ()
signupView owner = do
  submitted <- nanoFormSubmit owner "signup" "Sign up" signupForm
  for_ submitted $ \(Signup name _) -> label ("Welcome, " <> name)
```

Use `nanoFormLive` for continuous `Maybe a` output while valid, `nanoFormEx` for `FormConfig`, and `inputWidget` to wrap custom `Var a -> NanoUI Response` controls.

### Markdown (`nano-ui-markdown`)

Import `NanoUI.Markdown` and allocate `mdCache <- newMarkdownCache` once at setup. Parse static documents once outside the view with `parseMarkdown`, then render with `markdown mdCache doc` (or `markdownWith mods mdCache doc`), which returns `Maybe Text` for any link clicked that frame. For streamed replies or logs, fold incoming chunks into `emptyMarkdown` using `appendMarkdown` inside `useStream` (batch multiple tokens arriving in one frame into a single `appendMarkdown` call). Override `MarkdownConfig.mdBlock` to customize code blocks or custom elements.

### SVG export (`nano-ui-svg`)

Export raw `DrawOp` lists via `NanoUI.Draw.Svg` (`drawOpsToSvg`), or export full UI frames via `NanoUI.Draw.FrameSvg` (`enableSvgExport ctx` before `runFrame`, then `frameToSvg defaultFrameSvgConfig ctx inp drawData`). Headless `newPixelContext` uses a 16 px monospace grid; run frames inside `withSdl` for real TrueType metrics.
