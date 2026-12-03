# Styling rules, surface routing, and visual design

`nano-ui` has no CSS selectors and no per-widget stylesheets. Appearance flows from a `Theme` holding five surface `Style` records plus semantic colors, adjusted for subtrees with `styled :: (Theme -> Theme) -> NanoUI a -> NanoUI a` or replaced outright with `themed :: Theme -> NanoUI a -> NanoUI a`. Theme scopes affect painting only and never change layout geometry.

## The five surfaces and semantic slots

| Theme field | Modifier | Primary consumers |
| --- | --- | --- |
| `themeButton` | `buttonStyle` | Buttons, icon buttons, toggle buttons (off), selects, checkbox/radio borders and labels, tree labels |
| `themeInput` | `inputStyle` | Text/search/numeric inputs, combo boxes, text areas, sliders, bounded scrollers, checkbox/radio wells |
| `themePanel` | `panelStyle` | Panels, cards, callouts, labels (`styleFg`), tabs (`TabUnderline`/`TabPill`/`TabContained`), tables, sparklines |
| `themePopup` | `popupStyle` | Dropdown menus, context menus, popups, modals, menu items, checkbox/radio outlines inside modals |
| `themeFloatingWindow` | `windowStyle` | Draggable `floatingWindow` panels and inspectors |

Each `Style` holds `styleBg`, `styleFg`, `styleBorder`, `styleBorderWidth`, `styleCornerRadius`, `styleHoverBg`, `styleActiveBg`, and `styleBorderSides`.

Beyond the five surfaces, `Theme` provides shared colors: `themeWindow` (and optional `themePage`, read via `pageBackground`), `themeSeparator`, `themeAccent`, `themeOnAccent`, `themeMuted`, `themeSelection`, `themeFocusRing`, `themeLink`, `themeOverlayDim`, `themeShadow`, `themeDisabledFade`, series colors (`themeRed`, `themeOrange`, `themeYellow`, `themeGreen`, `themePurple` via `themeSeries`), and semantic tones (`themeSuccess`, `themeWarning`, `themeDanger`).

## Widget-to-surface routing matrix

Consult this table before styling a widget with `styled`. Picking the wrong surface slot silently does nothing.

| Widget | Resting fill / well | Border / outline | Text / glyph | Active, focus, and caveats |
| --- | --- | --- | --- | --- |
| `button`, `iconButton` | `themeButton` `styleBg` | `themeButton` `styleBorder` | `themeButton` `styleFg` | Hover `styleHoverBg`, press `styleActiveBg`, focus 2 px `themeFocusRing`. Plain `button` ignores `themeAccent` (use `styled primary`). |
| `toggleButton` | Off: `themeButton`; On: `toneColor` | Off: `themeButton`; On: `toneColor` | Off: `themeButton`; On: `readableOn` | Active state overwrites `buttonStyle` colors with its `Tone`. |
| `checkbox`, `radio` | Unchecked well: `themeInput` `styleBg` | `themeButton` `styleBorder` (`themePopup` inside `modal`) | `themeButton` `styleFg` (`themePopup` inside `modal`) | Checked fill/mark: `themeAccent` + `themeOnAccent`. `buttonStyle (background ...)` is stripped. |
| `select` | `themeButton` `styleBg` | `themeButton` `styleBorder` | `themeButton` `styleFg` (text and chevron) | Focused border: `themeAccent`. Open menu: `themePopup`. Uses `themeButton`, not `themeInput`. |
| `comboBox` | `themeInput` `styleBg` | `themeInput` `styleBorder` | `themeInput` `styleFg` (chevron 45% lerp to bg) | Focused border `themeAccent`, bg `styleActiveBg`. Menu: `themePopup`. |
| `textInput`, `searchInput`, `numericInput`, `textArea` | `themeInput` `styleBg` | `themeInput` `styleBorder` | `themeInput` `styleFg` (placeholder 40% lerp to bg) | Focused swaps border to `themeAccent` and bg to `styleActiveBg` (no outer focus ring). |
| `slider` | 35% lerp from `themeInput` `styleBg` to `styleBorder` | `themeInput` `styleBorder` (1 px fixed) | Thumb fill: `themeOnAccent` | Filled track: `themeAccent`. Focus: outer `themeFocusRing`. Ignores `borderWidth` and `cornerRadius`. |
| `panel`, `card`, `callout` | `themePanel` `styleBg` | `themePanel` `styleBorder` | Child labels inherit `themePanel` `styleFg` | `callout` / `calloutTone` applies a tinted `panelStyle` to its entire subtree. |
| `label`, `heading`, `kv` | Transparent | None | `themePanel` `styleFg` (overridden by `fontColor` / `fontTone`) | `heading` uses `fontHeading` (medium weight). Font modifiers never cascade from parent containers. |
| `scrollWith` / `scrollConfigured` | Bounded: `themeInput` `styleBg`; `grow`: `pageBackground` | Bounded: `themeInput` `styleBorder`; `grow` or `scrollBare`: none | Scrollbar blends `themeInput` and `themeSeparator` | Scroll well always forces `styleCornerRadius = 0`. |
| `tabs`, `tabBar` | `themePanel` / `themeAccent` | `themePanel` (`TabSegmented` active border uses `themeButton`) | `themePanel` `styleFg` (inactive alpha 175) | Selected indicator: `themeAccent`. `buttonStyle` is ignored on `TabUnderline`, `TabPill`, and `TabContained`. |
| `table`, `simpleTable` | Header: 55% `themePanel` + `themeButton`; rows striped | Outer: `themePanel` (none when `tableBare = True`); dividers `themeSeparator` | Cells `themePanel` `styleFg`; sorted header `themeButton` `styleFg`; unsorted `themeMuted` | Selected row blends 25% toward `themeAccent`. Unsorted headers ignore `buttonStyle (foreground ...)`. |
| `tree` | Even rows blend 25% `themeWindow`; odd 35% `themeButton` over `themePanel` | None (forced 0) | `themeButton` `styleFg` (label and chevron) | Selected row blends 25% toward `themeAccent`. |
| `modal`, `popup`, `menuItem` | `themePopup` `styleBg` (modal scrim: `themeOverlayDim`) | `themePopup` `styleBorder` | `themePopup` `styleFg` | Menu hover falls back to `themeButton` `styleHoverBg` when popup `hoverBg == bg`. Inner `panel`s still read `themePanel`. |
| `toggleSwitch`, `progressBar`, `knob`, `sparkline` | Controls: `themeButton` `styleBg`; `sparkline`: `themePanel` `styleBg` | `themeButton` `styleBorder` (fixed 1 to 1.5 px) | `themeButton` `styleFg` | Active fill/arc/line: `themeAccent` + `themeOnAccent`. Custom canvas paths ignore `cornerRadius` and `borderWidth`. |

## Eight styling traps and their fixes

1. **`checkbox` and `radio` span three surfaces (and shift inside modals).**
   `styled (buttonStyle (background red))` leaves checkboxes unchanged because the unchecked interior comes from `themeInput`, the outline and label come from `themeButton` (or `themePopup` inside a `modal`), and the checked fill comes from `themeAccent`. Style all three:

   ```haskell
   styled
     ( inputStyle (background wellBg)
         . buttonStyle (borderColor ringCol . foreground txtCol)
         . popupStyle (borderColor ringCol . foreground txtCol)
         . accentColor checkCol
     )
     (checkbox "Enable sync" enabledVar)
   ```

2. **`select` and `comboBox` read different surfaces.**
   `select` reads `themeButton`, while `comboBox` reads `themeInput`. Styling a form with `inputStyle` alone leaves every `select` unstyled. Apply shared field styling to both slots:

   ```haskell
   styled (inputStyle fieldStyle . buttonStyle fieldStyle) $ do
     comboBox "Choose..." opts comboVar
     select opts idxVar
   ```

3. **`scrollWith` changes surface depending on sizing.**
   A bounded scroller (`fixedH`, `maxH`) draws a square-cornered, bordered `themeInput` well. A full-viewport scroller (`scrollWith grow`) drops the border and fills with `pageBackground` (`themeWindow` by default, or `themePanel` under `styled panelPage`). Use `scrollConfigured defaultScrollConfig {scrollBare = True} (fixedH 240 . fillW)` when you want a bounded scroller without an inner bordered well, or wrap a `grow` scroller inside a styled `panelWith`.

4. **`callout` tints nested `panel` and `card` children.**
   `callout` and `calloutTone` wrap their body in `styled (panelStyle ...)`, so inner panels inherit the tinted background and border. Save and restore `themePanel` when placing a clean card inside a callout:

   ```haskell
   basePanel <- themePanel <$> uiTheme
   calloutTone Warning $ do
     label "Disk space low"
     styled (\t -> t {themePanel = basePanel}) (card (label "Clean card"))
   ```

5. **`toggleButton` ignores `buttonStyle` when active.**
   While `False`, `toggleButton` uses `themeButton`. While `True`, it overwrites `styleBg`, `styleHoverBg`, `styleBorder`, and `styleFg` from its `Tone` (`toneColor` and `readableOn`). Customize active color via `accentColor` (for `Accent`) or the corresponding theme tone field:

   ```haskell
   styled (buttonStyle (fillColor offBg) . accentColor onBg) $
     toggleButton Accent "Live" liveVar
   ```

6. **`borderWidth` does not add layout padding, and partial borders ignore `cornerRadius`.**
   Borders stroke inset inside the widget rectangle without pushing children inward. Pair thick borders with matching padding (`padAll`, `padLeft`, or `padLRTB`). Drawing fewer than four sides (`borderLeft`, `borderBottom`, `borderSides`) draws flat corners regardless of `cornerRadius`:

   ```haskell
   styled (panelStyle (borderLeft 4 accent)) $
     panelWith (fillW . padLRTB 12 10 8 8) (label "Accent bar clears text")
   ```

7. **Composition order in `(.)` vs. nested `styled`.**
   In `(f . g) x`, `g` runs first and `f` runs second, so the **leftmost** modifier wins in a `(.)` chain (`primary . destructive` resolves to `primary`; `fixedW 110 . fixedW 220` resolves to `110`). In nested `styled outer (styled inner view)`, scopes apply outside in, so the **innermost** scope wins.

8. **`tabs` and `tabBar` read `themePanel`, not `themeButton`.**
   `buttonStyle` has no effect on `TabUnderline`, `TabPill`, or `TabContained`. Style tab strips through `panelStyle` and `accentColor`.

## Building a custom theme

Never construct `Theme { ... }` or `Style { ... }` from scratch: fields are added between versions, and hand-filling 25 fields invites missed hover, selection, or focus colors. Pick one of two patterns instead:

1. **Base16 generator (`NanoUI.Themes`):** Provide 16 `Color` slots in `Base16` and call `themeFromBase16` (auto-detects dark vs. light from luminance), `themeFromBase16Dark`, or `themeFromBase16Light`.
2. **Palette record updating `defaultTheme` or `defaultLightTheme`:** Define a small `Palette` record, construct ONE top-level `appTheme :: Theme` (never rebuild themes inside per-row loops), and derive hover/press shades with `background` (shifts existing hover/press delta) or `fillColor` (derives fresh hover/press tints from foreground and black).

```haskell
module AppTheme
  ( appTheme
  , quiet
  , pillPrimary
  ) where

import NanoUI

data Palette = Palette
  { palWell :: !Color
  , palPanel :: !Color
  , palControl :: !Color
  , palBorder :: !Color
  , palText :: !Color
  , palMuted :: !Color
  , palAccent :: !Color
  }

darkPalette :: Palette
darkPalette =
  Palette
    { palWell = colorHex 0x121316
    , palPanel = colorHex 0x1b1d22
    , palControl = colorHex 0x262a33
    , palBorder = colorHex 0x343946
    , palText = colorHex 0xebedf2
    , palMuted = colorHex 0x969cab
    , palAccent = colorHex 0x38bdf8
    }

appTheme :: Theme
appTheme =
  let p = darkPalette
      panelMod = background (palPanel p) . foreground (palText p) . borderColor (palBorder p) . cornerRadius 4
      btnMod = fillColor (palControl p) . foreground (palText p) . borderColor (palBorder p) . cornerRadius 4
      inpMod = background (palWell p) . foreground (palText p) . borderColor (palBorder p) . cornerRadius 4
      base =
        ( windowColor (palWell p)
            . panelStyle panelMod
            . windowStyle panelMod
            . popupStyle panelMod
            . buttonStyle btnMod
            . inputStyle inpMod
            . accentColor (palAccent p)
            . mutedColor (palMuted p)
        )
          defaultTheme
   in base
        { themeSeparator = palBorder p
        , themeOnAccent = readableOn base (palAccent p)
        }

-- | Borderless secondary/toolbar button that adapts to any base theme.
quiet :: Theme -> Theme
quiet t = (subtle . buttonStyle (foreground (themeMuted t))) t

-- | Rounded primary action button.
pillPrimary :: Theme -> Theme
pillPrimary = buttonStyle (cornerRadius 14) . primary
```

Note the color helper types and the difference between `background` and `fillColor`:

- `colorHex 0x38bdf8` (`0xRRGGBB`) and `colorHexA 0x38bdf8cc` (`0xRRGGBBAA`) take `Word32` numeric literals, not strings; use `colorFromHex :: Text -> Maybe Color` when parsing hex strings at runtime.
- `background c` updates `styleBg` and shifts `styleHoverBg`/`styleActiveBg` by the same relative delta as the previous style. If the previous style was transparent (`subtle`), it falls back to `fillColor`.
- `fillColor c` sets `styleBg = c` and computes fresh hover (+12% toward `styleFg`) and active (+18% toward black) fills. Prefer `fillColor` when recoloring interactive controls from a flat color.
- When you override `themeAccent`, `accentColor c` also updates `themeFocusRing` and recolors `themeSelection` while keeping selection alpha. Check `readableOn theme c` (or `contrastRatio fg bg >= 4.5`) whenever choosing custom label colors over filled backgrounds.

## Visual design rules for desktop apps

Apply these defaults unless the user asks for a different aesthetic:

1. **Keep three clear surface levels.**
   Separate recessed wells (`themeWindow`, `themeInput`), content shelves (`themePanel`, `themeFloatingWindow`, `themePopup`), and raised interactive controls (`themeButton`). Match `themeFloatingWindow` and `themePopup` to `themePanel` (or one subtle step higher) so padded dialog bodies do not show a recessed inner box.
2. **One border owner per seam.**
   Do not stack bordered containers (`panel` inside `card`, bounded `scrollWith` inside `popup`, bordered `table` inside a `panel`). Put one `separator` between adjacent regions, set `scrollBare = True` on embedded scrollers, and set `tableBare = True` on tables inside panes.
3. **Spend accent color with restraint.**
   Use `styled primary` for the single main action in a toolbar or dialog, not for every button in a row. Use `subtle` (or a `quiet` helper) for secondary toolbar actions and icon buttons. Reserve `destructive`, `warning`, and `success` for real risk or status.
4. **Use one spacing grid and strip structural wrapper padding.**
   Pick a 4 px or 8 px rhythm (`gap 8`, `padAll 12` or `16` on content panels, `padXY 12 8` on toolbars). Default containers (`row`, `column`) include 3 px padding and an 8 px gap: put `tight` on structural wrapper rows/columns so nested containers do not accumulate stray 3 px insets.
5. **Align mixed-height rows intentionally.**
   Put `itemsCenter` on toolbars and form rows mixing labels, buttons, and inputs; put `itemsBaseline` on rows aligning large and small text sizes. Remember `alignMiddle` on a `row` centers the row inside its parent, not its children.
6. **Prevent visual jitter in live data.**
   Pin counters, timestamps, and numeric badges with `fixedW` and `fontTabular`. Use `fontMono` for paths, IDs, code, and logs. Give variable-length titles in lists and sidebars `fillW . singleLine` (plus `ellipsisMiddle` for file paths) so one long string never spawns a horizontal scrollbar.
7. **Derive helper styles from theme fields.**
   Write `Theme -> Theme` helpers in terms of `uiTheme` fields (`themeMuted`, `themeAccent`, `toneColor`, `readableOn`) rather than raw RGB literals inside views. Views then stay legible across dark, light, and `followSystemTheme` switches automatically.
8. **Respect system light and dark mode when no fixed palette is requested.**
   Pass `sdlAppThemeFor = Just defaultThemeFor` (or `Just (lightDark myLight myDark)`) in `SdlOptions` (or `optThemeFor` in `RgfwOptions`, `webThemeFor` in `SdlWebOptions`) so the window tracks OS appearance changes live.
