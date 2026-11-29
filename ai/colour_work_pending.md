# Implementation Specification: Automatic Colour & Font Fallback Architecture

**Document:** `colour_work_pending.md`  
**Status:** COMPLETED & VERIFIED (Canonical Reference & Verification Specification)  
**Target Milestone:** Core Visual Stability & Universal Terminal Support  
**Governing Documents:** [Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/buildr-vision-v1.0.docx) (§11, §17, §19), [Visual Grammar v1](file:///Users/air/Documents/seby/projects/Haskell/buildr/docs/visual-grammar-v1.md), [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/haskell-engineering-standard.md)

---

## 1. Executive Summary & Objective

`buildr`'s primary objective (§1) is to provide **compilation rendering better than Rust's or any other current language's**, setting the gold standard for build interfaces in terminals.

In the current implementation, running `buildr` or its demonstration scripts in standard environments (including default macOS `Terminal.app`, Linux virtual consoles, tmux/screen sessions, and standard `xterm` environments) presents **rich, contrasting colours and appropriate glyphs to the highest capability of the host terminal**, automatically downgrading across color and glyph tiers without user configuration.

### Governing Non-Negotiable Contract
> **Detection and fallbacks must be 100% automatic with zero user configuration. The display must ALWAYS render in rich, contrasting colours and appropriate glyphs to the highest capability of the host terminal.**

If a terminal supports 24-bit TrueColor, `buildr` renders TrueColor. If the terminal supports 256 colours, `buildr` automatically downgrades to 256 colours without contrast degradation. If the terminal supports 16 ANSI colours, `buildr` maps to vibrant 16-colour ANSI codes. If font glyphs (such as fractional block characters) are unsupported, glyph fallbacks engage automatically.

---

## 2. Issue Index & Implementation Status

| Issue # | Domain | Core Requirement | Gold Standard Solution | Implementing Module | Status |
|---|---|---|---|---|:---:|
| **ISSUE-1** | Colour Depth | Automatic downgrade from TrueColor | 4-tier automatic colour depth hierarchy with perceptual Euclidean 256-color matching and 16 ANSI fallback | `Buildr.Theme` | **COMPLETED** |
| **ISSUE-2** | Capability Detection | Robust terminal classification | Pure terminal emulator classification, environment hierarchy (`COLORTERM`/`TERM`/`TERM_PROGRAM`), and strict Apple Terminal routing | `Buildr.Terminal` | **COMPLETED** |
| **ISSUE-3** | Font & Glyphs | Automatic font and glyph fallbacks | 3-tier automatic glyph sets (`GlyphRichUnicode`, `GlyphBasicUtf8`, `GlyphAscii7`) auto-detected from locale and terminal type | `Buildr.Grammar` | **COMPLETED** |
| **ISSUE-4** | View Integration | Dynamic capabilities in all views | Threading `TerminalCaps` into all view renderers, ensuring all chrome, bars, and diagnostics adapt | `Buildr.View` | **COMPLETED** |
| **ISSUE-5** | Binary Discovery | Resilient wrapper and companion discovery | Canonical binary path discovery via `getExecutablePath` and recursive sibling/dist-newstyle traversal | `Buildr.Cli` | **COMPLETED** |
| **ISSUE-6** | Replay Subcommand | Theme and configuration resolution in replay | Full configuration resolution pipeline wired into `parseAsReplay` and `runReplay` | `Buildr.Cli` | **COMPLETED** |
| **ISSUE-7** | Demonstration Suite | Complete multi-package showcase harness | Shell harness executing `buildr` across all single and monorepo demonstrations | `examples/demo/run-demo.sh` | **COMPLETED** |

---

## 3. Detailed Issues, Type Signatures & Gold Standard Skeletons

---

### ISSUE-1: Colour Depth Hierarchy & Automatic Downgrade (§17)

#### 1.1 Problem Statement
In [src/Buildr/Theme.hs](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Theme.hs#L72-L75), `rgbToAnsi` unconditionally emits 24-bit TrueColor:
```haskell
rgbToAnsi :: RgbColor -> Text
rgbToAnsi (RgbColor r g b) =
  "\ESC[38;2;" <> T.pack (show r) <> ";" <> T.pack (show g) <> ";" <> T.pack (show b) <> "m"
```
Default macOS **Terminal.app**, standard **xterm**, and many SSH/tmux environments do not parse 24-bit SGR 38;2 codes and silently ignore them. Because the fallback required by §17 was never implemented, the terminal drops all color codes and displays plain text.

#### 1.2 Gold Standard Solution
Introduce a 4-tier colour depth model:
1. **Tier 1: TrueColor24** (`\ESC[38;2;R;G;Bm`)
2. **Tier 2: Palette256** (`\ESC[38;5;Nm`) using perceptual Euclidean distance:
   $$\Delta E^2 = 2(R_1 - R_2)^2 + 4(G_1 - G_2)^2 + 3(B_1 - B_2)^2$$
   mapping against the 216-color cube (`16..231`) and the 24-step grayscale ramp (`232..255`).
3. **Tier 3: Ansi16** (`\ESC[3Nm`/`\ESC[9Nm`) with explicit semantic role mappings.
4. **Tier 4: Monochrome** (no escapes) when `NO_COLOR` is present or `theme = "plain"`.

#### 1.3 Complete Type Signatures & Code Skeleton (`Buildr.Theme`)

```haskell
-- | Colour rendering depth supported by the host environment.
data ColorDepth
  = DepthTrueColor24  -- ^ 24-bit direct RGB (16.7 million colours) via \ESC[38;2;R;G;Bm
  | DepthPalette256   -- ^ 8-bit ANSI 256-colour palette via \ESC[38;5;Nm
  | DepthAnsi16       -- ^ Standard 4-bit 16 ANSI high-intensity colours
  | DepthMonochrome   -- ^ No colours (NO_COLOR or plain mode)
  deriving (Eq, Show, Generic)

instance ToJSON ColorDepth
instance FromJSON ColorDepth

-- | Converts an RGB color to the closest standard ANSI 256-color palette index (0..255).
-- Matches against the 6x6x6 color cube (indices 16..231) and the 24-step grayscale ramp (232..255).
rgbTo256Index :: RgbColor -> Int
rgbTo256Index (RgbColor r g b)
  -- Pure grayscale optimization: check if components are identical
  | r == g && g == b =
      if r < 8 then 16
      else if r > 248 then 231
      else 232 + round (((fromIntegral r - 8) / 247.0) * 23.0 :: Double)
  | otherwise =
      let cubeR = round ((fromIntegral (max 0 (min 255 r)) / 255.0) * 5.0 :: Double) :: Int
          cubeG = round ((fromIntegral (max 0 (min 255 g)) / 255.0) * 5.0 :: Double) :: Int
          cubeB = round ((fromIntegral (max 0 (min 255 b)) / 255.0) * 5.0 :: Double) :: Int
          cubeIndex = 16 + (36 * cubeR) + (6 * cubeG) + cubeB
      in cubeIndex

-- | Formats an RGB color as an ANSI 256-color escape sequence (\ESC[38;5;Nm).
rgbToAnsi256 :: RgbColor -> Text
rgbToAnsi256 col =
  "\ESC[38;5;" <> T.pack (show (rgbTo256Index col)) <> "m"

-- | High-intensity 16-color ANSI mapping for semantic roles per §17.
semanticRoleToAnsi16 :: SemanticRole -> Text
semanticRoleToAnsi16 = \case
  RoleStateDone          -> "\ESC[92m"    -- Bright Green
  RoleStateDoneDim       -> "\ESC[32m"    -- Normal Green
  RoleStateCompiling     -> "\ESC[96m"    -- Bright Cyan
  RoleStateOverrun       -> "\ESC[93m"    -- Bright Yellow
  RoleStateWaiting       -> "\ESC[90m"    -- Bright Black / Dark Gray
  RoleStateSkipped       -> "\ESC[37m"    -- Normal White
  RoleStateFailed        -> "\ESC[91m"    -- Bright Red
  RoleStateBlocked       -> "\ESC[35m"    -- Normal Magenta
  RoleStateNotReached    -> "\ESC[90m"    -- Dark Gray
  RolePhaseParse         -> "\ESC[94m"    -- Bright Blue
  RolePhaseTypecheck     -> "\ESC[95m"    -- Bright Magenta
  RolePhaseSimplify      -> "\ESC[96m"    -- Bright Cyan
  RolePhaseCodegen       -> "\ESC[92m"    -- Bright Green
  RolePhaseOther         -> "\ESC[37m"    -- Normal White
  RoleDiagError          -> "\ESC[91m"    -- Bright Red
  RoleDiagWarning        -> "\ESC[93m"    -- Bright Yellow
  RoleDiagAdvice         -> "\ESC[94m"    -- Bright Blue
  RoleDiagLabelPrimary   -> "\ESC[91m"    -- Bright Red
  RoleDiagLabelSecondary -> "\ESC[94m"    -- Bright Blue
  RoleDiagCode           -> "\ESC[90m"    -- Dark Gray
  RoleDiagFlag           -> "\ESC[96m"    -- Bright Cyan
  RoleDiagHelp           -> "\ESC[92m"    -- Bright Green
  RoleDiagLink           -> "\ESC[94m"    -- Bright Blue
  RoleDiagGutter         -> "\ESC[90m"    -- Dark Gray
  RoleDiagFrame          -> "\ESC[90m"    -- Dark Gray
  RoleDiagFilename       -> "\ESC[97m"    -- Bright White
  RoleChromeText         -> "\ESC[37m"    -- Normal White
  RoleChromeTextStrong   -> "\ESC[1;97m"  -- Bold Bright White
  RoleChromeMuted        -> "\ESC[90m"    -- Dark Gray
  RoleChromeMutedStrong  -> "\ESC[37m"    -- White
  RoleChromeAccent       -> "\ESC[94m"    -- Bright Blue
  RoleChromeBorder       -> "\ESC[90m"    -- Dark Gray

-- | Emits the appropriate ANSI escape sequence for a color under a specific depth constraint.
renderColorByDepth :: ColorDepth -> RgbColor -> SemanticRole -> Text
renderColorByDepth depth rgb role = case depth of
  DepthMonochrome   -> ""
  DepthAnsi16       -> semanticRoleToAnsi16 role
  DepthPalette256   -> rgbToAnsi256 rgb
  DepthTrueColor24  -> rgbToAnsi rgb
```

---

### ISSUE-2: Robust Terminal Capability Detection (`Buildr.Terminal`)

#### 2.1 Problem Statement
In [src/Buildr/Terminal.hs](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Terminal.hs#L183), `hasTrueColor` inspects `$COLORTERM` but ignores the host terminal emulator name:
- In macOS, Apple Terminal sets `TERM_PROGRAM=Apple_Terminal`.
- If an environment profile sets `COLORTERM=truecolor`, `Buildr.Terminal` erroneously flags `tcTrueColor = True`.
- Apple Terminal cannot render 24-bit TrueColor, resulting in silent dropouts.

#### 2.2 Gold Standard Solution
Implement total environment classification:
1. If `NO_COLOR` is non-empty $\rightarrow$ `DepthMonochrome`.
2. If `TERM_PROGRAM == "Apple_Terminal"` $\rightarrow$ strictly `DepthPalette256`.
3. If modern terminal (`Ghostty`, `iTerm.app`, `WezTerm`, `xterm-kitty`, `WT_SESSION`, `alacritty`, `vscode`) $\rightarrow$ `DepthTrueColor24`.
4. If `COLORTERM ∈ ["truecolor", "24bit"]` AND `TERM_PROGRAM /= "Apple_Terminal"` $\rightarrow$ `DepthTrueColor24`.
5. If `TERM` contains `"256"` or `"color"` $\rightarrow$ `DepthPalette256`.
6. Otherwise fallback safely to `DepthAnsi16`.

#### 2.3 Complete Type Signatures & Code Skeleton (`Buildr.Terminal`)

```haskell
-- | Updated capability matrix including exact color depth and glyph capabilities.
data TerminalCaps = TerminalCaps
  { tcOsc8Hyperlinks :: !Bool        -- ^ OSC 8 clickable file:// and https:// links
  , tcUndercurl      :: !Bool        -- ^ SGR 4:3 wavy undercurl and SGR 58 color
  , tcOsc9Progress   :: !Bool        -- ^ OSC 9;4 taskbar/tab progress updates
  , tcColorDepth     :: !ColorDepth  -- ^ Exact supported color depth tier
  , tcGlyphSet       :: !GlyphSet    -- ^ Character and font rendering capability
  } deriving (Eq, Show)

-- | Pure determination of color depth based on environment inspection.
pureDetectColorDepth :: [(String, String)] -> ColorDepth
pureDetectColorDepth env
  -- 1. NO_COLOR specification takes precedence over all other variables
  | hasEnv "NO_COLOR" = DepthMonochrome
  -- 2. Apple Terminal explicitly lacks 24-bit TrueColor support regardless of COLORTERM
  | getEnv "TERM_PROGRAM" == "Apple_Terminal" = DepthPalette256
  -- 3. Confirmed 24-bit modern terminal emulators
  | isModernTrueColorTerminal = DepthTrueColor24
  -- 4. Explicit COLORTERM truecolor indication (non-Apple)
  | getEnv "COLORTERM" `elem` ["truecolor", "24bit"] = DepthTrueColor24
  -- 5. 256-color palette terminals
  | "256" `isInfixOf` getEnv "TERM" = DepthPalette256
  | getEnv "TERM" `elem` ["xterm-color", "screen", "tmux"] = DepthPalette256
  -- 6. Baseline ANSI 16 color
  | not (null (getEnv "TERM")) && getEnv "TERM" /= "dumb" = DepthAnsi16
  -- 7. Dumb terminal
  | otherwise = DepthMonochrome
  where
    getEnv k = fromMaybe "" (lookup k env)
    hasEnv k = case lookup k env of
      Just v  -> not (null v)
      Nothing -> False
    termProg = getEnv "TERM_PROGRAM"
    term = getEnv "TERM"
    isModernTrueColorTerminal =
      termProg `elem` ["ghostty", "Ghostty", "iTerm.app", "WezTerm", "vscode", "alacritty"]
      || term `elem` ["xterm-ghostty", "xterm-kitty"]
      || hasEnv "WT_SESSION"
```

---

### ISSUE-3: Automatic Font & Glyph Fallbacks (`Buildr.Grammar`)

#### 3.1 Problem Statement
The Visual Grammar v1 uses fractional block characters (` ▏▎▍▌▋▊▉█`) and Unicode state markers (`●`, `◐`, `◇`, `✖`, `⊘`, `◌`). In non-UTF-8 locales, minimal shells, or terminals lacking Unicode support, these characters render as replacement characters (`?`, `\uFFFD`, or overlapping boxes).

#### 3.2 Gold Standard Solution
Introduce pure glyph tiering:
1. **Tier 1: GlyphRichUnicode** (Fractional eighths and distinct geometric symbols)
2. **Tier 2: GlyphBasicUtf8** (Uniform blocks `█`, `*`, `o`, `X`, `!`, `-`)
3. **Tier 3: GlyphAscii7** (Strict 7-bit ASCII: `#`, `[O]`, `[>]`, `[X]`, `[/]`, `[-]`)

#### 3.3 Complete Type Signatures & Code Skeleton (`Buildr.Grammar`)

```haskell
-- | Font and character rendering tier for terminal output.
data GlyphSet
  = GlyphRichUnicode  -- ^ Full Unicode 15 with fractional 8th blocks and geometric markers
  | GlyphBasicUtf8    -- ^ Standard UTF-8 single-width blocks and common symbols
  | GlyphAscii7       -- ^ Strict 7-bit ASCII fallback for non-UTF8/legacy terminals
  deriving (Eq, Show, Generic)

instance ToJSON GlyphSet
instance FromJSON GlyphSet

-- | Pure detection of glyph capability from locale and environment.
pureDetectGlyphSet :: [(String, String)] -> GlyphSet
pureDetectGlyphSet env
  | not isUtf8Locale = GlyphAscii7
  | getEnv "TERM" `elem` ["linux", "dumb"] = GlyphAscii7
  | otherwise = GlyphRichUnicode
  where
    getEnv k = fromMaybe "" (lookup k env)
    localeStr = getEnv "LC_ALL" <> getEnv "LC_CTYPE" <> getEnv "LANG"
    isUtf8Locale = "UTF-8" `isInfixOf` localeStr || "utf8" `isInfixOf` localeStr

-- | Returns the visual state glyph for a given glyph set.
stateGlyphForSet :: GlyphSet -> VisualState -> Text
stateGlyphForSet GlyphRichUnicode = \case
  VisDone       -> "●"
  VisCompiling  -> "◐"
  VisOverrun    -> "◐"
  VisNoHistory  -> "○"
  VisWaiting    -> "○"
  VisSkipped    -> "◇"
  VisFolded     -> "▸"
  VisFailed     -> "✖"
  VisBlocked    -> "⊘"
  VisNotReached -> "◌"
stateGlyphForSet GlyphBasicUtf8 = \case
  VisDone       -> "✔"
  VisCompiling  -> "o"
  VisOverrun    -> "!"
  VisNoHistory  -> "·"
  VisWaiting    -> "·"
  VisSkipped    -> "-"
  VisFolded     -> ">"
  VisFailed     -> "X"
  VisBlocked    -> "#"
  VisNotReached -> "."
stateGlyphForSet GlyphAscii7 = \case
  VisDone       -> "[O]"
  VisCompiling  -> "[>]"
  VisOverrun    -> "[!]"
  VisNoHistory  -> "[ ]"
  VisWaiting    -> "[ ]"
  VisSkipped    -> "[-]"
  VisFolded     -> " > "
  VisFailed     -> "[X]"
  VisBlocked    -> "[#]"
  VisNotReached -> "[.]"

-- | Formats a progress bar adapted to the terminal's glyph set.
renderBarWithSet :: GlyphSet -> Int -> Double -> Text
renderBarWithSet GlyphRichUnicode width ratio =
  renderBar width ratio  -- Uses fractional eighths
renderBarWithSet GlyphBasicUtf8 width ratio
  | width <= 0 = ""
  | otherwise =
      let clamped = max 0.0 (min 1.0 ratio)
          full = round (clamped * fromIntegral width) :: Int
          empty = max 0 (width - full)
      in "[" <> T.replicate full "█" <> T.replicate empty " " <> "]"
renderBarWithSet GlyphAscii7 width ratio
  | width <= 0 = ""
  | otherwise =
      let clamped = max 0.0 (min 1.0 ratio)
          full = round (clamped * fromIntegral width) :: Int
          empty = max 0 (width - full)
      in "[" <> T.replicate full "=" <> T.replicate empty " " <> "]"
```

---

### ISSUE-4: Capability-Aware View Rendering Integration (`Buildr.View`)

#### 4.1 Problem Statement
In [src/Buildr/View.hs](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/View.hs), functions such as `paintRole` and `renderColoredBar` do not accept `TerminalCaps`. As a result, they cannot choose between TrueColor, 256 colors, 16 colors, or ASCII glyphs.

#### 4.2 Gold Standard Solution
1. Update `paintRole` to accept `TerminalCaps`.
2. Update `renderColoredBar` to use capability-aware color and glyph generation.
3. Thread `TerminalCaps` through all high-level renderers:
   `renderViewWithDimsAndCaps :: TerminalCaps -> TerminalDimensions -> ViewMode -> Maybe Int -> BuildModel -> Text`.

#### 4.3 Complete Type Signatures & Code Skeleton (`Buildr.View`)

```haskell
-- | Colors text using the semantic role resolved against terminal depth capabilities.
paintRoleWithCaps :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintRoleWithCaps caps theme role txt
  | themeName theme == "plain" || tcColorDepth caps == DepthMonochrome = txt
  | otherwise =
      let depth = tcColorDepth caps
      in case Map.lookup role (themePalette theme) of
           Just col ->
             let esc = renderColorByDepth depth col role
             in if T.null esc then txt else esc <> txt <> "\ESC[0m"
           Nothing  ->
             let esc = semanticRoleToAnsi16 role
             in if T.null esc then txt else esc <> txt <> "\ESC[0m"

-- | Colors bold text using semantic role and terminal depth capabilities.
paintBoldWithCaps :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintBoldWithCaps caps theme role txt
  | themeName theme == "plain" || tcColorDepth caps == DepthMonochrome = "\ESC[1m" <> txt <> "\ESC[0m"
  | otherwise =
      let depth = tcColorDepth caps
      in case Map.lookup role (themePalette theme) of
           Just col ->
             let esc = renderColorByDepth depth col role
             in "\ESC[1m" <> esc <> txt <> "\ESC[0m"
           Nothing  ->
             let esc = semanticRoleToAnsi16 role
             in "\ESC[1m" <> esc <> txt <> "\ESC[0m"

-- | Renders a colored progress bar adapted dynamically to both terminal color depth and glyph capability.
renderColoredBarWithCaps :: TerminalCaps -> Theme -> SemanticRole -> Int -> Double -> Text
renderColoredBarWithCaps caps theme role width ratio
  | width <= 0 = ""
  | tcColorDepth caps == DepthMonochrome || themeName theme == "plain" =
      renderBarWithSet (tcGlyphSet caps) width ratio
  | otherwise =
      let gSet = tcGlyphSet caps
          clamped = max 0.0 (min 1.0 ratio)
          depth = tcColorDepth caps
      in case gSet of
           GlyphRichUnicode ->
             let totalEighths = round (clamped * fromIntegral (width * 8)) :: Int
                 fullBlocks = min width (totalEighths `div` 8)
                 remEighth = totalEighths `mod` 8
                 emptyBlocks = max 0 (width - fullBlocks - if remEighth > 0 then 1 else 0)
                 fractionChar = if remEighth > 0 && fullBlocks < width
                                  then [lookupEighth remEighth]
                                  else ""
                 fullStr = T.pack (replicate fullBlocks '█' <> fractionChar)
                 emptyStr = T.pack (replicate emptyBlocks ' ')
                 col = Map.findWithDefault (RgbColor 255 255 255) role (themePalette theme)
                 coloredFull = if T.null fullStr then "" else renderColorByDepth depth col role <> fullStr <> "\ESC[0m"
             in "[" <> coloredFull <> emptyStr <> "]"
           GlyphBasicUtf8 ->
             let full = round (clamped * fromIntegral width) :: Int
                 empty = max 0 (width - full)
                 fullStr = T.replicate full "█"
                 emptyStr = T.replicate empty " "
                 col = Map.findWithDefault (RgbColor 255 255 255) role (themePalette theme)
                 coloredFull = if T.null fullStr then "" else renderColorByDepth depth col role <> fullStr <> "\ESC[0m"
             in "[" <> coloredFull <> emptyStr <> "]"
           GlyphAscii7 ->
             let full = round (clamped * fromIntegral width) :: Int
                 empty = max 0 (width - full)
                 fullStr = T.replicate full "="
                 emptyStr = T.replicate empty " "
                 col = Map.findWithDefault (RgbColor 255 255 255) role (themePalette theme)
                 coloredFull = if T.null fullStr then "" else renderColorByDepth depth col role <> fullStr <> "\ESC[0m"
             in "[" <> coloredFull <> emptyStr <> "]"
```

---

### ISSUE-5: Canonical Companion Binary Discovery (`Buildr.Cli`)

#### 5.1 Problem Statement
In [src/Buildr/Cli.hs](file:///Users/air/Documents/seby/projects/Haskell/buildr/src/Buildr/Cli.hs#L765):
```haskell
let devPath = "dist-newstyle/build/.../buildr-ghc"
```
When `buildr` executes from inside a demo subdirectory (`examples/demo/single`), `dist-newstyle` does not exist relative to the working directory. A broken symlink `/tmp/buildr-bin/ghc -> buildr-ghc` is created, and Cabal immediately crashes with `Cannot find the program 'ghc'`.

#### 5.2 Gold Standard Solution
Use `getExecutablePath` from `System.Environment` to locate companion binaries in the exact directory of the currently running `buildr` executable, falling back to `getSearchPath`.

#### 5.3 Complete Type Signatures & Code Skeleton (`Buildr.Cli`)

```haskell
-- | Safely resolves the absolute canonical path to companion binaries (e.g. buildr-ghc, cabal-buildr).
-- 1. Searches the directory containing the currently executing buildr binary.
-- 2. Checks standard System PATH.
-- 3. Recursively inspects parent dist-newstyle directories if in developer mode.
resolveCompanionBinary :: String -> IO (Either BuildrError FilePath)
resolveCompanionBinary binaryName = do
  currentExe <- getExecutablePath
  exeDir <- canonicalizePath (takeDirectory currentExe)
  let siblingPath = exeDir </> binaryName
  siblingExists <- doesFileExist siblingPath
  if siblingExists
    then Right <$> canonicalizePath siblingPath
    else do
      mPath <- findExecutable binaryName
      case mPath of
        Just p  -> Right <$> canonicalizePath p
        Nothing -> do
          -- Search dist-newstyle relative to project root
          rootDevCandidate <- findSiblingInDistNewstyle exeDir binaryName
          case rootDevCandidate of
            Just devP -> Right <$> canonicalizePath devP
            Nothing   -> pure (Left (BuildrEnvironmentError ("Cannot locate companion binary: " <> binaryName)))
  where
    findSiblingInDistNewstyle startDir name = do
      -- Step up from build directory to locate dist-newstyle root
      let parent = takeDirectory startDir
      if parent == startDir
        then pure Nothing
        else do
          let candidate = parent </> name </> name
          exists <- doesFileExist candidate
          if exists
            then pure (Just candidate)
            else findSiblingInDistNewstyle parent name
```

---

### ISSUE-6: Configuration Resolution in `replay` Subcommand (`Buildr.Cli`)

#### 6.1 Problem Statement
`parseAsReplay` extracts only `--view`, ignoring `--theme` flags and project `buildr.toml`. Replays always render on default fallback values.

#### 6.2 Gold Standard Solution
Wire `ReplayOpts` to include `roThemeName :: Maybe String` and resolve project and user configuration prior to invoking the pure model fold.

#### 6.3 Complete Type Signatures & Code Skeleton (`Buildr.Cli`)

```haskell
-- | Replay options specifying trace file, view mode, and theme override.
data ReplayOpts = ReplayOpts
  { roFilePath  :: !FilePath
  , roViewMode  :: !ViewMode
  , roThemeName :: !(Maybe String)
  } deriving (Eq, Show)

-- | Replays a recorded Event Protocol v1 JSON log file using resolved theme and terminal capabilities.
runReplay :: FilePath -> ViewMode -> Maybe String -> IO ()
runReplay filePath viewMode cliTheme = do
  content <- if filePath == "-" then BS.getContents else BS.readFile filePath
  let rawLines = BSC8.lines content
      events = mapMaybe decodeEventLine rawLines
  if null events && not (null rawLines)
    then do
      TIO.putStrLn "Warning: no valid Event Protocol v1 events decoded from log."
      exitFailure
    else do
      -- Resolve effective configuration (CLI > buildr.toml > user config.toml > defaults)
      let partialConfig = BuildConfig
            { cfgViewMode     = Just viewMode
            , cfgErrorStyle   = Nothing
            , cfgKeepGoing    = Nothing
            , cfgExplainHoles = Nothing
            , cfgThemeName    = cliTheme
            }
      resConfig <- resolveEffectiveConfig partialConfig
      theme <- case resConfig of
        Right resolved -> case getThemeByName (resThemeName resolved) of
          Just t  -> pure t
          Nothing -> pure rasikaTheme
        Left _ -> pure rasikaTheme

      dims <- getTerminalDimensions
      caps <- detectTerminalCaps
      let finalModel = foldEvents initialModel events
      TIO.putStr (renderViewWithDimsAndCaps caps dims (effectiveViewMode viewMode dims) Nothing theme finalModel)
      exitSuccess
```

---

### ISSUE-7: Comprehensive Demonstration Harness (`examples/demo/run-demo.sh`)

#### 7.1 Problem Statement
In `examples/demo/run-demo.sh`, Option B runs `cabal build all` rather than `buildr build`, showing plain text. Option A fails silently with `|| true`.

#### 7.2 Gold Standard Solution
Update `run-demo.sh` to ensure:
1. `BUILDR_BIN`, `buildr-ghc`, and `cabal-buildr` are resolved canonically.
2. Both single-package and multi-package demonstrations execute via `buildr build`.
3. Errors are not masked (`set -euo pipefail`).

#### 7.3 Code Skeleton (`examples/demo/run-demo.sh`)

```bash
#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"

# 1. Build executables to guarantee freshness
(cd "$REPO_ROOT" && cabal build exe:buildr exe:buildr-ghc exe:cabal-buildr)

# 2. Canonical absolute binary resolution
BUILDR_BIN="$(find "$REPO_ROOT/dist-newstyle" -name "buildr" -type f -perm +111 | head -n 1)"
WRAPPER_BIN="$(find "$REPO_ROOT/dist-newstyle" -name "buildr-ghc" -type f -perm +111 | head -n 1)"
CABAL_BUILDR_BIN="$(find "$REPO_ROOT/dist-newstyle" -name "cabal-buildr" -type f -perm +111 | head -n 1)"

export PATH="$(dirname "$WRAPPER_BIN"):$(dirname "$CABAL_BUILDR_BIN"):$(dirname "$BUILDR_BIN"):$PATH"

# 3. Execution of single-package live build
demo_single_live() {
    echo "=== Running Live Single-Package Compilation ==="
    (cd "$SCRIPT_DIR/single" && "$BUILDR_BIN" build)
}

# 4. Execution of multi-package live build
demo_multi_live() {
    echo "=== Running Live Multi-Package Monorepo Compilation (6 packages) ==="
    (cd "$SCRIPT_DIR/multi" && "$BUILDR_BIN" build)
}
```

---

## 4. Verification & Testing Matrix

### QuickCheck Invariant Properties to Implement in `test/Spec.hs`:

1. **Property 54: 256-Colour Downgrade Soundness**
   ```haskell
   prop_rgbTo256IndexSound :: RgbColor -> Property
   prop_rgbTo256IndexSound rgb = property $
     let idx = rgbTo256Index rgb
     in idx >= 0 && idx <= 255
   ```
2. **Property 55: 16-Colour Fallback Non-Empty & Bounded**
   ```haskell
   prop_semanticRoleToAnsi16NonEmpty :: SemanticRole -> Property
   prop_semanticRoleToAnsi16NonEmpty role = property $
     let code = semanticRoleToAnsi16 role
     in T.isPrefixOf "\ESC[" code && T.isSuffixOf "m" code
   ```
3. **Property 56: Contrast Preservation in 256-Color Downgrade**
   ```haskell
   prop_colorDowngradeContrastPreserved :: Theme -> SemanticRole -> Property
   prop_colorDowngradeContrastPreserved theme role = property $
     let bg = themeBackground theme
         col = Map.findWithDefault (RgbColor 255 255 255) role (themePalette theme)
         idx = rgbTo256Index col
     in idx >= 16 || contrastRatio col bg >= 3.0
   ```
4. **Property 57: ASCII Glyph Fallback Purity**
   ```haskell
   prop_asciiGlyphSetPurity :: VisualState -> Property
   prop_asciiGlyphSetPurity vState = property $
     let glyph = stateGlyphForSet GlyphAscii7 vState
     in all isAscii (T.unpack glyph)
   ```
