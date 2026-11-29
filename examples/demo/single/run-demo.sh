#!/usr/bin/env bash
# ==============================================================================
# buildr Capability Showcase & Demonstration Runner
# ==============================================================================

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"

# Color codes for terminal presentation
BOLD="\033[1m"
GREEN="\033[32m"
CYAN="\033[36m"
YELLOW="\033[33m"
RESET="\033[0m"

echo -e "${BOLD}${CYAN}====================================================================${RESET}"
echo -e "${BOLD}${CYAN}           buildr: High-Performance Compilation Visualizer         ${RESET}"
echo -e "${BOLD}${CYAN}                      Capability Showcase Demo                      ${RESET}"
echo -e "${BOLD}${CYAN}====================================================================${RESET}"
echo ""

# Find buildr binary (from PATH or dist-newstyle)
BUILDR_BIN=""
if command -v buildr &>/dev/null; then
    BUILDR_BIN="buildr"
elif [[ -f "$REPO_ROOT/dist-newstyle/build/aarch64-osx/ghc-9.10.3/buildr-0.1.0.0/x/buildr/build/buildr/buildr" ]]; then
    BUILDR_BIN="$REPO_ROOT/dist-newstyle/build/aarch64-osx/ghc-9.10.3/buildr-0.1.0.0/x/buildr/build/buildr/buildr"
elif [[ -f "$REPO_ROOT/dist-newstyle/build/x86_64-linux/ghc-9.10.3/buildr-0.1.0.0/x/buildr/build/buildr/buildr" ]]; then
    BUILDR_BIN="$REPO_ROOT/dist-newstyle/build/x86_64-linux/ghc-9.10.3/buildr-0.1.0.0/x/buildr/build/buildr/buildr"
else
    # Search dist-newstyle
    BUILDR_BIN="$(find "$REPO_ROOT/dist-newstyle" -name "buildr" -type f -perm +111 2>/dev/null | head -n 1 || true)"
fi

if [[ -z "$BUILDR_BIN" ]]; then
    echo -e "${YELLOW}Notice: 'buildr' binary not found in PATH or dist-newstyle.${RESET}"
    echo -e "To compile buildr from source: cabal build exe:buildr"
    exit 1
fi

# Export dist-newstyle binary paths to PATH for seamless discovery
GHC_WRAPPER_DIR="$(dirname "$(find "$REPO_ROOT/dist-newstyle" -name "buildr-ghc" -type f -perm +111 2>/dev/null | head -n 1 || true)")"
CABAL_BUILDR_DIR="$(dirname "$(find "$REPO_ROOT/dist-newstyle" -name "cabal-buildr" -type f -perm +111 2>/dev/null | head -n 1 || true)")"
BUILDR_DIR="$(dirname "$BUILDR_BIN")"

export PATH="$GHC_WRAPPER_DIR:$CABAL_BUILDR_DIR:$BUILDR_DIR:$PATH"

echo -e "${GREEN}✓ Using buildr binary:${RESET} $BUILDR_BIN"
echo -e "${GREEN}✓ Environment PATH enriched with buildr-ghc & cabal-buildr${RESET}"
echo ""

step() {
    local title="$1"
    echo -e "${BOLD}${YELLOW}--------------------------------------------------------------------${RESET}"
    echo -e "${BOLD}${YELLOW}▶ DEMO: ${title}${RESET}"
    echo -e "${BOLD}${YELLOW}--------------------------------------------------------------------${RESET}"
}

# 1. Configuration Resolution
step "1. Project Configuration Resolution (§18)"
echo -e "Checking ${BOLD}buildr.toml${RESET} settings (theme, view mode, error style, keep-going):"
cat "$SCRIPT_DIR/buildr.toml"
echo ""

# 2. Environment Diagnostics
step "2. Environment Diagnostics (buildr doctor) (§7, §8.3, §15, §18, §19)"
"$BUILDR_BIN" doctor || true
echo ""

# 3. Built-in Theming
step "3. Rasika Palette & WCAG 2.1 Theming (§17)"
echo "Available built-in semantic themes:"
"$BUILDR_BIN" theme list
echo ""

# 4. View 1: Graph Frontier View
step "4. Graph Frontier View (Default View) (§12.1, §11)"
echo "Visualizing multi-unit compilation graph, 20-cell progress bars, and module phases:"
"$BUILDR_BIN" replay "$SCRIPT_DIR/events/clean-build.jsonl" --view=graph
echo ""

# 5. View 2: Zen View
step "5. Zen View (Single-line for narrow windows & watch mode) (§12.2)"
"$BUILDR_BIN" replay "$SCRIPT_DIR/events/clean-build.jsonl" --view=zen
echo ""

# 6. View 3: Mosaic View
step "6. Mosaic View (High-density multi-column module grid) (§12.3)"
"$BUILDR_BIN" replay "$SCRIPT_DIR/events/clean-build.jsonl" --view=mosaic
echo ""

# 7. View 4: Plain CI View
step "7. Plain CI View with GitHub Actions Workflow Annotations (§12.4, §19)"
"$BUILDR_BIN" replay "$SCRIPT_DIR/events/clean-build.jsonl" --view=plain
echo ""

# 8. View 5: Linear Accessible View
step "8. Linear Accessible View (Zero redraws for screen-readers) (§12.5)"
"$BUILDR_BIN" replay "$SCRIPT_DIR/events/clean-build.jsonl" --view=linear
echo ""

# 9. Failure Handling & Actionable Rebuilds
step "9. Diagnostics, Blocked Cascades, & Rebuild Guidance (§13, §16)"
echo "Simulating a compilation failure with downstream blocked modules and actionable guidance:"
"$BUILDR_BIN" replay "$SCRIPT_DIR/events/failure-build.jsonl" --view=graph
echo ""

# 10. Live Build Demonstration (if Cabal is available)
step "10. Live Compilation Demonstration"
if command -v cabal &>/dev/null; then
    echo "Running live buildr build on demo-project:"
    (cd "$SCRIPT_DIR" && "$BUILDR_BIN" build) || true
else
    echo "cabal-install not present in the current execution environment."
    echo "To test live compilation on your host: cd examples/demo-project && buildr build"
fi

echo ""
echo -e "${BOLD}${GREEN}====================================================================${RESET}"
echo -e "${BOLD}${GREEN}               buildr Capability Showcase Complete!                 ${RESET}"
echo -e "${BOLD}${GREEN}====================================================================${RESET}"
