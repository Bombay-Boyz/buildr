#!/usr/bin/env bash
# ==============================================================================
# buildr Comprehensive Demonstration Launcher
# Single & Multi-Package Workspace Capability Showcase
# ==============================================================================

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"

BOLD="\033[1m"
GREEN="\033[32m"
CYAN="\033[36m"
YELLOW="\033[33m"
MAGENTA="\033[35m"
RED="\033[31m"
RESET="\033[0m"

# Locate buildr binary
BUILDR_BIN=""
if command -v buildr &>/dev/null; then
    BUILDR_BIN="buildr"
elif [[ -f "$REPO_ROOT/dist-newstyle/build/aarch64-osx/ghc-9.10.3/buildr-0.1.0.0/x/buildr/build/buildr/buildr" ]]; then
    BUILDR_BIN="$REPO_ROOT/dist-newstyle/build/aarch64-osx/ghc-9.10.3/buildr-0.1.0.0/x/buildr/build/buildr/buildr"
elif [[ -f "$REPO_ROOT/dist-newstyle/build/x86_64-linux/ghc-9.10.3/buildr-0.1.0.0/x/buildr/build/buildr/buildr" ]]; then
    BUILDR_BIN="$REPO_ROOT/dist-newstyle/build/x86_64-linux/ghc-9.10.3/buildr-0.1.0.0/x/buildr/build/buildr/buildr"
else
    BUILDR_BIN="$(find "$REPO_ROOT/dist-newstyle" -name "buildr" -type f -perm +111 2>/dev/null | head -n 1 || true)"
fi

if [[ -z "$BUILDR_BIN" ]]; then
    echo -e "${RED}Error: 'buildr' binary not found. Please compile buildr with 'cabal build exe:buildr'.${RESET}"
    exit 1
fi

# Enrich PATH with buildr-ghc and cabal-buildr
GHC_WRAPPER_DIR="$(dirname "$(find "$REPO_ROOT/dist-newstyle" -name "buildr-ghc" -type f -perm +111 2>/dev/null | head -n 1 || true)")"
CABAL_BUILDR_DIR="$(dirname "$(find "$REPO_ROOT/dist-newstyle" -name "cabal-buildr" -type f -perm +111 2>/dev/null | head -n 1 || true)")"
BUILDR_DIR="$(dirname "$BUILDR_BIN")"

export PATH="$GHC_WRAPPER_DIR:$CABAL_BUILDR_DIR:$BUILDR_DIR:$PATH"

header() {
    echo -e "${BOLD}${CYAN}====================================================================${RESET}"
    echo -e "${BOLD}${CYAN}           buildr: High-Performance Compilation Visualizer         ${RESET}"
    echo -e "${BOLD}${CYAN}                 Comprehensive Capability Showcase                  ${RESET}"
    echo -e "${BOLD}${CYAN}====================================================================${RESET}"
    echo -e "${GREEN}✓ buildr binary:${RESET} $BUILDR_BIN"
    echo -e "${GREEN}✓ PATH enriched with:${RESET} buildr-ghc, cabal-buildr"
    echo ""
}

banner() {
    local title="$1"
    echo -e "${BOLD}${YELLOW}--------------------------------------------------------------------${RESET}"
    echo -e "${BOLD}${YELLOW}▶ DEMO: ${title}${RESET}"
    echo -e "${BOLD}${YELLOW}--------------------------------------------------------------------${RESET}"
}

demo_doctor() {
    banner "Environment Diagnostics (buildr doctor)"
    "$BUILDR_BIN" doctor || true
    echo ""
    echo "Available Built-in Themes:"
    "$BUILDR_BIN" theme list
    echo ""
}

demo_single() {
    banner "Option A: Single-Package Project Showcase"
    echo "Inspecting single project configuration (examples/demo/single/buildr.toml):"
    cat "$SCRIPT_DIR/single/buildr.toml"
    echo ""

    echo "Replaying clean build (7 modules, 20-cell progress bars, module allocation):"
    "$BUILDR_BIN" replay "$SCRIPT_DIR/single/events/clean-build.jsonl" --view=graph
    echo ""

    if command -v cabal &>/dev/null; then
        echo "Running live buildr build on single project:"
        (cd "$SCRIPT_DIR/single" && "$BUILDR_BIN" build)
    fi
    echo ""
}

demo_multi() {
    banner "Option B: Multi-Package Monorepo Workspace Showcase"
    echo -e "Multi-package topology: ${BOLD}6 distinct Cabal packages${RESET} in workspace:"
    echo "  1. core-types     (Level 0: Foundation models & clocks)"
    echo "  2. crypto-util    (Level 1: Hashing & token generation)"
    echo "  3. storage-db     (Level 1: In-memory KV storage)"
    echo "  4. compute-engine (Level 2: Execution pipeline & workers)"
    echo "  5. api-gateway    (Level 3: Request router & dispatch)"
    echo "  6. app-cli        (Level 4: Unified client executable)"
    echo ""
    echo "Replaying multi-package clean build (6 units, 12 modules, dynamic concurrency slots):"
    "$BUILDR_BIN" replay "$SCRIPT_DIR/multi/events/multi-clean.jsonl" --view=graph
    echo ""

    if command -v cabal &>/dev/null; then
        echo "Running live multi-package compilation with buildr:"
        (cd "$SCRIPT_DIR/multi" && "$BUILDR_BIN" build all)
        echo -e "${GREEN}✓ All 6 packages compiled successfully!${RESET}"
        echo "Running compiled multi-package binary:"
        (cd "$SCRIPT_DIR/multi" && cabal run exe:app-cli)
    fi
    echo ""
}

demo_failure() {
    banner "Option C: Multi-Package Cascading Failure & Diagnostics"
    echo "Simulating failure in foundational package 'core-types':"
    echo "Demonstrates downstream blocked cascades (5 packages blocked), error source spans, and rebuild recommendations:"
    "$BUILDR_BIN" replay "$SCRIPT_DIR/multi/events/multi-failure.jsonl" --view=graph
    echo ""
}

demo_tour() {
    banner "Option D: Multi-View Visual Tour (All 5 Canonical Views)"
    echo -e "${BOLD}1. Graph Frontier View (Default):${RESET}"
    "$BUILDR_BIN" replay "$SCRIPT_DIR/multi/events/multi-clean.jsonl" --view=graph
    echo ""

    echo -e "${BOLD}2. Zen View (Single-line for narrow windows & watch mode):${RESET}"
    "$BUILDR_BIN" replay "$SCRIPT_DIR/multi/events/multi-clean.jsonl" --view=zen
    echo ""

    echo -e "${BOLD}3. Mosaic View (High-density multi-column module matrix):${RESET}"
    "$BUILDR_BIN" replay "$SCRIPT_DIR/multi/events/multi-clean.jsonl" --view=mosaic
    echo ""

    echo -e "${BOLD}4. Plain CI View (GitHub Actions workflow annotations):${RESET}"
    "$BUILDR_BIN" replay "$SCRIPT_DIR/multi/events/multi-clean.jsonl" --view=plain
    echo ""

    echo -e "${BOLD}5. Linear Accessible View (Deterministic, zero redraws for screen readers):${RESET}"
    "$BUILDR_BIN" replay "$SCRIPT_DIR/multi/events/multi-clean.jsonl" --view=linear
    echo ""
}

demo_fallbacks() {
    banner "Option E: Automatic Colour & Font Fallback Architecture (§11, §17, §19)"
    echo "Demonstrating 100% automatic colour depth downgrade and font glyph adaptation:"
    echo ""
    echo -e "${BOLD}1. 24-bit TrueColor Tier (Modern Terminals: Ghostty, iTerm2, WezTerm, VSCode):${RESET}"
    TERM_PROGRAM="Ghostty" COLORTERM="truecolor" TERM="xterm-ghostty" "$BUILDR_BIN" replay "$SCRIPT_DIR/single/events/clean-build.jsonl" --view=zen
    echo ""

    echo -e "${BOLD}2. 256-Colour Palette Downgrade (Apple Terminal.app, tmux, screen):${RESET}"
    TERM_PROGRAM="Apple_Terminal" COLORTERM="" TERM="xterm-256color" "$BUILDR_BIN" replay "$SCRIPT_DIR/single/events/clean-build.jsonl" --view=zen
    echo ""

    echo -e "${BOLD}3. 16-Colour High-Intensity ANSI Tier (Linux virtual consoles, VT100):${RESET}"
    TERM_PROGRAM="" COLORTERM="" TERM="vt100" "$BUILDR_BIN" replay "$SCRIPT_DIR/single/events/clean-build.jsonl" --view=zen
    echo ""

    echo -e "${BOLD}4. Monochrome Tier (NO_COLOR standard or theme = 'plain'):${RESET}"
    NO_COLOR=1 "$BUILDR_BIN" replay "$SCRIPT_DIR/single/events/clean-build.jsonl" --view=zen
    echo ""

    echo -e "${BOLD}5. Strict 7-bit ASCII Glyph Fallback (Non-UTF8 locales, minimal shells):${RESET}"
    LC_ALL="C" LANG="C" TERM="dumb" "$BUILDR_BIN" replay "$SCRIPT_DIR/single/events/clean-build.jsonl" --view=zen
    echo ""
}

run_all() {
    demo_doctor
    demo_single
    demo_multi
    demo_failure
    demo_tour
    demo_fallbacks
    echo -e "${BOLD}${GREEN}====================================================================${RESET}"
    echo -e "${BOLD}${GREEN}            Full Showcase Demo Completed Successfully!              ${RESET}"
    echo -e "${BOLD}${GREEN}====================================================================${RESET}"
}

# Entrypoint routing
header

if [[ $# -eq 0 ]]; then
    # Interactive menu when no CLI arguments provided
    echo -e "${BOLD}Select a demonstration option:${RESET}"
    echo "  1) Single-Package Demo (Module frontier, diagnostics, live build)"
    echo "  2) Multi-Package Monorepo Demo (6 packages, parallel units, inter-package DAG)"
    echo "  3) Multi-Package Failure Cascade (Dependency blocking & store logs)"
    echo "  4) Multi-View Visual Tour (Graph, Zen, Mosaic, Plain, Linear)"
    echo "  5) Automatic Colour & Font Fallback Showcase (TrueColor, 256-Color, 16-Color, ASCII)"
    echo "  6) Run Everything (Full End-to-End Showcase)"
    echo ""
    read -rp "Enter choice [1-6, default: 6]: " choice
    case "${choice:-6}" in
        1) demo_single ;;
        2) demo_multi ;;
        3) demo_failure ;;
        4) demo_tour ;;
        5) demo_fallbacks ;;
        6) run_all ;;
        *) echo "Invalid choice. Exiting."; exit 1 ;;
    esac
else
    case "$1" in
        --single)     demo_single ;;
        --multi)      demo_multi ;;
        --failure)    demo_failure ;;
        --tour)       demo_tour ;;
        --fallbacks)  demo_fallbacks ;;
        --all)        run_all ;;
        --help|-h)
            echo "Usage: $0 [--single | --multi | --failure | --tour | --fallbacks | --all]"
            exit 0
            ;;
        *)
            echo "Unknown option: $1. Run with --help for usage."
            exit 1
            ;;
    esac
fi
