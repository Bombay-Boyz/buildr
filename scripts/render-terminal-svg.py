#!/usr/bin/env python3
"""Render real `buildr` terminal output (with ANSI SGR colors & Unicode)
into a crisp dark-theme SVG screenshot (audit M-18 / §8).

Zero external dependencies (Python stdlib only).

Usage:
  python3 scripts/render-terminal-svg.py \\
    --out docs/assets/dashboard-demo.svg \\
    --cols 100 --rows 34 \\
    -- buildr replay examples/demo/multi/events/multi-clean.jsonl --view dashboard --final
"""
import argparse
import fcntl
import html
import os
import pty
import re
import struct
import subprocess
import sys
import termios

SGR_RE = re.compile(r"\x1b\[([0-9;]*)m")
CSI_RE = re.compile(r"\x1b\[[0-9;?]*[ -/]*[@-~]")
OSC_RE = re.compile(r"\x1b\].*?(?:\x07|\x1b\\)")

ANSI16 = {
    30: "#282c34", 31: "#e06c75", 32: "#98c379", 33: "#e5c07b",
    34: "#61afef", 35: "#c678dd", 36: "#56b6c2", 37: "#dcdfe4",
    90: "#5c6370", 91: "#ff7b86", 92: "#a9dc76", 93: "#ffd866",
    94: "#78dce8", 95: "#ab9df2", 96: "#70e1e8", 97: "#ffffff",
}
DEFAULT_FG = "#e6e1dc"
BG = "#14161b"
CHROME_BG = "#1e2129"
BORDER = "#2c313c"


def xterm256_hex(idx):
    if idx < 16:
        keys = [30, 31, 32, 33, 34, 35, 36, 37, 90, 91, 92, 93, 94, 95, 96, 97]
        return ANSI16[keys[idx]]
    if idx < 232:
        idx -= 16
        r = (idx // 36) % 6
        g = (idx // 6) % 6
        b = idx % 6
        levels = [0, 95, 135, 175, 215, 255]
        return f"#{levels[r]:02x}{levels[g]:02x}{levels[b]:02x}"
    v = 8 + (idx - 232) * 10
    return f"#{v:02x}{v:02x}{v:02x}"


def parse_ansi_lines(raw):
    text = OSC_RE.sub("", raw)
    # Keep SGR; strip other CSI sequences (e.g., cursor hide/show).
    out = []
    pos = 0
    for m in SGR_RE.finditer(text):
        out.append(CSI_RE.sub("", text[pos:m.start()]))
        out.append(m.group(0))
        pos = m.end()
    out.append(CSI_RE.sub("", text[pos:]))
    cleaned = "".join(out).replace("\r\n", "\n").replace("\r", "")

    lines = []
    fg = DEFAULT_FG
    bold = False
    for raw_line in cleaned.splitlines():
        spans = []
        idx = 0
        for m in SGR_RE.finditer(raw_line):
            seg = raw_line[idx:m.start()]
            if seg:
                spans.append((seg, fg, bold))
            codes = [int(c) if c else 0 for c in m.group(1).split(";")]
            i = 0
            while i < len(codes):
                c = codes[i]
                if c == 0:
                    fg, bold = DEFAULT_FG, False
                elif c == 1:
                    bold = True
                elif c == 22:
                    bold = False
                elif c == 39:
                    fg = DEFAULT_FG
                elif c in ANSI16:
                    fg = ANSI16[c]
                elif c == 38 and i + 2 < len(codes) and codes[i + 1] == 5:
                    fg = xterm256_hex(codes[i + 2])
                    i += 2
                elif c == 38 and i + 4 < len(codes) and codes[i + 1] == 2:
                    fg = f"#{codes[i+2]:02x}{codes[i+3]:02x}{codes[i+4]:02x}"
                    i += 4
                i += 1
            idx = m.end()
        tail = raw_line[idx:]
        if tail:
            spans.append((tail, fg, bold))
        lines.append(spans)
    while lines and not lines[-1]:
        lines.pop()
    return lines


def capture_pty(cmd, cols, rows):
    master_fd, slave_fd = pty.openpty()
    fcntl.ioctl(slave_fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))
    env = os.environ.copy()
    env.update({
        "TERM": "xterm-256color",
        "COLORTERM": "truecolor",
        "FORCE_COLOR": "1",
        "LANG": "en_US.UTF-8",
        "LC_ALL": "en_US.UTF-8",
        "COLUMNS": str(cols),
        "LINES": str(rows),
    })
    proc = subprocess.Popen(cmd, stdin=slave_fd, stdout=slave_fd, stderr=subprocess.DEVNULL, env=env, close_fds=True)
    os.close(slave_fd)
    chunks = []
    try:
        while True:
            try:
                data = os.read(master_fd, 65536)
                if not data:
                    break
                chunks.append(data)
            except OSError:
                break
    finally:
        os.close(master_fd)
        proc.wait(timeout=15)
    return b"".join(chunks).decode("utf-8", errors="replace")


def render_svg(title, lines, cols):
    char_w = 8.4
    line_h = 19.0
    pad_x = 18
    pad_top = 48
    pad_bot = 18
    width = int(pad_x * 2 + max(cols, 60) * char_w)
    height = int(pad_top + len(lines) * line_h + pad_bot)

    parts = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" viewBox="0 0 {width} {height}" role="img" aria-label="{html.escape(title)}">',
        f'  <rect x="0.5" y="0.5" width="{width-1}" height="{height-1}" rx="10" fill="{BG}" stroke="{BORDER}"/>',
        f'  <path d="M1 11a10 10 0 0 1 10-10h{width-22}a10 10 0 0 1 10 10v25H1z" fill="{CHROME_BG}"/>',
        '  <circle cx="20" cy="18" r="5" fill="#ff5f56"/>',
        '  <circle cx="38" cy="18" r="5" fill="#ffbd2e"/>',
        '  <circle cx="56" cy="18" r="5" fill="#27c93f"/>',
        f'  <text x="{width/2:.1f}" y="22" text-anchor="middle" fill="#8b949e" font-family="ui-monospace,SFMono-Regular,Menlo,Consolas,monospace" font-size="12">{html.escape(title)}</text>',
        '  <g font-family="ui-monospace,SFMono-Regular,Menlo,Consolas,monospace" font-size="13.5" xml:space="preserve">',
    ]
    for row_idx, spans in enumerate(lines):
        if not spans:
            continue
        y = pad_top + row_idx * line_h + 13
        tspans = []
        for seg, fg, bold in spans:
            weight = ' font-weight="700"' if bold else ""
            tspans.append(f'<tspan fill="{fg}"{weight}>{html.escape(seg)}</tspan>')
        parts.append(f'    <text x="{pad_x}" y="{y:.1f}">{"".join(tspans)}</text>')
    parts.append("  </g>")
    parts.append("</svg>")
    return "\n".join(parts) + "\n"


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", required=True)
    ap.add_argument("--title", default="buildr")
    ap.add_argument("--cols", type=int, default=100)
    ap.add_argument("--rows", type=int, default=34)
    ap.add_argument("cmd", nargs=argparse.REMAINDER)
    args = ap.parse_args()
    cmd = args.cmd[1:] if args.cmd and args.cmd[0] == "--" else args.cmd
    if not cmd:
        print("error: missing command after --", file=sys.stderr)
        return 2
    raw = capture_pty(cmd, args.cols, args.rows)
    lines = parse_ansi_lines(raw)
    if not lines:
        print("error: command produced no output", file=sys.stderr)
        return 1
    os.makedirs(os.path.dirname(os.path.abspath(args.out)), exist_ok=True)
    with open(args.out, "w", encoding="utf-8") as f:
        f.write(render_svg(args.title, lines, args.cols))
    print(f"wrote {args.out} ({len(lines)} lines)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
