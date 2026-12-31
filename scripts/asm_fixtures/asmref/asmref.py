"""Independent reference parser for rustc/LLVM `--emit asm` text.

Written from the semantics in TESTSPEC-T8.md, deliberately in a different style from the
Rust implementation (regexes, dicts), so that agreement is evidence.

parse(text) -> dict with keys:
  files:   {id: {"dir": str|None, "name": str, "path": str, "md5": hex|None}}
  rows:    [{"line": asm line (1-based), "text": str, "symbol": int|None,
             "loc": None | {"file","line","col","is_stmt","prologue_end","epilogue_begin",
                            "basic_block","discriminator","isa","loc_line"}}]
  symbols: [{"name", "line"}]
  stats:   {...}
"""
import re

OCT = re.compile(r"\\([0-7]{1,3})")


def unescape(s: str) -> str:
    """Decode the inside of an LLVM/gas quoted string to text (octal escapes are bytes)."""
    out = bytearray()
    i = 0
    n = len(s)
    while i < n:
        c = s[i]
        if c == "\\" and i + 1 < n:
            d = s[i + 1]
            if d in "01234567":
                m = re.match(r"[0-7]{1,3}", s[i + 1 :])
                v = int(m.group(0), 8) & 0xFF
                out.append(v)
                i += 1 + len(m.group(0))
                continue
            mapping = {"n": 10, "t": 9, "r": 13, "b": 8, "f": 12, '"': 34, "\\": 92}
            if d in mapping:
                out.append(mapping[d])
                i += 2
                continue
            out.extend(d.encode("utf-8"))
            i += 2
            continue
        out.extend(c.encode("utf-8"))
        i += 1
    return out.decode("utf-8", errors="replace")


QUOTED = r'"((?:[^"\\]|\\.)*)"'
FILE_RE = re.compile(r"^\.file\s+(\S+)\s+" + QUOTED + r"(?:\s+" + QUOTED + r")?(.*)$")
MODFILE_RE = re.compile(r"^\.file\s+" + QUOTED + r"\s*$")
LOC_RE = re.compile(r"^\.loc\s+(\S+)\s+(\S+)(?:\s+(\S+))?(.*)$")
CV_FILE_RE = re.compile(r"^\.cv_file\s+(\S+)\s+" + QUOTED + r"(.*)$")
CV_LOC_RE = re.compile(r"^\.cv_loc\s+(\S+)\s+(\S+)\s+(\S+)(?:\s+(\S+))?(.*)$")
UINT = re.compile(r"^[0-9]+$")
LABEL_RE = re.compile(r'^(?:"((?:[^"\\]|\\.)*)"|([^\s:"]+)):(.*)$')

U32 = 0xFFFFFFFF


def num(tok):
    if tok is not None and UINT.match(tok):
        v = int(tok)
        if v <= U32:
            return v
    return None


def join_path(d, n):
    if d is None or d == "":
        return n
    if n.startswith("/") or re.match(r"^[A-Za-z]:[\\/]", n) or n.startswith("\\\\"):
        return n
    if d.endswith("/") or d.endswith("\\"):
        return d + n
    sep = "\\" if ("\\" in d and "/" not in d) else "/"
    return d + sep + n


SECTION_DIRS = {".text", ".data", ".bss", ".rodata"}


def rest_md5(rest):
    """First `md5 0x<32 hex>` among the whitespace tokens of `rest`, skipping `source "..."`."""
    i, n = 0, len(rest)
    found = None
    toks = []
    while i < n:
        while i < n and rest[i] in " \t":
            i += 1
        if i >= n:
            break
        j = i
        if rest[i] == '"':
            j = i + 1
            while j < n and rest[j] != '"':
                j += 2 if rest[j] == "\\" else 1
            j += 1
        else:
            while j < n and rest[j] not in " \t":
                j += 1
        toks.append(rest[i:j])
        i = j
    k = 0
    while k < len(toks):
        t = toks[k]
        if t.startswith("#") or t.startswith("//"):
            break
        if t == "md5" and k + 1 < len(toks):
            h = toks[k + 1]
            m = re.fullmatch(r"0[xX]([0-9a-fA-F]{32})", h)
            if m and found is None:
                found = m.group(1).lower()
            k += 2
            continue
        if t == "source" and k + 1 < len(toks) and toks[k + 1].startswith('"'):
            k += 2
            continue
        k += 1
    return found


def parse(text: str):
    lines = text.split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    macho = any(
        re.match(r"^[ \t]*(\.subsections_via_symbols|\.build_version|\.section[ \t]+__(TEXT|DATA|DWARF))", l)
        for l in lines
    )
    files = {}
    rows = []
    symbols = []
    stats = dict(lines=len(lines), instructions=0, locs=0, files=0, bad_locs=0,
                 bad_files=0, conflicting_files=0, cv=0)
    sect = "__TEXT,__text" if macho else ".text"
    stack = []
    prev = None
    state = {}  # section -> {"symbol": idx|None, "loc": dict|None}
    is_stmt = True
    isa = 0
    pending = None

    def skey(s):
        parts = s.split(None, 1)
        args = parts[1] if len(parts) > 1 else ""
        a = args.split(",")
        if macho:
            return a[0].strip() + "," + (a[1].strip() if len(a) > 1 else "")
        return a[0].strip().strip('"')

    def st():
        return state.setdefault(sect, {"symbol": None, "loc": None})

    def is_local(name):
        if name.startswith(".L"):
            return True
        if macho and (name.startswith("L") or name.startswith("l")):
            return True
        return False

    for ln, raw in enumerate(lines, 1):
        line = raw.rstrip("\r")
        s = line.strip()
        if not s:
            continue
        while True:
            m = LABEL_RE.match(s) if not s.startswith((".", "#", "//", "@", ";")) else None
            if m and not s.split()[0].endswith(("::",)):
                name = m.group(1) if m.group(1) is not None else m.group(2)
                if m.group(1) is not None:
                    name = unescape(name)
                rest = m.group(3).strip()
                # an instruction like `movq %fs:40, %rax` has a space before the colon-token
                # only when the first token carries the colon; labels end the first token.
                if not is_local(name):
                    symbols.append({"name": name, "line": ln})
                    st()["symbol"] = len(symbols) - 1
                s = rest
                if not s:
                    break
                continue
            break
        if not s:
            continue
        if s.startswith(("#", "//", "@", ";")):
            continue
        if s.startswith("."):
            head = s.split(None, 1)[0]
            if head == ".file":
                mf = MODFILE_RE.match(s)
                if mf:
                    continue
                m = FILE_RE.match(s)
                if not m:
                    stats["bad_files"] += 1
                    continue
                fid = num(m.group(1))
                if fid is None:
                    stats["bad_files"] += 1
                    continue
                if m.group(3) is None and m.group(4).lstrip().startswith('"'):
                    stats["bad_files"] += 1
                    continue
                a = unescape(m.group(2))
                b = unescape(m.group(3)) if m.group(3) is not None else None
                rest = m.group(4)
                if b is None:
                    d, n = None, a
                else:
                    d, n = a, b
                md5 = rest_md5(rest)
                ent = {"dir": d, "name": n, "path": join_path(d, n), "md5": md5}
                if fid in files:
                    if files[fid]["path"] != ent["path"]:
                        stats["conflicting_files"] += 1
                else:
                    files[fid] = ent
                    stats["files"] += 1
            elif head == ".cv_file":
                stats["cv"] += 1
                m = CV_FILE_RE.match(s)
                fid = num(m.group(1)) if m else None
                if fid is None:
                    stats["bad_files"] += 1
                    continue
                p = unescape(m.group(2))
                if fid not in files:
                    files[fid] = {"dir": None, "name": p, "path": p, "md5": None}
                    stats["files"] += 1
                else:
                    stats["conflicting_files"] += files[fid]["path"] != p
            elif head in (".loc", ".cv_loc"):
                if head == ".loc":
                    m = LOC_RE.match(s)
                    if not m:
                        stats["bad_locs"] += 1
                        continue
                    f, l, c, rest = m.group(1), m.group(2), m.group(3), m.group(4)
                    if c is not None and not UINT.match(c):
                        rest = " " + c + " " + rest
                        c = None
                else:
                    m = CV_LOC_RE.match(s)
                    stats["cv"] += 1
                    if not m:
                        stats["bad_locs"] += 1
                        continue
                    if num(m.group(1)) is None:
                        stats["bad_locs"] += 1
                        continue
                    f, l, c, rest = m.group(2), m.group(3), m.group(4), m.group(5)
                    if c is not None and not UINT.match(c):
                        rest = " " + c + " " + rest
                        c = None
                fv, lv = num(f), num(l)
                cv = 0 if c is None else num(c)
                if fv is None or lv is None or cv is None:
                    stats["bad_locs"] += 1
                    pending = None
                    continue
                toks = rest.split()
                flags = dict(prologue_end=False, epilogue_begin=False, basic_block=False,
                             discriminator=0)
                i = 0
                while i < len(toks):
                    t = toks[i]
                    if t in ("prologue_end", "epilogue_begin", "basic_block"):
                        flags[t] = True
                    elif t == "is_stmt" and i + 1 < len(toks):
                        is_stmt = toks[i + 1] != "0"
                        i += 1
                    elif t == "isa" and i + 1 < len(toks):
                        isa = num(toks[i + 1]) or 0
                        i += 1
                    elif t == "discriminator" and i + 1 < len(toks):
                        flags["discriminator"] = num(toks[i + 1]) or 0
                        i += 1
                    elif t == "view" and i + 1 < len(toks):
                        i += 1
                    elif t.startswith(("#", "//", ";", "@")):
                        break
                    i += 1
                pending = dict(file=fv, line=lv, col=cv, is_stmt=is_stmt, isa=isa,
                               loc_line=ln, **flags)
                stats["locs"] += 1
            elif head == ".section":
                prev = sect
                sect = skey(s)
                st()
            elif head in SECTION_DIRS:
                prev = sect
                sect = {".text": "__TEXT,__text", ".data": "__DATA,__data"}.get(head, head) if macho else head
                st()
            elif head == ".pushsection":
                stack.append(sect)
                prev = sect
                sect = skey(s)
            elif head == ".popsection":
                if stack:
                    sect = stack.pop()
            elif head == ".previous":
                if prev is not None:
                    sect, prev = prev, sect
            continue
        if not (s[0].isalpha() or s[0] in "_$"):
            continue
        parts2 = s.split(None, 2)
        if len(parts2) >= 2 and parts2[1] == "=":
            continue
        if pending is not None:
            st()["loc"] = pending
            pending = None
        stats["instructions"] += 1
        sti = st()
        rows.append({"line": ln, "text": s, "symbol": sti["symbol"], "loc": sti["loc"]})
        # note: section switches via .section remember the previous one for .previous
    return {"files": files, "rows": rows, "symbols": symbols, "stats": stats}
