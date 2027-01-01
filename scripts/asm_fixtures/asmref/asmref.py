"""Independent reference parser for rustc/LLVM `--emit asm` text.

Written from the rules in the module documentation of `marigold_grammar::asm` and from what
`llvm-mc` does with the same text, deliberately in a different style from the Rust
implementation (regexes, dicts), so that agreement is evidence. A disagreement between the two
is settled by `llvm-mc` (see xcheck.py), never by "whichever is newer".

parse(text) -> dict with keys:
  files:   {id: {"dir": str|None, "name": str, "path": str, "md5": hex|None}}
  rows:    [{"line": asm line (1-based), "text": str, "symbol": int|None,
             "loc": None | {"file","line","col","is_stmt","prologue_end","epilogue_begin",
                            "basic_block","discriminator","isa","loc_line"}}]
  symbols: [{"name", "line"}]
  stats:   {...}
"""
import re

QUOTED = r'"((?:[^"\\]|\\.)*)"'
FILE_RE = re.compile(r"^\.file\s+(\S+)\s+" + QUOTED + r"(?:\s+" + QUOTED + r")?(.*)$", re.I)
MODFILE_RE = re.compile(r"^\.file\s+" + QUOTED + r"\s*$", re.I)
CV_FILE_RE = re.compile(r"^\.cv_file\s+(\S+)\s+" + QUOTED + r"(.*)$")
LABEL_RE = re.compile(r'^(?:"((?:[^"\\]|\\.)*)"|([^\s:"]+)):(.*)$')
PTX_FUNC_RE = re.compile(r"^(?:\.(?:visible|weak|extern|global)\s+)*\.(?:func|entry)\s+(?:\([^)]*\)\s*)?([^\s(]+)\s*\(")
BPF_REG = re.compile(r"^[rw](?:[0-9]|10)$")
PREFIX_ONLY = re.compile(r"^(?:data16|addr32|rex|rex64|rex\.[A-Za-z]+|lock|xacquire|xrelease|rep|repe|repz|repne|repnz|bnd|notrack|cs|ds|es|fs|gs|ss)$")
BLANKS = re.compile(r"[ \t]+")
COMMENT_STARTS = ("#", "//", ";", "@")
U32 = 0xFFFFFFFF
PRIVATE_L = ("LBB", "LJTI", "LCPI", "Lfunc_", "Ltmp", "Lcfi", "Leh_", "Lexception", "Lsec_end", "Ldebug", "Linfo",
             "Lstr", "Lline_", "Lsection_", "Lloclists_", "Lrnglists_", "Lcu_", "Laddr_")

DATA_DIRECTIVES = {
    ".byte", ".short", ".word", ".hword", ".half", ".dword", ".xword", ".2byte", ".4byte", ".8byte",
    ".int", ".long", ".quad", ".octa", ".value", ".ascii", ".asciz", ".string", ".float", ".single",
    ".double", ".incbin", ".uleb128", ".sleb128", ".dc.b", ".dc.w", ".dc.l", ".dc.a", ".dc.d", ".dc.s", ".inst",
}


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
                out.append(int(m.group(0), 8) & 0xFF)
                i += 1 + len(m.group(0))
                continue
            mapping = {"n": 10, "t": 9, "r": 13, "b": 8, "f": 12}
            if d in mapping:
                out.append(mapping[d])
            else:
                out.extend(d.encode("utf-8"))
            i += 2
            continue
        out.extend(c.encode("utf-8"))
        i += 1
    return out.decode("utf-8", errors="replace")


def num(tok):
    """The assembler's integer syntax: decimal, 0x hex, leading-0 octal; must fit 32 bits."""
    if tok is None:
        return None
    if re.fullmatch(r"0[xX][0-9a-fA-F]+", tok):
        v = int(tok[2:], 16)
    elif re.fullmatch(r"0[0-7]+", tok):
        v = int(tok[1:], 8)
    elif re.fullmatch(r"(?:0|[1-9][0-9]*)", tok):
        v = int(tok)
    else:
        return None
    return v if v <= U32 else None


def join_path(d, n):
    if d is None or d == "":
        return n
    if n.startswith("/") or re.match(r"^[A-Za-z]:[\\/]", n) or n.startswith("\\\\"):
        return n
    if d.endswith("/") or d.endswith("\\"):
        return d + n
    sep = "\\" if ("\\" in d and "/" not in d) else "/"
    return d + sep + n


def words(s):
    """Whitespace separated tokens of `s` (space and tab only), a quoted string is one token."""
    out = []
    i, n = 0, len(s)
    while i < n:
        while i < n and s[i] in " \t":
            i += 1
        if i >= n:
            break
        j = i
        if s[i] == '"':
            j = i + 1
            while j < n and s[j] != '"':
                j += 2 if s[j] == "\\" else 1
            j += 1
        else:
            while j < n and s[j] not in " \t":
                j += 1
        out.append(s[i:j])
        i = j
    return out


def rest_md5(rest):
    """First `md5 0x<32 hex>` among the tokens of `rest`, skipping `source "..."`."""
    toks = words(rest)
    found = None
    k = 0
    while k < len(toks):
        t = toks[k]
        if t.startswith(COMMENT_STARTS):
            break
        if t == "md5" and k + 1 < len(toks):
            m = re.fullmatch(r"0[xX]([0-9a-fA-F]{32})", toks[k + 1])
            if m and found is None:
                found = m.group(1).lower()
            k += 2
            continue
        if t == "source" and k + 1 < len(toks) and toks[k + 1].startswith('"'):
            k += 2
            continue
        k += 1
    return found


def parse_loc(toks, codeview):
    """-> None if the directive is invalid, else (file, line, col, flags, is_stmt, isa)."""
    toks = list(toks)
    if codeview:
        if not toks or num(toks.pop(0)) is None:
            return None
    if len(toks) < 2:
        return None
    f, l = num(toks[0]), num(toks[1])
    if f is None or l is None:
        return None
    rest = toks[2:]
    col = 0
    if rest and rest[0][0] in "0123456789-+":
        col = num(rest[0])
        if col is None:
            return None
        rest = rest[1:]
    flags = dict(prologue_end=False, epilogue_begin=False, basic_block=False, discriminator=0,
                 is_stmt=None, isa=0)
    i = 0
    while i < len(rest):
        t = rest[i]
        if t.startswith(COMMENT_STARTS):
            break
        if t in ("prologue_end", "epilogue_begin", "basic_block"):
            flags[t] = True
        elif t in ("is_stmt", "isa", "discriminator"):
            v = num(rest[i + 1]) if i + 1 < len(rest) else None
            if v is None or (t == "is_stmt" and v > 1):
                return None
            flags[t] = bool(v) if t == "is_stmt" else v
            i += 1
        elif t == "view":
            i += 1
        i += 1
    return f, l, col, flags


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
                 bad_files=0, conflicting_files=0, unrecognized_lines=0, cv=0, notes_total=0)
    sect = "__TEXT,__text" if macho else ".text"
    stack = []
    prev = None
    notes = []

    def note(kind, ln):
        stats["notes_total"] += 1
        if len(notes) < 64:
            notes.append((kind, ln))
    state = {}
    is_stmt = True
    pending = None

    def section_key(args):
        args = args.strip(" \t")
        if args.startswith('"'):
            m = re.match(r'"((?:[^"\\]|\\.?)*)("?)', args)
            name = unescape(m.group(1))
            rest = args[m.end():]
        else:
            m = re.match(r"[^, \t]*", args)
            name = m.group(0)
            rest = args[m.end():]
        if not macho:
            return name
        second = rest.lstrip(" \t")
        second = re.match(r",[ \t]*([^, \t]*)", second).group(1) if second.startswith(",") else ""
        return name + "," + second

    def st():
        return state.setdefault(sect, {"symbol": None, "loc": None})

    def switch(key):
        nonlocal sect, prev, pending
        if key != sect:
            pending = None
        prev = sect
        sect = key
        st()

    def is_local(name):
        if name.startswith(".L") or (name.startswith("$") and "$" not in name[1:]) or re.fullmatch(r"[0-9]+", name):
            return True
        if name.startswith(PRIVATE_L):
            return True
        return macho and name.startswith(("L", "l"))

    def consume():
        nonlocal pending
        if pending is not None:
            st()["loc"] = pending
            pending = None

    for ln, raw in enumerate(lines, 1):
        s = raw.rstrip("\r").strip(" \t")
        while s and not s.startswith(COMMENT_STARTS):
            m = LABEL_RE.match(s)
            if not m:
                break
            name = unescape(m.group(1)) if m.group(1) is not None else m.group(2)
            if not is_local(name):
                symbols.append({"name": name, "line": ln})
                st()["symbol"] = len(symbols) - 1
            s = m.group(3).strip(" \t")
        if not s or s.startswith(("#", "//", ";")):
            continue
        if s.startswith("@") and not s.startswith(("@%", "@!")):
            continue
        if s[0] in "{}()":
            continue
        if s.startswith("."):
            head = BLANKS.split(s, 1)[0]
            low = head.lower()
            if low == ".file":
                if MODFILE_RE.match(s):
                    continue
                m = FILE_RE.match(s)
                if not m:
                    stats["bad_files"] += 1
                    note("bad_file", ln)
                    continue
                fid = num(m.group(1))
                if fid is None or (m.group(3) is None and m.group(4).lstrip().startswith('"')):
                    stats["bad_files"] += 1
                    note("bad_file", ln)
                    continue
                a = unescape(m.group(2))
                b = unescape(m.group(3)) if m.group(3) is not None else None
                d, n = (None, a) if b is None else (a, b)
                ent = {"dir": d, "name": n, "path": join_path(d, n), "md5": rest_md5(m.group(4))}
                if fid in files:
                    if files[fid]["path"] != ent["path"]:
                        stats["conflicting_files"] += 1
                        note("conflicting_file", ln)
                else:
                    files[fid] = ent
                    stats["files"] += 1
            elif head == ".cv_file":
                stats["cv"] += 1
                m = CV_FILE_RE.match(s)
                fid = num(m.group(1)) if m else None
                if fid is None:
                    stats["bad_files"] += 1
                    note("bad_file", ln)
                    continue
                p = unescape(m.group(2))
                if fid not in files:
                    files[fid] = {"dir": None, "name": p, "path": p, "md5": None}
                    stats["files"] += 1
                elif files[fid]["path"] != p:
                    stats["conflicting_files"] += 1
                    note("conflicting_file", ln)
            elif low == ".loc" or head == ".cv_loc":
                codeview = head == ".cv_loc"
                if codeview:
                    stats["cv"] += 1
                parsed = parse_loc([t for t in BLANKS.split(s) if t][1:], codeview)
                if parsed is None:
                    stats["bad_locs"] += 1
                    note("bad_loc", ln)
                    continue
                f, l, c, fl = parsed
                if fl["is_stmt"] is not None:
                    is_stmt = fl["is_stmt"]
                if pending is not None:
                    st()["loc"] = pending
                pending = dict(file=f, line=l, col=c, is_stmt=is_stmt, isa=fl["isa"], loc_line=ln,
                               prologue_end=fl["prologue_end"], epilogue_begin=fl["epilogue_begin"],
                               basic_block=fl["basic_block"], discriminator=fl["discriminator"])
                stats["locs"] += 1
            elif head == ".section":
                switch(section_key(s[len(head):]))
            elif head in (".ident", ".lcomm", ".subsection"):
                pending = None
            elif head in (".rodata", ".tdata") and not macho:
                switch(head)
            elif head in (".text", ".data", ".bss"):
                switch({".text": "__TEXT,__text", ".data": "__DATA,__data"}.get(head, head) if macho else head)
            elif head == ".pushsection":
                stack.append((sect, prev))
                switch(section_key(s[len(head):]))
            elif head == ".popsection":
                if stack:
                    back, back_prev = stack.pop()
                    switch(back)
                    prev = back_prev
            elif head == ".previous":
                if prev is not None:
                    switch(prev)
            elif head in DATA_DIRECTIVES:
                consume()
            elif head == ".fill":
                operand = s[len(head):].split(",")[0].strip(" \t")
                if num(operand) != 0:
                    consume()
            else:
                m = PTX_FUNC_RE.match(s)
                if m:
                    symbols.append({"name": m.group(1), "line": ln})
                    st()["symbol"] = len(symbols) - 1
            continue
        first = s[0]
        if first.isascii() and (first.isalpha() or first in "_$*@"):
            parts = words(s)
            if PREFIX_ONLY.match(parts[0]) and (len(parts) == 1 or parts[1].startswith(COMMENT_STARTS)):
                continue
            if len(parts) >= 2 and parts[1] == "=" and not BPF_REG.match(parts[0]):
                continue
            consume()
            stats["instructions"] += 1
            sti = st()
            rows.append({"line": ln, "text": s, "symbol": sti["symbol"], "loc": sti["loc"]})
            if sti["symbol"] is not None:
                sym = symbols[sti["symbol"]]
                sym["last_row"] = len(rows) - 1
                sym.setdefault("first_row", len(rows) - 1)
            continue
        stats["unrecognized_lines"] += 1
        note("unrecognized_line", ln)
    return {"files": files, "rows": rows, "symbols": symbols, "stats": stats, "notes": notes}
