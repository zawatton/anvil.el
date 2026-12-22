#!/usr/bin/env python3
"""Pure-Python answer oracle for the frozen Doc 64 phase 2 benchmark tasks.

Everything is read through git objects, never from the working tree.
Usage: python3 oracle.py --out FILE
"""

import argparse
import json
import os
import subprocess
import sys
from bisect import bisect_left
from concurrent.futures import ProcessPoolExecutor

SUBJECT = "d31b385c28808bd55ebe64e562a673849fe796d9"
BASE = "5277d7800607260024bec4b54476c54503f72391"
CONTROL = "anvil-git--tool-log"
DEFINERS = frozenset(("defun", "defmacro", "cl-defun", "cl-defmacro", "defsubst"))

SPACE = frozenset(" \t\n\r\f\v\xa0") | frozenset(map(chr, range(0x21)))
DELIMITERS = SPACE | frozenset("\"';()[]#`,")
HEX = frozenset("0123456789abcdefABCDEF")
OCTAL = frozenset("01234567")
DIGITS = frozenset("0123456789")


class ParseError(Exception):
    pass


class Node:
    """One datum. KIND: list, vector, record, propstr, prefix, symbol, string, atom."""

    __slots__ = ("kind", "start", "end", "value", "items", "tail", "dot")

    def __init__(self, kind, start, value=None):
        self.kind = kind
        self.start = start
        self.end = start
        self.value = value
        self.items = None
        self.tail = None
        self.dot = False


def skip_char_literal(text, i):
    """Return the index after the character literal whose '?' is at I."""
    n = len(text)
    i += 1
    while True:
        if i >= n:
            raise ParseError("unterminated character literal")
        if text[i] != "\\":
            return i + 1
        i += 1
        if i >= n:
            raise ParseError("unterminated character escape")
        c = text[i]
        if c in "CMSHAs" and text[i + 1 : i + 2] == "-":
            i += 2  # modifier; the modified character follows
        elif c == "^":
            i += 1
        elif c == "x":
            i += 1
            while i < n and text[i] in HEX:
                i += 1
            return i
        elif c in "uU":
            end = i + 1 + (4 if c == "u" else 8)
            if not all(d in HEX for d in text[i + 1 : end]):
                raise ParseError("bad unicode escape")
            return end
        elif c == "N" and text[i + 1 : i + 2] == "{":
            end = text.find("}", i)
            if end < 0:
                raise ParseError("unterminated \\N{...}")
            return end + 1
        elif c in OCTAL:
            end = i
            while end < n and end < i + 3 and text[end] in OCTAL:
                end += 1
            return end
        else:
            return i + 1


def read_string(text, i):
    """Read the string opening at I; return (decoded value, index after it)."""
    simple = {"n": "\n", "t": "\t", "r": "\r", "f": "\f", "e": "\x1b",
              "a": "\a", "b": "\b", "v": "\v", "d": "\x7f", "s": " "}
    out = []
    n = len(text)
    j = i + 1
    while j < n:
        c = text[j]
        if c == '"':
            return "".join(out), j + 1
        if c != "\\":
            out.append(c)
            j += 1
            continue
        j += 1
        if j >= n:
            break
        c = text[j]
        if c in "\n ":
            j += 1
        elif c == "x" or c in "uU" or c in OCTAL:
            digits = OCTAL if c in OCTAL else HEX
            k = j if c in OCTAL else j + 1
            limit = {"x": n, "u": k + 4, "U": k + 8}.get(c, k + 3)
            end = k
            while end < min(n, limit) and text[end] in digits:
                end += 1
            out.append(chr(int(text[k:end], 8 if c in OCTAL else 16)))
            j = end
        else:
            # Other escapes (including \C-x) keep the following character.
            out.append(simple.get(c, c))
            j += 1
    raise ParseError("unterminated string")


def read_token(text, i):
    """Read a symbol or number at I; return (name, raw text, index after it)."""
    out = []
    n = len(text)
    j = i
    while j < n and text[j] not in DELIMITERS:
        if text[j] == "\\":
            j += 1
            if j >= n:
                raise ParseError("trailing backslash")
        out.append(text[j])
        j += 1
    return "".join(out), text[i:j], j


def parse(text):
    """Parse TEXT completely and return its top-level data."""
    top = Node("top", 0)
    top.items = []
    stack = [top]
    n = len(text)
    i = 0

    def add(node, end):
        node.end = end
        while stack[-1].kind == "prefix":
            prefix = stack.pop()
            prefix.items = [node]
            prefix.end = end
            node = prefix
        parent = stack[-1]
        if parent.dot:
            if parent.tail is not None:
                raise ParseError("two data after a dot at offset %d" % node.start)
            parent.tail = node
        else:
            parent.items.append(node)

    def open_seq(kind, start, closer):
        node = Node(kind, start, closer)
        node.items = []
        stack.append(node)

    def prefix(mark, start):
        stack.append(Node("prefix", start, mark))

    while i < n:
        c = text[i]
        if c in SPACE:
            i += 1
        elif c == ";":
            i = text.find("\n", i)
            i = n if i < 0 else i + 1
        elif c == "(":
            open_seq("list", i, ")")
            i += 1
        elif c == "[":
            open_seq("vector", i, "]")
            i += 1
        elif c in ")]":
            node = stack.pop()
            if node.kind in ("top", "prefix") or node.value != c:
                raise ParseError("stray %r at offset %d" % (c, i))
            if node.dot:
                if node.tail is None:
                    raise ParseError("dot without a tail at offset %d" % i)
                if node.tail.kind == "list":  # (a . (b c)) reads as (a b c)
                    node.items.extend(node.tail.items)
                    node.tail = node.tail.tail
            i += 1
            add(node, i)
        elif c == '"':
            value, end = read_string(text, i)
            add(Node("string", i, value), end)
            i = end
        elif c == "'" or c == "`":
            prefix(c, i)
            i += 1
        elif c == ",":
            mark = ",@" if text.startswith(",@", i) else ","
            prefix(mark, i)
            i += len(mark)
        elif c == "?":
            end = skip_char_literal(text, i)
            if end < n and text[end] not in DELIMITERS and text[end] != "?":
                raise ParseError("junk after character literal at offset %d" % i)
            add(Node("atom", i), end)
            i = end
        elif c == "#":
            d = text[i + 1 : i + 2]
            if d == "'":
                prefix("#'", i)
                i += 2
            elif d == "(":
                open_seq("propstr", i, ")")
                i += 2
            elif d == "[":
                open_seq("vector", i, "]")
                i += 2
            elif text.startswith("#s(", i):
                open_seq("record", i, ")")
                i += 3
            elif text.startswith("#^[", i) or text.startswith("#^^[", i):
                open_seq("vector", i, "]")
                i = text.index("[", i) + 1
            elif d == "#":
                add(Node("symbol", i, ""), i + 2)
                i += 2
            elif d in (":", "_"):
                name, _, end = read_token(text, i + 2)
                add(Node("atom", i, name), end)
                i = end
            elif d in tuple("xXoObB"):
                _, _, end = read_token(text, i + 2)
                add(Node("atom", i), end)
                i = end
            elif d == "&":
                quote = text.index('"', i)
                _, end = read_string(text, quote)
                add(Node("atom", i), end)
                i = end
            elif d in DIGITS:
                j = i + 1
                while j < n and text[j] in DIGITS:
                    j += 1
                e = text[j : j + 1]
                if e == "=":
                    i = j + 1  # label: transparent
                elif e == "#":
                    add(Node("atom", i), j + 1)
                    i = j + 1
                elif e in ("r", "R"):
                    _, _, end = read_token(text, j + 1)
                    add(Node("atom", i), end)
                    i = end
                else:
                    raise ParseError("unknown # syntax at offset %d" % i)
            else:
                raise ParseError("unknown # syntax at offset %d" % i)
        else:
            name, raw, end = read_token(text, i)
            if raw == ".":
                parent = stack[-1]
                if parent.kind not in ("list", "vector") or parent.dot:
                    raise ParseError("misplaced dot at offset %d" % i)
                parent.dot = True
            else:
                add(Node("symbol", i, name), end)
            i = end
    if len(stack) != 1:
        raise ParseError("unclosed form at offset %d" % stack[-1].start)
    return top.items


def symbol_at(node, index):
    if len(node.items) > index and node.items[index].kind == "symbol":
        return node.items[index].value
    return None


def is_symbol(node, name):
    return node.kind == "symbol" and node.value == name


def analyze(job):
    """Parse one file; return its definitions, calling forms and registrations."""
    path, text = job
    try:
        forms = parse(text)
    except (ParseError, ValueError) as error:
        raise ParseError("%s: %s" % (path, error)) from None
    newlines = []
    pos = text.find("\n")
    while pos >= 0:
        newlines.append(pos)
        pos = text.find("\n", pos + 1)

    def line(offset):
        return bisect_left(newlines, offset) + 1

    defs, calls, regs = [], {}, []
    for form in forms:
        enclosing = None
        if form.kind == "list" and symbol_at(form, 0) in DEFINERS:
            enclosing = symbol_at(form, 1)
            if enclosing is not None:
                defs.append({"name": enclosing,
                             "start": line(form.start),
                             "end": line(form.end - 1),
                             "text": text[form.start : form.end]})
        todo = [(form, False)]
        while todo:
            node, quoted = todo.pop()
            if node.items is None:
                continue
            if node.kind == "prefix":
                quoted = quoted or node.value in ("'", "`", "#'")
            elif node.kind == "list":
                head = symbol_at(node, 0)
                if head is not None and not quoted:
                    calls.setdefault(head, []).append(
                        (line(node.items[0].start), enclosing))
                quoted = quoted or head in ("quote", "function")
                items = node.items
                ids = [b.value for a, b in zip(items, items[1:])
                       if is_symbol(a, ":id") and b.kind == "string"]
                if ids and any(is_symbol(x, ":description") for x in items):
                    regs.append((node.start, ids[0],
                                 any(is_symbol(x, ":intent") for x in items)))
            if node.tail is not None:
                todo.append((node.tail, quoted))
            todo.extend((child, quoted) for child in node.items)
    return path, {"defs": defs, "calls": calls, "regs": regs}


def self_test():
    sample = (';; ) (\n(defun a? (x) "s\\")\\\n(" ?( ?\\( ?\\" ?\\; ?\\\\ ?; ?" '
              "?\\C-x ?\\M-\\C-x ?\\^? ?\\x41 ?\\s ?\\N{BULLET} b\\(c "
              "'(q) `(r ,(s) ,@(t)) #'u (function (v)) [w (y)] #s(h d (z)) "
              '#("p" 0 1 (face bold)) (k . v) #x1F #:g (m x))\n')
    result = analyze(("self-test", sample))[1]
    heads = sorted(result["calls"])
    expected = ["defun", "face", "function", "k", "m", "x", "y", "z"]
    assert heads == expected, heads
    assert [(d["name"], d["start"], d["end"]) for d in result["defs"]] == [("a?", 2, 3)]
    for bad in ("(a", "a)", '"a', "(a]", "'", "(a . )"):
        try:
            parse(bad)
        except ParseError:
            continue
        raise AssertionError("accepted unbalanced input %r" % bad)


def git(*args, data=None):
    here = os.path.dirname(os.path.abspath(__file__))
    return subprocess.run(("git", "-C", here) + args, input=data, check=True,
                          stdout=subprocess.PIPE).stdout


def modules(commit):
    """Map each root anvil*.el file of COMMIT to its blob id."""
    out = {}
    for record in git("ls-tree", "-z", "--full-tree", commit).split(b"\0"):
        if not record:
            continue
        meta, name = record.split(b"\t", 1)
        _, kind, oid = meta.decode().split()
        name = name.decode()
        if kind == "blob" and name.startswith("anvil") and name.endswith(".el"):
            out[name] = oid
    return out


def read_blobs(oids):
    data = git("cat-file", "--batch", data="".join(o + "\n" for o in oids).encode())
    texts, pos = [], 0
    for _ in oids:
        eol = data.index(b"\n", pos)
        size = int(data[pos:eol].split()[2])
        texts.append(data[eol + 1 : eol + 1 + size].decode("utf-8"))
        pos = eol + size + 2
    return texts


def task_d(new, old):
    out = []
    for path, info in new.items():
        if path not in old:
            continue  # unchanged blob
        before = {}
        for d in old[path]["defs"]:
            before.setdefault(d["name"], set()).add(d["text"])
        for d in info["defs"]:
            if d["text"] in before.get(d["name"], ()):
                continue
            callers = sorted(
                ((f, line, enclosing) for f, other in new.items()
                 for line, enclosing in other["calls"].get(d["name"], ())),
                key=lambda c: (c[0], c[1], c[2] or ""))
            out.append({"name": d["name"], "file": path,
                        "start": d["start"], "end": d["end"],
                        "callers": [{"file": f, "line": line, "in": enclosing}
                                    for f, line, enclosing in callers]})
    return sorted(out, key=lambda x: (x["name"], x["file"], x["start"]))


def task_e(new):
    total = missing = 0
    by_file = {}
    for path, info in new.items():
        total += len(info["regs"])
        ids = sorted(i for _, i, has_intent in info["regs"] if not has_intent)
        if ids:
            by_file[path] = ids
            missing += len(ids)
    return {"total": total, "missing_intent_total": missing, "by_file": by_file}


def task_f(new):
    # --full-history: every reachable commit that changes a module counts,
    # including those git's default history simplification would hide.
    log = git("log", "--full-history", "--no-merges", "--no-renames", "-30",
              "--format=%x01%H", "--name-only", SUBJECT, "--",
              ":(top,glob)anvil*.el").decode()
    chunks = log.split("\x01")[1:]
    assert len(chunks) == 30, len(chunks)
    counts = {}
    for chunk in chunks:
        for name in set(chunk.split("\n")[1:]):
            if name in new:
                counts[name] = counts.get(name, 0) + 1
    out = []
    for name, commits in sorted(counts.items(), key=lambda x: (-x[1], x[0]))[:5]:
        defs = new[name]["defs"]
        longest = None
        if defs:
            lines, dname = min((d["start"] - d["end"] - 1, d["name"]) for d in defs)
            longest = {"name": dname, "lines": -lines}
        out.append({"file": name, "commits": commits,
                    "definitions": len(defs), "longest": longest})
    return out


def task_control(new):
    found = [{"name": CONTROL, "file": path, "start": d["start"], "end": d["end"]}
             for path, info in new.items() for d in info["defs"]
             if d["name"] == CONTROL]
    assert len(found) == 1, found
    return found[0]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", required=True)
    args = parser.parse_args()
    self_test()
    head, base = modules(SUBJECT), modules(BASE)
    changed = sorted(p for p, oid in head.items() if base.get(p) != oid)
    jobs = [(SUBJECT, p, head[p]) for p in sorted(head)]
    jobs += [(BASE, p, base[p]) for p in changed if p in base]
    texts = read_blobs([oid for _, _, oid in jobs])
    with ProcessPoolExecutor(max_workers=min(4, os.cpu_count() or 1)) as pool:
        results = list(pool.map(analyze, [(j[1], t) for j, t in zip(jobs, texts)]))
    new = {p: info for (c, _, _), (p, info) in zip(jobs, results) if c == SUBJECT}
    old = {p: info for (c, _, _), (p, info) in zip(jobs, results) if c == BASE}
    for path in changed:
        old.setdefault(path, {"defs": []})  # file added since BASE
    answer = {"d": task_d(new, old), "e": task_e(new), "f": task_f(new),
              "control": task_control(new)}
    with open(args.out, "w", encoding="utf-8", newline="\n") as handle:
        handle.write(json.dumps(answer, sort_keys=True, indent=1,
                                ensure_ascii=False) + "\n")
    print("parsed %d modules completely" % len(new), file=sys.stderr)


if __name__ == "__main__":
    main()
