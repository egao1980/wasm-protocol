"""Regenerate the reference binaries of wasm-protocol's binary tests.

Run from anywhere (paths are relative to this file):

    uv run -q --with wasmtime==51.0.0 python -I tests/fixtures/gen_reference.py

The encoder is the `wat` crate (the one `wasm-tools parse` uses), reached
through wasmtime-py's `wat2wasm`. Writes:

- binary/<name>.wasm for every binary/<name>.wat (each must also validate);
- reference/<name>.txt for every spec/<name>.wast with modules, and
  reference-3.0/<path>.txt for every spec-3.0/<path>.wast (wg-3.0, by slice): one row per
  text module and per quote module outside assert_malformed, keyed by the line
  of the command's opening parenthesis (what read-wast reports as
  wast-command-line): `<line> <hex>`, or `<line> refused <message>` when the
  wat crate does not take the module.
"""
import os
import sys

import wasmtime

HERE = os.path.dirname(os.path.abspath(__file__))
VERSION = "wasmtime 51.0.0"
COMMANDS = {"assert_invalid", "assert_malformed", "assert_trap",
            "assert_unlinkable", "assert_uninstantiable", "assert_exhaustion",
            "assert_return"}
FIELDS = {"type", "rec", "tag", "import", "func", "table", "memory", "global", "export",
          "start", "elem", "data"}


class Node:
    def __init__(self, kind, start, line):
        self.kind, self.start, self.line = kind, start, line
        self.end, self.children, self.text = None, [], None


def parse(src):
    """Top-level forms of SRC: strings, ;; and nested (; ;) comments aware."""
    i, line, n = 0, 1, len(src)
    stack, top = [], []

    def add(node):
        (stack[-1].children if stack else top).append(node)

    while i < n:
        c = src[i]
        if c == "\n":
            line += 1
            i += 1
        elif c in " \t\r":
            i += 1
        elif src.startswith(";;", i):
            j = src.find("\n", i)
            i = n if j < 0 else j
        elif src.startswith("(;", i):
            depth, i = 1, i + 2
            while depth:
                if src.startswith("(;", i):
                    depth, i = depth + 1, i + 2
                elif src.startswith(";)", i):
                    depth, i = depth - 1, i + 2
                else:
                    if src[i] == "\n":
                        line += 1
                    i += 1
        elif c == "(":
            # (@id ...) is an annotation (annotations.wast); (@custom ...) is a field
            annot = src.startswith("(@", i) and not src.startswith("(@custom", i)
            node = Node("annot" if annot else "list", i, line)
            add(node)
            stack.append(node)
            i += 1
        elif c == ")":
            node = stack.pop()
            node.end = i + 1
            i += 1
        elif c == '"':
            node = Node("string", i, line)
            i += 1
            while src[i] != '"':
                if src[i] == "\\":
                    i += 1
                if src[i] == "\n":
                    line += 1
                i += 1
            i += 1
            node.end = i
            node.text = src[node.start:i]
            add(node)
        else:
            node = Node("atom", i, line)
            i += 1  # a lone ";" (annotations.wast) is a one-character atom
            while i < n and src[i] not in ' \t\r\n()";':
                i += 1
            node.end = i
            node.text = src[node.start:i]
            add(node)
    assert not stack, "unbalanced script"
    return top


def string_bytes(literal):
    """The bytes of a WAT string literal (with its quotes)."""
    s, out, i = literal[1:-1], bytearray(), 0
    simple = {"t": 9, "n": 10, "r": 13, '"': 34, "'": 39, "\\": 92}
    while i < len(s):
        c = s[i]
        if c != "\\":
            out += c.encode("utf-8")
            i += 1
        elif s[i + 1] in simple:
            out.append(simple[s[i + 1]])
            i += 2
        elif s[i + 1] == "u":
            j = s.index("}", i)
            out += chr(int(s[i + 3:j].replace("_", ""), 16)).encode("utf-8")
            i = j + 1
        else:
            out.append(int(s[i + 1:i + 3], 16))
            i += 3
    return bytes(out)


def kids(node):
    """NODE's children without annotations."""
    return [c for c in node.children if c.kind != "annot"]


def head(node):
    children = kids(node) if node.kind == "list" else []
    return children[0].text if children and children[0].kind == "atom" else None


def module_text(src, command):
    """(kind, text) of the module COMMAND holds, or None."""
    name = head(command)
    if name == "module":
        module = command
    elif name in COMMANDS and len(kids(command)) > 1 \
            and head(kids(command)[1]) == "module":
        module = kids(command)[1]
    else:
        return None
    rest = kids(module)[1:]
    definition = rest and rest[0].kind == "atom" and rest[0].text == "definition"
    if definition:  # 3.0 script syntax: (module definition $id? ...) is not instantiated
        rest = rest[1:]
    if rest and rest[0].kind == "atom" and rest[0].text == "instance":
        return None  # (module instance $i $m): no module text
    if rest and rest[0].kind == "atom" and rest[0].text.startswith("$"):
        rest = rest[1:]
    if rest and rest[0].kind == "atom" and rest[0].text == "binary":
        return None
    if rest and rest[0].kind == "atom" and rest[0].text == "quote":
        if name == "assert_malformed":
            return None
        return "quote", b"".join(string_bytes(s.text) for s in rest[1:])
    if definition:
        return "text", "(module " + " ".join(src[n.start:n.end] for n in rest) + ")"
    return "text", src[module.start:module.end]


def encode(text):
    try:
        return bytes(wasmtime.wat2wasm(text)).hex(), None
    except Exception as e:  # the wat crate refuses the module
        return None, " ".join(str(e).split())[:200]


def wast_files(spec_dir):
    """Paths of the .wast files under SPEC_DIR, relative to it, sorted."""
    found = []
    for base, _dirs, files in os.walk(spec_dir):
        for name in files:
            if name.endswith(".wast"):
                found.append(os.path.relpath(os.path.join(base, name), spec_dir))
    return sorted(found)


def spec(spec_name="spec", out_name="reference"):
    spec_dir = os.path.join(HERE, spec_name)
    out_dir = os.path.join(HERE, out_name)
    total = refused = 0
    for name in wast_files(spec_dir):
        with open(os.path.join(spec_dir, name), encoding="utf-8") as f:
            src = f.read()
        rows = []
        forms = parse(src)
        if forms and head(forms[0]) in FIELDS:
            hexed, why = encode("(module\n" + src + "\n)")
            total += 1
            refused += hexed is None
            rows.append(f"{forms[0].line} " + (hexed or f"refused {why}"))
            forms = []
        for command in forms:
            found = module_text(src, command)
            if not found:
                continue
            kind, text = found
            if kind == "quote":
                try:
                    text = text.decode("utf-8")
                except UnicodeDecodeError:
                    hexed, why = None, "quote module is not UTF-8"
                else:
                    hexed, why = encode(text)
            else:
                hexed, why = encode(text)
            total += 1
            if hexed is None:
                refused += 1
                rows.append(f"{command.line} refused {why}")
            else:
                rows.append(f"{command.line} {hexed}")
        if rows:
            out = os.path.join(out_dir, name[:-5] + ".txt")
            os.makedirs(os.path.dirname(out), exist_ok=True)
            with open(out, "w") as f:
                f.write(f"# {VERSION} wat2wasm of {spec_name}/{name}: <line> <hex> | <line> refused <why>\n")
                f.write("\n".join(rows) + "\n")
    print(f"{spec_name}: {total} modules, {refused} refused")


def curated():
    bin_dir = os.path.join(HERE, "binary")
    engine = wasmtime.Engine()
    for name in sorted(os.listdir(bin_dir)):
        if not name.endswith(".wat"):
            continue
        with open(os.path.join(bin_dir, name), encoding="utf-8") as f:
            data = bytes(wasmtime.wat2wasm(f.read()))
        try:
            wasmtime.Module.validate(engine, data)
        except Exception as e:
            sys.exit(f"binary/{name} does not validate: {e}")
        with open(os.path.join(bin_dir, name[:-4] + ".wasm"), "wb") as f:
            f.write(data)
        print(f"binary/{name}: {len(data)} bytes")


if __name__ == "__main__":
    curated()
    spec()
    spec("spec-3.0", "reference-3.0")
    sys.exit(0)
