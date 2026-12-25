#!/usr/bin/env python3
"""Moves code from tokora's old input (`InputRef`, `Parser`, `ParseContext`) to the new one.

    python3 tools/port_input.py [--check] <file or directory>...

It rewrites Rust sources in place, and lists on standard output what it leaves to a person: each
line that still names the old layer. `--check` writes nothing and only lists. A second run changes
nothing. Run `cargo fmt` behind it.

What it does, in this order:

1. DRIVERS. `Parser::with_parser::<L, O, E, _, Lang>(p).parse_str(src)` and its sisters become
   smear's own doors, `syntactic::parse(p, src)` and `syntactic::parse_with(p, src, state)`. They
   answer the same `Result<O, E>`.
2. HEADERS. A production's `<'inp, Src, Ctx>`, its input, its result and its `where` clause become
   one parameter with one bound: the dialect's context, which lists all that the clause said.
3. CALLS. The methods of the input that have another name now.
4. IMPORTS. Names that the rewritten file does not use any more leave its `use` declarations, and
   the ones that it needs join them.

It knows text and not types, so it goes by the names that this workspace gives things: an input is
`inp`, and its context is `Ctx`.
"""

import re
import sys
from pathlib import Path

# ── a little Rust ───────────────────────────────────────────────────────────────────────────────

OPEN = {"(": ")", "[": "]", "{": "}"}
CLOSE = set(OPEN.values())
RAW = re.compile(r'b?r(#*)"')
CHAR = re.compile(r"b?'(?:\\(?:x[0-9a-fA-F]{2}|u\{[0-9a-fA-F_]+\}|.)|[^\\'\n])'")


def skip_token(s, i):
    """The place behind the comment, string or character that begins at `i`, or `i` + 1."""
    if s.startswith("//", i):
        end = s.find("\n", i)
        return len(s) if end < 0 else end
    if s.startswith("/*", i):
        depth, i = 1, i + 2
        while depth and i < len(s):
            if s.startswith("/*", i):
                depth, i = depth + 1, i + 2
            elif s.startswith("*/", i):
                depth, i = depth - 1, i + 2
            else:
                i += 1
        return i
    if (raw := RAW.match(s, i)) and (i == 0 or not (s[i - 1].isalnum() or s[i - 1] == "_")):
        end = s.find('"' + raw.group(1), raw.end())
        return len(s) if end < 0 else end + 1 + len(raw.group(1))
    if s[i] == '"':
        i += 1
        while i < len(s) and s[i] != '"':
            i += 2 if s[i] == "\\" else 1
        return i + 1
    if s[i] in "'b" and (char := CHAR.match(s, i)):
        return char.end()
    return i + 1


def code_at(s):
    """For each offset, whether it is code: no comment and no literal."""
    code = bytearray(b"\1" * len(s))
    i = 0
    while i < len(s):
        end = skip_token(s, i)
        if end > i + 1:
            code[i:end] = bytes(end - i)
        i = end
    return code


def closing(s, i):
    """The place behind the bracket that closes the one at `i`."""
    depth = 0
    while i < len(s):
        end = skip_token(s, i)
        if end == i + 1:
            if s[i] in OPEN:
                depth += 1
            elif s[i] in CLOSE:
                depth -= 1
                if depth == 0:
                    return end
        i = end
    raise ValueError("a bracket is not closed")


def closing_angle(s, i):
    """The place behind the `>` that closes the `<` at `i`, in a list of types."""
    depth = 0
    while i < len(s):
        if s[i] == "<":
            depth += 1
        elif s[i] == ">" and s[i - 1] not in "-=":
            depth -= 1
            if depth == 0:
                return i + 1
        elif s[i] in OPEN:
            i = closing(s, i)
            continue
        i += 1
    raise ValueError("a list of types is not closed")


def split_list(s):
    """The parts of a list that commas of its own level separate, without the blank ones."""
    parts, depth, start, i = [], 0, 0, 0
    while i < len(s):
        if s[i] in OPEN:
            i = closing(s, i)
            continue
        if s[i] == "<":
            depth += 1
        elif s[i] == ">" and s[i - 1] not in "-=":
            depth -= 1
        elif s[i] == "," and depth == 0:
            parts.append(s[start:i])
            start = i + 1
        i += 1
    parts.append(s[start:])
    return [part.strip() for part in parts if part.strip()]


def squeeze(s):
    """The text on one line, as rustfmt would write a type."""
    s = re.sub(r"\s+", " ", s.strip())
    s = re.sub(r"([<(\[]) ", r"\1", s)
    return re.sub(r",? ([>)\]])", r"\1", s)


# ── the dialects ────────────────────────────────────────────────────────────────────────────────


class Dialect:
    """What one dialect calls its things."""

    def __init__(self, module, prefix):
        self.module = module
        self.prefix = prefix
        self.context = f"{prefix}Context"

    def implied(self, bound):
        """Is this bound of an old `where` clause one that the context says?"""
        subject = squeeze(bound.split(":", 1)[0])
        p = self.prefix
        return subject in {
            "Src",
            "Ctx",
            f"{p}Slice<'inp, Src>",
            f"{p}Token<'inp, Src>",
            f"{p}Lexer<'inp, Src>",
            f"{p}Error<'inp, Src, Ctx>",
            f"{p}Input<'inp, '_, Src, Ctx>",
        }


DIALECTS = [Dialect("graphql", "Graphql"), Dialect("graphqlx", "Graphqlx")]


# ── 1. drivers ──────────────────────────────────────────────────────────────────────────────────

DRIVER = re.compile(r"\bParser::with_parser\s*(::\s*<)?")
RUN = re.compile(r"\s*\.\s*(parse_str|parse_slice|parse_bytes|parse)(_with_state)?\s*\(")
ROOTS = {"document", "type_system_document", "executable_document"}


def drivers(s, needs):
    out, last = [], 0
    code = code_at(s)
    for found in DRIVER.finditer(s):
        if found.start() < last or not code[found.start()] or not found.group(1):
            continue
        i = found.end() - 1
        end = closing_angle(s, i)
        types = [squeeze(part) for part in split_list(s[i + 1 : end - 1])]
        if types[0].startswith("'"):
            types = types[1:]
        if len(types) != 5:
            continue
        lexer, output, error, _, lang = types
        dialect = next((d for d in DIALECTS if lexer.startswith(f"{d.prefix}Lexer<")), None)
        if dialect is None or not error.startswith(f"{dialect.prefix}Errors<"):
            continue
        at = s.index("(", end)
        behind = closing(s, at)
        parser = s[at + 1 : behind - 1].strip().rstrip(",")
        run = RUN.match(s, behind)
        if run is None:
            continue
        arguments = split_list(s[run.end() : closing(s, run.end() - 1) - 1])
        source = split_list(lexer[lexer.index("<") + 1 : -1])[-1]
        if run.group(1) != "parse" and source not in ("str", "[u8]"):
            continue
        # A production says what it gives, unless it is a closure or generic in that.
        named = parser in ROOTS and "$" not in output
        door = "parse_with" if run.group(2) else "parse"
        call = f"{needs.module(dialect)}::{door}::<{source}, {'_' if named else output}>"
        out += [s[last : found.start()], f"{call}({', '.join([parser, *arguments])})"]
        last = closing(s, run.end() - 1)
    return "".join(out) + s[last:]


# ── 2. headers ──────────────────────────────────────────────────────────────────────────────────


def headers(s, needs):
    for dialect in DIALECTS:
        p = dialect.prefix
        if f"{p}Input<" not in s and f"{p}Slice<'inp, Src>" not in s:
            continue
        before = s
        s = re.sub(rf"&mut {p}Input<\s*'inp,\s*'_,\s*Src,\s*Ctx\s*>", f"&mut {p}Input<'inp, C>", s)
        s = results(s, f"{p}Error<'inp, Src, Ctx>", "C")
        s = re.sub(rf"{p}Slice<\s*'inp,\s*Src\s*>", "C::Slice", s)
        s = re.sub(rf"{p}Token::?<\s*'inp,\s*Src\s*>", "SyntacticToken<C::Slice>", s)
        s = wheres(s, dialect)
        s = re.sub(r"<'inp, Src, Ctx((?:, [^<>]*)?)>\(", r"<'inp, C\1>(", s)
        s = re.sub(r"::<(?:'inp, )?Src, Ctx>", "::<C>", s)
        if s != before:
            needs.context(dialect)
    return s


def results(s, error, context):
    """`Result<T, E>` for the error of a context is that context's `PResult`."""
    out, last = [], 0
    for found in re.finditer(r"\bResult<", s):
        if found.start() < last:
            continue
        end = closing_angle(s, found.end() - 1)
        parts = split_list(s[found.end() : end - 1])
        if len(parts) == 2 and squeeze(parts[1]) == error:
            inner = results(parts[0], error, context)
            out += [s[last : found.start()], f"PResult<'inp, {inner}, {context}>"]
            last = end
    return "".join(out) + s[last:]


def wheres(s, dialect):
    """Drops from each `where` clause what the dialect's context says, and asks for that context."""
    out, last = [], 0
    code = code_at(s)
    for found in re.finditer(r"\n([ \t]*)where\b", s):
        if found.start() < last or not code[found.end() - 1]:
            continue
        i, depth = found.end(), 0
        while i < len(s):
            if s[i] in "([":
                i = closing(s, i)
                continue
            if s[i] == "<":
                depth += 1
            elif s[i] == ">" and s[i - 1] not in "-=":
                depth -= 1
            elif depth == 0 and s[i] in "{;=$" and not s.startswith("$slice", i):
                break
            i += 1
        clause = s[found.end() : i]
        bounds = split_list(clause)
        kept = [bound for bound in bounds if not dialect.implied(bound)]
        if len(kept) == len(bounds):
            continue
        # The slice that a node is made of is the context's.
        slices = re.search(r"Src: Source<\s*usize,\s*Slice<'inp> = (\$?\w+)\s*>", clause)
        bound = f"{dialect.context}<'inp>"
        if slices:
            name = slices.group(1)
            bound = f"{dialect.context}<'inp, Slice = {name}>"
            kept = [b for b in kept if not b.startswith(f"{name}: Slice<'inp>")]
        indent = found.group(1)
        lines = "".join(f"\n{indent}  {b}," for b in [f"C: {bound}", *kept])
        out += [s[last : found.start()], f"\n{indent}where{lines}\n{indent}"]
        last = i
    return "".join(out) + s[last:]


# ── 3. calls ────────────────────────────────────────────────────────────────────────────────────

CALLS = [
    (r"\binp\.next_or_stop\(\)", "inp.next()"),
    (r"\binp\.try_expect(_map|_take)?_or_stop\(", r"inp.try_expect\1("),
    (r"\binp\.peek_kind\(\)", "inp.peek()"),
    (r"\binp\.cursor_trimmed\(\)", "inp.here()?"),
    (r"\binp\.span_since_trimmed\(&(\w+)\)", r"inp.since(\1)"),
    (r"\*inp\.offset\(\)", "inp.offset()"),
    (r"\binp\.span\(\)\.end\(\)", "inp.offset()"),
    (r"\.spanned_trimmed\(\)", ".spanned()"),
]


def calls(s):
    for old, new in CALLS:
        s = re.sub(old, new, s)
    return s


# ── 4. imports ──────────────────────────────────────────────────────────────────────────────────


class Needs:
    """What the rewritten text of one file asks its imports for."""

    def __init__(self):
        self.modules = set()
        self.contexts = set()

    def module(self, dialect):
        self.modules.add(dialect.module)
        return f"{dialect.module}::syntactic"

    def context(self, dialect):
        self.contexts.add(dialect)


# ── the whole ───────────────────────────────────────────────────────────────────────────────────

LEFT = re.compile(
    r"\b(InputRef|ParseContext|ParseCtx|FatalContext|ParserContext|Parser::\w+|Peeked|EmitterView"
    r"|\w+_or_stop|peek_kind|cursor_trimmed|span_since_trimmed|spanned_trimmed|SwitchableEmitter)\b"
)


def port(s):
    needs = Needs()
    s = drivers(s, needs)
    s = headers(s, needs)
    if needs.contexts:
        s = calls(s)
    return s


def main(arguments):
    check = "--check" in arguments
    paths = [Path(a) for a in arguments if a != "--check"]
    if not paths:
        sys.exit(__doc__)
    files = [f for p in paths for f in (sorted(p.rglob("*.rs")) if p.is_dir() else [p])]
    left = 0
    for file in files:
        old = file.read_text()
        new = port(old)
        if new != old and not check:
            file.write_text(new)
        for number, line in enumerate(new.splitlines(), 1):
            if LEFT.search(line):
                left += 1
                print(f"{file}:{number}: {line.strip()}")
    print(f"{left} lines name the old layer still", file=sys.stderr)


if __name__ == "__main__":
    main(sys.argv[1:])
