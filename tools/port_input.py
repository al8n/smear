#!/usr/bin/env python3
"""Moves code from tokora's old input (`Parser`, `InputRef`, `ParseContext`) to the new one.

    python3 tools/port_input.py [--only graphql|graphqlx] [--check] <file or directory>...

It rewrites Rust sources in place, with the examples in their documentation and in Markdown files,
and lists on standard output what it leaves to a person: each line that still names the old input.
`--check` writes nothing and only lists. `--only` moves the code of one dialect, for a tree in which the other
stands on the old input still. A second run changes nothing. Run `cargo fmt` behind it.

What it does, in this order:

1. DRIVERS. `Parser::with_parser::<L, O, E, _, Lang>(p).parse_str(src)` and its sisters become the
   dialect's own doors, `syntactic::parse(p, src)` and `syntactic::parse_with(p, src, state)`, which
   answer the same `Result<O, E>`.
2. HEADERS. A production's `<'inp, Src, Ctx>`, its input, its result and its `where` clause become
   one parameter with one bound: the dialect's context, which lists all that the clause said. A
   function that takes a production, or runs one in a context of its own, has its types moved.
3. CALLS. The methods of the input that have another name now, where a header was moved.
4. LIFETIMES. One that a function's header declared for its body alone goes, where elision gives the
   same signature without it.
5. IMPORTS. A name that the new text does not use any more leaves its `use` declaration, one that has
   moved is imported from where it is now, and what the new text needs joins them.

It knows text and not types, so it goes by the names that this workspace gives things: an input is
`inp`, and its context is `Ctx`. What it cannot do is listed at `LEFT` and in the pull request that
brings it.
"""

import re
import sys
from pathlib import Path

# ── a little Rust ───────────────────────────────────────────────────────────────────────────────

OPEN = {"(": ")", "[": "]", "{": "}"}
CLOSE = set(OPEN.values())
COMMENT = re.compile(r"//[^\n]*|/\*.*?\*/", re.S)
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


def blanked(s):
    """The text with its comments and literals blanked, at the same offsets."""
    out, i = [], 0
    while i < len(s):
        end = skip_token(s, i)
        out.append(s[i] if end == i + 1 else re.sub(r"[^\n]", " ", s[i:end]))
        i = end
    return "".join(out)


def closing(code, i):
    """The place behind the bracket that closes the one at `i` of a blanked text."""
    depth = 0
    for at in range(i, len(code)):
        if code[at] in OPEN:
            depth += 1
        elif code[at] in CLOSE:
            depth -= 1
            if depth == 0:
                return at + 1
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
    code, parts, depth, start, i = blanked(s), [], 0, 0, 0
    while i < len(s):
        if code[i] in OPEN:
            i = closing(code, i)
            continue
        if code[i] == "<":
            depth += 1
        elif code[i] == ">" and code[i - 1] not in "-=":
            depth -= 1
        elif code[i] == "," and depth <= 0:
            parts.append(s[start:i])
            start = i + 1
        i += 1
    parts.append(s[start:])
    return [part.strip() for part in parts if COMMENT.sub("", part).strip()]


def squeeze(s):
    """The text on one line, as rustfmt would write a type."""
    s = re.sub(r"\s+", " ", s.strip())
    s = re.sub(r"([<(\[]) ", r"\1", s)
    return re.sub(r",? ([>)\]])", r"\1", s)


def replace_spans(s, spans):
    """The text with each `(start, end, new)` replaced. They do not overlap."""
    out, last = [], 0
    for start, end, new in sorted(spans):
        if start < last:
            continue
        out += [s[last:start], new]
        last = end
    return "".join(out) + s[last:]


# What stands for the `# ` of an example's hidden line while the example is Rust.
HIDDEN = "/*#*/"


def shown(s):
    """The text without the marks of hidden lines, for a piece that goes on one line."""
    return s.replace(HIDDEN, "")


# ── the dialects ────────────────────────────────────────────────────────────────────────────────


class Dialect:
    """What one dialect calls its things."""

    def __init__(self, module, prefix):
        self.module = module
        self.prefix = prefix
        self.context = f"{prefix}Context"

    def said(self, bounds):
        """Those of an old `where` clause's bounds that the context says, if it is of this dialect."""
        subjects = {bound: squeeze(blanked(bound).split(":", 1)[0]) for bound in bounds}
        own = re.compile(rf"{self.prefix}(Slice|Token|Lexer|Error|Input)<'inp, (?:'_, )?Src(, Ctx)?>")
        if not any(own.fullmatch(subject) for subject in subjects.values()):
            return []
        return [b for b, at in subjects.items() if own.fullmatch(at) or at in ("Src", "Ctx")]


DIALECTS = [Dialect("graphql", "Graphql"), Dialect("graphqlx", "Graphqlx")]

# ── 1. drivers ──────────────────────────────────────────────────────────────────────────────────

# Some files call tokora's parser by another name, beside another crate's.
DRIVER = re.compile(r"\b\w*Parser::with_parser\s*::\s*<")
RUN = re.compile(r"\s*\.\s*(parse_str|parse_slice|parse_bytes|parse)(_with_state)?\s*\(")
PLAIN = re.compile(r'\w+|"(?:[^"\\]|\\.)*"|r(#*)".*"\1', re.S)
ROOT = r"\b((type_system_|executable_)?document|graphql|graphqlx(_schema)?)$"


def drivers(s, needs):
    code, spans = blanked(s), []
    for found in DRIVER.finditer(code):
        i = found.end() - 1
        end = closing_angle(code, i)
        types = [squeeze(part) for part in split_list(s[i + 1 : end - 1])]
        if types[0].startswith("'"):
            types = types[1:]
        if len(types) != 5:
            continue
        lexer, output, error, _, _ = types
        dialect = next((d for d in needs.dialects if lexer.startswith(f"{d.prefix}Lexer<")), None)
        if dialect is None or not error.startswith(f"{dialect.prefix}Errors<"):
            continue
        at = code.index("(", end)
        behind = closing(code, at)
        run = RUN.match(code, behind)
        if run is None:
            continue
        parser = shown(s[at + 1 : behind - 1]).strip().rstrip(",")
        finish = closing(code, run.end() - 1)
        arguments = split_list(shown(s[run.end() : finish - 1]))
        source = split_list(lexer[lexer.index("<") + 1 : -1])[-1]
        door = "parse_with" if run.group(2) else "parse"
        # A production says what it gives, unless it is a closure or generic in that.
        output = "_" if re.search(ROOT, parser) else output
        # Without its type, a `&String` is no `&str`, a `b"…"` is no slice, and what a closure is
        # handed is nothing yet.
        is_plain = source == "str" and PLAIN.fullmatch(arguments[0])
        if is_plain and re.search(rf"\|(?:\w+, )*{re.escape(arguments[0])}(?:, \w+)*\|", code):
            is_plain = False
        types = "" if is_plain and output == "_" else f"::<{source}, {output}>"
        call = f"{needs.module(dialect)}::{door}{types}"
        spans.append((found.start(), finish, f"{call}({', '.join([parser, *arguments])})"))
    return replace_spans(s, spans)


CONTEXT = re.compile(r"\bParserContext<")
GOES_ON = re.compile(r"\bParser::with_parser_and_context\s*::\s*<")
GIVEN = re.compile(r"ParserContext::of\((.*)\)$", re.S)


def contexts(s, needs):
    """A context that names its emitter names its error too, and an emitter is handed to a run."""
    code, spans = blanked(s), []
    collects = r"\btype (\w+)<'inp>\s*=\s*Verbose<(\w+<[^,;]*>),"
    named = [(found.start(), *found.groups()) for found in re.finditer(collects, s)]
    ours = [f"{d.prefix}{part}<" for d in needs.dialects for part in ("Lexer", "Errors")]
    for found in CONTEXT.finditer(code):
        end = closing_angle(code, found.end() - 1)
        types = split_list(s[found.end() : end - 1])
        if len(types) != 5 or not types[3].startswith("DefaultCache<"):
            continue
        inp, lexer, emitter, _, language = types
        verbose = re.match(r"Verbose<(\w+<[^,;]*>),", emitter)
        # By the name that stands nearest before it: two dialects in one file call theirs the same.
        above = [e for at, name, e in named if at < end and emitter.startswith(f"{name}<")]
        error = verbose.group(1) if verbose else (above or [None])[-1]
        if error and error.startswith(tuple(ours)):
            new = ", ".join([inp, lexer, error, emitter, language])
            spans.append((found.start(), end, f"ParserContext<{new}>"))
    if not spans:
        return s
    s = replace_spans(s, spans)
    code, spans = blanked(s), []
    for found in GOES_ON.finditer(code):
        i = found.end() - 1
        end = closing_angle(code, i)
        types = [squeeze(part) for part in split_list(s[i + 1 : end - 1])]
        types = types[1:] if types[0].startswith("'") else types
        at = code.index("(", end)
        behind = closing(code, at)
        run, handed = RUN.match(code, behind), split_list(s[at + 1 : behind - 1])
        given = GIVEN.match(handed[1]) if len(handed) == 2 else None
        if not (run and given and types[0].startswith(tuple(ours))):
            continue
        finish = closing(code, run.end() - 1)
        source, *state = split_list(s[run.end() : finish - 1])
        state = state[0] if state else "Default::default()"
        arguments = ", ".join([handed[0], source, state, given.group(1), "Limits::DEFAULT"])
        call = f"parse_with::<{types[2]}, _>({arguments}).0.map_err(Failure::into_error)"
        spans.append((found.start(), finish, call))
    needs.runs = bool(spans)
    return replace_spans(s, spans)


COLLECTS = re.compile(r"\bVerbose<")


def emitters(s, needs):
    """A collecting emitter has the allocator where it had the language, and is the new layer's."""
    code, spans = blanked(s), []
    ours = tuple(f"{d.prefix}Errors<" for d in needs.dialects)
    given = []
    for found in CONTEXT.finditer(code):
        types = split_list(s[found.end() : closing_angle(code, found.end() - 1) - 1])
        if len(types) == 5 and types[2].startswith(ours):
            given.append((found.start(), types[3]))
    for found in COLLECTS.finditer(code):
        end = closing_angle(code, found.end() - 1)
        types = split_list(s[found.end() : end - 1])
        named = re.search(r"\btype (\w+)<'inp>\s*=\s*$", code[: found.start()])
        spelled = s[found.start() : end] if named is None else f"{named.group(1)}<'inp>"
        # Another dialect's of the same name may stand further below: the nearest one is meant.
        again = re.search(rf"\btype {named.group(1)}<", code[end:]) if named else None
        until = end + again.start() if again else len(code)
        if len(types) == 3 and any(
            squeeze(emitter) == squeeze(spelled) and (named is None or found.start() < at < until)
            for at, emitter in given
        ):
            spans.append((found.start(), end, f"Verbose<{', '.join(types[:2])}>"))
    needs.collects = bool(spans)
    return replace_spans(s, spans)


# ── 2. headers ──────────────────────────────────────────────────────────────────────────────────


def headers(s, needs):
    for dialect in needs.dialects:
        p, before = dialect.prefix, s
        s = signatures(s, dialect)
        if not re.search(rf"{p}Input<\s*'inp,\s*'_,\s*Src,\s*Ctx\s*>", s):
            needs.moved |= s != before
            continue
        s = re.sub(rf"&mut {p}Input<\s*'inp,\s*'_,\s*Src,\s*Ctx\s*>", f"&mut {p}Input<'inp, C>", s)
        s = results(s, lambda error, p=p: "C" if error == f"{p}Error<'inp, Src, Ctx>" else None)
        s = re.sub(rf"{p}Slice<\s*'inp,\s*Src\s*>", "C::Slice", s)
        s = re.sub(rf"{p}Token(::)?<\s*'inp,\s*Src\s*>", r"SyntacticToken\1<C::Slice>", s)
        s = wheres(s, dialect)
        s = re.sub(r"\bfn \w+<('inp, [^<>]*)>\(", parameters, s)
        s = re.sub(r"::<(?:'inp, )?Src, Ctx((?:, [^<>]*)?)>", r"::<C\1>", s)
        if s != before:
            needs.moved = True
    return s


def parameters(found):
    """A function's type parameters: its context alone, where it had a source beside it."""
    names = split_list(found.group(1))
    if not {"Src", "Ctx"} <= set(names):
        return found.group(0)
    names = ["'inp", "C"] + [n for n in names if n not in ("'inp", "Src", "Ctx")]
    return found.group(0).replace(found.group(1), ", ".join(names))


def signatures(s, dialect):
    """The types of a function that takes a production, or that is one in a context by name."""
    p = dialect.prefix
    code, spans = blanked(s), []
    for found in re.finditer(rf"&mut {p}Input<", code):
        end = closing_angle(code, found.end() - 1)
        types = split_list(s[found.end() : end - 1])
        if len(types) != 4 or types[2:] == ["Src", "Ctx"]:
            continue
        inp, _, _, context = types
        spans.append((found.start(), end, f"&mut {p}Input<{inp}, {context}>"))
        # The result behind the list of parameters that this input stands in.
        depth, at = 0, end
        while at < len(code) and depth >= 0:
            depth += (code[at] in OPEN) - (code[at] in CLOSE)
            at += 1
        result = re.compile(r"\s*->\s*Result<").match(code, at)
        if not result:
            continue
        close = closing_angle(code, result.end() - 1)
        parts = split_list(s[result.end() : close - 1])
        if len(parts) == 2 and parts[1].startswith(f"{p}Errors<"):
            new = f"PResult<{inp}, {parts[0]}, {context}>"
            spans.append((result.end() - len("Result<"), close, new))
    s = replace_spans(s, spans)
    if spans:
        s = re.sub(r"impl for<'\w+> FnMut\(", "impl FnOnce(", s)
        s = re.sub(rf"\bOk::<_, {p}Errors<[^<>()]*>>\(", "Ok(", s)
    return s


def results(s, context_of):
    """`Result<T, E>` for the error of a context is that context's `PResult`."""
    code, spans = blanked(s), []
    for found in re.finditer(r"\bResult<", code):
        end = closing_angle(code, found.end() - 1)
        parts = split_list(s[found.end() : end - 1])
        if len(parts) == 2 and (context := context_of(squeeze(parts[1]))):
            inner = results(parts[0], context_of)
            spans.append((found.start(), end, f"PResult<'inp, {inner}, {context}>"))
    return replace_spans(s, spans)


def wheres(s, dialect):
    """Drops from each `where` clause what the dialect's context says, and asks for that context."""
    code, spans = blanked(s), []
    for found in re.finditer(r"\n([ \t]*)where\b", code):
        i, depth = found.end(), 0
        while i < len(code):
            if code[i] in "([":
                i = closing(code, i)
                continue
            if code[i] == "<":
                depth += 1
            elif code[i] == ">" and code[i - 1] not in "-=":
                depth -= 1
            elif depth == 0 and (code[i] in "{;" or re.match(r"\$\(|\$body", code[i:])):
                break
            i += 1
        clause = s[found.end() : i]
        bounds = split_list(clause)
        said = dialect.said(bounds)
        if not said:
            continue
        kept = [bound for bound in bounds if bound not in said]
        # The slice that a node is made of is the context's.
        bound = f"{dialect.context}<'inp>"
        slices = re.search(r"Src: Source<\s*usize,\s*Slice<'inp> = (\$?\w+)\s*>", clause)
        if slices:
            name = slices.group(1)
            bound = f"{dialect.context}<'inp, Slice = {name}>"
            if not any(b.startswith(f"{name}: tokora::Slice<'inp>") for b in kept):
                kept = [b for b in kept if not b.startswith(f"{name}: Slice<'inp>")]
                kept.insert(0, f"{name}: tokora::Slice<'inp> + Clone")
        indent = found.group(1)
        lines = "".join(f"\n{indent}  {b}," for b in [f"C: {bound}", *kept])
        spans.append((found.start(), i, f"\n{indent}where{lines}\n{indent}"))
    return replace_spans(s, spans)


# ── 3. calls ────────────────────────────────────────────────────────────────────────────────────

CALLS = [
    (r"\binp\.next_or_stop\(\)", "inp.next()"),
    (r"\binp\.try_expect(_map|_take)?_or_stop\(", r"inp.try_expect\1("),
    (r"\binp\.peek_kind\(\)", "inp.peek()"),
    (r"\binp\.cursor_trimmed\(\)\?", "inp.here()?"),
    (r"\binp\.span_since_trimmed\(&(\w+)\)", r"inp.since(\1)"),
    (r"\*inp\.offset\(\)", "inp.offset()"),
    (r"\binp\.span\(\)\.end\(\)", "inp.offset()"),
    (r"\.spanned_trimmed\(\)", ".spanned()"),
    # It is lent now, and was a value.
    (r"(= |\()inp\.state\(\)(?=[;,)])", r"\1*inp.state()"),
    (r"\binp\.emitter_ref\(\)", "inp.emitter()"),
    (r"\binp\.token_budget\(\)\.spent\(\)", "inp.spent()"),
]
# The functions of `value::materialized` have the number behind their context.
NUMBER = (r"(\bvalue|_value|_field)::<_, _, (\$?\w+)>", r"\1::<_, \2>")


def calls(s, needs):
    for old, new in (CALLS if needs.moved else []) + ([NUMBER] if needs.any() else []):
        s = re.sub(old, new, s)
    return s


# ── 4. lifetimes ────────────────────────────────────────────────────────────────────────────────

LIFETIME = re.compile(r"\bfn\s+(\w+)\s*(<)\s*('\w+)")


def functions(code):
    """Each function whose first generic is a lifetime: its name, the lifetime, and the places of its
    generics, its parameters, the rest of its header and its body."""
    for found in LIFETIME.finditer(code):
        generics = found.start(2), closing_angle(code, found.start(2))
        given = generics[1], closing(code, generics[1])
        body = re.compile(r"[{;]").search(code, given[1])
        if body and body[0] == "{":
            spans = generics, given, (given[1], body.start()), (body.start(), closing(code, body.start()))
            yield found[1], found[3], spans


def lifetimes(old, new):
    """The new text without the lifetimes that only the old one's bodies named."""
    names = lambda text, lifetime: len(re.findall(re.escape(lifetime) + r"\b(?!')", text))
    code, spans = blanked(old), []
    named = {(name, a) for name, a, (*_, (i, j)) in functions(code) if names(code[i:j], a)}
    code = blanked(new)
    for name, a, places in functions(code):
        generics, given, rest, body = (code[i:j] for i, j in places)
        elided = given.count("&") == 1 and re.search(rf"&{a}\b", given) and "self" not in given
        alone = generics.count("'") == given.count("'") == 1 and "where" not in rest
        if (name, a) not in named or names(body, a) or not (elided and alone):
            continue
        for i, j in places[:3]:
            piece = re.sub(rf"&{a}\s+", "&", new[i:j])
            piece = re.sub(rf"^<\s*{a}\s*,?\s*", "<", piece) if i == places[0][0] else piece
            spans.append((i, j, "" if piece == "<>" else re.sub(rf"{a}\b", "'_", piece)))
    return replace_spans(new, spans)


# ── 5. imports ──────────────────────────────────────────────────────────────────────────────────

USE = re.compile(r"(?m)^((?:/\*#\*/)?[ \t]*)((?:pub(?:\([^)]*\))? )?use )([^;]*);")

# Names of the old input that the new one has too, and names that it alone has, all below the one
# name that this workspace has for it.
MOVED = {"FatalContext", "ParserContext"}
ADDED = {
    "PResult": r"\bPResult<",
    "Failure": r"\bFailure::into_error\b",
    "Limits": r"\bLimits::DEFAULT\b",
    "parse::parse_with": r"(?<!::)\bparse_with::<",
}
LAYER = {"smear_lexer": "crate::tk", "smear": "smear::lexer::tk"}


def leaves(tree, prefix=""):
    """The paths that a `use` declaration names, each with its `as` part."""
    tree = tree.strip()
    group = re.match(r"((?:\w+\s*::\s*|::\s*)*)\{(.*)\}$", tree, re.S)
    if group:
        inner = prefix + re.sub(r"\s", "", group.group(1))
        return [leaf for part in split_list(group.group(2)) for leaf in leaves(part, inner)]
    path = re.sub(r"\s*::\s*", "::", tree)
    if path == "self" or path.startswith("self as "):
        return [prefix.removesuffix("::") + path[len("self") :]]
    return [prefix + path]


def segments(path):
    """The names of a path. A chain of `super` is one, which only a path's beginning may be."""
    up = re.match(r"(?:super::)*super(?=::)", path)
    up = up.group(0) if up else ""
    rest = path[len(up) :].removeprefix("::").split("::")
    return [up, *rest] if up else rest


def render(paths):
    """One `use` tree over these paths, in groups as rustfmt's `imports_granularity = "Crate"`."""
    tree = {}
    for path in paths:
        path, _, alias = path.partition(" as ")
        node = tree
        *front, last = segments(path)
        for part in front:
            node = node.setdefault(part, {})
        node.setdefault("", []).append((last, f" as {alias}" if alias else ""))
    return write(tree)


def write(node):
    parts = []
    for name, alias in node.get("", []):
        below = node.get(name)
        if below is None or alias:
            parts.append(name + alias)
        elif name in node:
            below.setdefault("", []).insert(0, ("self", ""))
    parts += [f"{name}::{write(below)}" for name, below in node.items() if name]
    parts = list(dict.fromkeys(parts))
    return parts[0] if len(parts) == 1 else "{" + ", ".join(sorted(parts, key=order)) + "}"


def order(part):
    return (not part.startswith("self"), part)


def bound_name(path):
    path, _, alias = path.partition(" as ")
    return alias.strip() or path.rsplit("::", 1)[-1]


def words(code):
    """The names that an import may give: neither the later parts of a path, nor a field or a method."""
    return set(re.findall(r"(?<!::)(?<![^.]\.)\b[A-Za-z_]\w*\b", code))


def without_uses(code):
    return USE.sub(lambda use: " " * len(use.group(0)), code)


def scope(code, at):
    """What a `use` declaration at `at` holds for: the block around it, or the whole file."""
    depth = 0
    for i in range(at - 1, -1, -1):
        if code[i] == "}":
            depth += 1
        elif code[i] == "{":
            if depth == 0:
                return i, closing(code, i)
            depth -= 1
    return 0, len(code)


def module(code, at):
    """Where the module around `at` begins. What a file imports does not hold in one inside it."""
    begins = 0
    for found in re.finditer(r"\bmod\s+\w+\s*\{", code[:at]):
        if at < closing(code, found.end() - 1):
            begins = found.end()
    return begins


def three_types(name, code):
    """Does the code name this type with three arguments, as the old input has it?"""
    spans = [(m.end(), closing_angle(code, m.end() - 1)) for m in re.finditer(rf"\b{name}<", code)]
    return any(len(split_list(code[start : end - 1])) == 3 for start, end in spans)


class Declared:
    """A `use` declaration: where it stands and holds, and the paths that it had and has."""

    def __init__(self, use, code):
        self.use, self.code = use, code
        self.start, self.end = scope(code, use.start())
        self.module = module(code, use.start())
        self.inside = words(without_uses(code)[self.start : self.end]) - {"_"}
        self.paths = leaves(shown(use.group(3)))
        self.kept = list(self.paths)

    def holds(self, at):
        return self.start <= at < self.end and self.module == module(self.code, at)

    def has(self, path):
        return path in self.kept


def declarations(s):
    code = blanked(s)
    uses = [use for use in USE.finditer(s) if code[use.start(2)] != " "]
    return code, [Declared(use, code) for use in uses]


def imports(old, new, needs, crate):
    """Brings the `use` declarations of the new text in line with what it says."""
    if old == new:
        return new
    code, declared = declarations(new)
    for before, now in zip(declarations(old)[1], declared):
        gone, now.kept = before.inside - now.inside, []
        here = without_uses(code)[now.start : now.end]
        for path in now.paths:
            name = bound_name(path)
            if re.search(r"tokora::Parser?( as |$)", path) and name in gone | {"_", "Parse", "Parser"}:
                # A builder, or the trait that has its methods. Another crate has a `Parser` too.
                builder = "Parser" if name in ("_", "Parse") else name
                if not re.search(rf"(?<!::)\b\w*{builder}::with_parser", here):
                    continue
            elif name in gone:
                continue
            elif name in MOVED and "tokora::" in path and needs.any():
                if f"{name}::" not in here:
                    path = f"{layer(crate)}::{name}"
            elif name == "Verbose" and "tokora::" in path and needs.collects:
                if not three_types("Verbose", here):
                    path = f"{layer(crate)}::{name}"
            now.kept.append(path)

    text, before = without_uses(code), without_uses(blanked(old))
    for name, spelled in ADDED.items():
        if len(re.findall(spelled, text)) > len(re.findall(spelled, before)):
            for found in re.finditer(spelled, text):
                bring(f"{layer(crate)}::{name}", found.start(), declared, needs, crate)
    for dialect in needs.dialects:
        module = f"{parser(crate)}::{dialect.module}::syntactic"
        lexer = f"{layer(crate).removesuffix('::tk')}::{dialect.module}::syntactic"
        for name, path in [(dialect.context, module), ("SyntacticToken", lexer)]:
            if dialect.context in words(text) and name not in words(before):
                for found in re.finditer(rf"\b{name}\b", text):
                    bring(f"{path}::{name}", found.start(), declared, needs, crate)
        name = needs.modules.get(dialect)
        for found in re.finditer(rf"\b{name}::parse", text) if name else []:
            path = module if name == "syntactic" else f"{module} as {name}"
            bring(path, found.start(), declared, needs, crate)

    spans = []
    for now in declared:
        if now.kept == now.paths:
            continue
        use, roots = now.use, dict.fromkeys(segments(path)[0] for path in now.kept)
        trees = [render([p for p in now.kept if segments(p)[0] == root]) for root in roots]
        lines = "\n".join(f"{use.group(1)}{use.group(2)}{tree};" for tree in trees)
        end = use.end() + (not now.kept and new[use.end() : use.end() + 1] == "\n")
        spans.append((use.start(), end, lines))
    return replace_spans(new, spans)


# A crate of this workspace, and the same one as `smear` shows it.
SAME = [("smear::parser", "smear_parser", "crate"), ("smear::lexer", "smear_lexer")]


def spellings(path):
    """The path as each crate may write it."""
    for names in SAME:
        for name in names:
            if path.startswith(f"{name}::"):
                return [other + path[len(name) :] for other in names]
    return [path]


def bring(path, at, declared, needs, crate):
    """Has `path` imported where `at` stands."""
    holding = [now for now in declared if now.holds(at)]
    if any(p in now.kept for now in holding for p in spellings(path)):
        return
    # It may be there by another path, such as one that begins with `super`.
    if any(bound_name(p) == bound_name(path) for now in holding for p in now.kept):
        return
    # The innermost declaration that names the nearest neighbours, or the outermost that names no
    # more than the crate.
    for spelled in spellings(path):
        parts = spelled.partition(" as ")[0].split("::")
        for length in range(len(parts), 1, -1):
            prefix = "::".join(parts[:length]) + "::"
            near = [now for now in holding if any(p.startswith(prefix) for p in now.kept)]
            if near:
                near[-1].kept.append(spelled)
                return
    root = path.partition("::")[0]
    near = [now for now in holding if any(p.startswith(f"{root}::") for p in now.kept)]
    if near:
        near[0].kept.append(path)
    elif crate != "example" and any(p == "super::*" for now in holding for p in now.paths):
        needs.notes.append(f"import `{path}`, unless `super` has it")
    elif holding:
        holding[0].kept.append(path)
    else:
        needs.notes.append(f"import `{path}`")


def layer(crate):
    return LAYER.get(crate, "smear_lexer::tk")


def parser(crate):
    return {"smear_parser": "crate", "smear": "smear::parser"}.get(crate, "smear_parser")


class Needs:
    """What the rewritten text of one file asks its imports for."""

    def __init__(self, dialects, s):
        self.dialects = dialects
        self.modules = {}
        self.moved = False
        self.runs = False
        self.collects = False
        self.notes = []
        both = all(f"{d.prefix}Lexer" in s for d in DIALECTS)
        self.name = (lambda d: f"{d.module}_syntactic") if both else (lambda _: "syntactic")

    def module(self, dialect):
        return self.modules.setdefault(dialect, self.name(dialect))

    def any(self):
        return self.moved or self.runs or self.collects or bool(self.modules)


# ── 6. examples in documentation ────────────────────────────────────────────────────────────────

FENCE = re.compile(r"\s*```+\s*([\w,-]*)\s*$")
NOT_RUST = {"text", "graphql", "json", "toml", "sh", "bash", "console", "diff", "yaml", "mermaid"}


def documentation(s, is_markdown, move):
    """Has `move` rewrite the Rust between fences: in a Markdown file, or behind `//!` and `///`."""
    lines, out, i = s.split("\n"), [], 0
    mark = re.compile(r"()" if is_markdown else r"([ \t]*//[/!])(?!/)")
    while i < len(lines):
        opened = mark.match(lines[i])
        fence = opened and FENCE.match(lines[i][opened.end() :])
        out.append(lines[i])
        i += 1
        if not fence:
            continue
        # To the closing fence, or to where the comment ends.
        prefix, start = opened.group(1), i
        while i < len(lines) and lines[i].startswith(prefix):
            if FENCE.match(lines[i][len(prefix) :]):
                break
            i += 1
        block = lines[start:i]
        if i < len(lines) and lines[i].startswith(prefix):
            i += 1
        behind = lines[start + len(block) : i]
        if not set(fence.group(1).split(",")) & NOT_RUST:
            prefix += "" if is_markdown else " "
            block = example(block, prefix, move)
        out += block + behind
    return "\n".join(out)


def example(block, prefix, move):
    """The lines of one example as `move` rewrites them."""
    # A hidden line's mark is a comment while the block is Rust.
    old = "\n".join(re.sub(r"^#(?= |$)", HIDDEN, line[len(prefix) :]) for line in block)
    new = move(old)
    if new == old:
        return block
    width, rows = 100 - len(prefix), []
    for row in USE.sub(lambda use: lay_out(use.group(0), width), new).split("\n"):
        door = re.match(r"(.*\bsyntactic::parse(?:_with)?(?:::<.*>)?)(\(.*\))$", row)
        if door and len(row) > width:
            indent = re.match(r"(?:/\*#\*/)?[ \t]*", row).group(0)
            arguments = split_list(door.group(2)[1:-1])
            rows += [f"{door.group(1)}(", *(f"{indent}  {a}," for a in arguments), f"{indent})"]
        else:
            rows.append(row)
    rows = ["#" + row.removeprefix(HIDDEN) if row.startswith(HIDDEN) else row for row in rows]
    return [(prefix + row).rstrip() for row in rows]


def lay_out(tree, width):
    """A `use` declaration over as many lines as it needs, as rustfmt would write it."""
    indent = re.match(r"(?:/\*#\*/)?[ \t]*", tree).group(0)
    if len(tree) <= width or "{" not in tree:
        return tree
    at = tree.index("{")
    end = closing(tree, at)
    parts, inner = split_list(tree[at + 1 : end - 1]), f"{indent}  "
    if any("{" in part for part in parts):
        rows = [lay_out(f"{inner}{part},", width) for part in parts]
    else:
        rows = [inner]
        for part in parts:
            if len(rows[-1]) + len(part) + 1 > width:
                rows[-1] = rows[-1].rstrip()
                rows.append(inner)
            rows[-1] += f"{part}, "
        rows[-1] = rows[-1].rstrip()
    return "\n".join([tree[: at + 1], *rows, f"{indent}}}{tree[end:]}"])


# ── the whole ───────────────────────────────────────────────────────────────────────────────────

LEFT = re.compile(
    r"(?<!::)\b(InputRef|ParseContext|ParseCtx|ErrorOf|ParserContext::\w+|Parser::\w+|Peeked"
    r"|DefaultCache|TokenBudget"
    r"|\w+_or_stop|peek_kind|cursor_trimmed|span_since_trimmed|spanned_trimmed|with_parser\w*)\b"
)


def port(s, dialects, crate):
    needs = Needs(dialects, s)
    new = emitters(contexts(drivers(s, needs), needs), needs)
    new = lifetimes(s, calls(headers(new, needs), needs))
    return imports(s, new, needs, crate), needs.notes


def port_file(s, dialects, crate, is_markdown):
    notes = []

    def move(block):
        # An example names the crates as somebody else does.
        outside = "smear" if "smear::" in block else "example"
        block, more = port(block, dialects, outside)
        notes.extend(more)
        return block

    s = documentation(s, is_markdown, move)
    if is_markdown:
        return s, notes
    s, more = port(s, dialects, crate)
    return s, notes + more


def crate_of(file, s):
    """Whose way to name the crates a file has: that of the library it is in, or of `smear`."""
    for library in ("smear-parser", "smear-lexer"):
        if f"/{library}/src/" in file.resolve().as_posix():
            return library.replace("-", "_")
    code = blanked(s)
    through_smear = re.search(r"\bsmear::", code) and not re.search(r"\bsmear_(lexer|parser)::", code)
    return "smear" if through_smear else ""


def main(arguments):
    check = "--check" in arguments
    arguments = [a for a in arguments if a != "--check"]
    dialects = DIALECTS
    if "--only" in arguments:
        at = arguments.index("--only")
        dialects = [d for d in DIALECTS if d.module == arguments[at + 1]]
        del arguments[at : at + 2]
    if not arguments or not dialects:
        sys.exit(__doc__)
    paths = [Path(a) for a in arguments]
    sources = [sorted([*p.rglob("*.rs"), *p.rglob("*.md")]) if p.is_dir() else [p] for p in paths]
    files = [file for some in sources for file in some if not file.is_symlink()]
    left = 0
    for file in files:
        old = file.read_text()
        new, notes = port_file(old, dialects, crate_of(file, old), file.suffix == ".md")
        if new != old and not check:
            file.write_text(new)
        for note in notes:
            left += 1
            print(f"{file}: {note}")
        for number, line in enumerate(new.splitlines(), 1):
            if LEFT.search(line):
                left += 1
                print(f"{file}:{number}: {line.strip()}")
    print(f"{left} places are left", file=sys.stderr)


if __name__ == "__main__":
    main(sys.argv[1:])
