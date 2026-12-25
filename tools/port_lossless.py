#!/usr/bin/env python3
"""Moves the lossless productions of a dialect from tokora's old input to the new one.

    python3 tools/port_lossless.py [--check] <file>...

The files are those of `smear-parser/src/<dialect>/lossless`. What the macro `lossless_production!` has
written so far is written out: each production is a function over the dialect's context, which has one
bound. In its body

- `node(kind.raw(), |inp: ..| body).parse_input(inp)` is `node(inp, kind, |inp| body)`, `node_at`
  likewise, and one that is only tried is `node_at_if` over a body that says whether it is there;
- a frame of `super::descend` is `inp.descend(|inp| ..)` around what follows it;
- a turn of a loop over items is a `match` on what it gives, since a stop is one by its type;
- the allowances, a look ahead, and the levels that are left are asked of the input alone;
- a call names no source and no context any more.

What a production imports follows, and what both dialects say of the old input in the same words.

Each line that still names the old input is listed, and is to be written by hand: the windows of
`peek_map`, an `emit_error` that builds its own error, a turn that is judged inside a driver, a
`recursion()` bound to a name, and what kept a lexer's state or a frontier across reads. `--check`
writes nothing and only lists. A second run changes nothing. Run `cargo fmt` behind it.
"""

import re
import sys

DIALECTS = {
    "graphql": ("GraphqlLossless", "ContextualKeyword"),
    "graphqlx": ("GraphqlxLossless", "Keyword"),
}
OPEN, CLOSE = "([{", ")]}"


def skip(text, i):
    """The end of a comment, a string or a character that begins at `i`, or `i` if none does."""
    if text.startswith("//", i):
        end = text.find("\n", i)
        return len(text) if end < 0 else end
    if text[i] == '"':
        i += 1
        while text[i] != '"':
            i += 2 if text[i] == "\\" else 1
        return i + 1
    if text[i] == "'":
        found = re.compile(r"'(?:\\.[^']*|[^\\'])'").match(text, i)
        return found.end() if found else i
    return i


def close_of(text, i):
    """Where the bracket at `i` is closed."""
    depth = 0
    while i < len(text):
        end = skip(text, i)
        if end != i:
            i = end
            continue
        if text[i] in OPEN:
            depth += 1
        elif text[i] in CLOSE:
            depth -= 1
            if depth == 0:
                return i
        i += 1
    raise ValueError("a bracket is not closed")


def split(text):
    """The parts of an argument list between its own commas."""
    parts, start, i, angles = [], 0, 0, 0
    while i < len(text):
        end = skip(text, i)
        if end != i:
            i = end
            continue
        if text[i] in OPEN:
            i = close_of(text, i)
        elif text[i] == "<":
            angles += 1
        elif text[i] == ">" and text[i - 1] not in "-=":
            angles -= 1
        elif text[i] == "," and angles == 0:
            parts.append(text[start:i])
            start = i + 1
        i += 1
    parts.append(text[start:])
    return [part for part in parts if part.strip()]


def strip_macro(text):
    """Writes the productions of each `lossless_production!` at the level of the file."""
    while (found := re.search(r"^lossless_production! \{\n", text, re.M)) is not None:
        begin = found.end() - 2
        end = close_of(text, begin)
        body = text[begin + 1 : end]
        body = re.sub(r"\A\s*dialect = [\w:]+;\n(?:\s*expressions;\n)?", "", body)
        body = re.sub(r"^  ", "", body, flags=re.M).strip("\n")
        text = text[: found.start()] + body + "\n\n" + text[end + 1 :].lstrip("\n")
    return text


def headers(text, dialect):
    name = DIALECTS[dialect][0]
    out, at = [], 0
    for found in re.finditer(r"^fn (\w+)<'inp, Src, Ctx>\(", text, re.M):
        begin = found.end() - 1
        end = close_of(text, begin)
        args = [arg.strip() for arg in split(text[begin + 1 : end])]
        if args[0] != "inp":
            continue
        args[0] = f"inp: &mut {name}Input<'inp, C>"
        args = [arg for arg in args if arg != "stop: &mut depth::RootStop"]
        out.append(text[at : found.start()])
        out.append(
            f"pub(crate) fn {found[1]}<'inp, C: {name}Context<'inp>>({', '.join(args)}) "
            "-> PResult<'inp, (), C>"
        )
        at = end + 1
    return "".join(out) + text[at:]


def calls(text, dialect):
    name, keyword = DIALECTS[dialect]
    text = re.sub(r"\bpeek_as::<Src, Ctx, %s>" % keyword, "peek_keyword", text)
    text = re.sub(
        r"^(?!\s*//).*::<Src, Ctx>.*$",
        lambda line: line[0].replace("::<Src, Ctx>", ""),
        text,
        flags=re.M,
    )
    text = re.sub(r"\b%sToken<'inp, Src>" % name, r"Tok<'inp, C>", text)
    text = re.sub(r"\bDecided<'inp, Src>", r"Decided<'inp, C>", text)
    closure = r"\|(inp|_): &mut %sInput<'inp, '_, Src, Ctx>\|" % name
    result = r"\s*-> Result<\(\), %sError<'inp, Src, Ctx>>\s*\{\s*Ok\(\(\)\)\s*\}" % name
    text = re.sub(closure + result, r"|\1| Ok(())", text)
    text = re.sub(closure, r"|\1|", text)
    text = text.replace("inp.try_expect_or_stop(|_| true)?;", "inp.take();")
    text = re.sub(
        r"\brecover::allowances\(\s*inp\.token_budget\(\),\s*inp\.state\(\)\.token\(\)\.tokens\(\),?\s*\)",
        "recover::allowances(inp)",
        text,
    )
    text = re.sub(
        r"\bfits\(\s*inp\.recursion\(\)\.depth\(\),\s*inp\.recursion\(\)\.limitation\(\),\s*",
        "fits(inp, ",
        text,
    )
    return text.replace("inp.look_ahead(|inp|", "crate::lossless::recover::look(inp, |inp|")


def nodes(text):
    """The combinators `node` and `node_at` as functions."""
    at = 0
    while (found := re.compile(r"\b(node|node_at)\(").search(text, at)) is not None:
        begin = found.end() - 1
        end = close_of(text, begin)
        run = re.compile(r"\s*\.(try_)?parse_input\(inp\)").match(text, end + 1)
        args = [arg.strip() for arg in split(text[begin + 1 : end])]
        if run is None:
            at = found.end()
            continue
        name, body = found[1], args[-1]
        if run[1]:
            name, body = name + "_if", body.replace("try_eat(", "eat_if(")
        kind = args[-2].removesuffix(".raw()")
        head = ["inp"] + ([args[0]] if found[1] == "node_at" else []) + [kind, body]
        new = f"{name}({', '.join(head)})"
        begin = found.start()
        if run[1]:
            tried = re.search(r"if let ParseAttempt::Accept\(\(\)\) =\s*\Z", text[:begin])
            if tried is not None:
                begin, new = tried.start(), "if " + new
        text = text[:begin] + new + text[run.end() :]
        at = begin + new.index("(") + 1
    return text


def frames(text):
    """`super::descend` as a function that runs what follows it."""
    pattern = re.compile(r"let mut (\w+) = super::descend\(inp\)\?;\s*let inp = &mut \*\1;\n")
    while (found := pattern.search(text)) is not None:
        depth, i = 1, found.end()
        while depth:
            end = skip(text, i)
            if end != i:
                i = end
                continue
            depth += (text[i] in OPEN) - (text[i] in CLOSE)
            i += 1
        body = text[found.end() : i - 1].rstrip()
        text = text[: found.start()] + "inp.descend(|inp| {\n" + body + "\n})\n" + text[i - 1 :]
    return text


def turns(text):
    """A turn of a loop over items as a `match` on what the production gives."""
    pattern = re.compile(
        r"(?:let JudgedTurn \{ turn, \.\. \}[^=]*=\s*depth::judge_turn|match depth::root_turn)\("
    )
    at = 0
    while (found := pattern.search(text, at)) is not None:
        begin = found.end() - 1
        end = close_of(text, begin)
        arms = re.compile(r"(?:;\s*match turn)? \{").match(text, end + 1)
        if arms is None:
            at = found.end()
            continue
        production = split(text[begin + 1 : end])[-1].strip()
        call = re.sub(r"^\|inp\|\s*", "", production)
        if call == production:
            call += "(inp)"
        elif call.startswith("{"):
            call = call[1:-1].strip()
        begin = arms.end() - 1
        end = close_of(text, begin)
        body = text[begin + 1 : end].rstrip()
        body = body.replace("RootTurn::Parsed(_)", "Ok(())")
        body = body.replace("RootTurn::Recoverable(_)", "Err(Failure::Error(_))")
        body = re.sub(r"\n\s*RootTurn::EndsTheDocument\(error\) => return Err\(error\),", "", body)
        new = f"match {call} {{{body}\nErr(stop) => return Err(stop),\n"
        text = text[: found.start()] + new + text[end:]
        at = found.start() + len(new)
    return text


def imports(text, dialect):
    name, _ = DIALECTS[dialect]
    text = re.sub(r"^use crate::lossless::depth::[^;]*;\n\n?", "", text, flags=re.M)

    def tokora(found):
        names = [
            part.strip()
            for part in split(found[1])
            if part.strip().split(" ")[0] not in ("ParseInput", "TryParseInput", "ParseAttempt")
            and part.strip() != "cst::EventMark"
        ]
        return f"use tokora::{{{', '.join(names)}}};\n" if names else ""

    text = re.sub(r"^use tokora::\{([^;]*)\};\n", tokora, text, flags=re.M)
    text = re.sub(r"^use tokora::(?:Try)?ParseInput as _;\n", "", text, flags=re.M)
    text = re.sub(
        r"^(use super::\{\s*)%sInput\b" % name, rf"\1{name}Context, {name}Input", text, flags=re.M
    )
    text = re.sub(r"\bpeek_as, peek_kind\b", "peek_keyword, peek_kind", text)
    text = re.sub(r"\beat_if, expect, peek(\w+), try_eat\b", r"eat_if, expect, peek\1", text)
    text = re.sub(r"\bpeek_kind, try_eat\b", "peek_kind", text)
    code = re.sub(r"^\s*//.*$", "", text, flags=re.M)
    has_wraps = re.search(r"\bnode_at_if\(", code) is not None
    has_marks = re.search(r"\bnode_at\(", code) is not None
    if has_wraps and "node_at_if}" not in text:
        both = "node, node_at, node_at_if" if has_marks else "node, node_at_if"
        text = text.replace("coverage::{node, node_at}", "coverage::{%s}" % both)
    layer = []
    if re.search(r"\bFailure::", code):
        layer.append("Failure")
    if re.search(r"\bPResult<", code):
        layer.append("PResult")
    if "EventMark" in code:
        layer.append("cst::EventMark")
    if re.search(r"\bTok<'inp", code):
        layer.append("input::Tok")
    layer = f"use tokora::{{{', '.join(layer)}}};\n" if layer else ""

    def shared(found):
        names = [part.strip() for part in split(found[1] or found[2])]
        names = [
            part
            for part in names
            if part != "lossless_production" and not part.startswith("depth::")
        ]
        kept = f"use crate::lossless::{{{', '.join(names)}}};\n" if names else ""
        return kept + layer

    pattern = re.compile(r"^use crate::lossless::(?:\{([^;]*)\}|(lossless_\w+));\n", re.M)
    text, found = pattern.subn(shared, text, count=1)
    if not found and "PResult" in code:
        text = text.replace("use super::{", f"{layer}\nuse super::{{", 1)
    return text


def prose(text):
    """What the files of both dialects say in the same words of the old input."""
    text = re.sub(
        r"(?:^//(?!/|!).*\n)+(?=use super::coverage::)",
        "// `coverage` opens the nodes, and counts them for the gate that wants each kind reached.\n",
        text,
        flags=re.M,
    )
    text = re.sub(
        r"(are not repeated here) — the two kind spaces, the\n//! `::<Src, Ctx>` on every generic "
        r"call, and the fully spelled `node\(…\)` closure parameter\.",
        r"\1.",
        text,
    )
    return text.replace("[`tokora::combinator::node_at`]", "`node_at_if`")


LEFT = re.compile(
    r"\bSrc\b|\bCtx\b|\.(?:try_)?parse_input\b|InputRef|_or_stop|token_budget|recursion\(\)|emit_error|"
    r"peek_map|\.cache\(\)|root_turn|judge_turn|RootStop|RootTurn|descend\(inp\)|scanner_|"
    r"\*inp\.offset\(\)|try_eat"
)


def main():
    check = "--check" in sys.argv
    for path in [arg for arg in sys.argv[1:] if not arg.startswith("--")]:
        dialect = "graphqlx" if "graphqlx" in path else "graphql"
        with open(path, encoding="utf-8") as file:
            old = file.read()
        text = old
        if "lossless_production! {" in old:
            text = calls(headers(strip_macro(old), dialect), dialect)
            text = prose(imports(turns(frames(nodes(text))), dialect))
        if text != old and not check:
            with open(path, "w", encoding="utf-8") as file:
                file.write(text)
        for number, line in enumerate(text.splitlines(), 1):
            if LEFT.search(line) and not line.lstrip().startswith("//"):
                print(f"{path}:{number}: {line.strip()}")


main()
