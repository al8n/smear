#!/usr/bin/env python3
"""compare.py <before> <after>: fails on an answer that differs from `main`'s in a way not listed here.

Each file has one line for each question, `<question> => <answer>`, in the same order. An answer is
a tree, as the hash of what `Debug` writes, or the errors; then what the emitter was told; then what
is read next. `classify` says which differences are meant. Everything else is printed and fails.
"""

import collections
import re
import sys

LINE = re.compile(r'(\S+ \S+(?: bytes)? d=(\S+) i=(\S+) \S+ "((?:[^"\\]|\\.)*)") => (.*)$', re.S)
SPAN = r"SimpleSpan \{ start: (\d+), end: (\d+) \}"
TAIL = re.compile(r" (next " + SPAN + r"|end|stopped)$")
STOP = re.compile(r"SimpleSpan \{ start: \d+, end: \d+ \}(, data: TerminalEndOfInput)")
REFUSED = re.compile(
    r"Errors\(\[Error \{ span: " + SPAN + r", data: UnexpectedToken\(UnexpectedToken \{ found: Some\(Identifier\), "
)
BEGINS_NOTHING = re.compile(r'expected: (Production\(|Keyword\("extend"\))')
FEW = re.compile(SPAN + r'(, data: Other\("too few elements"\))')
TOLD_FEW = re.compile(SPAN + r'( Errors\(\[Error \{ span: SimpleSpan \{[^}]*\}, data: Other\("too few elements"\))')
LEXICAL = re.compile(r"Errors\(\[Error \{ span: " + SPAN + r", data: Lexical\(")
TOLD = re.compile(SPAN + r" Errors\(\[Error \{ span: SimpleSpan \{[^}]*\}, data: (Lexical\(|TerminalEndOfInput)")


class Answer:
    def __init__(self, said):
        tail = TAIL.search(said)
        self.next = tail[1].split(" ")[0] if tail else ""
        self.at = (int(tail[2]), int(tail[3])) if tail and tail[2] else None
        self.first, *self.told = (said[: tail.start()] if tail else said).split(" told ")

    def is_tree(self):
        return self.first.startswith("tree")

    def stops(self):
        """The same without the places of a stop, neither the error's nor the emitter's."""
        told = [STOP.sub(r"@\1", t) for t in self.told]
        told = [re.sub(r"^SimpleSpan \{[^}]*\} ", "", t) if "TerminalEndOfInput" in t else t for t in told]
        return STOP.sub(r"@\1", self.first), told


def unescaped(text):
    """The text of the question, out of what `Debug` wrote of it."""
    out = re.sub(
        r"\\(?:u\{([0-9a-f]+)\}|(.))",
        lambda m: chr(int(m[1], 16)) if m[1] else {"n": "\n", "r": "\r", "t": "\t", "0": "\0"}.get(m[2], m[2]),
        text,
        flags=re.S,
    )
    return out.encode("utf-8", "surrogatepass")


def place(told):
    """Where a lexical error or a stop stands that the emitter was told."""
    found = TOLD.match(told)
    return int(found[1]) if found else -1


def once(told, twice):
    """What was told, each of `twice` at its first place alone."""
    out = []
    for one in told:
        if one not in twice or one not in out:
            out.append(one)
    return out


def at_the_angle(answer, text):
    """An answer with every "too few elements" of an angle list at its `<` alone."""

    def narrow(found):
        start = int(found[1])
        if text[start : start + 1] != b"<":
            return found[0]
        return f"SimpleSpan {{ start: {start}, end: {start + 1} }}{found[3]}"

    return FEW.sub(narrow, TOLD_FEW.sub(narrow, answer))


def classify(limited, text, old, new):
    """The name of a difference that is meant, or None."""
    # An identifier that begins no definition is refused as before, and stays the next token.
    refused = REFUSED.match(new.first)
    if refused and new.at == (int(refused[1]), int(refused[2])) and new.first == old.first:
        if new.told == old.told and BEGINS_NOTHING.search(new.first):
            return "a refused word stays the next token"
        # What stands behind it is then not read, so nothing is told of it either.
        if new.told == old.told[:-1] and TOLD.match(old.told[-1]) and place(old.told[-1]) >= new.at[1]:
            return "a refused word stays the next token, and what is behind it is not told"

    if limited:
        # A stop stands where the token begins that is refused, and what is read next follows it.
        if old.stops() == new.stops():
            return "the place of a stop"
        # A budget that is spent exactly at the end of the text is no stop.
        if new.is_tree() and not old.is_tree() and "TerminalEndOfInput" in old.first and new.next == "end":
            return "a budget spent at the end is no stop"

    at = old.at
    angle = at and at[1] == at[0] + 1 and text[at[0] : at[1]] == b"<"
    # `<>`, or a failure right behind a `<`: the `<` is taken.
    if angle and old.first == new.first and not new.is_tree():
        # The next read is behind it, and may tell what stands there.
        read = new.told[len(old.told) :]
        if new.told[: len(old.told)] == old.told and len(read) <= 1 and all(place(t) >= at[1] for t in read):
            return "a `<` with a failure behind it is taken"

    # A lexical error right behind a token that begins something: the token is taken.
    lexical = LEXICAL.match(old.first)
    if at and lexical and old.first == new.first and old.told == new.told:
        if at[1] <= int(lexical[1]) and not text[at[1] : int(lexical[1])].strip(b" \t\r\n,"):
            return "a token with a lexical error behind it is taken"

    # In a `where` clause an unexpected name is told, and not the lexical error behind it.
    if b"where" in text and lexical and refused and (old.told, old.next, at) == (new.told, new.next, new.at):
        if int(refused[2]) <= int(lexical[1]) and not text[int(refused[2]) : int(lexical[1])].strip(b" \t\r\n,"):
            return "a `where` clause tells the unexpected name before a lexical error behind it"

    # A lexical error inside a `const { ... }` block is told once, and a fatal emitter's input goes on.
    if b"const" in text and old.first == new.first:
        places = {place(told) for told in old.told if "data: Lexical(" in told}
        places |= {int(lexical[1])} if lexical else set()
        if old.told == new.told and places and (old.next == "stopped" or at and at[0] in places):
            return "a lexical error in a block is told once"
        twice = [told for told in set(old.told) if "data: Lexical(" in told and old.told.count(told) > 1]
        if len(new.told) < len(old.told) and new.told == once(old.told, twice):
            return "a lexical error in a block is told once"

    return None


def main():
    limit = int(sys.argv[3]) if len(sys.argv) > 3 else 12
    total, same, classes, wrong = 0, 0, collections.Counter(), collections.defaultdict(list)
    with open(sys.argv[1], encoding="utf-8") as before, open(sys.argv[2], encoding="utf-8") as after:
        for a, b in zip(before, after, strict=True):
            total += 1
            if a == b:
                same += 1
                continue
            question, depth, items, text, x = LINE.match(a.rstrip("\n")).groups()
            other, _, _, _, y = LINE.match(b.rstrip("\n")).groups()
            if question != other:
                sys.exit(f"the two sides asked different questions:\n  {question}\n  {other}")
            text = unescaped(text)
            old, new = Answer(x), Answer(y)
            # An angle list with no element and no `>` is told at the `<` alone.
            angle = at_the_angle(x, text)
            name = None
            if angle != x:
                old = Answer(angle)
                name = "too few elements at the `<` alone" if angle == y else None
            name = name or classify(depth != "None" or items != "-1", text, old, new)
            if name:
                classes[name] += 1
                continue
            kind = "a tree" if old.is_tree() else "an error"
            kind += " -> " + ("a tree" if new.is_tree() else "an error")
            kind += f", told {len(old.told)} -> {len(new.told)}, {old.next or '-'} -> {new.next or '-'}"
            wrong[kind].append((question, x, y))
    print(f"{total} questions, {same} answered alike")
    for name, count in classes.most_common():
        print(f"{count:9}  {name}")
    for kind, found in sorted(wrong.items(), key=lambda one: -len(one[1])):
        print(f"\n{len(found):9}  NOT MEANT: {kind}")
        for question, x, y in sorted(found, key=lambda one: len(one[0]))[:limit]:
            print(f"  {question[:240]}\n    before {x[:600]}\n    after  {y[:600]}")
    if not total:
        sys.exit("no question was asked")
    sys.exit(1 if wrong else 0)


main()
