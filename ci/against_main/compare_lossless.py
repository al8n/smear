#!/usr/bin/env python3
"""compare_lossless.py <before> <after>: fails on a tree or a report that differs from `main`'s.

Each file has one line for each question, `<question> => <tree> | <told> | <refused>`, in the same
order. `classify` says which differences are meant. Everything else is printed and fails.
"""

import collections
import re
import sys

LINE = re.compile(r'(\S+ (\S+) \S+ "((?:[^"\\]|\\.)*)") => (.*?) \|(.*?) \| (\d+)$', re.S)


def tokens(tree):
    """The tokens of a tree in their order, without the nodes."""
    return re.findall(r"[A-Za-z]+\d+", tree)


def classify(limited, text, old, new):
    """The name of a difference that is meant, or None."""
    (tree, told, refused), (new_tree, new_told, new_refused) = old, new
    if (
        limited
        and (told, refused) == (new_told, new_refused)
        and tokens(tree) == tokens(new_tree)
        and new_tree.count("Error(") == tree.count("Error(") + 1
    ):
        return "a bracket that was passed over before a limit is in its `Error` node"
    return None


def main():
    limit = int(sys.argv[3]) if len(sys.argv) > 3 else 25
    total, same, classes, wrong = 0, 0, collections.Counter(), collections.defaultdict(list)
    with open(sys.argv[1], encoding="utf-8") as before, open(sys.argv[2], encoding="utf-8") as after:
        for a, b in zip(before, after, strict=True):
            total += 1
            if a == b:
                same += 1
                continue
            question, limited, text, tree, told, refused = LINE.match(a.rstrip("\n")).groups()
            other, _, _, new_tree, new_told, new_refused = LINE.match(b.rstrip("\n")).groups()
            if question != other:
                sys.exit(f"the two sides asked different questions:\n  {question}\n  {other}")
            old, new = (tree, told.split(), refused), (new_tree, new_told.split(), new_refused)
            name = classify(limited != "-", text, old, new)
            if name:
                classes[name] += 1
                continue
            kind = "the tree is the same" if tree == new_tree else "another tree"
            if old[1] == new[1]:
                kind += ", and what is told"
            elif sorted(old[1]) == sorted(new[1]):
                kind += ", and the same is told in another order"
            else:
                kind += f", told {len(old[1])} -> {len(new[1])}"
            kind += " (limited)" if limited != "-" else ""
            wrong[kind].append((question, a.split(" => ", 1)[1], b.split(" => ", 1)[1]))
    print(f"{total} questions, {same} answered alike")
    for name, count in classes.most_common():
        print(f"{count:9}  {name}")
    for kind, found in sorted(wrong.items(), key=lambda one: -len(one[1])):
        print(f"\n{len(found):9}  NOT MEANT: {kind}")
        for question, x, y in sorted(found, key=lambda one: len(one[0]))[:limit]:
            print(f"  {question[:300]}\n    before {x.rstrip()[:900]}\n    after  {y.rstrip()[:900]}")
    if not total:
        sys.exit("no question was asked")
    sys.exit(1 if wrong else 0)


main()
