#!/usr/bin/env python3
"""Build spec-wasm-no-trap: spec-wasm with the premise-separable trap rules dropped.

Categories 1 (complementary comparison), 2 (disjunctive bounds) and 4 (negated
match, `~$match_*`) split normal execution from a trap with a premise inside
the normal rule; structuring pairs `e` with `~e` the same way it pairs `<` with
`>=`. Dropping the trap counterpart leaves that premise without a paired rule,
so structuring marks it dangling. Categories 3 (null reference) and 5
(unconditional) are not separable at premise level and are left alone: a null
trap differs from its normal rule only in the operand pattern, so dropping it
sends null operands to a shared case-analysis fall-through, and `unreachable`
has no premise at all.
"""
import pathlib, re, shutil, sys

SRC = pathlib.Path("spec-wasm")
DST = pathlib.Path("spec-wasm-no-trap")
TARGET = "4.3-execution.instructions.watsup"

COMPLEMENTARY = [
    "array-fill-oob", "array-get-some-oob", "array-get-none-oob",
    "array-new-data-oob", "array-new-elem-oob", "array-set-oob",
    "call-indirect-bounds", "load-num-oob", "load-vec-oob",
    "load-vec-lane-oob", "memory-fill-oob", "return-call-indirect-bounds",
    "store-num-oob", "store-vec-oob", "store-vec-lane-oob",
    "table-fill-oob", "table-get-oob", "table-get-i64-oob", "table-set-oob",
]
DISJUNCTIVE = [
    "array-copy-oob", "array-init-data-oob", "array-init-elem-oob",
    "memory-copy-oob", "memory-init-oob", "table-copy-oob", "table-init-oob",
]
NEGATED = [
    "call-indirect-mismatch", "return-call-indirect-mismatch", "ref-cast-fail",
]
DROP = COMPLEMENTARY + DISJUNCTIVE + NEGATED


def rule_blocks(lines):
    """Yield (name, start, end_exclusive) for every `rule Rel/name:` block."""
    starts = []
    for i, line in enumerate(lines):
        m = re.match(r"^rule\s+[A-Za-z_][\w]*/([^\s:]+)\s*:", line)
        if m:
            starts.append((i, m.group(1)))
    for k, (start, name) in enumerate(starts):
        end = len(lines)
        for j in range(start + 1, len(lines)):
            if lines[j].strip() and not lines[j][0].isspace():
                end = j
                break
        # swallow the blank lines that separated this block from the next
        while end - 1 > start and not lines[end - 1].strip():
            end -= 1
        yield name, start, end


def main():
    if DST.exists():
        shutil.rmtree(DST)
    shutil.copytree(SRC, DST)

    path = DST / TARGET
    lines = path.read_text(encoding="utf-8").split("\n")
    blocks = list(rule_blocks(lines))
    by_name = {name: (s, e) for name, s, e in blocks}

    missing = [name for name in DROP if name not in by_name]
    if missing:
        print("ERROR: rule names not found:", missing)
        return 1

    # delete from the bottom so earlier indices stay valid
    drop_spans = sorted((by_name[n] for n in DROP), reverse=True)
    for start, end in drop_spans:
        # also drop the blank separator line that followed the block
        stop = end
        while stop < len(lines) and not lines[stop].strip():
            stop += 1
        del lines[start:stop]

    path.write_text("\n".join(lines), encoding="utf-8")

    remaining = {name for name, _, _ in rule_blocks(path.read_text(encoding='utf-8').split("\n"))}
    still = [n for n in DROP if n in remaining]
    print(f"rules in source          : {len(blocks)}")
    print(f"requested for removal    : {len(DROP)} "
          f"({len(COMPLEMENTARY)} complementary + {len(DISJUNCTIVE)} disjunctive"
          f" + {len(NEGATED)} negated)")
    print(f"still present after edit : {len(still)} {still}")
    print(f"rules remaining          : {len(remaining)}")
    print(f"wrote {path}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
