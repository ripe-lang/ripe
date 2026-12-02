# SPDX-License-Identifier: Apache-2.0
import sys

import harness

TYPE = "%%T%%"
LIT = "%%L%%"

SHAPES = (
    ("Int32", "0"),
    ("Array(Int32, 2)", "[0, 0]"),
    ("(Int32) -> Int32", "h0"),
    ("Never", "spin()"),
    ('extern "C" (Int32) -> Int32', "abs"),
    ("Bool", "true"),
    ("Char", "'a'"),
    ("Float64", "1.0"),
    ("CString", '"s"'),
    ("Pt", "Pt.{ x = 0 }"),
    ("Word", "0"),
)

PRELUDE = (
    "h0 = fn(a: Int32) -> Int32 { return a };\n"
    'abs : (Int32) -> Int32 = extern "C";\n'
    "spin = fn() -> Never { loop {} };\n"
    "Pt = data { x: Int32 };\n"
    "Word = Int32;\n"
)

HOLE_SHAPES = (
    ("_", "0"),
    ("Array(Int32, _)", "[0, 0]"),
    ("Array(_, 2)", "[0, 0]"),
    ("Array(_, _)", "[0, 0]"),
    ("(_) -> Int32", "h0"),
    ("(Int32) -> _", "h0"),
    ('extern "C" (_) -> _', "abs"),
)

HOLE_READS = {"local", "global"}

SKIP = {
    ("ret", "Never"),
    ("local_ret", "Never"),
}

CORRUPTIONS = {
    "eats_next": lambda t: "q: " + t,
    "gone": lambda _: "",
    "open_brace": lambda t: "{" + t,
    "open_bracket": lambda t: "[" + t,
    "open_paren": lambda t: "(" + t,
    "close_paren": lambda t: t + ")",
    "close_brace": lambda t: t + "}",
    "trailing_colon": lambda t: t + ":",
}

BOUND = 2


def cases():
    for n, t in harness.contexts("types"):
        for shape, lit in SHAPES:
            if (n, shape) in SKIP:
                continue

            body = t.replace(LIT, lit)

            yield (
                "%s/%s/none" % (n, shape),
                PRELUDE + body.replace(TYPE, shape),
                "valid",
            )

            for kn, corrupt in CORRUPTIONS.items():
                broken = corrupt(shape)

                yield (
                    "%s/%s/%s" % (n, shape, kn),
                    PRELUDE + body.replace(TYPE, broken),
                    "broken",
                )

        for shape, lit in HOLE_SHAPES:
            body = t.replace(LIT, lit)
            kind = "valid" if n in HOLE_READS else "broken"

            yield (
                "%s/%s/none" % (n, shape),
                PRELUDE + body.replace(TYPE, shape),
                kind,
            )

            for kn, corrupt in CORRUPTIONS.items():
                yield (
                    "%s/%s/%s" % (n, shape, kn),
                    PRELUDE + body.replace(TYPE, corrupt(shape)),
                    "broken",
                )


def main():
    shown = harness.shown()

    ran = 0
    bad = []
    worst = 0

    for lab, src, kind, code, out in harness.each(cases()):
        ran += 1

        tag = harness.fatal(code, out)
        if tag:
            bad.append((tag, lab, src, out))
            continue

        errors = harness.err_count(out)

        if kind == "valid":
            if errors:
                bad.append(("BROKE-VALID", lab, src, out))
            continue

        worst = max(worst, errors)

        if errors > BOUND:
            bad.append(("CASCADE", lab, src, out))

    print("worst %d errors" % worst)

    return harness.summary("type position cases", ran, bad, shown)


if __name__ == "__main__":
    sys.exit(main())
