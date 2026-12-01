# SPDX-License-Identifier: Apache-2.0
import argparse
import collections
import difflib
import itertools
import os
import shutil
import subprocess
import sys
import tempfile

TEST_DIR = os.path.dirname(os.path.abspath(__file__))
TEST_TIMEOUT = 10
BROKEN_MARK = "// BROKEN:"
BROKEN_SCAN_LINES = 10
FLAGS_FILE = "flags.txt"
FLAGS_WITHOUT_BINARY = {"-e", "--emit", "-h", "--help"}
UNSUPPORTED_EXIT = 3
FORMS = ("explicit", "infer", "implicit")
CC = "cc"
RESET = "\033[0m"
CYAN = "\033[36m"
GREEN = "\033[32m"
RED = "\033[31m"


def indented(text):
    return " " + text.rstrip("\n").replace("\n", "\n ") + "\n"


def color_diff_line(line):
    if line.startswith(("---", "+++", "@@")):
        color = CYAN
    elif line.startswith("+"):
        color = GREEN
    elif line.startswith("-"):
        color = RED
    else:
        return line
    newline = "\n" if line.endswith("\n") else ""
    body = line[:-1] if newline else line
    return color + body + RESET + newline


def find_ripec(explicit):
    if explicit:
        return os.path.abspath(explicit)

    built = os.path.join(
        TEST_DIR, "..", "..", "_build", "install", "default", "bin", "ripec"
    )
    built = os.path.abspath(built)
    if os.path.isfile(built):
        return built

    found = shutil.which("ripec")
    if found:
        return found

    return built


def tests(testname):
    root = os.path.join(TEST_DIR, testname) if testname else TEST_DIR
    found = []
    for dirpath, _, filenames in os.walk(root):
        if "main.rp" in filenames:
            found.append(dirpath)
    return sorted(found)


def form_parent(testdir):
    """The test folder a form like explicit/ sits in, or None for a plain test."""
    if os.path.basename(testdir) in FORMS:
        return os.path.dirname(testdir)
    return None


def shared(testdir, name):
    """A form's own file, or the one its forms share in the folder above."""
    path = os.path.join(testdir, name)
    parent = form_parent(testdir)
    if parent and not os.path.exists(path):
        return os.path.join(parent, name)
    return path


def diff(want, actual, golden):
    lines = difflib.unified_diff(
        want.splitlines(keepends=True),
        actual.splitlines(keepends=True),
        fromfile=golden,
        tofile="actual",
    )

    if sys.stdout.isatty():
        lines = map(color_diff_line, lines)

    return indented("".join(lines))


def broken_reason(testdir):
    """The reason from a BROKEN directive near the top of main.rp."""
    path = os.path.join(testdir, "main.rp")
    with open(path, encoding="utf-8", errors="replace") as f:
        for line in itertools.islice(f, BROKEN_SCAN_LINES):
            found = line.partition(BROKEN_MARK)
            if found[1]:
                return found[2].strip() or "no reason given"
    return None


def extra_flags(testdir):
    """The extra ripec arguments a test needs."""
    path = shared(testdir, FLAGS_FILE)
    if not os.path.isfile(path):
        return None
    with open(path, encoding="utf-8") as f:
        return f.read().split()


def c_sources(testdir):
    """The C files a test links against the compiled ripe object."""
    for folder in (testdir, form_parent(testdir)):
        if folder is None:
            continue
        found = [name for name in os.listdir(folder) if name.endswith(".c")]
        if found:
            return sorted(os.path.join(folder, name) for name in found)
    return []


def scrub(text, testdir):
    return text.replace(os.path.realpath(testdir) + os.sep, "")


def compare(actual, golden, label, promote):
    with open(golden, encoding="utf-8") as f:
        want = f.read()
    if actual == want:
        return "ok", ""
    if promote:
        with open(golden, "w", encoding="utf-8") as f:
            f.write(actual)
        return "promoted", ""
    return "mismatch", diff(want, actual, label)


def link(binary, object_file, sources):
    """Put the ripe object and the test's C files through cc the way ripec would."""
    command = [CC, "-o", binary, object_file] + sources
    return subprocess.run(command, capture_output=True, text=True, timeout=TEST_TIMEOUT)


def check_one(ripec, testdir, workdir, promote=False):
    """A short status and a detailed failure log for one test directory."""
    binary = os.path.join(workdir, "prog")
    object_file = os.path.join(workdir, "main.o")
    flags = extra_flags(testdir) or []
    builds = FLAGS_WITHOUT_BINARY.isdisjoint(flags)
    sources = c_sources(testdir) if builds else []
    command = [ripec] + flags
    if builds and sources:
        command += ["--emit", "obj", "-o", object_file]
    elif builds:
        command += ["-o", binary]
    command.append("main.rp")
    try:
        compile = subprocess.run(
            command,
            cwd=testdir,
            capture_output=True,
            text=True,
            timeout=TEST_TIMEOUT,
        )
    except subprocess.TimeoutExpired:
        return "compiler timeout", "compiler did not finish\n"

    err_golden = shared(testdir, "compilererr.txt")
    if os.path.isfile(err_golden):
        if compile.returncode == 0:
            return "compiled clean", "expected a compile error, got none\n"
        actual = scrub(compile.stdout + compile.stderr, testdir)
        return compare(actual, err_golden, "compilererr.txt", promote)

    if compile.returncode == UNSUPPORTED_EXIT:
        return "unsupported", (compile.stdout + compile.stderr).strip()

    if compile.returncode != 0:
        return "compiler error", "Error:\n" + indented(compile.stdout + compile.stderr)

    out_golden = shared(testdir, "out.txt")
    if not builds:
        actual = scrub(compile.stdout + compile.stderr, testdir)
        if not os.path.isfile(out_golden):
            return "no golden", "out.txt missing\nActual:\n" + indented(actual)
        return compare(actual, out_golden, "out.txt", promote)

    if sources:
        try:
            linked = link(binary, object_file, sources)
        except subprocess.TimeoutExpired:
            return "link timeout", "the linker didn't finish\n"
        if linked.returncode != 0:
            return "link error", "Error:\n" + indented(linked.stdout + linked.stderr)

    try:
        run = subprocess.run(
            [binary], capture_output=True, text=True, timeout=TEST_TIMEOUT
        )
    except subprocess.TimeoutExpired:
        return "run timeout", "program did not finish\n"
    actual = run.stdout + run.stderr + "exit: %d\n" % run.returncode

    if not os.path.isfile(out_golden):
        return "no golden", "out.txt missing\nActual:\n" + indented(actual)
    return compare(actual, out_golden, "out.txt", promote)


def report(results, succeeded, failed, broken, unsupported):
    print("[Tests]")
    for name, status in results:
        print("%s: %s" % (name, status))

    # The cases are grouped by message so the gap that blocks the most tests sits on top
    if unsupported:
        print()
        print("[Unsupported]")
        counts = collections.Counter(message for _, message in unsupported)
        for message, count in counts.most_common():
            print("%s: %d" % (message, count))

    if broken:
        print()
        print("[Broken]")
        for name, reason in broken:
            print("%s: %s" % (name, reason))

    if failed:
        print()
        print("[Failed]")
        for name, status, log in failed:
            print("%s: %s" % (name, status))
            print(log)

    print()
    print("[Summary]")
    print("Passed: %d" % len(succeeded))
    if unsupported:
        print("Unsupported: %d" % len(unsupported))
    if broken:
        print("Broken: %d" % len(broken))
    if failed:
        print("Failed: %d" % len(failed))


def check(ripec, testname, verbose, promote=False):
    results = []
    succeeded = []
    failed = []
    broken = []
    unsupported = []

    with tempfile.TemporaryDirectory() as workdir:
        for testdir in tests(testname):
            name = os.path.relpath(testdir, TEST_DIR)
            reason = broken_reason(testdir)
            # A broken test would bake its wrong output into the golden
            status, log = check_one(
                ripec, testdir, workdir, promote and reason is None
            )
            passing = status in ("ok", "promoted")

            # A broken test that starts passing has to be noticed or the marker rots
            if reason is not None and passing:
                status = "marked broken but passes"
            elif reason is not None:
                status = "broken"

            results.append((name, status))

            if reason is not None and not passing:
                broken.append((name, reason))
            elif passing:
                succeeded.append(name)
            elif status == "unsupported":
                unsupported.append((name, log))
            else:
                failed.append((name, status, log))

    if failed or broken or unsupported or verbose:
        report(results, succeeded, failed, broken, unsupported)

    return len(failed)


def main():
    parser = argparse.ArgumentParser(description="Run the ripe program tests.")
    parser.add_argument(
        "--ripec",
        default=None,
        help="ripe compiler to use (defaults to the build dir, then ripec on PATH)",
    )
    parser.add_argument(
        "testname",
        nargs="?",
        help="only run tests under the given subdirectory",
    )
    parser.add_argument(
        "-v",
        "--verbose",
        action="store_true",
        help="print the full report even when every test passes",
    )
    parser.add_argument(
        "--promote",
        action="store_true",
        help="overwrite the golden files with what the compiler produced",
    )
    args = parser.parse_args()

    ripec = find_ripec(args.ripec)

    return check(ripec, args.testname, args.verbose, args.promote)


if __name__ == "__main__":
    sys.exit(main())
