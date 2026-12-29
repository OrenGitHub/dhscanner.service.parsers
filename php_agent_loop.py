"""Agent loop: improve PhpParser.y / PhpLexer.x grammar coverage.

The runner-chain sibling of js_agent_loop.py ( same gate, same compose
override, same picker ) for PHP :

                        js_agent_loop.py          php_agent_loop.py (this file)
  front service         frontjs :5009             frontphp :5010 ( container :5000 )
  front endpoint        /to/esprima/js/ast        /to/php/ast
  parsers endpoint      /from/js/to/dhscanner     /from/php/to/dhscanner
  native AST shape      ESTree JSON, one line     nikic/PhpParser NodeDumper text,
                                                  MULTI-LINE, indented, every node
                                                  `Kind[l:c - l:c](` .. `)`
  editable files        JsParser.y +              src/PhpParser.y +
                        JsParserActions.hs +      src/PhpLexer.x
                        JsLexer.x
  default corpus        $JS_CORPUS_DIR            $PHP_CORPUS_DIR ( or --corpus )
  cached baseline       .dev/js-baseline.json     .dev/php-baseline.json
  iterations log        .dev/js-iterations/       .dev/php-iterations/
  snapshot              .dev/js-snapshot/         .dev/php-snapshot/

Each run :

  1. Builds ( or loads the cached ) baseline : every production `*.php`
     file at --corpus ( vendor / node_modules / tests, `*.blade.php`,
     `*Test.php` excluded ) through frontphp -> parsers.
  2. Picks a failing file ( --pick ; `top-node` = the biggest bucket of
     the NodeDumper node path at the failure position ).
  3. Asks OpenAI for a minimal patch to PhpParser.y / PhpLexer.x.
  4. Applies it, rebuilds parsers ( Dockerfile.dev, cached ), re-parses
     the corpus and runs the strict-progress gate ( every passing file
     still passes, every failing file fails at a ( line, col ) >= before,
     one file strictly progresses ).

The older stand-alone-stack loop is php_agent_loop_standalone.py ( unused ).

Usage ( from the runner root, the parsers-dev compose override up ) :

  $env:PHP_CORPUS_DIR = 'C:/path/to/repo'
  python dhscanner.core/dhscanner.service.parsers/php_agent_loop.py --baseline-only
  python dhscanner.core/dhscanner.service.parsers/php_agent_loop.py
"""

from __future__ import annotations

import argparse
import collections
import concurrent.futures
import hashlib
import json
import os
import random
import re
import subprocess
import sys
import threading
import time
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import requests


HERE = Path(__file__).resolve().parent
SRC_DIR = HERE / "src"
DEV_DIR = HERE / ".dev"
BASELINE_PATH = DEV_DIR / "php-baseline.json"
ITERATIONS_DIR = DEV_DIR / "php-iterations"
SNAPSHOT_DIR = DEV_DIR / "php-snapshot"
ATTEMPTS_PATH = DEV_DIR / "php-attempts.json"

# a file picked this many times without an accepted iteration is skipped
# until the next accepted iteration ( a new grammar resets every count ) :
# one stuck file can't eat an unattended batch.
MAX_ATTEMPTS_PER_FILE = 2

# HERE is `<runner>/dhscanner.core/dhscanner.service.parsers`.
DEFAULT_RUNNER_ROOT = HERE.parents[1]

# the PHP repo to grow the grammar on : $PHP_CORPUS_DIR or --corpus
DEFAULT_CORPUS_DIR = Path(os.environ["PHP_CORPUS_DIR"]) if os.environ.get("PHP_CORPUS_DIR") else None
DEFAULT_MODEL = "gpt-5.4"
DEFAULT_CONTEXT_RADIUS = 1500
HEALTHCHECK_TIMEOUT_S = 180
# frontphp and parsers ( warp ) both serve concurrently
BASELINE_WORKERS = 8

PARSERS_SERVICE = "parsers"

RUNNER_COMPOSE_FILES: tuple[str, ...] = (
    "compose/compose.base.yaml",
    "compose/compose.app.yaml",
    "compose/compose.fronts.yaml",
    "compose/compose.prebuilt.yaml",
    "compose/compose.workers.yaml",
    "compose/compose.parsers-dev.yaml",
)

EDITABLE_RELPATHS: tuple[str, ...] = (
    "src/PhpParser.y",
    "src/PhpLexer.x",
)

GRAMMAR_HASH_RELPATHS: tuple[str, ...] = EDITABLE_RELPATHS

GRAMMAR_PATCH_SCHEMA: dict[str, Any] = {
    "name": "GrammarPatch",
    "strict": True,
    "schema": {
        "type": "object",
        "additionalProperties": False,
        "properties": {
            "rationale": {"type": "string"},
            "edits": {
                "type": "array",
                "items": {
                    "type": "object",
                    "additionalProperties": False,
                    "properties": {
                        "file": {
                            "type": "string",
                            "enum": list(EDITABLE_RELPATHS),
                        },
                        "old_string": {"type": "string"},
                        "new_string": {"type": "string"},
                    },
                    "required": ["file", "old_string", "new_string"],
                },
            },
        },
        "required": ["rationale", "edits"],
    },
}


# --------------------------------------------------------------------------- #
# Data types                                                                  #
# --------------------------------------------------------------------------- #


@dataclass
class ParseResult:
    status: str          # "ok" | "fail" | "frontphp_fail" | "transport_fail"
    col_start: int | None
    line_start: int | None
    native_ast_len: int | None
    detail: str | None   # short human-readable detail for fails
    node: str | None = None  # native node name at the failure offset

    def to_baseline(self) -> dict[str, Any]:
        return {
            "status": self.status,
            "col_start": self.col_start,
            "line_start": self.line_start,
            "node": self.node,
        }


# --------------------------------------------------------------------------- #
# Corpus discovery                                                            #
# --------------------------------------------------------------------------- #


# Path components we never descend into : dependencies, build outputs,
# tests ( adversarial constructs skew the picker, as in the other loops ).
EXCLUDED_PATH_COMPONENTS: frozenset[str] = frozenset({
    "vendor",
    "node_modules",
    ".git",
    "storage",
    "test",
    "tests",
    "Tests",
    "fixtures",
})


def is_excluded_basename(name: str) -> bool:
    # blade templates are not PHP ; `*Test.php` are PHPUnit / pest tests
    return (
        name.endswith(".blade.php")
        or name.endswith("Test.php")
        or ".test." in name
    )


def discover_corpus(corpus_dir: Path) -> list[Path]:
    """Return production PHP files under corpus_dir."""
    if not corpus_dir.is_dir():
        raise SystemExit(f"corpus directory not found: {corpus_dir}")

    out: list[Path] = []
    for p in corpus_dir.rglob("*.php"):
        if not p.is_file():
            continue
        rel_parts = p.relative_to(corpus_dir).parts
        if set(rel_parts) & EXCLUDED_PATH_COMPONENTS:
            continue
        if is_excluded_basename(p.name):
            continue
        out.append(p)
    out.sort()
    return out


# --------------------------------------------------------------------------- #
# HTTP clients                                                                #
# --------------------------------------------------------------------------- #


def frontphp_native_ast(
    session: requests.Session,
    frontphp_url: str,
    file_path: Path,
    timeout: float,
) -> tuple[str | None, str | None]:
    """POST source file to frontphp; return (native_ast, error_detail).

    frontphp ( dhscanner.core/dhscanner.service.fronts/php ) answers with
    nikic/PhpParser's NodeDumper text, or the bare string `ERROR` when
    nikic rejects the source."""
    try:
        with file_path.open("rb") as fl:
            files = {"source": (file_path.name, fl, "text/plain")}
            resp = session.post(
                f"{frontphp_url}/to/php/ast",
                files=files,
                timeout=timeout,
            )
    except requests.RequestException as exc:
        return None, f"frontphp transport error: {exc}"

    if resp.status_code != 200:
        return None, f"frontphp http {resp.status_code}: {resp.text[:200]}"
    if resp.text.strip() == "ERROR":
        return None, "frontphp: nikic/PhpParser parse error"
    return resp.text, None


def parsers_translate(
    session: requests.Session,
    parsers_url: str,
    filename: str,
    native_ast: str,
    timeout: float,
) -> ParseResult:
    """POST native AST to parsers /from/php/to/dhscanner/ast."""
    body = {
        "filename": filename,
        "content": native_ast,
        "optional_github_url": None,
        "source_containing_dirs": [],
        "all_filenames": [filename],
        "path_mappings": None,
    }
    try:
        resp = session.post(
            f"{parsers_url}/from/php/to/dhscanner/ast",
            json=body,
            timeout=timeout,
            headers={"Content-Type": "application/json"},
        )
    except requests.RequestException as exc:
        return ParseResult("transport_fail", None, None, len(native_ast), str(exc))

    if resp.status_code != 200:
        return ParseResult(
            "transport_fail",
            None,
            None,
            len(native_ast),
            f"http {resp.status_code}: {resp.text[:200]}",
        )

    try:
        data = resp.json()
    except json.JSONDecodeError:
        return ParseResult(
            "transport_fail",
            None,
            None,
            len(native_ast),
            f"non-json response: {resp.text[:200]}",
        )

    if isinstance(data, dict) and data.get("status") == "FAILED":
        loc = data.get("location") or {}
        col = loc.get("colStart")
        return ParseResult(
            status="fail",
            col_start=col,
            line_start=loc.get("lineStart"),
            native_ast_len=len(native_ast),
            detail=None,
            node=node_at(native_ast, loc.get("lineStart"), col),
        )
    return ParseResult("ok", None, None, len(native_ast), None)


def parse_file(
    session: requests.Session,
    frontphp_url: str,
    parsers_url: str,
    file_path: Path,
    rel_filename: str,
    timeout: float,
) -> tuple[ParseResult, str | None]:
    """Run the full frontphp -> parsers pipeline. Returns (result, native_ast)."""
    native, err = frontphp_native_ast(session, frontphp_url, file_path, timeout)
    if native is None:
        return ParseResult("frontphp_fail", None, None, None, err), None
    res = parsers_translate(session, parsers_url, rel_filename, native, timeout)
    return res, native


def wait_for_healthy(
    url: str,
    timeout: float = HEALTHCHECK_TIMEOUT_S,
    headers: dict[str, str] | None = None,
) -> None:
    deadline = time.monotonic() + timeout
    last_err: str | None = None
    while time.monotonic() < deadline:
        try:
            resp = requests.get(f"{url}/healthcheck", timeout=5, headers=headers)
            if resp.status_code == 200:
                return
            last_err = f"http {resp.status_code}: {resp.text[:120]}"
        except requests.RequestException as exc:
            last_err = str(exc)
        time.sleep(1)
    raise SystemExit(f"timeout waiting for {url}/healthcheck: {last_err}")


# --------------------------------------------------------------------------- #
# Native AST helpers                                                          #
# --------------------------------------------------------------------------- #


def offset_of(native: str, line: int | None, col: int | None) -> int | None:
    """0-indexed offset of the 1-indexed ( line, col ) alex position."""
    if not native or not isinstance(col, int) or col < 1:
        return None
    line = line if isinstance(line, int) and line >= 1 else 1
    off = 0
    for _ in range(line - 1):
        nl = native.find("\n", off)
        if nl < 0:
            break
        off = nl + 1
    return min(off + col - 1, len(native))


# `    0: Stmt_Class[2:1 - 2:94](` / `    expr: Expr_Assign[3:5 - 3:9](`
_NODE_LINE = re.compile(r"^( *)(?:[A-Za-z_0-9]+: )?([A-Z][A-Za-z_0-9]*)(?:\[[^\]]*\])?\($")

# structural wrappers that say nothing about the construct
_TRANSPARENT_KINDS: frozenset[str] = frozenset({
    "Stmt_Expression", "array",
})


def node_at(native: str, line: int | None, col: int | None) -> str | None:
    """The NodeDumper construct the failure position falls in : the last
    two enclosing `Kind[..](` nodes ( structural wrappers skipped ), eg
    `Stmt_ClassMethod/Param`. NodeDumper indents 4 spaces per level, so a
    node encloses every following line indented deeper than it."""
    if not native or not isinstance(line, int) or line < 1:
        return None
    stack: list[tuple[int, str]] = []
    for text in native.split("\n")[: line]:
        stripped = text.rstrip("\r")
        indent = len(stripped) - len(stripped.lstrip(" "))
        while stack and stack[-1][0] >= indent:
            stack.pop()
        m = _NODE_LINE.match(stripped)
        if m:
            stack.append((indent, m.group(2)))
    path = [k for _, k in stack if k not in _TRANSPARENT_KINDS]
    return "/".join(path[-2:]) or None


def node_histogram(files_map: dict[str, dict[str, Any]]) -> list[tuple[str, int]]:
    counts: collections.Counter[str] = collections.Counter(
        info.get("node") or "?"
        for info in files_map.values()
        if info.get("status") == "fail"
    )
    return counts.most_common()


def print_summary(files_map: dict[str, dict[str, Any]], top: int = 15) -> None:
    total = len(files_map)
    ok = sum(1 for v in files_map.values() if v.get("status") == "ok")
    fail = sum(1 for v in files_map.values() if v.get("status") == "fail")
    other = total - ok - fail
    pct = (100.0 * ok / total) if total else 0.0
    print(f"coverage: {ok}/{total} ok ( {pct:.1f}% )  fail={fail}  other={other}")
    hist = node_histogram(files_map)
    if hist:
        print("failing files by NodeDumper node path at the failure position:")
        for node, n in hist[:top]:
            print(f"  {n:5d}  {node}")


# --------------------------------------------------------------------------- #
# Baseline                                                                    #
# --------------------------------------------------------------------------- #


def grammar_hash() -> str:
    h = hashlib.sha256()
    for rel in GRAMMAR_HASH_RELPATHS:
        p = HERE / rel
        if p.is_file():
            h.update(rel.encode("utf-8"))
            h.update(b"\0")
            h.update(p.read_bytes())
            h.update(b"\0")
    return h.hexdigest()


def build_baseline(
    corpus_dir: Path,
    files: list[Path],
    frontphp_url: str,
    parsers_url: str,
    timeout: float,
) -> dict[str, dict[str, Any]]:
    sessions = threading.local()

    def one(p: Path) -> tuple[str, ParseResult]:
        if not hasattr(sessions, "s"):
            sessions.s = requests.Session()
        rel = str(p.relative_to(corpus_dir)).replace("\\", "/")
        res, _ = parse_file(sessions.s, frontphp_url, parsers_url, p, rel, timeout)
        return rel, res

    out: dict[str, dict[str, Any]] = {}
    n = len(files)
    last_print = 0.0
    pool = concurrent.futures.ThreadPoolExecutor(BASELINE_WORKERS)
    for i, (rel, res) in enumerate(pool.map(one, files), start=1):
        out[rel] = res.to_baseline()
        now = time.monotonic()
        if now - last_print > 1.0 or i == n:
            ok = sum(1 for v in out.values() if v["status"] == "ok")
            fail = sum(1 for v in out.values() if v["status"] == "fail")
            other = i - ok - fail
            sys.stdout.write(
                f"\rbaseline: {i}/{n}  ok={ok}  fail={fail}  other={other}   "
            )
            sys.stdout.flush()
            last_print = now
    pool.shutdown()
    sys.stdout.write("\n")
    return out


def load_baseline_or_none() -> dict[str, Any] | None:
    if not BASELINE_PATH.is_file():
        return None
    try:
        return json.loads(BASELINE_PATH.read_text(encoding="utf-8"))
    except (json.JSONDecodeError, OSError):
        return None


def save_baseline(corpus_dir: Path, files_map: dict[str, dict[str, Any]]) -> None:
    DEV_DIR.mkdir(parents=True, exist_ok=True)
    payload = {
        "schema_version": 1,
        "grammar_hash": grammar_hash(),
        "corpus_dir": str(corpus_dir).replace("\\", "/"),
        "files": files_map,
    }
    BASELINE_PATH.write_text(
        json.dumps(payload, indent=2, ensure_ascii=False),
        encoding="utf-8",
    )


def baseline_is_fresh(baseline: dict[str, Any], corpus_dir: Path) -> bool:
    if baseline.get("schema_version") != 1:
        return False
    if baseline.get("grammar_hash") != grammar_hash():
        return False
    if baseline.get("corpus_dir") != str(corpus_dir).replace("\\", "/"):
        return False
    return True


# --------------------------------------------------------------------------- #
# Failure picker / context window                                             #
# --------------------------------------------------------------------------- #


def is_trivial_failure_location(info: dict[str, Any]) -> bool:
    """A ( 1, 1 ) failure means the parser bailed at the first token of the
    native AST ( or the error carried no location ); the window can't show
    the cause."""
    return info.get("line_start") == 1 and info.get("col_start") == 1


def failure_position_key(info: dict[str, Any]) -> tuple[int, int]:
    """Sort/comparison key for a fail location : ( line, col ) into the
    multi-line NodeDumper text."""
    line = info.get("line_start") or 0
    col = info.get("col_start") or 0
    return (line, col)


def load_attempts() -> dict[str, int]:
    try:
        return json.loads(ATTEMPTS_PATH.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return {}


def save_attempts(attempts: dict[str, int]) -> None:
    DEV_DIR.mkdir(parents=True, exist_ok=True)
    ATTEMPTS_PATH.write_text(json.dumps(attempts, indent=2), encoding="utf-8")


def pick_failure(
    files_map: dict[str, dict[str, Any]],
    strategy: str,
    rng: random.Random,
    target_node: str | None,
    attempts: dict[str, int] | None = None,
    focus: str | None = None,
) -> str | None:
    failures = [
        rel
        for rel, info in files_map.items()
        if info.get("status") == "fail"
        and isinstance(info.get("col_start"), int)
        and isinstance(info.get("line_start"), int)
        and not is_trivial_failure_location(info)
        and (target_node is None or info.get("node") == target_node)
        and (attempts or {}).get(rel, 0) < MAX_ATTEMPTS_PER_FILE
        and (focus is None or rel.startswith(focus.rstrip("/") + "/"))
    ]
    if not failures:
        return None
    if strategy == "top-node":
        # the biggest bucket first, its earliest offset within it
        top = collections.Counter(files_map[rel].get("node") for rel in failures).most_common(1)[0][0]
        failures = [rel for rel in failures if files_map[rel].get("node") == top]
        strategy = "earliest"
    if strategy == "random":
        return rng.choice(failures)
    if strategy == "earliest":
        # the smallest native AST offset first : the shortest window to
        # reason about, and usually the plainest instance of the node.
        return min(failures, key=lambda rel: (failure_position_key(files_map[rel]), rel))
    return sorted(failures)[0]


def context_window(native: str, line: int | None, col_start: int | None, radius: int) -> str:
    """Return `radius` chars on each side of the failure position of the
    native AST, marking it with `<<<HERE line=L col=C>>>`."""
    if not native:
        return "<empty native ast>"
    offset = offset_of(native, line, col_start)
    if offset is None:
        return native[: 2 * radius] + ("..." if len(native) > 2 * radius else "")
    lo = max(0, offset - radius)
    hi = min(len(native), offset + radius)
    leading = "..." if lo > 0 else ""
    trailing = "..." if hi < len(native) else ""
    return f"{leading}{native[lo:offset]}<<<HERE line={line} col={col_start}>>>{native[offset:hi]}{trailing}"


# --------------------------------------------------------------------------- #
# OpenAI prompt                                                               #
# --------------------------------------------------------------------------- #


SYSTEM_PROMPT = """\
You are an expert Haskell + Happy/Alex grammar engineer working on the
dhscanner parsers service, which translates the native PHP AST emitted by
`dhscanner.service.fronts/php` into the dhscanner AST.

The native AST is nikic/PhpParser's NodeDumper text : MULTI-LINE, indented
4 spaces per level, every node a `Kind[line:col - line:col](` header, its
sub-nodes as `key: value` lines, then a closing `)` line :

    0: Stmt_Expression[3:1 - 3:12](
        expr: Expr_Assign[3:1 - 3:11](
            var: Expr_Variable[3:1 - 3:2](
                name: x
            )
            expr: Scalar_Int[3:6 - 3:6](
                value: 1
            )
        )
    )

  * lists are `array(` .. `)` with `0: `, `1: ` .. numbered items ( the
    grammar's `arrayof(numbered(x))` / `possibly_empty_arrayof(..)` ).
  * the location `[l:c - l:c]` is lexed into the `loc` token.
  * modifiers are `flags: PUBLIC | STATIC (9)`, `flags: 0`.

How PhpLexer.x tokenizes it :

  * every node KIND and every KEY the grammar knows is a KEYWORD token
    ( `Stmt_Property` -> 'Stmt_Property', `attrGroups` -> 'attrGroups' ).
  * any other word is `ID` ( names, values ), numbers are `INT`.
  * A name that happens to equal a keyword ( a variable named `name`,
    `type`, `args`, `expr`, .. ) lexes as that keyword, so names are read
    with `tokenID`, which accepts ID or the keyword alternatives listed
    there. When you add a keyword that is also a plausible PHP name, add
    it to `tokenID` too.
  * A node kind or key the grammar does not know yet needs a NEW TOKEN,
    wired in four places ( see how an existing kind, eg `Stmt_Property`,
    is wired ) :

       a. PhpLexer.x macro      : `@Stmt_Property = Stmt_Property`
       b. PhpLexer.x rule       : `@Stmt_Property {lex' AlexRawToken_Stmt_Property}`
       c. PhpLexer.x data ctor  : `     | AlexRawToken_Stmt_Property`
       d. PhpParser.y %token    : `'Stmt_Property' { AlexTokenTag AlexRawToken_Stmt_Property _ }`

     ( copy the exact spelling / spacing of the sibling you mirror ). Put
     each new line next to a sibling so every old_string anchor is unique.
     Before adding one, search the %token block : it may exist.

Your job in this turn: propose ONE minimal, surgical patch that lets the
parser advance past a specific failure position on a specific input. The
patch may touch ONLY:

  - src/PhpParser.y          ( the Happy grammar, actions inline )
  - src/PhpLexer.x           ( the Alex lexer )

Rules of the road:

  1. The parser reports failure as a 1-indexed ( line, column ) into the
     native AST. Your patch is accepted iff EVERY previously-passing corpus
     file still parses AND every previously-failing file now passes or
     fails at a ( line, col ) >= its previous one ( lexicographic ), AND at
     least one file strictly progresses. You only see the chosen file's
     window. Aim for a conservative, locally-scoped change ( add one
     production, add one alternative to `exp` / `stmt`, widen one list to
     `possibly_empty_arrayof`, make one key `optional(..)` ), not a refactor.

  2. Follow the style of the neighboring rules : actions are inline Haskell
     building the dhscanner AST ( `Ast.ExpCall`, `Ast.StmtBlock`, .. ). Reuse
     helpers already defined at the bottom of PhpParser.y ( search for
     them : `callify`, `varify`, `expify`, .. ) rather than writing new
     record builds. A new rule is named camelCase and gets a one-line
     mapping comment right above it, either
     `-- direct dhscanner subtree creation: Ast.<Constructor>` or
     `-- instrumented as dhscanner Ast.<Constructor>`. New rules go below
     the start rule.

  3. Map to the dhscanner AST the way the neighbors do : same-shape
     constructors directly, transparent wrappers return their inner
     expression, otherwise an instrumented `Ast.ExpCall`. Keep data flow :
     never drop a sub-expression a call or a variable could live in, keep
     declaration NAMES ( function parameters are the user inputs ) and keep
     function / method BODIES.

  4. If you cannot see a clearly safe minimal edit, return `edits: []` and
     explain in `rationale`. An empty patch beats a guess that regresses.

  5. The module builds with `-Werror=missing-fields` : every record build
     fills every field ; every `$i` you pass must exist in the production
     ( count every symbol, including '(' ')' ':' and `loc` ).

  6. Do NOT introduce anonymous lambdas ( `\\... -> ...` ). Use a named
     top-level function with a type signature and one clause per case.

  7. The dhscanner AST binary operators are exactly `Ast.EQ`, `Ast.NEQ`,
     `Ast.PLUS`, `Ast.MINUS`, `Ast.TIMES`, `Ast.DIVIDE`, `Ast.PERCENT`.
     Map any other operator to the nearest. Never write `Ast.AND`, `Ast.LT`.

  8. ANY new shift/reduce or reduce/reduce conflict is a rejection. Every
     node starts with `'Kind' loc '('`, so two rules for the same Kind must
     differ in a later token ; a second rule identical up to an arbitrary
     sub-node is a conflict : widen the existing rule instead ( a sum
     nonterminal for the differing slot ).

  9. Each edit is ( file, old_string, new_string ). `old_string` MUST
     appear EXACTLY ONCE in the current file content shown to you,
     including whitespace. Include 1-3 lines of context to make it unique.
     To INSERT, choose an anchor line as old_string and repeat it in
     new_string with the insertion before/after it.
"""

def build_user_prompt(
    failing_relpath: str,
    line: int,
    col: int,
    node: str | None,
    native_window: str,
    full_native_len: int,
    parser_y_text: str,
    lexer_x_text: str,
) -> str:
    return f"""\
## Failing file

`{failing_relpath}` -- the parser fails at line {line}, column {col} of the \
native AST ( total length {full_native_len} chars ). NodeDumper node path \
at the failure position: `{node or '?'}`.

### Native AST window around the failure

```
{native_window}
```

## Current src/PhpParser.y

```happy
{parser_y_text}
```

## Current src/PhpLexer.x

```alex
{lexer_x_text}
```

## Task

Return a GrammarPatch JSON with at most a few edits. Keep the change as \
narrow as possible. The strict-progress gate will run automatically after \
your patch is applied; do not preemptively explain how to test.
"""


def call_openai(
    model: str,
    system_prompt: str,
    user_prompt: str,
    timeout: float,
) -> dict[str, Any]:
    try:
        from openai import OpenAI
    except ImportError as exc:
        raise SystemExit(
            "openai package not installed. Run: pip install openai python-dotenv"
        ) from exc

    client = OpenAI(timeout=timeout)
    resp = client.chat.completions.create(
        model=model,
        messages=[
            {"role": "system", "content": system_prompt},
            {"role": "user", "content": user_prompt},
        ],
        response_format={
            "type": "json_schema",
            "json_schema": GRAMMAR_PATCH_SCHEMA,
        },
    )
    msg = resp.choices[0].message
    content = msg.content or "{}"
    return json.loads(content)


# --------------------------------------------------------------------------- #
# Snapshot / apply / revert                                                   #
# --------------------------------------------------------------------------- #


def snapshot_editables() -> dict[str, bytes]:
    snap: dict[str, bytes] = {}
    for rel in EDITABLE_RELPATHS:
        p = HERE / rel
        if p.is_file():
            snap[rel] = p.read_bytes()
    return snap


def restore_snapshot(snap: dict[str, bytes]) -> None:
    for rel, content in snap.items():
        (HERE / rel).write_bytes(content)


def loose_unique_match(text: str, old: str) -> str | None:
    """The exact text span `old` matches when runs of spaces may differ in
    length, iff there is exactly one such span."""
    # runs of spaces may differ in length, trailing whitespace and line
    # endings may differ per line
    lines = [line.rstrip(" \t\r") for line in old.split("\n")]
    pattern = r"[ \t]*\r?\n".join(
        " +".join(re.escape(part) for part in re.split(r" +", line)) for line in lines
    )
    hits = list(re.finditer(pattern, text))
    if len(hits) != 1:
        return None
    return hits[0].group(0)


def apply_edits(edits: list[dict[str, str]]) -> tuple[bool, str]:
    """Apply each edit in order. Returns (ok, reason)."""
    if not edits:
        return False, "patch contained no edits"

    for i, edit in enumerate(edits):
        rel = edit["file"]
        if rel not in EDITABLE_RELPATHS:
            return False, f"edit {i} targets disallowed file {rel}"
        old = edit["old_string"]
        new = edit["new_string"]
        p = HERE / rel
        if not p.is_file():
            return False, f"edit {i} target file does not exist: {rel}"
        with p.open(encoding="utf-8", newline="") as fl:
            text = fl.read()
        if "\r\n" in text:
            # a CRLF file : the model writes \n line breaks
            old = old.replace("\r\n", "\n").replace("\n", "\r\n")
            new = new.replace("\r\n", "\n").replace("\n", "\r\n")
        count = text.count(old)
        if count == 0:
            # the model often squeezes the column padding of aligned lines
            loose = loose_unique_match(text, old)
            if loose is not None:
                old, count = loose, 1
        if count == 0:
            return False, f"edit {i} old_string not found in {rel}"
        if count > 1:
            return False, f"edit {i} old_string is not unique in {rel} ({count} matches)"
        text = text.replace(old, new, 1)
        with p.open("w", encoding="utf-8", newline="") as fl:
            fl.write(text)
    return True, ""


# --------------------------------------------------------------------------- #
# Docker control                                                              #
# --------------------------------------------------------------------------- #


def _compose_base_cmd(runner_root: Path) -> list[str]:
    cmd: list[str] = ["docker", "compose"]
    env_file = runner_root / ".env"
    if env_file.is_file():
        cmd += ["--env-file", str(env_file)]
    for rel in RUNNER_COMPOSE_FILES:
        cmd += ["-f", str(runner_root / rel)]
    return cmd


def run_compose(runner_root: Path, args: list[str]) -> subprocess.CompletedProcess:
    cmd = _compose_base_cmd(runner_root) + args
    return subprocess.run(cmd, cwd=runner_root, capture_output=True, text=True)


def docker_stop_parsers(runner_root: Path) -> None:
    res = run_compose(runner_root, ["stop", PARSERS_SERVICE])
    if res.returncode != 0:
        raise SystemExit(
            f"docker compose stop {PARSERS_SERVICE} failed:\n{res.stderr}"
        )


def docker_rebuild_parsers(runner_root: Path) -> None:
    res = run_compose(runner_root, ["build", PARSERS_SERVICE])
    if res.returncode != 0:
        raise SystemExit(
            f"docker compose build {PARSERS_SERVICE} failed:\n"
            f"{res.stdout[-3000:]}\n{res.stderr[-3000:]}"
        )
    # `--no-deps` : the fronts are stable across grammar iterations.
    res = run_compose(runner_root, ["up", "-d", "--no-deps", PARSERS_SERVICE])
    if res.returncode != 0:
        raise SystemExit(
            f"docker compose up -d --no-deps {PARSERS_SERVICE} failed:\n{res.stderr}"
        )


# --------------------------------------------------------------------------- #
# Strict progress gate                                                        #
# --------------------------------------------------------------------------- #


@dataclass
class ProgressVerdict:
    accepted: bool
    reason: str
    strict_improvements: list[tuple[str, str, str]]  # (file, before, after)
    regressing_file: str | None = None
    regressing_detail: str | None = None


def _fmt_pos(info: dict[str, Any]) -> str:
    return f"col={info.get('col_start')} ({info.get('node') or '?'})"


def strict_progress(
    old: dict[str, dict[str, Any]],
    new: dict[str, dict[str, Any]],
) -> ProgressVerdict:
    improvements: list[tuple[str, str, str]] = []
    for rel in sorted(set(old) & set(new)):
        o = old[rel]
        n = new[rel]
        o_status = o.get("status")
        n_status = n.get("status")

        if o_status == "ok":
            if n_status != "ok":
                detail = (
                    f"parsed before, now status={n_status}"
                    + (f" {_fmt_pos(n)}" if n_status == "fail" else "")
                )
                return ProgressVerdict(False, f"regression: {rel} {detail}", [], rel, detail)
            continue

        if o_status != "fail":
            # frontphp / transport errors in the baseline: don't gate on them
            continue

        if n_status == "ok":
            improvements.append((rel, f"fail@{_fmt_pos(o)}", "ok"))
            continue
        if n_status != "fail":
            detail = f"failed cleanly before, now status={n_status}"
            return ProgressVerdict(False, f"regression: {rel} {detail}", [], rel, detail)
        o_key = failure_position_key(o)
        n_key = failure_position_key(n)
        if n_key < o_key:
            detail = f"fail ( line, col ) went {o_key} -> {n_key}"
            return ProgressVerdict(False, f"regression: {rel} {detail}", [], rel, detail)
        if n_key > o_key:
            improvements.append((rel, f"fail@{_fmt_pos(o)}", f"fail@{_fmt_pos(n)}"))

    if not improvements:
        return ProgressVerdict(False, "no file strictly progressed", [])
    return ProgressVerdict(True, f"{len(improvements)} file(s) strictly progressed", improvements)


# --------------------------------------------------------------------------- #
# Iteration logging                                                           #
# --------------------------------------------------------------------------- #


def log_iteration(payload: dict[str, Any]) -> Path:
    ITERATIONS_DIR.mkdir(parents=True, exist_ok=True)
    ts = time.strftime("%Y%m%d-%H%M%S")
    p = ITERATIONS_DIR / f"{ts}.json"
    p.write_text(json.dumps(payload, indent=2, ensure_ascii=False), encoding="utf-8")
    return p


# --------------------------------------------------------------------------- #
# Main                                                                        #
# --------------------------------------------------------------------------- #


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    ap = argparse.ArgumentParser(
        description=(
            "Iterate one OpenAI-driven PHP grammar patch. Apply / build "
            "failures auto-revert; regression-gate failures leave edits in "
            "place for post-mortem inspection."
        )
    )
    ap.add_argument("--corpus", type=Path, default=DEFAULT_CORPUS_DIR,
                    required=DEFAULT_CORPUS_DIR is None,
                    help="corpus directory (default: $PHP_CORPUS_DIR)")
    ap.add_argument("--focus", default=None,
                    help="pick failures only under this corpus subdirectory ( the gate still "
                         "covers the whole corpus : grow one repo, keep the others )")
    ap.add_argument("--model", default=os.environ.get("OPENAI_MODEL", DEFAULT_MODEL),
                    help=f"OpenAI model (default: {DEFAULT_MODEL} or $OPENAI_MODEL)")
    ap.add_argument("--pick", choices=["first", "random", "earliest", "top-node"], default="earliest",
                    help="failure-picking strategy (default: earliest failure offset)")
    ap.add_argument("--reshuffle", action="store_true",
                    help="shorthand for --pick random with a non-deterministic seed")
    ap.add_argument("--seed", type=int, default=None, help="random seed")
    ap.add_argument("--target-node", default=None, metavar="NODE",
                    help="only pick files failing on this NodeDumper node path (eg Stmt_ClassMethod/Param)")
    ap.add_argument("--baseline-only", action="store_true",
                    help="build / load the baseline, print coverage + node histogram, exit")
    ap.add_argument("--rebuild-baseline", action="store_true",
                    help="ignore cached baseline and rebuild from scratch")
    ap.add_argument("--context-radius", type=int, default=DEFAULT_CONTEXT_RADIUS,
                    help="chars before/after the failure offset to show the LLM")
    ap.add_argument("--per-file-timeout", type=float, default=30.0,
                    help="HTTP timeout (seconds) per frontphp/parsers call")
    ap.add_argument("--openai-timeout", type=float, default=300.0,
                    help="OpenAI API call timeout (seconds)")
    ap.add_argument("--frontphp-url", default=os.environ.get("FRONTPHP_URL", "http://localhost:5010"))
    ap.add_argument("--parsers-url", default=os.environ.get("PARSERS_URL", "http://localhost:4001"))
    ap.add_argument("--runner-root", type=Path,
                    default=Path(os.environ.get("RUNNER_ROOT", str(DEFAULT_RUNNER_ROOT))),
                    help="dhscanner.runner working copy that owns compose/ (default: ../..)")
    ap.add_argument("--revert-on-reject", action="store_true",
                    help="on a gate rejection restore the snapshot and rebuild parsers "
                         "( for unattended runs ; default leaves the edits for post-mortem )")
    ap.add_argument("--dry-run", action="store_true",
                    help="ask OpenAI but do not apply / rebuild / regate")
    ap.add_argument("--post_mortem_show_native_ast_of", type=Path, default=None, metavar="PATH",
                    help="print the native AST of PATH via frontphp and exit")
    return ap.parse_args(argv)


def maybe_load_dotenv(runner_root: Path) -> None:
    """Load OPENAI_API_KEY from the runner-root `.env` ( else a local one ).
    `override=True` : the file wins over a stale shell export."""
    try:
        from dotenv import load_dotenv  # type: ignore[import-untyped]
    except ImportError:
        return
    for candidate in (runner_root / ".env", HERE / ".env"):
        if candidate.is_file():
            load_dotenv(candidate, override=True)
            return


def ensure_openai_key() -> None:
    if not os.environ.get("OPENAI_API_KEY"):
        raise SystemExit(
            "OPENAI_API_KEY not set. Export it or place it in the runner-root .env"
        )


def ensure_runner_root(runner_root: Path) -> None:
    missing = [rel for rel in RUNNER_COMPOSE_FILES if not (runner_root / rel).is_file()]
    if missing:
        raise SystemExit(
            f"runner root {runner_root} is missing compose files:\n"
            + "\n".join(f"  {rel}" for rel in missing)
            + "\n\npass --runner-root <path-to-dhscanner.runner> or set RUNNER_ROOT."
        )


def read_text_safe(p: Path) -> str:
    return p.read_text(encoding="utf-8") if p.is_file() else ""


def post_mortem_show_native_ast(path: Path, frontphp_url: str, timeout: float) -> int:
    abs_path = path.resolve()
    if not abs_path.is_file():
        print(f"file not found: {abs_path}", file=sys.stderr)
        return 1
    try:
        wait_for_healthy(frontphp_url, timeout=60)
    except SystemExit as exc:
        print(str(exc), file=sys.stderr)
        return 1
    native, err = frontphp_native_ast(requests.Session(), frontphp_url, abs_path, timeout)
    if native is None:
        print(f"frontphp failed: {err}", file=sys.stderr)
        return 1
    print(f"native AST length: {len(native)} chars", file=sys.stderr)
    print(native)
    return 0


def load_or_build_baseline(args: argparse.Namespace, corpus: list[Path]) -> dict[str, dict[str, Any]]:
    cached = load_baseline_or_none() if not args.rebuild_baseline else None
    if cached and baseline_is_fresh(cached, args.corpus):
        corpus_rels = {str(p.relative_to(args.corpus)).replace("\\", "/") for p in corpus}
        cached_files: dict[str, dict[str, Any]] = cached["files"]
        files_map = {rel: info for rel, info in cached_files.items() if rel in corpus_rels}
        missing = corpus_rels - set(files_map)
        if not missing:
            print("baseline: cached")
            return files_map
        print(f"baseline: cache misses {len(missing)} corpus file(s), rebuilding...")
    else:
        print("baseline: rebuilding...")
    files_map = build_baseline(
        args.corpus, corpus, args.frontphp_url, args.parsers_url, args.per_file_timeout
    )
    save_baseline(args.corpus, files_map)
    return files_map


def main(argv: list[str] | None = None) -> int:
    args = parse_args(argv)
    maybe_load_dotenv(args.runner_root)

    if args.post_mortem_show_native_ast_of is not None:
        return post_mortem_show_native_ast(
            args.post_mortem_show_native_ast_of, args.frontphp_url, args.per_file_timeout
        )

    if not args.baseline_only:
        ensure_openai_key()
    ensure_runner_root(args.runner_root)

    rng = random.Random(args.seed)

    corpus = discover_corpus(args.corpus)
    if not corpus:
        raise SystemExit(f"no .php files under {args.corpus}")
    print(f"corpus: {len(corpus)} files under {args.corpus}")

    print("checking frontphp and parsers health...")
    wait_for_healthy(args.frontphp_url, timeout=60)
    wait_for_healthy(args.parsers_url, timeout=60)

    files_map = load_or_build_baseline(args, corpus)
    print_summary(files_map)
    if args.baseline_only:
        return 0

    pick_strategy = "random" if args.reshuffle else args.pick
    attempts = load_attempts()
    chosen = pick_failure(files_map, pick_strategy, rng, args.target_node, attempts, args.focus)
    if chosen is None:
        scope = f" on node {args.target_node}" if args.target_node else ""
        print(f"no actionable failures{scope} in baseline -- nothing to do.")
        return 0

    chosen_abs = args.corpus / chosen
    chosen_info = files_map[chosen]
    col = chosen_info.get("col_start")
    line = chosen_info.get("line_start")
    node = chosen_info.get("node")

    print(f"chosen failed file: {chosen}")
    if not args.dry_run:
        attempts[chosen] = attempts.get(chosen, 0) + 1
        save_attempts(attempts)
    print(f"location of failure: line={line} col={col} node={node}")

    native, ferr = frontphp_native_ast(
        requests.Session(), args.frontphp_url, chosen_abs, args.per_file_timeout
    )
    if native is None:
        print(f"could not re-fetch native AST for chosen file: {ferr}")
        return 1
    window = context_window(native, line, col, args.context_radius)
    print("window before/after the failed location (native ast):")
    print(window)

    user_prompt = build_user_prompt(
        chosen,
        line or 1,
        col or 1,
        node,
        window,
        len(native),
        read_text_safe(SRC_DIR / "PhpParser.y"),
        read_text_safe(SRC_DIR / "PhpLexer.x"),
    )

    print(f"asking {args.model} for a grammar patch...")
    try:
        patch = call_openai(args.model, SYSTEM_PROMPT, user_prompt, args.openai_timeout)
    except Exception as exc:  # noqa: BLE001
        print(f"openai call failed: {exc}")
        return 1

    rationale = patch.get("rationale", "")
    edits = patch.get("edits", []) or []
    base_log = {
        "chosen": chosen,
        "location": {"line": line, "col": col, "node": node},
        "rationale": rationale,
        "edits": edits,
    }

    print(f"found parser adjustment: {rationale}")
    if not edits:
        print("(model returned no edits; aborting)")
        log_iteration({**base_log, "verdict": "no_edits"})
        return 1

    if args.dry_run:
        print("dry-run: would apply", len(edits), "edit(s); skipping rebuild.")
        for e in edits:
            print(f"--- {e['file']}\n-{e['old_string']}\n+{e['new_string']}")
        log_iteration({**base_log, "verdict": "dry_run"})
        return 0

    snap = snapshot_editables()
    SNAPSHOT_DIR.mkdir(parents=True, exist_ok=True)
    for rel, content in snap.items():
        (SNAPSHOT_DIR / rel.replace("/", "__")).write_bytes(content)

    ok, reason = apply_edits(edits)
    if not ok:
        restore_snapshot(snap)
        print(f"could not apply edits: {reason}")
        log_iteration({**base_log, "verdict": f"apply_failed: {reason}"})
        return 1

    print("stopping container ......")
    try:
        docker_stop_parsers(args.runner_root)
    except SystemExit as exc:
        restore_snapshot(snap)
        print(str(exc))
        return 1

    print("rebuilding ......")
    try:
        docker_rebuild_parsers(args.runner_root)
        wait_for_healthy(args.parsers_url, timeout=HEALTHCHECK_TIMEOUT_S)
    except SystemExit as exc:
        restore_snapshot(snap)
        print(str(exc))
        log_iteration({**base_log, "verdict": "build_failed", "build_log": str(exc)[-4000:]})
        # bring the previous grammar back up so the next iteration starts clean
        print("restoring previous grammar container ......")
        docker_rebuild_parsers(args.runner_root)
        return 1

    print("retrying .....")
    new_files_map = build_baseline(
        args.corpus, corpus, args.frontphp_url, args.parsers_url, args.per_file_timeout
    )

    verdict = strict_progress(files_map, new_files_map)
    log_iteration(
        {
            **base_log,
            "verdict": "accepted" if verdict.accepted else f"rejected: {verdict.reason}",
            "strict_improvements": verdict.strict_improvements,
        }
    )

    if not verdict.accepted and args.revert_on_reject:
        print(f"REJECTED: {verdict.reason}")
        print("reverting the grammar and rebuilding parsers ......")
        restore_snapshot(snap)
        docker_stop_parsers(args.runner_root)
        docker_rebuild_parsers(args.runner_root)
        wait_for_healthy(args.parsers_url, timeout=HEALTHCHECK_TIMEOUT_S)
        return 1

    if not verdict.accepted:
        if verdict.regressing_file is not None:
            regressing_abs = (args.corpus / verdict.regressing_file).resolve()
            print(f"regression failed on: {regressing_abs}")
            if verdict.regressing_detail:
                print(f"reason: {verdict.regressing_detail}")
            print()
            print("inspect its native AST with:")
            print(f'    python "{HERE / "php_agent_loop.py"}" '
                  f'--post_mortem_show_native_ast_of "{regressing_abs}"')
        else:
            print(f"REJECTED: {verdict.reason}")
        print()
        print("(grammar edits left in place; parsers container is running the rejected grammar.")
        print(" to manually revert: restore src/PhpParser.y + src/PhpLexer.x from")
        print(" .dev/php-snapshot/, then re-run the compose build + up chain for `parsers`.)")
        return 1

    print(f"ACCEPTED: {verdict.reason}")
    for rel, before, after in verdict.strict_improvements[:10]:
        print(f"  {rel}: {before} -> {after}")
    if len(verdict.strict_improvements) > 10:
        print(f"  ... and {len(verdict.strict_improvements) - 10} more")

    save_baseline(args.corpus, new_files_map)
    save_attempts({})
    print_summary(new_files_map)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
