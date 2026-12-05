# 2026-12-05: Format, edit, and run through the public API

Scope: a consumer program drives `parseProgram`, `prettyPrint`, `nodeSpan`,
and `HasLeadingTrivia` on PHP 8.2–8.5. Three journeys: format a commented
program and run it, edit a literal by span and recover from a bad edit, and
format-and-run version-specific programs, including a near-miss accept/reject
comparison with `php -n -l`. Library under test: `0.1.16.0` (commit
`77d944dbff2ae263e974f6dbf74538746ba26300`).

## Setup

- Branch `main`, tracking `origin/main`, at that commit. No local
  modifications before the report. GHC 9.12.1, Cabal 3.16.1.0. No
  `cabal.project.freeze`. The library was built offline from the workspace
  Cabal store: `cabal build all --offline --enable-tests
  --ghc-options="-Wall -Werror"` succeeded.
- PHP oracles: `/opt/homebrew/opt/php@8.2/bin/php` 8.2.33, `@8.3` 8.3.33,
  `@8.4` 8.4.25, `@8.5` 8.5.9. Default `php` is 8.5.9. Lint used `php -n -l`.
  Execution used `php -n -d display_errors=1 -d error_reporting=E_ALL`.
- Consumer: a scratch Cabal package depending on this checkout. Modes:
  `format`, `roundtrip`, `spans`, `replace`, `diag`. `diag` is `parseProgram`.
  The custom-annotation check is two extra executables, `good-ann` and
  `bad-ann`.
- Build outputs stayed in the workspace `dist-newstyle` (library) and
  `dist-newstyle/et-consumer` (consumer). Fleet policy keeps mutable build
  outputs in this workspace, so they were not moved into the scratch
  directory and were not reached through a symlink into another checkout.
  Scripts, fixtures, and transcripts stayed in the scratch directory
  `$TMPDIR/et.18lNqy`.
- Evidence is local only and is not committed.

## Journeys

1. **Format a commented program and run it.** Goal: comments survive
   `prettyPrint`, and the printed file has the same observable PHP result
   as the original. Grounded in the README: pair annotations keep comments;
   `stripAnnotations` drops them; a custom annotation needs its own
   `HasLeadingTrivia` instance.
   - Ordinary path: `comments.php` (line, docblock, and block comments
     around a typed function). Format kept every `ETCOMMENT_*` marker.
     PHP 8.5 stdout, stderr, and exit matched the original (`3750`).
   - Variation: CRLF file and a UTF-8 comment. Span slices of the UTF-8
     file matched the source bytes. Execution matched.
   - Variation: a line comment immediately before `?>`, a comment between
     `clone` and `new`, and HTML `tail`. Execution of the original and the
     printed file matched on 8.2 and 8.5 (`keep-metail` then `7`). The
     close-tag comment was reprinted after the HTML, still inside PHP.
     That is a placement change, not a dropped comment, and it did not
     change the run. Recorded as a usability observation, not a bug.
   - Variation: `good-ann` maps to a pair annotation and prints `// keep`.
     `bad-ann` fails to compile with no `HasLeadingTrivia` instance for
     `Meta`. That is the 0.1.16 contract, not a bug.

2. **Edit by span, then recover from a bad edit.** Goal: replacing the
   source slice of a node changes the program PHP runs, and a parse error
   names the bad token so the user can correct it and retry.
   - Ordinary path: `edit-price.php`. The first expression whose slice is
     `1250` is the assigned literal. Replacing it with `1250 + 50` parsed.
     PHP 8.5 then printed `cost 1300`, `3900`, `other`, and `<p>1300</p>`.
     The match arm was still `1250`, so the arm change to `other` is the
     new price missing that arm, not a stale edit.
   - Variation: a second replace of the remaining `1250` hit the `1250`
     inside `1250 + 50`, not the match arm. Output became `1350` / `4050`.
     That is first-match replacement, not a wrong span.
   - Variation: replacing the first `$price` slice rewrote the assignment
     target. Later `$price` uses warned as undefined. The first `$price`
     expression is the target. Not a library bug.
   - Variation: `echo $price *;`. `parseProgram` and `php -l` both report
     an unexpected `;` on line 3. Inserting `2` at that point parsed and
     printed `2500`.
   - Malformed span file `edit-broken.php` did not produce an out-of-range
     span on the valid price file. Every expression slice in the valid
     fixtures matched the source, including the UTF-8 file.

3. **Format a version-specific program and run it.** Goal: a program the
   supported PHP versions accept still runs the same way after
   `prettyPrint`, and a program none of them accept is rejected.
   - Ordinary path: readonly/DNF, literals and heredoc, an HTML template,
     8.4 hooks and asymmetric visibility, and an 8.5 pipe plus clone-with.
     Each printed file reparsed equal (`AST_MATCH`, `FIXPOINT_MATCH`).
     PHP 8.5 stdout matched, except the backtick deprecation warning,
     whose path and line number changed because the printer inserted a
     line. The program output stayed `hi`.
   - Variation: PHP 8.2 rejects the 8.4 and 8.5 fixtures, and PHP 8.4
     rejects the 8.5 fixture, before and after printing. The printed 8.2
     file still runs on 8.2. A typed class constant in a mixed fixture
     makes 8.2 fail on both the original and the print; only the reported
     line number moved.
   - Variation: `1 |> ;` is rejected. The diagnostic names the `;`.
     Replacing it with `strlen(...)` parsed and printed `5`.
   - Variation: `else if` in alternative syntax is rejected; `elseif` is
     accepted, prints, and runs the same HTML.
   - Variation: 543 small programs compared with `php -n -l` on all four
     versions. 464 agreed. 46 were accepted by the library and by only
     some versions, which is the union contract in
     `docs/testing/php-oracle.md` and #338. The disagreements below were
     minimized and replayed from fresh fixtures.

## Confirmed findings

| Issue | Direction | Program | PHP 8.2–8.5 | Library |
| --- | --- | --- | --- | --- |
| [#426](https://github.com/jonbaldie/php-parser/issues/426) | false reject | `public function __construct(public int $x { get => $this->x; })` | 8.4 and 8.5 accept | unexpected `{` |
| [#427](https://github.com/jonbaldie/php-parser/issues/427) | false reject | `namespace list;` | all accept | unexpected `nam` |
| [#428](https://github.com/jonbaldie/php-parser/issues/428) | false accept | `public readonly int $x = 1;` | readonly property cannot have a default | accepts |
| [#429](https://github.com/jonbaldie/php-parser/issues/429) | false accept | `function f(true\|false $x)` | bool must be used instead | accepts |
| [#430](https://github.com/jonbaldie/php-parser/issues/430) | false accept | `function f(?null $x)` | null cannot be nullable | accepts |
| [#431](https://github.com/jonbaldie/php-parser/issues/431) | false accept | `function f(mixed&A $x)` | mixed cannot be in an intersection | accepts |
| [#432](https://github.com/jonbaldie/php-parser/issues/432) | false accept | `void\|int`, `never\|int`, `(A&B)\|never` | must be standalone | accepts |
| [#433](https://github.com/jonbaldie/php-parser/issues/433) | false accept | `function f(): static` | no class scope | accepts |
| [#434](https://github.com/jonbaldie/php-parser/issues/434) | false accept | `interface I { private int $x { get; } }` | interface property cannot be private or protected | accepts |
| [#435](https://github.com/jonbaldie/php-parser/issues/435) | false accept | `const` clone, eval, include, variable, or call default | invalid constant expression | accepts |
| [#436](https://github.com/jonbaldie/php-parser/issues/436) | false accept | `public const int A = "x";` | no version accepts it | accepts |
| [#437](https://github.com/jonbaldie/php-parser/issues/437) | false accept | child redeclares a final parent constant | cannot override final constant | accepts |
| [#438](https://github.com/jonbaldie/php-parser/issues/438) | false accept | `goto` into a `while` | goto into loop is disallowed | accepts |

Each row was observed in the 543-program sweep and again from a fresh
one-file fixture. User impact: a formatter or linter built on
`parseProgram` either refuses valid 8.4/8.5 code (#426, #427) or lets
through a file `php -l` rejects on every supported version.

#437 and #438 need more than one declaration (a parent constant, or a
label inside a loop). They are not on `outOfContractRules` in
`Test.Oracle.PHP`, which only excludes duplicate imports and a name
redeclared across two top-level declarations. They are filed because
`php -l` rejects them on every supported version and the library accepts
them, not because the oracle suite currently gates that tier.

## Rejected

- `clone($a, with: [])` is rejected by the library and accepted by PHP 8.5
  `php -l`. #309 and the 0.1.11 changelog made the wrong clone-with name a
  parse error on purpose. Not refiled.
- Nested `namespace`, `use`, and `const`, including inside a function or
  block, are #337.
- Pinned known false accepts were not refiled: `static`, `never`, `void`,
  and `?mixed` parameter types; a variadic default; `final private const`;
  a class constant, property, or method declared twice. A promoted
  parameter that redeclares an existing property is the same "property
  declared twice" pin, in a different syntax. Not a new issue.
- `new` in a class constant stays rejected (#328). `callable` on a class
  constant stays rejected (#342).
- Programs only some PHP versions accept (pipe, clone-with, hooks,
  asymmetric visibility, typed constants, `exit(...)`) are the union
  contract, not bugs. `#[Deprecated]` on a parameter is the reverse case:
  8.2 and 8.3 accept it, 8.4 and 8.5 reject the attribute target. The
  library accepts it. That is also the union contract.
- The missing `HasLeadingTrivia` instance on a custom annotation is the
  documented 0.1.16 break.
- Comment movement across `?>`, deprecation line numbers, and 8.2 error
  line numbers after printing did not change program output or the error
  kind.

## Unresolved

None. The accept/reject disagreements that survived replay are the filed
issues. No intermittent failure and no tool failure blocked a replay.

## Blocked and unexplored

- No real-world corpus this pass. The 2026-10-10 and 2026-10-24 reports
  covered Laravel, Symfony, Tempest, and nikic/php-parser. This pass stayed
  on synthetic journeys.
- The 543-program sweep compared `php -l` verdicts, not execution after
  printing. Execution comparison was limited to the journey fixtures.
  String-escape meaning differences remain #266 and #245; this pass did
  not find a new execution mismatch on the fixtures it ran.
- `parseProgramLazy` and `parseExpressionLazy` were not driven. #303
  already covers their full-text materialization.
- Attribute target validation beyond the `Deprecated` union case, and
  inheritance checks other than the final-constant override, were not
  swept.

## Usability

- A successful span edit is one node. The first `1250` and the first
  `$price` are not every occurrence. A rename tool has to walk the spans
  itself. The spans it gets are accurate.
- The diagnostic names the unexpected token and a long expected-token
  list. That was enough to correct both broken fixtures on the first
  retry. It does not explain why a promoted hook or a keyword namespace
  was rejected (#426, #427).
