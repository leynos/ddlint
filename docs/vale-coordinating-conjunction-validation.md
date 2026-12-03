# Coordinating-conjunction rule validation

The `concordat.CommaBeforeCoordConj` rule was exercised with Vale 3.29.0
against 24 labelled examples of technical prose. The expected column covers the
rule's stated scope of `nor`, `but`, `yet`, and `so`. The examples include
punctuation controls and the intentionally excluded `and` and `or`.

## Results

The rule found eight of the twelve intended warnings and raised two warnings
among twelve controls. On this corpus, precision was 80%, recall was 67%, and
the false-positive rate was 17%. The figures describe this corpus.

<!-- markdownlint-disable MD013 -->

| Case | Text                                                                                        | Expected warning | Observed warning |
| ---- | ------------------------------------------------------------------------------------------- | ---------------- | ---------------- |
| 1    | The parser records errors but it continues scanning.                                        | Yes              | Yes              |
| 2    | The build finished yet jobs remain queued.                                                  | Yes              | Yes              |
| 3    | The client disconnected so the servers are restarting.                                      | Yes              | Yes              |
| 4    | The scanner does not consume comments nor does it discard whitespace.                       | Yes              | No               |
| 5    | The server keeps its socket open but it is being restarted.                                 | Yes              | Yes              |
| 6    | The worker reports a timeout yet the watchdog continues polling.                            | Yes              | Yes              |
| 7    | The parser emits traces but they fall back to standard error.                               | Yes              | No               |
| 8    | The database closed its connections so recovery begins immediately.                         | Yes              | No               |
| 9    | The cache preserves the manifest yet retaining an index is optional.                        | Yes              | Yes              |
| 10   | The rule skips this branch but to skip the next would hide an error.                        | Yes              | Yes              |
| 11   | The job did not find useful errors nor are any recoverable.                                 | Yes              | No               |
| 12   | The scanner reports an error but after reading the complete header the clients can recover. | Yes              | Yes              |
| 13   | The scanner reports an error, but it continues scanning.                                    | No               | No               |
| 14   | The compiler reports an error; yet the test can inspect the AST.                            | No               | No               |
| 15   | The worker can parse but cannot validate the expression.                                    | No               | No               |
| 16   | The runner stores the spans but not the token text.                                         | No               | No               |
| 17   | The scanner checks indentation but without changing tokens.                                 | No               | No               |
| 18   | The client restarts so that the socket remains reachable.                                   | No               | No               |
| 19   | Only process raw files but not those that are already open.                                 | No               | Yes              |
| 20   | The parser scans only the header but leaves enough tokens for the validator.                | No               | No               |
| 21   | Neither dropping tokens nor breaking conventions is acceptable.                             | No               | Yes              |
| 22   | The guide recommends neither caching the spans nor specifying a new format.                 | No               | No               |
| 23   | The parser records errors and it continues scanning.                                        | No               | No               |
| 24   | The client retries or it aborts the operation.                                              | No               | No               |

<!-- markdownlint-enable MD013 -->

Cases 4 and 11 use subject–verb inversion after `nor`. The regex expects the
subject before the finite verb. Cases 7 and 8 use finite verbs outside the
rule's verb list. Cases 10 and 12 show where the bridge and modifier windows
allow an intended match. Case 19 shows the same windows matching a dependent
clause. In case 21 the match crosses from the second gerund phrase into the
main clause.

The sample covers the reported failure modes and leaves the current regex in
place. Changes to the verb list or word limits should preserve the punctuation
and shared-subject controls and be checked against a larger set of labelled
examples before changing the rule's default behaviour.

## Reproduce

Save the text column in order as Markdown, with one blank line between
sentences. Run the following from the repository root. The reported line number
is twice the case number minus one.

```sh
vale --no-global --config=.vale.ini --no-exit --output=JSON \
  --filter='.Name == "concordat.CommaBeforeCoordConj"' --ext=.md < samples.md
```
