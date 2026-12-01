Feature: Sequencing and control-flow tails follow upstream DDlog
  `;` separates items only inside a block, and rule-level `for` forms align
  with upstream. Each scenario lands with the milestone that implements its
  decision.

  @SF-D1
  Scenario: A semicolon sequences items inside a block
    Given the expression source "{ a; b }"
    When the expression is parsed
    Then the s-expression is "(block (stmts a) (value b))"

  @SF-D1
  Scenario Outline: A semicolon outside a block is rejected once
    Given the expression source "<source>"
    When the expression is parsed
    Then parsing fails with exactly one diagnostic "<message>"

    Examples:
      | source      | message                                                               |
      | (a; b)      | `;` separates items only inside a block; wrap the sequence in `{ … }` |
      | f(a; b)     | `;` separates items only inside a block; wrap the sequence in `{ … }` |
      | return x; y | `;` separates items only inside a block; wrap the sequence in `{ … }` |

  @SF-D3
  Scenario: A rule-body for loop is an expression clause
    Given the program "R(x) :- S(x), for (y in ys(x)) { f(y) }."
    When the rule body terms are classified
    Then term 1 is an expression containing a for loop

  @SF-D4
  Scenario: A loop is not an assignment target
    Given the program "R(x) :- S(xs), for (x in xs) y = f(x)."
    When the rule body terms are classified
    Then classification fails with "the left-hand side of `=` must be a pattern; wrap a loop body in `{ … }`"

  @SF-D2
  Scenario: An operator after an if expression applies to the whole if
    Given the expression source "if (c) { a } else { b } ++ x"
    When the expression is parsed
    Then the s-expression is "(++ (if (group c) (block (value a)) (block (value b))) x)"

  @SF-D2 @SF-D14 @SF-D16
  Scenario Outline: Control-flow tails are single terms
    Given the expression source "<source>"
    When the expression is parsed
    Then parsing fails with exactly one diagnostic "<message>"

    Examples:
      | source                   | message                                                                                   |
      | if x > 1 { a }           | an `if` condition and branches are single terms; parenthesize the condition and brace the branches |
      | if (c) f(x) else g(x)    | `else` must directly follow the `if` branch; wrap the branch in `{ … }`                   |
      | for (x in xs) f(x)       | a `for` loop has type `()`; brace the body: `for (x in xs) { f(x) }`                       |
      | for (x in xs if g) { a } | an expression `for` takes no `if` guard; test the condition in the body                    |
