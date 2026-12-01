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
