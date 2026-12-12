Feature: Top-level for statements lower into rules
  A top-level `for` takes upstream's atom header and a statement body, and
  lowers by `convertStatement`. Rendered rules use s-expressions.

  @SF-D5 @SF-D7
  Scenario: A for statement over an atom becomes one rule
    Given the program "for (A(a)) B(a)"
    When the program is parsed
    Then the semantic rules are
      | rule                     |
      | (call B a) :- (call A a) |

  @SF-D6 @SF-D7
  Scenario: A binder, guard, and if-else statement lower into two rules
    Given the program "for (r in A(a) if a > 0) if (ok(r)) B(a) else C(a)"
    When the program is parsed
    Then the semantic rules are
      | rule                                                        |
      | (call B a) :- r in (call A a), (> a 0), (call ok r)           |
      | (call C a) :- r in (call A a), (> a 0), not ((call ok r))     |

  @SF-D6 @SF-D7
  Scenario: A statement block lowers each statement in order and skip yields nothing
    Given the program "for (A(a)) { B(a); skip; C(a) }"
    When the program is parsed
    Then the semantic rules are
      | rule                     |
      | (call B a) :- (call A a) |
      | (call C a) :- (call A a) |

  @SF-D7
  Scenario: A match statement filters each arm
    Given the program "for (A(a)) match (a) { 0 -> B(a), _ -> C(a) }"
    When the program is parsed
    Then the semantic rules are
      | rule                                                             |
      | (call B a) :- (call A a), (match a (arm 0 true) (arm _ false))     |
      | (call C a) :- (call A a), (match a (arm 0 false) (arm _ true))     |

  @SF-D7
  Scenario: An assignment statement binds a pattern
    Given the program "for (A(a)) var b = f(a) in B(b)"
    When the program is parsed
    Then the semantic rules are
      | rule                                  |
      | (call B b) :- (call A a), var b = (call f a) |

  @SF-D6
  Scenario: A declaration after a statement parses normally
    Given the program "for (A(a)) B(a) R(x) :- A(x)."
    When the program is parsed
    Then there are no diagnostics
    And the program has 1 rule and 1 semantic rule

  @SF-D5 @SF-D6
  Scenario Outline: Malformed statements are rejected once
    Given the program "<program>"
    When the program is parsed
    Then parsing fails with exactly one diagnostic "<message>"

    Examples:
      | program                            | message                                                          |
      | for (A(a)) B(a).                   | a top-level `for` statement takes no terminating `.`              |
      | for ((k, v) in Pairs(k, v)) Out(k) | a top-level `for` binds a single lower-case variable before `in`  |
      | for (a + b) Out(x)                 | a top-level `for` iterates a relation atom: write `for (R(…))` or `for (v in R(…))` |
      | for (A(a)) if a > 0 B(a)           | an `if` statement condition is parenthesized: `if (cond) …`       |
      | for (A(a)) { B(a); }               | statements in a block are separated by `;` with no trailing `;`   |

  @SF-D5
  Scenario: The published guide examples parse as documented
    Given the users' guide is loaded
    Then every ddlog example in the guide parses
