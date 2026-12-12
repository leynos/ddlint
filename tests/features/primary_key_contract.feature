Feature: Primary-key clauses follow upstream DDlog

  Scenario: A capitalized binder is rejected at the binder
    Given the DDlog source "input relation R(x: u32) primary key (Foo) Foo.x"
    When the relations are listed
    Then the relation names are ""
    And the parse reports only "D-REL-007" at "Foo" after "key"

  Scenario: A second binder is rejected at the group
    Given the DDlog source "input relation R(a: u32) primary key (a, b) a"
    When the relations are listed
    Then the relation names are ""
    And the parse reports only "D-REL-007" at "(" after "key"

  Scenario: A key without an expression is rejected at the group's end
    Given the DDlog source "input relation R(x: u32) primary key (x)"
    When the relations are listed
    Then the relation names are ""
    And the parse reports only "D-REL-007" at ")" after "key"

  Scenario: An expression may start on the next line
    Given the DDlog source "input relation R(x: u32) primary key (x)\n  (x.id)"
    When the relations are listed
    Then the relation names are "R"