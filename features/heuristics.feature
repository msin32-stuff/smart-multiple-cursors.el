Feature: Deciding what to do with unknown commands
  In order to not be asked about every new command
  As an Emacs user with multiple-cursors
  I want it to work out which commands are per-cursor

  Background:
    Given the heuristic uses its default settings
    And I reset the run counter

  Scenario: A command that edits at point runs for all cursors
    Given C-! runs the command "heur-stamp"
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "C-!"
    Then I should see "This !text contains the word !text twice"
    And the command should have run 2 times

  Scenario: The same through M-x
    Given C-! runs the command "heur-stamp"
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "M-x heur-stamp"
    Then I should see "This !text contains the word !text twice"

  Scenario: A command that opens a window runs once
    Given C-! runs the command "heur-peek"
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "C-!"
    Then the command should have run 1 time
    And I should have 2 cursors

  Scenario: A command that writes to another buffer runs once, every time
    Given C-! runs the command "heur-log"
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "C-!"
    And I press "C-!"
    Then the command should have run 2 times

  Scenario: Rewriting a small buffer runs once
    Given C-! runs the command "heur-flip"
    And I have cursors at "x" on separate lines "x1 x2 x3"
    When I press "C-!"
    Then the command should have run 1 time
    And the lines should read "x3 x2 x1"

  Scenario: Rewriting a small buffer runs once with only one other cursor
    Given C-! runs the command "heur-flip"
    And I have cursors at "x" on separate lines "x1 y2 x3"
    When I press "C-!"
    Then the command should have run 1 time
    And the lines should read "x3 y2 x1"

  Scenario: An unsure command runs once, and can then be applied to all
    Given C-! runs the command "heur-hm"
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "C-!"
    Then the command should have run 1 time
    When I press "M-x mc/run-last-command-for-all"
    Then the command should have run 2 times
    When I press "C-!"
    Then the command should have run 4 times

  Scenario: Unsure commands can be set to run for all
    Given C-! runs the command "heur-hm"
    And weak heuristic scores run for all cursors
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "C-!"
    Then the command should have run 2 times

  Scenario: Demoting a command to run once
    Given C-! runs the command "heur-stamp"
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "C-!"
    And I press "M-x mc/remember-last-command-as-once"
    And I press "C-!"
    Then the command should have run 3 times

  Scenario: The run-once list beats the heuristic
    Given C-! runs the command "heur-stamp"
    And "heur-stamp" is listed to run once
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "C-!"
    Then I should see "This !text contains the word text twice"

  Scenario: mc/always-run-once beats the heuristic
    Given C-! runs the command "heur-stamp"
    And multiple-cursors always runs unknown commands once
    And I have cursors at "text" in "This text contains the word text twice"
    When I press "C-!"
    Then I should see "This !text contains the word text twice"

  Scenario: Quitting partway keeps every cursor
    Given C-! runs the command "heur-stamp-or-quit"
    And I have cursors at "x" in "x1 x2 x3"
    When I press "C-!"
    Then I should see "!x1 x2 x3"
    And I should have 3 cursors
    When I type "a"
    Then I should see "!ax1 ax2 ax3"

  Scenario: mc/mark-pop returns when the mark ring has nothing new
    Given I insert "some text"
    And the mark ring holds nothing new
    When I press "M-x mc/mark-pop"
    Then I should see "some text"
