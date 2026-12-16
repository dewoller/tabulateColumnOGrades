# tabulateColumnOGrades

A small Shiny app (2019) that turns a pasted column of marks into a grade
distribution, for checking a subject's results before they are submitted.

## Input

- Max Mark: what the marks are out of (default 100).
- Raw Marks: one column of marks pasted from a spreadsheet, separated by
  whitespace or new lines. Each entry must be a number, `NS` (did not sit) or
  `W` (withdrawn). Anything else is rejected with a message.

No student names or IDs are needed or used.

## Output

One table with the count and the percentage of entries in each grade. Marks are
converted to a percentage of Max Mark and graded on the La Trobe scale:
A 80 and above, B 70-79, C 60-69, D 50-59, N below 50. NS and W are counted as
their own columns.

## Running it

In R, with the shiny and tidyverse packages installed:

    shiny::runApp("path/to/tabulateColumnOGrades")

`ui.R` and `server.R` are the app. `testing.R` is the scratch script the
grading logic was worked out in.

## Status

Unmaintained, archived 2026-12.
