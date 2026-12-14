# Idea: interactive group comparison matrix

A correlation matrix that shows **where two groups differ**, instead of leaving the reader to
compare two tables cell by cell.

Status: working prototype, written 2026-12-11 while analysing a two-site scale validation.
**Not wired into SEMpathy yet.** The demo uses simulated data; no participant data belongs here.

## Try it

```sh
Rscript example.R      # needs jsonlite; writes example.html
```

## Files

| File | What it is |
|---|---|
| `group_matrix.R` | Computes the numbers and writes the page |
| `widget_template.html` | The whole front end: plain HTML, CSS and JS, no libraries |
| `example.R` | Simulated-data demo |

## What the user sees

- **Difference view** (default): group A minus group B. Cells that differ are shaded (blue = higher
  in A, orange = higher in B, darker = bigger gap). Cells that do not differ are grey.
- **A / B / Full views**: ordinary correlations with stars; differing cells are boxed, so the
  differences stay visible after switching.
- **Detail panel**: click, hover or tab to a cell to see all groups as bars around zero, with n and
  the p-value of the difference. It opens on the largest difference.

## How it works

1. R computes one correlation matrix per group and a matrix of p-values for the differences.
2. That is serialised to JSON and substituted for `__DATA__` in the template.
3. The JS draws the lower triangle and redraws on view change. Nothing talks to a server.

Data contract:

```text
{ labels: [k], groups: [nameA, nameB], alpha: 0.05, test: "Fisher's z test",
  a:    { r: [k][k], p?: [k][k], n?: [k][k] },
  b:    { r: [k][k], p?, n? },
  full?: { r, p?, n? },
  pdiff: [k][k]          // null = not tested
}
```

Difference test (independent groups):

```r
z <- (atanh(r_a) - atanh(r_b)) / sqrt(1 / (n_a - 3) + 1 / (n_b - 3))
p <- 2 * pnorm(-abs(z))
```

## Design choices worth keeping

- Lead with the difference, not with two tables.
- Shade only differences that pass the test, so noise does not draw the eye.
- Colour is never the only signal: the sign is printed and differing cells are bold or boxed.
- Cells are real buttons with `aria-label`s, so it works from the keyboard.
- Pairwise n is computed per cell, so missing data does not distort the test.

## Limits

- Exactly two groups.
- No correction for multiple comparisons (the page says so). Adjust `pdiff` before passing it in
  if you want Holm or FDR.
- Fisher's z assumes independent groups and Pearson correlations.
- The "Full" correlation can fall outside both group values when the groups differ in their means.

## Why it is worth building in

On first use it surfaced two data errors that the pooled tables had hidden: one scale had been
pasted from the wrong rows for one group, and a set of items did not match between the two surveys.
Showing group differences is a data-quality check as much as a result.

## Bringing it into SEMpathy

The natural home is the Scales page, where correlations are already computed
(`get_correlations()` in `R/helpers.R`, called from `R/server_scales.R`). It also fits beside the
measurement invariance results, which already ask the user for a grouping variable.

1. Move `cor_parts()` and `group_matrix_data()` into `R/helpers.R`, with tests.
2. Add a "Compare groups" selector next to the correlation options, limited to two-level variables.
3. Render it:

```r
f <- tempfile(fileext = ".html")
x <- group_matrix_data(rv$df, vars, group = input$compare_group,
                       labels = display_variable_labels(vars, rv$variable_labels))
group_matrix_html(x, f, template = app_sys("app/www/widget_template.html"))
output$group_matrix <- renderUI(tags$iframe(
  srcdoc = paste(readLines(f), collapse = "\n"),
  style = "width:100%; height:700px; border:0;"))
```

(That sketch is untested inside the app. The iframe avoids CSS and id clashes between modules.)

4. Add the HTML file to the export bundle, and the R code to the replication script.

Worth checking while there: `get_correlations()` computes p-values with `n <- nrow(mat)` even when
correlations use pairwise deletion, so p-values are slightly optimistic with missing data. This
prototype uses the n behind each cell.

## Ideas to take further

- More than two groups: dropdowns to pick any pair, or a small-multiples view.
- A toggle for multiple-comparison correction.
- Sort or filter to "largest differences first".
- The same layout for factor loadings or reliabilities across groups, next to invariance testing.
