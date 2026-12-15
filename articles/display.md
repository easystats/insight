# Formatting, printing and exporting tables

## The difference between a dataframe and its render

Most of objects encountered throughout the {easystats} packages are
“tables”, i.e., a 2D matrix with columns and rows. In R, these objects
are often, at their core, *data frames*. Let’s create one to use as an
example:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`insight`](https://easystats.github.io/insight/)`)`\
\
`df`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  Variable ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``3``, ``5``, ``3``, ``1``)``,`\
`  Group ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"A"``, ``"A"``, ``"A"``, ``"B"``, ``"B"``)``,`\
`  CI ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.95``, ``0.95``, ``0.95``, ``0.95``, ``0.95``)``,`\
`  CI_low ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``3.35``, ``2.425``, ``6.213``, ``12.1``, ``1.23``)``,`\
`  CI_high ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``4.23``, ``5.31``, ``7.123``, ``13.5``, ``3.61``)``,`\
`  p ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.001``, ``0.0456``, ``0.45``, ``0.0042``, ``0.34``)`\
`)`\
\
`df`\
`#>   Variable Group   CI CI_low CI_high      p`\
`#> 1        1     A 0.95  3.350   4.230 0.0010`\
`#> 2        3     A 0.95  2.425   5.310 0.0456`\
`#> 3        5     A 0.95  6.213   7.123 0.4500`\
`#> 4        3     B 0.95 12.100  13.500 0.0042`\
`#> 5        1     B 0.95  1.230   3.610 0.3400`

When I display in in the console (calling an object - e.g. `df` - is
actually equivalent to calling `print(df)`), the output looks alright,
but it could be improved. Some packages, such as {knitr}, have functions
to create a nicer output. For instance, in markdown, so that it can be
nicely rendered in markdown documents when copied:

\
`knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(``df``, format ``=`` ``"markdown"``)`

    | Variable|Group |   CI| CI_low| CI_high|      p|
    |--------:|:-----|----:|------:|-------:|------:|
    |        1|A     | 0.95|  3.350|   4.230| 0.0010|
    |        3|A     | 0.95|  2.425|   5.310| 0.0456|
    |        5|A     | 0.95|  6.213|   7.123| 0.4500|
    |        3|B     | 0.95| 12.100|  13.500| 0.0042|
    |        1|B     | 0.95|  1.230|   3.610| 0.3400|

Or HTML, which again makes it look great in HTML files (such as this
webpage you’re reading):

\
`knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(``df``, format ``=`` ``"html"``)`

| Variable | Group |   CI | CI_low | CI_high |      p |
|---------:|:------|-----:|-------:|--------:|-------:|
|        1 | A     | 0.95 |  3.350 |   4.230 | 0.0010 |
|        3 | A     | 0.95 |  2.425 |   5.310 | 0.0456 |
|        5 | A     | 0.95 |  6.213 |   7.123 | 0.4500 |
|        3 | B     | 0.95 | 12.100 |  13.500 | 0.0042 |
|        1 | B     | 0.95 |  1.230 |   3.610 | 0.3400 |

## The *insight* workflow

The {insight} package also contains function to improve the “printing”,
or rendering, of tables. Its design dissociates two separate and
independent steps: *formatting* and *exporting*.

### Formatting

The purpose of formatting is to improve a given table, while still
keeping it as a regular R data frame, so that it can be for instance
further modified by the user.

\
[`format_table`](https://easystats.github.io/insight/reference/format_table.md)`(``df``)`\
`#>   Variable Group         95% CI     p`\
`#> 1        1     A [ 3.35,  4.23] 0.001`\
`#> 2        3     A [ 2.42,  5.31] 0.046`\
`#> 3        5     A [ 6.21,  7.12] 0.450`\
`#> 4        3     B [12.10, 13.50] 0.004`\
`#> 5        1     B [ 1.23,  3.61] 0.340`

As you can see,
[`format_table()`](https://easystats.github.io/insight/reference/format_table.md)
modifies columns, turning number into characters (so that it has the
same amount of digits), and detecting confidence intervals. This is
usually combined with column-specific formatting functions, like
[`format_p()`](https://easystats.github.io/insight/reference/format_p.md):

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`datawizard`](https://easystats.github.io/datawizard/)`)`` ``# for data_modify()`\
`df`` ``|>`\
`  `[`data_modify`](https://easystats.github.io/datawizard/reference/data_modify.html)`(``p ``=`` `[`format_p`](https://easystats.github.io/insight/reference/format_p.md)`(``p``, stars ``=`` ``TRUE``)``)`` ``|>`\
`  `[`format_table`](https://easystats.github.io/insight/reference/format_table.md)`(``)`\
`#>   Variable Group         95% CI           p`\
`#> 1        1     A [ 3.35,  4.23] p = 0.001**`\
`#> 2        3     A [ 2.42,  5.31] p = 0.046* `\
`#> 3        5     A [ 6.21,  7.12] p = 0.450  `\
`#> 4        3     B [12.10, 13.50] p = 0.004**`\
`#> 5        1     B [ 1.23,  3.61] p = 0.340`

## Using unicode symbols as effect size names

With `use_symbols = TRUE`, it is possible to render certain effect size
names as symbols, if these are used as column names. Note that this only
works on OS X or Linux, or on Windows from R 4.2 or higher.

\
`x`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  phi_adjusted ``=`` ``0.3``,`\
`  Glass_delta ``=`` ``0.4``,`\
`  Epsilon2 ``=`` ``0.7``,`\
`  R2 ``=`` ``0.4`\
`)`\
\
`# standard output`\
[`format_table`](https://easystats.github.io/insight/reference/format_table.md)`(``x``)`\
\
`# column names of effect sizes as symbols`\
[`format_table`](https://easystats.github.io/insight/reference/format_table.md)`(``x``, use_symbols ``=`` ``TRUE``)`

In combination with
[`export_table()`](https://easystats.github.io/insight/reference/export_table.md)
(see next section), this will give you nicely formatted tables.

\
[`export_table`](https://easystats.github.io/insight/reference/export_table.md)`(`[`format_table`](https://easystats.github.io/insight/reference/format_table.md)`(``x``, use_symbols ``=`` ``TRUE``)``)`

### Exporting

The next step is *exporting*, which takes a data frame and renders it in
a given format, so that it looks good in the console, or in markdown,
HTML or latex.

\
[`export_table`](https://easystats.github.io/insight/reference/export_table.md)`(``df``)`\
`#> Variable | Group |   CI | CI_low | CI_high |        p`\
`#> -----------------------------------------------------`\
`#>        1 |     A | 0.95 |   3.35 |    4.23 | 1.00e-03`\
`#>        3 |     A | 0.95 |   2.42 |    5.31 |     0.05`\
`#>        5 |     A | 0.95 |   6.21 |    7.12 |     0.45`\
`#>        3 |     B | 0.95 |  12.10 |   13.50 | 4.20e-03`\
`#>        1 |     B | 0.95 |   1.23 |    3.61 |     0.34`

For markdown or HTML, simply change the `format` argument to markdown
(“md”)…

\
[`export_table`](https://easystats.github.io/insight/reference/export_table.md)`(``df``, format ``=`` ``"md"``)`

| Variable | Group | CI   | CI_low | CI_high | p        |
|---------:|------:|:-----|-------:|--------:|:---------|
|        1 |     A | 0.95 |   3.35 |    4.23 | 1.00e-03 |
|        3 |     A | 0.95 |   2.42 |    5.31 | 0.05     |
|        5 |     A | 0.95 |   6.21 |    7.12 | 0.45     |
|        3 |     B | 0.95 |  12.10 |   13.50 | 4.20e-03 |
|        1 |     B | 0.95 |   1.23 |    3.61 | 0.34     |

…or HTML format.

\
[`export_table`](https://easystats.github.io/insight/reference/export_table.md)`(``df``, format ``=`` ``"html"``)`

| Variable | CI   | CI_low | CI_high | p        |
|----------|------|--------|---------|----------|
| A        |      |        |         |          |
| 1        | 0.95 | 3.35   | 4.23    | 1.00e-03 |
| 3        | 0.95 | 2.42   | 5.31    | 0.05     |
| 5        | 0.95 | 6.21   | 7.12    | 0.45     |
| B        |      |        |         |          |
| 3        | 0.95 | 12.10  | 13.50   | 4.20e-03 |
| 1        | 0.95 | 1.23   | 3.61    | 0.34     |

This can be combined with
[`format_table()`](https://easystats.github.io/insight/reference/format_table.md).

\
`df`` ``|>`\
`  `[`format_table`](https://easystats.github.io/insight/reference/format_table.md)`(``ci_brackets ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"("``, ``")"``)``)`` ``|>`\
`  `[`export_table`](https://easystats.github.io/insight/reference/export_table.md)`(``format ``=`` ``"html"``)`

| Variable | 95% CI         | p     |
|----------|----------------|-------|
| A        |                |       |
| 1        | ( 3.35, 4.23)  | 0.001 |
| 3        | ( 2.42, 5.31)  | 0.046 |
| 5        | ( 6.21, 7.12)  | 0.450 |
| B        |                |       |
| 3        | (12.10, 13.50) | 0.004 |
| 1        | ( 1.23, 3.61)  | 0.340 |

## Displaying tables with `display()`

While
[`export_table()`](https://easystats.github.io/insight/reference/export_table.md)
gives you fine-grained control, the
[`display()`](https://easystats.github.io/insight/reference/display.md)
function serves as a high-level wrapper. It is designed to take an
object and “display” it in a user-friendly format. Most of the functions
in [easystats](https://easystats.github.io/easystats/) that produce
table-like outputs usually also have a
[`display()`](https://easystats.github.io/insight/reference/display.md)
method, which is a convenient way to visualize the results in different
formats, which integrates nicely in markdown or quarto documents.

Let’s see how it works with our example data frame:

\
`# By default, display() creates a markdown table`\
[`display`](https://easystats.github.io/insight/reference/display.md)`(``df``)`

| Variable | Group | CI   | CI_low | CI_high | p        |
|---------:|------:|:-----|-------:|--------:|:---------|
|        1 |     A | 0.95 |   3.35 |    4.23 | 1.00e-03 |
|        3 |     A | 0.95 |   2.42 |    5.31 | 0.05     |
|        5 |     A | 0.95 |   6.21 |    7.12 | 0.45     |
|        3 |     B | 0.95 |  12.10 |   13.50 | 4.20e-03 |
|        1 |     B | 0.95 |   1.23 |    3.61 | 0.34     |

You can specify the output format using the `format` argument. For
instance, to create a rich HTML table (powered by the {gt} package), you
can use `format = "html"`:

\
[`display`](https://easystats.github.io/insight/reference/display.md)`(``df``, format ``=`` ``"html"``)`

| Variable | CI   | CI_low | CI_high | p        |
|----------|------|--------|---------|----------|
| A        |      |        |         |          |
| 1        | 0.95 | 3.35   | 4.23    | 1.00e-03 |
| 3        | 0.95 | 2.42   | 5.31    | 0.05     |
| 5        | 0.95 | 6.21   | 7.12    | 0.45     |
| B        |      |        |         |          |
| 3        | 0.95 | 12.10  | 13.50   | 4.20e-03 |
| 1        | 0.95 | 1.23   | 3.61    | 0.34     |

A special option is `format = "tt"`, which creates a table using the
{tinytable} package. This is a very flexible format, as the table can be
rendered to HTML, LaTeX, or other formats depending on the context.

\
[`display`](https://easystats.github.io/insight/reference/display.md)`(``df``, format ``=`` ``"tt"``)`

| Variable | Group | CI   | CI_low | CI_high | p        |
|----------|-------|------|--------|---------|----------|
| 1        | A     | 0.95 | 3.35   | 4.23    | 1.00e-03 |
| 3        | A     | 0.95 | 2.42   | 5.31    | 0.05     |
| 5        | A     | 0.95 | 6.21   | 7.12    | 0.45     |
| 3        | B     | 0.95 | 12.10  | 13.50   | 4.20e-03 |
| 1        | B     | 0.95 | 1.23   | 3.61    | 0.34     |

Since all arguments are passed to
[`export_table()`](https://easystats.github.io/insight/reference/export_table.md),
you can also use additional arguments like the `by` argument for
grouping.

\
[`display`](https://easystats.github.io/insight/reference/display.md)`(``df``, format ``=`` ``"tt"``, by ``=`` ``"Group"``)`

| Variable | CI   | CI_low | CI_high | p        |
|----------|------|--------|---------|----------|
| A        | A    | A      | A       | A        |
| 1        | 0.95 | 3.35   | 4.23    | 1.00e-03 |
| 3        | 0.95 | 2.42   | 5.31    | 0.05     |
| 5        | 0.95 | 6.21   | 7.12    | 0.45     |
| B        | B    | B      | B       | B        |
| 3        | 0.95 | 12.10  | 13.50   | 4.20e-03 |
| 1        | 0.95 | 1.23   | 3.61    | 0.34     |

## APA-style tables

APA style tables have horizontal rules above and below the column
headers and below the last row. They have no vertical rules and no
colors.
[`export_table()`](https://easystats.github.io/insight/reference/export_table.md)
has no `style = "apa"` argument. The `format = "tt"` output is a
{tinytable} object, so you can add the rules with
[`tinytable::style_tt()`](https://vincentarelbundock.github.io/tinytable/man/style_tt.html).
The same table renders to HTML, LaTeX, Word, and other formats.

\
`tab`` ``<-`` ``df`` ``|>`\
`  `[`format_table`](https://easystats.github.io/insight/reference/format_table.md)`(``ci_brackets ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"["``, ``"]"``)``)`` ``|>`\
`  `[`export_table`](https://easystats.github.io/insight/reference/export_table.md)`(`\
`    format ``=`` ``"tt"``,`\
`    caption ``=`` ``"Table 1"``,`\
`    footer ``=`` ``"Note. CI = confidence interval."`\
`  ``)`\
\
`tab`` ``|>`\
`  ``tinytable``::`[`style_tt`](https://vincentarelbundock.github.io/tinytable/man/style_tt.html)`(``i ``=`` ``0``, line ``=`` ``"tb"``, line_width ``=`` ``0.1``)`` ``|>`\
`  ``tinytable``::`[`style_tt`](https://vincentarelbundock.github.io/tinytable/man/style_tt.html)`(``i ``=`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``df``)``, line ``=`` ``"b"``, line_width ``=`` ``0.1``)`

| Variable                        | Group | 95% CI           | p     |
|---------------------------------|-------|------------------|-------|
| 1                               | A     | \[ 3.35, 4.23\]  | 0.001 |
| 3                               | A     | \[ 2.42, 5.31\]  | 0.046 |
| 5                               | A     | \[ 6.21, 7.12\]  | 0.450 |
| 3                               | B     | \[12.10, 13.50\] | 0.004 |
| 1                               | B     | \[ 1.23, 3.61\]  | 0.340 |
| Note. CI = confidence interval. |       |                  |       |

Table 1 {#tinytable_qiduvvrbm0usxq9uvijh .table .tinytable
style="width: auto; margin-left: auto; margin-right: auto;"
quarto-disable-processing="true"}

The italic title line of APA tables and the table number are not
generated. For complete APA formatting, see the [{tinytable}
documentation](https://vincentarelbundock.github.io/tinytable/) for
themes and styling.
