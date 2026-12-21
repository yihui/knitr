#' Create tables in LaTeX, HTML, Markdown and reStructuredText
#'
#' A very simple table generator, and it is simple by design. It is not intended
#' to replace any other R packages for making tables. The `kable()`
#' function returns a single table for a single data object, and returns a table
#' that contains multiple tables if the input object is a list of data objects.
#' The `kables()` function is similar to `kable(x)` when `x` is a
#' list of data objects, but `kables()` accepts a list of `kable()`
#' values directly instead of data objects (see examples below).
#'
#' Missing values (`NA`) in the table are displayed as `NA` by
#' default. If you want to display them with other characters, you can set the
#' option `knitr.kable.NA`, e.g. `options(knitr.kable.NA = '')` to
#' hide `NA` values, or use the `na` argument to do this for a single table.
#'
#' You can set the option `knitr.kable.max_rows` to limit the number of
#' rows to show in the table, e.g., `options(knitr.kable.max_rows = 30)`.
#'
#' By default, leading and trailing white spaces in table cells are trimmed. To
#' preserve them (e.g. to align numbers with a monospace font in the Markdown
#' source), set the option `knitr.kable.keep.whitespace` to `TRUE`, e.g.,
#' `options(knitr.kable.keep.whitespace = TRUE)`.
#' @param x For `kable()`, `x` is an R object, which is typically a
#'   matrix or data frame. For `kables()`, a list with each element being a
#'   returned value from `kable()`.
#' @param format A character string. Possible values are `latex`,
#'   `html`, `pipe` (Pandoc's pipe tables), `simple` (Pandoc's
#'   simple tables), `rst`, `jira`, and `org` (Emacs Org-mode).
#'   The value of this argument will be automatically determined if the function
#'   is called within a \pkg{knitr} document. The `format` value can also
#'   be set in the global option `knitr.table.format`. If `format` is
#'   a function, it must return a character string.
#' @param digits Maximum number of digits for numeric columns, passed to
#'   `round()`. This can also be a vector of length `ncol(x)`, to set
#'   the number of digits for individual columns.
#' @param row.names Whether to include row names. By default, row names are
#'   included if `rownames(x)` is neither `NULL` nor identical to
#'   `1:nrow(x)`.
#' @param col.names A character vector of column names to be used in the table.
#' @param align Column alignment: a character vector consisting of `'l'`
#'   (left), `'c'` (center) and/or `'r'` (right). By default or if
#'   `align = NULL`, numeric columns are right-aligned, and other columns
#'   are left-aligned. If `length(align) == 1L`, the string will be
#'   expanded to a vector of individual letters, e.g. `'clc'` becomes
#'   `c('c', 'l', 'c')`, unless the output format is LaTeX.
#' @param caption The table caption. By default, it is retrieved from the chunk
#'   option `tab.cap`.
#' @param label The table reference label. By default, the label is obtained
#'   from \code{knitr::\link{opts_current}$get('label')} (i.e., the current
#'   chunk label). To disable the label, use `label = NA`.
#' @param na The character string to display for missing values (`NA`) in the
#'   table. This is the per-call equivalent of the global option
#'   `knitr.kable.NA`, which it defaults to (so `NA`s are shown as `NA` unless
#'   the option is set), e.g. `na = ''` to hide `NA` values in a single table.
#' @param format.args A list of arguments to be passed to [format()]
#'   to format table values, e.g. `list(big.mark = ',')`.
#' @param escape Whether to escape special characters when producing HTML or
#'   LaTeX tables. When `escape = FALSE`, you have to make sure that
#'   special characters will not trigger syntax errors in LaTeX or HTML.
#' @param ... Other arguments (see Examples and References).
#' @section Arguments for the `latex` format:
#' \describe{
#'   \item{`booktabs`}{(`FALSE`) Whether to use the \pkg{booktabs} package
#'   style, i.e., generate `\toprule`, `\midrule`, and `\bottomrule`
#'   rules (and no vertical lines) instead of `\hline`.}
#'   \item{`longtable`}{(`FALSE`) Whether to use the \pkg{longtable} package to
#'   generate a table that may span multiple pages. This is a shortcut for
#'   `tabular = 'longtable'`.}
#'   \item{`tabular`}{The name of the LaTeX tabular environment, e.g.,
#'   `'tabular'` (the default), `'longtable'`, `'tabularx'`, or
#'   `'xltabular'`.}
#'   \item{`valign`}{The vertical alignment of the table specified in the
#'   optional (or, for `tabularx`/`xltabular`, the mandatory) argument of
#'   the tabular environment, e.g., `'[t]'`. Only applied when a `caption`
#'   is present or `valign` is explicitly provided.}
#'   \item{`position`}{The floating position of the `table` environment,
#'   e.g., `'h'`, `'!htbp'`. Only used when the table is wrapped in a
#'   `table` environment (i.e., when there is a caption).}
#'   \item{`centering`}{(`TRUE`) Whether to center the table with
#'   `\centering` (only takes effect when a `caption` is present).}
#'   \item{`vline`}{The vertical line separator between columns in the tabular
#'   preamble (defaults to `''` for `booktabs = TRUE`, otherwise `'|'`).
#'   Can be set globally via the option `knitr.table.vline`.}
#'   \item{`toprule`, `midrule`, `bottomrule`}{The horizontal rules at the
#'   top of the table, after the header row, and at the bottom of the table,
#'   respectively. They default to `\toprule`/`\midrule`/`\bottomrule`
#'   for `booktabs = TRUE`, otherwise `\hline`. Each can also be set
#'   globally via the options `knitr.table.toprule`,
#'   `knitr.table.midrule`, and `knitr.table.bottomrule`.}
#'   \item{`linesep`}{The separator(s) between rows in the table body. By
#'   default, an empty separator is used and (for `booktabs = TRUE`) an
#'   `\addlinespace` is inserted after every 5 rows; for `booktabs =
#'   FALSE`, `\hline` is used between all rows. Provide a character vector
#'   to control the separators (it is recycled over the body rows).}
#'   \item{`caption.short`}{A short caption for the table, used in the List of
#'   Tables (the optional argument of `\caption[]{}`).}
#'   \item{`caption.pos`}{The position of the caption relative to the table,
#'   either `'top'` (the default) or `'bottom'`. It only applies to tables
#'   wrapped in a floating `table` environment (i.e., not `longtable` or
#'   `xltabular`, which always place the caption at the top). The default can
#'   be set globally via `options(knitr.table.caption.pos = 'bottom')`.}
#'   \item{`table.envir`}{The LaTeX environment that wraps the tabular
#'   environment, e.g., `'table'` (the default when a caption is present) or
#'   `'table*'`.}
#'   \item{`numeric.math`}{Whether to typeset numeric columns in math mode,
#'   which improves rendering of minus signs, infinite values, and scientific
#'   notation. The default can be set globally via
#'   `options(knitr.table.numeric.math = TRUE)`.}
#' }
#' @section Arguments for the `html` format:
#' \describe{
#'   \item{`table.attr`}{A character string of attributes for the `<table>`
#'   tag, e.g., `'class="table" id="mytable"'`. Can be set globally via the
#'   option `knitr.table.html.attr`.}
#' }
#' Column headers are always given the `scope="col"` attribute for
#' accessibility. In addition, if the option `knitr.table.html.row.header` is
#' set to `TRUE`, the row-name cells (i.e., the first column when row names are
#' included) are marked up as row headers with `<th scope="row">` instead of
#' `<td>`. This is off by default because `<th>` cells may be rendered
#' differently from `<td>` (e.g., in bold) and could affect existing styles.
#' @section Arguments for the `pipe`, `simple`, `rst`, `jira`, and `org` formats:
#' \describe{
#'   \item{`padding`}{(`1`) The number of spaces used to pad table cells. Set
#'   `padding = 0` for no inner padding. Not used by the `rst` format.}
#'   \item{`caption.label`}{The prefix printed before the caption. It defaults
#'   to `'Table:'` for the `pipe` format and `'#+CAPTION:'` for the
#'   `org` format.}
#' }
#' @return A character vector of the table source code.
#' @seealso Other R packages such as \pkg{huxtable}, \pkg{xtable},
#'   \pkg{kableExtra}, \pkg{gt} and \pkg{tables} for HTML and LaTeX tables, and
#'   \pkg{ascii} and \pkg{pander} for different flavors of markdown output and
#'   some advanced features and table styles. For more on other packages for
#'   creating tables, see
#'   <https://pkg.yihui.org/rmarkdown-cookbook/table-other.html>.
#' @note When using `kable()` as a *top-level* expression, you do not
#'   need to explicitly `print()` it due to R's automatic implicit
#'   printing. When it is wrapped inside other expressions (such as a
#'   `for` loop), you must explicitly `print(kable(...))`.
#' @references See
#'   <https://pkg.yihui.org/rmarkdown-cookbook/kable.html> for some
#'   examples about this function, including specific arguments according to the
#'   `format` selected.
#' @export
#' @examples d1 = head(iris); d2 = head(mtcars)
#' # pipe tables by default
#' kable(d1)
#' kable(d2[, 1:5])
#' # no inner padding
#' kable(d2, format = "pipe", padding = 0)
#' # more padding
#' kable(d2, format = "pipe", padding = 2)
#' kable(d1, format = "latex")
#' kable(d1, format = "html")
#' kable(d1, format = "latex", caption = "Title of the table")
#' kable(d1, format = "html", caption = "Title of the table")
#' # use the booktabs package
#' kable(mtcars, format = "latex", booktabs = TRUE)
#' # use the longtable package
#' kable(matrix(1000, ncol = 5), format = "latex", digits = 2, longtable = TRUE)
#' # change LaTeX default table environment
#' kable(d1, format = "latex", caption = "My table", table.envir = "table*")
#' # add some table attributes
#' kable(d1, format = "html", table.attr = 'id="mytable"')
#' # reST output
#' kable(d2, format = "rst")
#' # no row names
#' kable(d2, format = "rst", row.names = FALSE)
#' # Pandoc simple tables
#' kable(d2, format = "simple", caption = "Title of the table")
#' # format numbers using , as decimal point, and ' as thousands separator
#' x = as.data.frame(matrix(rnorm(60, 1e6, 1e4), 10))
#' kable(x, format.args = list(decimal.mark = ",", big.mark = "'"))
#' # save the value
#' x = kable(d2, format = "html")
#' cat(x, sep = "\n")
#' # can also set options(knitr.table.format = 'html') so that the output is
#' # HTML
#'
#' # multiple tables via either kable(list(x1, x2)) or
#' # kables(list(kable(x1), kable(x2)))
#' kable(list(d1, d2), caption = "A tale of two tables")
#' kables(
#'   list(kable(d1, align = "l"), kable(d2)), caption = "A tale of two tables"
#' )
kable = function(
  x, format, digits = getOption('digits'), row.names = NA, col.names = NA,
  align, caption = opts_current$get('tab.cap'), label = NULL, format.args = list(),
  escape = TRUE, na = getOption('knitr.kable.NA'), ...
) {

  format = kable_format(format)
  # expand align if applicable
  if (!missing(align) && length(align) == 1L && !grepl('[^lcr]', align))
    align = strsplit(align, '')[[1]]

  if (inherits(x, 'list')) {
    format = kable_format_latex(format)
    res = lapply(
      x, kable, format = format, digits = digits, row.names = row.names,
      col.names = col.names, align = align, caption = NA,
      format.args = format.args, escape = escape, na = na, ...
    )
    return(kables(res, format, caption, label))
  }

  caption = kable_caption(label, caption, format, escape)

  if (!is.matrix(x)) x = as.data.frame(x)
  # show the maximum number of rows if set
  if (is.numeric(nr <- getOption('knitr.kable.max_rows'))) x = head(x, nr)
  if (identical(col.names, NA)) col.names = colnames(x)
  m = ncol(x)
  # numeric columns
  is_num = if (is.matrix(x)) rep(is.numeric(x), m) else sapply(x, is.numeric)
  if (missing(align) || (format == 'latex' && is.null(align)))
    align = ifelse(is_num, 'r', 'l')
  # rounding
  digits = rep(digits, length.out = m)
  for (j in seq_len(m)) {
    if (is_numeric(x[, j])) x[, j] = round(x[, j], digits[j])
  }
  if (any(is_num)) {
    if (is.matrix(x)) {
      if (is.table(x) && length(dim(x)) == 2) class(x) = 'matrix'
      x = format_matrix(x, format.args, na)
    } else for (j in which(is_num)) {
      # format columns as vectors; format() on a data-frame subclass may restructure
      # the table
      x[, j] = format_args(x[, j], format.args, na)
    }
  }
  if (is.na(row.names)) row.names = has_rownames(x)
  if (!is.null(align)) align = rep(align, length.out = m)
  if (row.names) {
    x = cbind(' ' = rownames(x), x)
    if (!is.null(col.names)) col.names = tail(c(' ', col.names), ncol(x))
    if (!is.null(align)) align = c('l', align)  # left align row names
    is_num = c(FALSE, is_num)
  }
  n = nrow(x)
  x = replace_na(to_character(x), is.na(x), na)
  if (!is.matrix(x)) x = matrix(x, nrow = n)
  # trim white spaces except those escaped by \ at the end (#2308); the trimming
  # can be disabled via options(knitr.kable.keep.whitespace = TRUE) to preserve
  # leading/trailing spaces in cells, e.g. for aligning numbers in a monospace
  # font in the Markdown source (#2066)
  if (!isTRUE(getOption('knitr.kable.keep.whitespace')))
    x = gsub('^\\s+|(?<!\\\\)\\s+$', '', x, perl = TRUE)
  colnames(x) = col.names
  if (format != 'latex' && length(align) && !all(align %in% c('l', 'r', 'c')))
    stop("'align' must be a character vector of possible values 'l', 'r', and 'c'")
  attr(x, 'align') = align
  attr(x, 'is_num') = is_num
  attr(x, 'rownames') = row.names
  # simple tables do not 0-row tables (--- will be treated as an hr line)
  if (format == 'simple' && nrow(x) == 0) format = 'pipe'
  res = do.call(
    paste('kable', format, sep = '_'),
    list(x = x, caption = caption, escape = escape, ...)
  )
  structure(res, format = format, class = 'knitr_kable')
}

kable_caption = function(label, caption, format, escape = TRUE) {
  # escape special characters in the caption (before prepending the label, which
  # must not be escaped), just as we do for cell content and column names (#2436)
  if (!is.null(caption) && !anyNA(caption) && format %in% c('latex', 'html'))
    if (escape) caption = if (format == 'latex') escape_latex(caption) else html_escape(caption)
  # create a label for bookdown if applicable
  if (is.null(label)) label = opts_current$get('label')
  if (is.null(label)) label = NA
  if (!is.null(caption) && !anyNA(caption) && !anyNA(label)) caption = paste0(
    create_label(
      opts_knit$get('label.prefix')[['table']],
      label, latex = (format == 'latex')
    ), caption
  )
  caption
}

# determine the table format
kable_format = function(format = NULL) {
  if (missing(format) || is.null(format)) format = getOption('knitr.table.format')
  if (is.null(format)) format = if (is.null(pandoc_to())) switch(
    out_format() %n% 'markdown',
    latex = 'latex', listings = 'latex', sweave = 'latex',
    html = 'html', markdown = 'pipe', rst = 'rst',
    stop('table format not implemented yet!')
  ) else if (isTRUE(opts_knit$get('kable.force.latex')) && is_latex_output()) {
    # force LaTeX table because Pandoc's longtable may not work well with floats
    # https://tex.stackexchange.com/q/276699/9128
    'latex'
  } else 'pipe'
  if (is.function(format)) format = format()
  # backward compatibility with knitr <= v1.28
  switch(format, pandoc = 'simple', markdown = 'pipe', format)
}

# if the output is for Pandoc and we want multiple tabular in one table, we
# should use the latex format instead, because Pandoc does not support Markdown
# in LaTeX yet https://github.com/jgm/pandoc/issues/2453
kable_format_latex = function(format) {
  if (format == 'pipe' && is_latex_output()) 'latex' else format
}

#' @rdname kable
#' @export
kables = function(x, format, caption = NULL, label = NULL) {
  format = kable_format(format)
  format = kable_format_latex(format)
  caption = kable_caption(label, caption, format)
  # in case `x` contains kable()s, make sure all kable()s use the same default format
  opts = options(knitr.table.format = format); on.exit(options(opts), add = TRUE)
  if (!inherits(x, 'list')) stop("'x' must be a list (of kable() values)")
  res = unlist(lapply(x, one_string))
  res = if (format == 'latex') {
    kable_latex_caption(res, caption)
  } else if (format == 'html' || (format == 'pipe' && is_html_output())) kable_html(
    matrix(paste0('\n\n', res, '\n\n'), 1), caption = caption, escape = FALSE,
    table.attr = 'class="kable_wrapper"'
  ) else {
    res = paste(res, collapse = '\n\n')
    if (format == 'pipe') kable_pandoc_caption(res, caption) else res
  }
  structure(res, format = format, class = 'knitr_kable')
}

# convert to character while preserving dim/dimnames attributes
to_character = function(x) {
  if (is.character(x)) return(x)
  # format columns individually if x is not a matrix
  if (!is.matrix(x)) {
    for (j in seq_len(ncol(x))) x[, j] = format_args(x[, j])
    x = as.matrix(x)
  }
  x2 = as.character(x); dim(x2) = dim(x); dimnames(x2) = dimnames(x)
  x2
}

# as.data.frame() does not allow duplicate row names (#898)
format_matrix = function(x, args, na = getOption('knitr.kable.NA')) {
  nms = rownames(x)
  rownames(x) = NULL
  x = as.matrix(format_args(as.data.frame(x), args, na))
  rownames(x) = nms
  x
}

format_args = function(x, args = list(), na = getOption('knitr.kable.NA')) {
  args$x = x
  args$trim = TRUE
  replace_na(do.call(format, args), is.na(x), na)
}

replace_na = function(x, which = is.na(x), to = getOption('knitr.kable.NA')) {
  if (is.null(to)) return(x)
  x[which] = to
  x
}

has_rownames = function(x) {
  !is.null(rownames(x)) && !identical(rownames(x), as.character(seq_len(NROW(x))))
}

#' @export
print.knitr_kable = function(x, ...) {
  if (!(attr(x, 'format') %in% c('html', 'latex'))) cat('\n\n')
  cat(x, sep = '\n')
}

#' @export
knit_print.knitr_kable = function(x, ...) {
  x = one_string(c(
    if (!(attr(x, 'format') %in% c('html', 'latex'))) c('', ''), x, '\n'
  ))
  asis_output(x)
}

kable_latex = function(
  x, booktabs = FALSE, longtable = FALSE, tabular = if (longtable) 'longtable' else 'tabular',
  valign = if (tabular %in% c('tabularx', 'xltabular')) '{\\linewidth}' else '[t]',
  position = '', centering = TRUE,
  vline = getOption('knitr.table.vline', if (booktabs) '' else '|'),
  toprule = getOption('knitr.table.toprule', if (booktabs) '\\toprule' else '\\hline'),
  bottomrule = getOption('knitr.table.bottomrule', if (booktabs) '\\bottomrule' else '\\hline'),
  midrule = getOption('knitr.table.midrule', if (booktabs) '\\midrule' else '\\hline'),
  linesep = if (booktabs) c('', '', '', '', '\\addlinespace') else '\\hline',
  caption = NULL, caption.short = '', table.envir = if (!is.null(caption)) 'table',
  caption.pos = getOption('knitr.table.caption.pos', 'top'),
  escape = TRUE, numeric.math = getOption('knitr.table.numeric.math', FALSE), ...
) {
  caption.pos = match.arg(caption.pos, c('top', 'bottom'))
  if (!is.null(align <- attr(x, 'align'))) {
    align = paste(align, collapse = vline)
    align = paste0('{', align, '}')
  }
  centering = if (centering && !is.null(caption)) '\n\\centering'
  # vertical align only if 'caption' is not NULL (may be NA) or 'valign' has
  # been explicitly specified; tabularx and xltabular always use 'valign'
  valign = if ((!is.null(caption) || !missing(valign) || tabular %in% c('tabularx', 'xltabular')) && valign != '') {
    if (grepl('^[[{]', valign)) valign else sprintf('[%s]', valign)
  } else ''
  if (identical(caption, NA)) caption = NULL
  if (position != '') position = paste0('[', position, ']')
  env1 = sprintf('\\begin{%s}%s\n', table.envir, position)
  env2 = sprintf('\n\\end{%s}',   table.envir)
  if (caption.short != '') caption.short = paste0('[', caption.short, ']')
  cap = if (is.null(caption)) '' else sprintf('\n\\caption%s{%s}', caption.short, caption)

  if (nrow(x) == 0) midrule = ""

  linesep = if (nrow(x) > 1) {
    c(rep(linesep, length.out = nrow(x) - 1), '')
  } else rep('', nrow(x))
  linesep = ifelse(linesep == "", linesep, paste0('\n', linesep))

  x = escape_latex_table(x, escape, booktabs)
  if (numeric.math && any(is_num <- attr(x, 'is_num')))
    x[, is_num] = latex_num(x[, is_num])
  if (!is.character(toprule)) toprule = NULL
  if (!is.character(bottomrule)) bottomrule = NULL

  # in a floating table environment, the caption may be placed either above
  # (default) or below the tabular; longtable/xltabular have no such environment
  # and always keep the caption at the top of the table (as a row before the
  # first rule), so caption.pos does not apply there (#1189)
  cap_env = !tabular %in% c('longtable', 'xltabular')
  cap_top = cap_env && caption.pos == 'top'
  cap_bottom = cap_env && caption.pos == 'bottom'
  paste(c(
    if (cap_env) c(env1, if (cap_top) cap, centering),
    sprintf('\n\\begin{%s}%s', tabular, valign), align,
    if (!cap_env && cap != '') c(cap, '\\\\'),
    sprintf('\n%s', toprule), '\n',
    if (!is.null(cn <- colnames(x))) {
      cn = escape_latex_table(cn, escape, booktabs)
      paste0(paste(cn, collapse = ' & '), sprintf('\\\\\n%s\n', midrule))
    },
    one_string(apply(x, 1, paste, collapse = ' & '), sprintf('\\\\%s', linesep), sep = ''),
    sprintf('\n%s', bottomrule),
    sprintf('\n\\end{%s}', tabular),
    if (cap_bottom) cap,
    if (cap_env) env2
  ), collapse = '')
}

# when using booktabs, add {} before [ so that the content in [] won't be
# treated as parameters of booktabs commands like \midrule:
# https://github.com/yihui/knitr/issues/1595
escape_latex_table = function(x, escape = TRUE, brackets = TRUE) {
  if (escape) x = escape_latex(x)
  if (brackets) x = gsub('^(\\s*)(\\[)', '\\1{}\\2', x)
  x
}

kable_latex_caption = function(x, caption) {
  paste(c(
    '\\begin{table}\n', sprintf('\\caption{%s}\n', caption), x, '\n\\end{table}'
  ), collapse = '')
}

kable_html = function(
  x, table.attr = getOption('knitr.table.html.attr', ''), caption = NULL, escape = TRUE, ...
) {
  table.attr = trimws(table.attr)
  # need a space between <table and attributes
  if (nzchar(table.attr)) table.attr = paste('', table.attr)
  align = if (is.null(align <- attr(x, 'align'))) '' else {
    sprintf(' style="text-align:%s;"', c(l = 'left', c = 'center', r = 'right')[align])
  }
  if (identical(caption, NA)) caption = NULL
  cap = if (length(caption)) sprintf('\n<caption>%s</caption>', caption) else ''
  # does the first column hold row names?
  has_rn = isTRUE(attr(x, 'rownames'))
  # whether to also mark up row-name cells as row headers (<th scope="row">) for
  # accessibility (#1747); off by default because <th> is rendered differently
  # from <td> (e.g., bold) and may affect existing CSS
  row_header = has_rn && isTRUE(getOption('knitr.table.html.row.header', FALSE))
  if (escape) x = html_escape(x)
  one_string(c(
    sprintf('<table%s>%s', table.attr, cap),
    if (!is.null(cn <- colnames(x))) {
      if (escape) cn = html_escape(cn)
      # column headers get scope="col"; the corner cell above the row names (if
      # any) is not a header for either dimension, so it gets no scope
      # TODO: drop this compatibility exception when revdeps update their tests
      if (xfun::check_old_package(c('arsenal', 'crmPack'), c('3.7.4', '2.3.0'))) scope = character(length(cn)) else
      scope = rep(' scope="col"', length(cn))
      if (has_rn) scope[1L] = ''
      c(' <thead>', '  <tr>', sprintf('   <th%s%s> %s </th>', scope, align, cn), '  </tr>', ' </thead>')
    },
    '<tbody>',
    paste(
      '  <tr>',
      apply(x, 1, function(z) {
        # the row-name cell (first column) becomes a row header
        tag = if (row_header) c('th scope="row"', rep('td', length(z) - 1L)) else rep('td', length(z))
        one_string(sprintf('   <%s%s> %s </%s>', tag, align, z, sub(' .*', '', tag)))
      }),
      '  </tr>', sep = '\n'
    ),
    '</tbody>',
    '</table>'
  ))
}

#' Generate tables for Markdown and reST
#'
#' This function provides the basis for Markdown and reST tables.
#' @param x The data matrix.
#' @param sep.row A length-3 character vector, specifying separators to be
#'   printed before the header, after the header, and at the end of the table
#'   respectively.
#' @param sep.col The column separator.
#' @param sep.head The column separator for the header of the table (i.e., the
#'   line with the column names).
#' @param padding Number of spaces for the table cell padding.
#' @param align.fun A function to process the separator under the header
#'   according to the alignment.
#' @return A character vector of the table content.
#' @noRd
kable_mark = function(x, sep.row = c('=', '=', '='), sep.col = '  ', padding = 0,
                      align.fun = function(s, a) s, rownames.name = '',
                      sep.head = sep.col, newline = NULL, ...) {
  # when the column separator is |, replace existing | with its HTML entity
  if (sep.col == '|') for (j in seq_len(ncol(x))) {
    x[, j] = gsub('\\|', '&#124;', x[, j])
  }
  l = if (prod(dim(x)) > 0) apply(x, 2, function(z) {
    max(nchar(remove_urls(z), type = 'width'), na.rm = TRUE)
  }) else integer(ncol(x))
  cn = colnames(x)
  if (length(cn) > 0) {
    cn[is.na(cn)] = "NA"
    if (sep.head == '|') cn = gsub('\\|', '&#124;', cn)
    if (grepl('^\\s*$', cn[1L])) cn[1L] = rownames.name  # no empty cells for reST
    l = pmax(if (length(l) == 0) 0 else l, nchar(remove_urls(cn), type = 'width'))
  }
  align = attr(x, 'align')
  padding = padding * if (length(align) == 0) 2 else {
    ifelse(align == 'c', 2, 1)
  }
  l = pmax(l + padding, 3)  # at least of width 3 for Github Markdown
  s = strrep(sep.row[2], l)
  res = rbind(
    if (!is.na(sep.row[1])) s, cn, if (is.null(align)) s else align.fun(s, align),
    x, if (!is.na(sep.row[3])) s
  )
  res = mat_pad(res, l, align)
  res = add_mark_col_sep(res, sep.col, sep.head)
  if (is.character(newline)) res = gsub('\n', newline, res, fixed = TRUE)
  res
}

# add column separators to header and body separately
add_mark_col_sep = function(table, sep.col, sep.head) {
  if (any(dim(table) == 0)) return(table)
  h = paste(table[1, ], collapse = sep.head)  # header
  b = table[-1, , drop = FALSE]
  b = apply(b, 1, paste, collapse = sep.col)  # body
  c(h, b)
}

kable_rst = function(x, rownames.name = '\\', ...) {
  kable_mark(x, rownames.name = rownames.name)
}

# Pandoc's pipe table
kable_pipe = function(x, caption = NULL, padding = 1, caption.label = 'Table:', ...) {
  if (is.null(colnames(x))) colnames(x) = rep('', ncol(x))
  res = kable_mark(x, c(NA, '-', NA), '|', padding, align.fun = function(s, a) {
    r = c(l = '^.', c = '^.|.$', r = '.$')
    for (i in seq_along(s)) {
      s[i] = gsub(r[a[i]], ':', s[i])
    }
    s
  }, ...)
  res = sprintf('|%s|', res)
  kable_pandoc_caption(res, caption, caption.label)
}

# Pandoc's simple table
kable_simple = function(x, caption = NULL, padding = 1, ...) {
  # simple tables cannot represent line breaks in cells; switch to a multiline
  # table when any cell contains \n (#2021)
  if (any(grepl('\n', x, fixed = TRUE)))
    return(kable_multiline(x, caption = caption, padding = padding, ...))
  tab = kable_mark(
    x, c(NA, '-', if (is_blank(colnames(x))) '-' else NA),
    padding = padding, ...
  )
  # when x has only one column with name, indent by one space so --- won't be
  # treated as an hr line
  if (ncol(x) == 1 && !is.null(colnames(x))) tab = paste0(' ', tab)
  kable_pandoc_caption(tab, caption)
}

# Pandoc's multiline table: like a simple table, but cells may span multiple
# lines, so logical rows are delimited by a blank line and the table is enclosed
# by rules at the top and bottom (#2021)
kable_multiline = function(x, caption = NULL, padding = 1, ...) {
  cn = colnames(x); align = attr(x, 'align'); is_num = attr(x, 'is_num')
  m = ncol(x); n = nrow(x); has_header = !is.null(cn)
  # split each cell into lines and stack the cells of a row into physical rows,
  # then separate logical rows by a blank physical row
  blocks = lapply(seq_len(n), function(i) {
    lines = lapply(seq_len(m), function(j) {
      z = strsplit(x[i, j], '\n', fixed = TRUE)[[1]]
      if (length(z) == 0) '' else z
    })
    h = max(lengths(lines))
    blk = matrix('', h, m)
    for (j in seq_len(m)) blk[seq_along(lines[[j]]), j] = lines[[j]]
    blk
  })
  body = if (n == 0) matrix('', 0, m) else {
    sep = matrix('', 1, m)
    do.call(rbind, head(do.call(c, lapply(blocks, list, sep)), -1))
  }
  colnames(body) = cn
  attr(body, 'align') = align
  attr(body, 'is_num') = is_num
  # header case: top rule, header, header rule, body, bottom rule; headerless
  # case: top rule, body, bottom rule
  tab = kable_mark(
    body, if (has_header) c('-', '-', '-') else c(NA, '-', '-'),
    padding = padding, ...
  )
  # when x has only one column with a name, indent by one space so --- won't be
  # treated as an hr line
  if (m == 1 && has_header) tab = paste0(' ', tab)
  # turn the space-only separator rows into truly blank lines for Pandoc
  tab = sub('^\\s+$', '', tab)
  kable_pandoc_caption(tab, caption)
}

# Jira table
kable_jira = function(x, caption = NULL, padding = 1, ...) {
  tab = kable_mark(x, c(NA, NA, NA), '|', padding, sep.head = '||', ...)
  if ((n <- length(tab)) == 0) return(tab)
  # remove the line that separates the table header from the table body
  if (n >= 2) tab = tab[-2]
  tab[1] = sprintf('||%s||', tab[1])
  tab[-1] = sprintf('|%s|', tab[-1])
  kable_pandoc_caption(tab, caption)
}

# Emacs Org-mode table
kable_org = function(x, caption = NULL, padding = 1, caption.label = '#+CAPTION:', ...) {
  has_header = !is.null(colnames(x))
  res = kable_mark(x, c(NA, '-', NA), '|', padding, align.fun = function(s, a) {
    r = c(l = '<l>', c = '<c>', r = '<r>')
    rbind(r[a], if (has_header) s)
  }, ...)
  if (!is.na(i <- grep('^(---+[|])+---+$', res)[1]))
    res[i] = gsub('|', '+', res[i], fixed = TRUE)
  res = sprintf('|%s|', res)
  kable_pandoc_caption(res, caption, caption.label)
}

kable_pandoc_caption = function(x, caption, label = 'Table:') {
  if (identical(caption, NA)) caption = NULL
  if (length(caption)) c(paste(label, caption), '', x) else x
}

# pad a matrix
mat_pad = function(m, width, align = NULL) {
  n = nrow(m); p = ncol(m)
  res = matrix('', nrow = n, ncol = p)
  if (n * p == 0) return(res)
  stopifnot(p == length(width))
  side = rep('both', p)
  if (!is.null(align)) side = c(l = 'right', c = 'both', r = 'left')[align]
  apply(m, 2, function(x) max(nchar(x, 'width') - nchar(x, 'chars')))
  matrix(pad_width(c(m), rep(width, each = n), rep(side, each = n)), ncol = p)
}

# pad a character vector to width (instead of number of chars), considering the
# case of width > chars (e.g. CJK chars)
pad_width = function(x, width, side) {
  if (!all(side %in% c('left', 'right', 'both')))
    stop("'side' must be 'left', 'right', or 'both'")
  w = width - nchar(x, 'width')
  w1 = floor(w / 2)  # the left half of spaces when side = 'both'
  s1 = strrep(' ', pmax(0, w * (side == 'left') + w1 * (side == 'both')))
  s2 = strrep(' ', pmax(0, w * (side == 'right') + (w - w1) * (side == 'both')))
  paste0(s1, x, s2)
}
