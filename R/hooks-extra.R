#' Built-in chunk hooks to extend knitr
#'
#' Hook functions are called when the corresponding chunk options are not
#' `NULL` to do additional jobs beside the R code in chunks. This package
#' provides a few useful hooks, which can also serve as examples of how to
#' define chunk hooks in \pkg{knitr}.
#'
#' The function `hook_pdfcrop()` calls [plot_crop()] to crop
#' the white margins of PDF plots.
#'
#' The function `hook_optipng()` calls the program \command{optipng} to
#' optimize PNG images. Note the chunk option `optipng` can be used to
#' provide additional parameters to the program \command{optipng}, e.g.
#' `optipng = '-o7'`.
#'
#' The function `hook_pngquant()` calls the program \command{pngquant} to
#' optimize PNG images. Note the chunk option `pngquant` can be used to
#' provide additional parameters to the program \command{pngquant}, e.g.
#' `pngquant = '--speed=1 --quality=0-50'`.
#'
#' The function `hook_mogrify()` calls the program \command{mogrify}.  Note
#' the chunk option `mogrify` can be used to provide additional parameters
#' to the program \command{mogrify} (with default `-trim` to trim PNG
#' files).
#'
#' When the plots are not recordable via [grDevices::recordPlot()]
#' and we save the plots to files manually via other functions (e.g. \pkg{rgl}
#' plots), we can use the chunk hook `hook_plot_custom` to help write code
#' for graphics output into the output document.
#'
#' The hook `hook_purl()` can be used to write the code chunks to an R
#' script. It is an alternative approach to [purl()], and can be more
#' reliable when the code chunks depend on the execution of them (e.g.
#' [read_chunk()], or \code{\link{opts_chunk}$set(eval = FALSE)}).
#' To enable this hook, it is recommended to associate it with the chunk option
#' `purl`, i.e. `knit_hooks$set(purl = hook_purl)`. When this hook is
#' enabled, an R script will be written while the input document is being
#' [knit()]. Currently the code chunks that are not R code or have the
#' chunk option `purl=FALSE` are ignored. Please note when the cache is
#' turned on (the chunk option `cache = TRUE`), no chunk hooks will be
#' executed, hence `hook_purl()` will not work, either. To solve this
#' problem, we need `cache = 2` instead of `TRUE` (see
#' <https://yihui.org/knitr/demo/cache/> for the meaning of `cache =
#' 2`).
#' @rdname chunk_hook
#' @param before,options,envir,... See *References* below.
#' @references <https://yihui.org/knitr/hooks/#chunk-hooks>
#' @seealso [rgl::rgl.snapshot()], [rgl::rgl.postscript()],
#'   [rgl::hook_rgl()], [rgl::hook_webgl()]
#' @note The two hook functions `hook_rgl()` and `hook_webgl()` were
#'   moved from \pkg{knitr} to the \pkg{rgl} package (>= v0.95.1247) after
#'   \pkg{knitr} v1.10.5, and you can `library(rgl)` to get them.
#' @export
#' @examples if (require("rgl") && exists("hook_rgl"))
#'   knit_hooks$set(rgl = hook_rgl)
#' # then in code chunks, use the option rgl=TRUE
hook_pdfcrop = function(before, ...) {
  # crops plots after a chunk is evaluated and plot files produced
  if (before) return()
  in_base_dir(for (f in get_plot_files()) plot_crop(f))
}

get_plot_files = function() {
  unique(opts_knit$get('plot_files'))
}

#' @export
#' @rdname chunk_hook
hook_optipng = function(...) hook_png(..., cmd = 'optipng')

hook_png = function(
  before, options, ..., cmd = c('optipng', 'pngquant', 'mogrify'), post_process = identity
) {
  if (before) return()
  cmd = match.arg(cmd)
  if (!nzchar(Sys.which(cmd))) {
    warning('cannot find ', cmd, '; please install and put it in PATH'); return()
  }
  opts = options[[cmd]]
  if (isFALSE(opts)) return()
  if (is.null(opts) || isTRUE(opts)) opts = switch(
    cmd, optipng = '-quiet', pngquant = '--skip-if-larger', mogrify = '-trim'
  )
  if (cmd == 'pngquant') opts = c(opts, '--ext', '-fs8.png')

  paths = get_plot_files()
  paths = grep('[.]png$', paths, ignore.case = TRUE, value = TRUE)

  in_base_dir(
    lapply(paths, function(x) {
      system2(cmd, c(opts, shQuote(x)))
      post_process(x)
    })
  )
  return()
}

#' @export
#' @rdname chunk_hook
hook_pngquant = function(...) {
  hook_png(..., cmd = 'pngquant', post_process = function(x) {
    # pngquant creates an output file with '-fs8.png' as the extension.
    x2 = sub("\\.png$", "-fs8.png", x)
    if (file.exists(x2)) file.rename(x2, x)
  })
}

#' @export
#' @rdname chunk_hook
hook_mogrify = function(...) hook_png(..., cmd = 'mogrify')

#' @export
#' @rdname chunk_hook
hook_plot_custom = function(before, options, envir){
  if (before) return() # run hook after the chunk
  if (options$fig.show == 'hide') return() # do not show figures

  ext = dev2ext(options)
  hook = knit_hooks$get('plot')

  n = options$fig.num
  if (n == 0L) n = options$fig.num = 1L # make sure fig.num is at least 1
  res = unlist(lapply(seq_len(n), function(i) {
    options$fig.cur = i
    hook(fig_path(ext, options, i), reduce_plot_opts(options))
  }), use.names = FALSE)
  paste(res, collapse = '')
}

#" a hook function to write out code from chunks
#' @export
#' @rdname chunk_hook
hook_purl = function(before, options, ...) {
  # at the moment, non-R chunks are ignored; it is unclear what I should do
  if (before || !options$purl || options$engine != 'R') return()

  output = .knitEnv$tangle.file
  if (isFALSE(.knitEnv$tangle.start)) {
    .knitEnv$tangle.start = TRUE
    unlink(output)
    # write out knit_params() data from YAML
    params = .knitEnv$tangle.params
    if (length(params)) write_utf8(params, output)
    .knitEnv$tangle.params = NULL
  }

  # `options` contains merged chunk options, but we need the *local* chunk
  # options to tell whether `error` and `comment` were explicitly set (the
  # merged `comment` is never NULL because of its global default)
  block = knit_code$get(options$label)
  local_opts = attr(block, 'chunk_opts')
  code = tangle_mask(options$code, options$eval, local_opts[['error']], local_opts[['comment']])
  if (is.character(output)) {
    # carry the raw `#|` option lines into label_code() so they are preserved in
    # the tangled script, matching purl()'s output (#2414)
    options$params.chunk = attr(block, 'chunk_src')
    code = c(
      if (file.exists(output)) read_utf8(output),
      label_code(code, options)
    )
    write_utf8(code, output)
  }
  invisible()
}
