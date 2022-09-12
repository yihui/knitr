## ideas borrowed from cacheSweave but not as sophisticated

## closure adapted from Hadley's decumar: https://github.com/hadley/decumar
## but it is using .rdb and .rdx as 'hard cache' (instead of cache in memory)
new_cache = function() {

  cache_path = function(hash) {
    d = dirname(hash)
    if (!file.exists(d)) dir.create(d, showWarnings = FALSE, recursive = TRUE)
    file.path(d, basename(hash))
  }

  cache_purge = function(hash) {
    # remove all cache files of a chunk: the lazy-load files (possibly numbered,
    # e.g., *.0.rds, *.1.rds, ...), the .RData file, and the .rdb/.rdx files from
    # the former (base R) implementation
    for (h in hash) unlink(paste0(cache_path(h), '.*'))
  }

  cache_save = function(keys, outname, hash, lazy = TRUE) {
    meta_name = cache_meta_name(hash)
    if (exists(meta_name, envir = knit_global())) outname = c(outname, meta_name)
    out0 = outname
    on.exit(rm(list = out0, envir = knit_global()), add = TRUE)
    # keys are new variables created; outname is the text output of a chunk
    path = cache_path(hash)
    # add random seed to cache if exists
    if (exists('.Random.seed', envir = globalenv(), inherits = FALSE)) {
      copy_env(globalenv(), knit_global(), '.Random.seed')
      outname = c('.Random.seed', outname)
    }
    if (!lazy) outname = c(keys, outname)
    save(list = outname, file = paste(path, 'RData', sep = '.'), envir = knit_global())
    if (!lazy) return()  # everything has been saved; no need to make lazy db
    # random seed is always load()ed
    keys = as.character(setdiff(keys, '.Random.seed'))
    # TODO: remove this compatibility hack when qwraps2 supports the .rds format
    if (xfun::check_old_package('qwraps2', '0.6.3')) {
      getFromNamespace('makeLazyLoadDB', 'tools')(knit_global(), path, variables = keys)
    } else {
    xfun::lazy_save(keys, path = paste0(path, '.'), method = cache_io, envir = knit_global())
    unlink(paste(path, c('rdb', 'rdx'), sep = '.')) # migrate from former implementation
    }
  }

  save_objects = function(objs, label, path) {
    if (length(objs) == 0L) objs = ''
    # save object names
    x = paste(c(label, objs), collapse = '\t')
    if (file.exists(path)) {
      lines = read_utf8(path)
      lines = lines[lines != label] # knitr < 1.5 may have lines == label
      idx = substr(lines, 1L, nchar(label) + 1L) == paste0(label, '\t')
      if (any(idx)) {
        lines[idx] = x  # update old objects
      } else lines = c(lines, x)
    } else lines = x
    write_utf8(lines, path)
  }
  cache_objects = function(keys, globals, label, path) {
    save_objects(keys, label, valid_path(path, '__objects'))
    save_objects(globals, label, valid_path(path, '__globals'))
  }

  cache_load = function(hash, lazy = TRUE) {
    path = cache_path(hash)
    if (!is_abs_path(path)) path = file.path(getwd(), path)
    if (lazy) {
      if (file.exists(paste(path, 'rdb', sep = '.'))) {
        lazyLoad(path, envir = knit_global()) # backward compatibility
      } else {
        xfun::lazy_load(paste0(path, '.'), method = cache_io, envir = knit_global())
      }
    }
    # load output from last run if exists
    if (file.exists(path2 <- paste(path, 'RData', sep = '.'))) {
      load(path2, envir = knit_global())
      if (exists('.Random.seed', envir = knit_global(), inherits = FALSE))
        copy_env(knit_global(), globalenv(), '.Random.seed')
      name = cache_meta_name(hash)
      if (exists(name, envir = knit_global())) {
        .knitEnv$meta = c(
          .knitEnv$meta, get(name, envir = knit_global(), inherits = FALSE)
        )
        rm(list = name, envir = knit_global())
      }
    }
  }

  cache_library = function(path, save = TRUE) {
    # save or load R packages
    path = valid_path(path, '__packages')
    if (save) {
      x = rev(.packages())
      if (file.exists(path)) x = setdiff(c(read_utf8(path), x), xfun::base_pkgs())
      write_utf8(x, path)
    } else {
      if (!file.exists(path)) return()
      for (p in read_utf8(path))
        suppressPackageStartupMessages(library(p, character.only = TRUE))
    }
  }

  cache_exists = function(hash, lazy = TRUE) {
    if (!is.character(hash)) return(FALSE)
    path = cache_path(hash)
    if (!file.exists(paste(path, 'RData', sep = '.'))) return(FALSE)
    if (!lazy) return(TRUE)

    # the lazy-load index file is <hash>.0.rds; for backward compatibility, also
    # allow the .rdb/.rdx files from the former (base R) implementation
    file.exists(paste(path, '0', 'rds', sep = '.')) ||
      all(file.exists(paste(path, c('rdb', 'rdx'), sep = '.')))
  }

  # when cache=3, code output is stored in .[hash], so cache=TRUE won't lose
  # output as cacheSweave does; for cache=1,2, output is the evaluate() list
  cache_output = function(hash, mode = 'character') {
    name = cache_output_name(hash)
    res = get(name, envir = knit_global(), mode = mode, inherits = FALSE)
    # clean up this hidden variable after we obtain its value
    if (mode == mode(res)) rm(list = name, envir = knit_global())
    res
  }

  list(purge = cache_purge, save = cache_save, load = cache_load, objects = cache_objects,
       exists = cache_exists, output = cache_output, library = cache_library)
}

#' Customize how objects are cached
#'
#' Some objects cannot be cached and restored correctly by the default method
#' (which serializes them to \file{.rds} files via [saveRDS()] and reads them
#' back via [readRDS()]), typically because they contain external pointers,
#' e.g., objects from the \pkg{terra} package. For these objects, you can define
#' S3 methods for the generic function `process_cache()`, which is called on
#' each object both before it is written to the cache (with `pack = TRUE`) and
#' after it is read from the cache (with `pack = FALSE`). When packing, the
#' method should return a serializable version of the object; when unpacking, it
#' should restore the original object. The default method returns the object
#' unchanged.
#'
#' Since `process_cache()` dispatches on the object's class, and packing and
#' unpacking are handled by the same generic, the packed object should have a
#' different class from the original so that the correct method is found in each
#' direction (this is naturally the case for \pkg{terra}, whose `wrap()` turns a
#' `SpatRaster` into a `PackedSpatRaster`). Package authors can register these
#' methods dynamically in their `.onLoad()` (see the examples), so users do not
#' need to configure anything.
#' @param x The object to be packed (before caching) or unpacked (after loading
#'   from the cache).
#' @param pack Whether the object is being packed (`TRUE`, before writing to the
#'   cache) or unpacked (`FALSE`, after reading from the cache).
#' @param ... Additional arguments (currently unused; reserved for future use).
#' @return The packed or unpacked object.
#' @export
#' @examples
#' # e.g., the terra package could register these methods in its .onLoad():
#' # registerS3method(
#' #   'process_cache', 'SpatRaster',
#' #   function(x, pack = TRUE, ...) if (pack) terra::wrap(x) else x,
#' #   envir = asNamespace('knitr')
#' # )
#' # registerS3method(
#' #   'process_cache', 'PackedSpatRaster',
#' #   function(x, pack = TRUE, ...) if (pack) x else terra::unwrap(x),
#' #   envir = asNamespace('knitr')
#' # )
process_cache = function(x, pack = TRUE, ...) UseMethod('process_cache')

#' @export
process_cache.default = function(x, pack = TRUE, ...) x

# the read/write method passed to xfun::lazy_save()/lazy_load(): objects are
# stored as .rds files, but each object is packed before writing and unpacked
# after reading, so that S3 methods for process_cache() can customize how
# special objects (e.g., those with external pointers) are cached. The
# (un)packing happens at the per-object level, preserving lazy loading: an
# object is only unpacked when it is actually accessed.
cache_io = list(
  name = 'rds',
  save = function(x, file, ...) saveRDS(process_cache(x, pack = TRUE), file),
  load = function(...) process_cache(readRDS(...), pack = FALSE)
)

# analyze code and find out all possible variables (not necessarily global variables)
find_symbols = function(code) {
  if (is.null(code) || length(p <- parse(text = code, keep.source = TRUE)) == 0) return()
  p = getParseData(p)
  p = p[p$terminal & p$token %in% c('SYMBOL', 'SYMBOL_FUNCTION_CALL', 'SPECIAL'), ]
  unique(p$text)
}

# a variable name to store the metadata object from code chunks
cache_meta_name = function(hash) sprintf('.%s_meta', hash)
# a variable name to store the text output of code chunks
cache_output_name = function(hash) sprintf('.%s', hash)

cache = new_cache()

# a regex for cache files: the hash, followed by either the numbered lazy-load
# files (e.g., .0.rds, .1.rds), .RData, or the legacy .rdb/.rdx files
cache_rx = '_[abcdef0123456789]{32}[.]([0-9]+[.]rds|rdb|rdx|RData)$'

#' Build automatic dependencies among chunks
#'
#' When the chunk option `autodep = TRUE`, all names of objects created in
#' a chunk will be saved in a file named \file{__objects} and all global objects
#' used in a chunk will be saved to \file{__globals}. This function can analyze
#' object names in these files to automatically build cache dependencies, which
#' is similar to the effect of the `dependson` option. It is supposed to be
#' used in the first chunk of a document and this chunk must not be cached.
#' @param path Path to the dependency file.
#' @param labels A vector of labels of chunks for which the dependencies will be
#'   built. By default, dependencies for all chunks will be built.
#' @return `NULL`. The dependencies are built as a side effect.
#' @note Be cautious about `path`: because this function is used in a
#'   chunk, the working directory when the chunk is evaluated is the directory
#'   of the input document in [knit()], and if that directory differs
#'   from the working directory before calling `knit()`, you need to adjust
#'   the `path` argument here to make sure this function can find the cache
#'   files \file{__objects} and \file{__globals}.
#' @export
#' @seealso [dep_prev()]
#' @references <https://yihui.org/knitr/demo/cache/>
dep_auto = function(path = opts_chunk$get('cache.path'), labels = all_labels()) {
  # this function should be evaluated in the original working directory
  owd = setwd(opts_knit$get('output.dir')); on.exit(setwd(owd))
  paths = valid_path(path, c('__objects', '__globals'))
  locals = parse_objects(paths[1L]); globals = parse_objects(paths[2L])
  if (is.null(locals) || is.null(globals)) return(invisible(NULL))
  if (!identical(names(locals), names(globals))) {
    warning('corrupt dependency files? \ntry remove ', paste(paths, collapse = '; '))
    return(invisible(NULL))
  }
  nms = intersect(all_labels(), names(locals)) # guarantee correct order
  for (i in match(labels, nms)) {
    # ignore first chunk (i < 2); locals may contain old chunk names (i will be NA)
    if (is.na(i) || i < 2 || length(g <- globals[[nms[i]]]) == 0) next
    for (j in 1:(i - 1L)) {
      # check if current globals are in old locals
      if (any(g %in% locals[[nms[j]]]))
        dep_list$set(setNames(list(unique(c(dep_list$get(nms[j]), nms[i]))), nms[j]))
    }
  }
}
# parse objects in dependency files
parse_objects = function(path) {
  if (!file.exists(path)) return()
  lines = strsplit(read_utf8(path), '\t')
  if (length(lines) < 2L) return()  # impossible for dependson
  objs = lapply(lines, `[`, -1L)
  names(objs) = lapply(lines, `[`, 1L)
  objs
}

#' Load the cache database of a code chunk
#'
#' If a code chunk has turned on the chunk option `cache = TRUE`, a cache
#' database will be established after the document is compiled. You can use this
#' function to manually load the database anywhere in the document (even before
#' the code chunk). This makes it possible to use objects created later in the
#' document earlier, e.g. in an inline R expression before the cached code
#' chunk, which is normally not possible because \pkg{knitr} compiles the
#' document in a linear fashion, and objects created later cannot be used before
#' they are created.
#' @param label The chunk label of the code chunk that has a cache database.
#' @param object The name of the object to be fetched from the database. If it
#'   is missing, `NULL` is returned).
#' @param notfound A value to use when the `object` cannot be found.
#' @param path Path of the cache database (normally set in the global chunk
#'   option `cache.path`).
#' @param dir Path to use as the working directory. Defaults to the output
#'   directory if run inside a \pkg{knitr} context and to the current working
#'   directory otherwise. Any relative `path` is defined from `dir`.
#' @param envir Environment to use for cache loading, into which all objects in
#'   the cache for the specified chunk (not just that in `object`) will be
#'   loaded. Defaults to the value in [knit_global()].
#' @param lazy Whether to [lazyLoad()] the cache database (depending
#'   on the chunk option `cache.lazy = TRUE` or `FALSE` of that code
#'   chunk).
#' @note Apparently this function loads the value of the object from the
#'   *previous* run of the document, which may be problematic when the
#'   value of the object becomes different the next time the document is
#'   compiled. Normally you must compile the document twice to make sure the
#'   cache database is created, and the object can be read from it. Please use
#'   this function with caution.
#' @references See the example #114 at
#'   <https://github.com/yihui/knitr-examples>.
#' @return Invisible `NULL` when `object` is not specified (the cache
#'   database will be loaded as a side effect), otherwise the value of the
#'   object if found.
#' @export
load_cache = function(
  label, object, notfound = 'NOT AVAILABLE', path = opts_chunk$get('cache.path'),
  dir = opts_knit$get('output.dir'), envir = NULL, lazy = TRUE
) {
  if (is.null(dir)) dir = "."
  owd = setwd(dir); on.exit(setwd(owd), add = TRUE)
  if (!is.null(envir)) {
    oldenv = .knitEnv$knit_global
    on.exit(.knitEnv$knit_global <- oldenv, add = TRUE)
    .knitEnv$knit_global = envir
  }

  path = valid_path(path, label)
  p0 = dirname(path); p1 = basename(path)
  p2 = list.files(p0, cache_rx)
  if (length(p2) == 0) return(notfound)
  p2 = p2[substr(p2, 1, nchar(p1)) == p1]
  if (length(p2) == 0) return(notfound)
  # strip the file extension (e.g., .0.rds, .RData) to recover the label_hash
  # prefix; a chunk may have several lazy-load files, so all map to one prefix
  p2 = unique(gsub('[.]([0-9]+[.]rds|rdb|rdx|RData)$', '', p2))
  if (length(p2) != 1) stop('Cannot identify the cache database for chunk ', label)
  cache$load(file.path(p0, p2), lazy)
  if (missing(object)) return(invisible(NULL))
  if (exists(object, envir = knit_global(), inherits = FALSE)) {
    get(object, envir = knit_global(), inherits = FALSE)
  } else notfound
}

#' Make later chunks depend on previous chunks
#'
#' This function can be used to build dependencies among chunks so that all
#' later chunks depend on previous chunks, i.e. whenever the cache of a previous
#' chunk is updated, the cache of all its later chunks will be updated.
#' @return `NULL`; the internal dependency structure is updated as a side
#'   effect.
#' @export
#' @seealso [dep_auto()]
#' @references <https://yihui.org/knitr/demo/cache/>
dep_prev = function() {
  labs = names(knit_code$get())
  if ((n <- length(labs)) < 2L) return() # one chunk or less; no sense of deps
  for (i in 1L:(n - 1L)) {
    dep_list$set(setNames(list(labs[(i + 1L):n]), labs[i]))
  }
}

#' An unevaluated expression to return .Random.seed if exists
#'
#' This expression returns `.Random.seed` when `eval(rand_seed)` and
#' `NULL` otherwise.
#'
#' It is designed to work with `opts_chunk$set(cache.extra = rand_seed)`
#' for reproducibility of chunks that involve with random number generation. See
#' references.
#' @export
#' @format NULL
#' @references <https://yihui.org/knitr/demo/cache/>
#' @examples eval(rand_seed)
#' rnorm(1) # .Random.seed is created (or modified)
#' eval(rand_seed)
rand_seed = quote({
  .GlobalEnv$.Random.seed
})

#' Clean cache files that are probably no longer needed
#'
#' If you remove or rename some cached code chunks, their original cache files
#' will not be automatically cleaned. You can use this function to identify
#' these possible files, and clean them if you are sure they are no longer
#' needed.
#' @param clean Whether to remove the files.
#' @param path Path to the cache.
#' @note  The identification is not guaranteed to be correct, especially when
#'   multiple documents share the same cache directory. You are recommended to
#'   call `clean_cache(FALSE)` and carefully check the list of files (if
#'   any) before you really delete them (`clean_cache(TRUE)`).
#'
#'   This function must be called within a code chunk in a source document,
#'   since it needs to know all chunk labels of the current document to
#'   determine which labels are no longer present, and delete cache
#'   corresponding to these labels.
#' @export
clean_cache = function(clean = FALSE, path = opts_chunk$get('cache.path')) {
  odir = opts_knit$get('output.dir')
  if (is.null(odir)) {
    warning('This function must be called inside a source document')
    return()
  }
  owd = setwd(odir); on.exit(setwd(owd))
  if (file_test('-d', path)) {
    p0 = path; p1 = ''
  } else {
    p0 = dirname(path); p1 = basename(path)
  }
  files = list.files(p0, cache_rx, full.names = TRUE)
  if (length(files) == 0) return()
  base = basename(files)
  labs = .knitEnv$labels
  if (length(labs) == 0) return()
  i = !(sub(cache_rx, '', base) %in% paste0(p1, labs))
  if (p1 != '') i = i & (substr(base, 1, nchar(p1)) == p1)
  if (!any(i)) return()
  if (clean) unlink(files[i], recursive = TRUE) else message(
    'Clean these cache files?\n\n', one_string(files[i]), '\n'
  )
}
