# =============================================================================
# LP row and column index tables
# =============================================================================
#
# The row/column index of an energyRt-style model is not computed: it is read.
# Every variable and equation carries a `domain` naming a mapping, and that
# mapping's `data` is the exact set of index tuples at which the symbol exists.
# So one LP column exists per row of the variable's domain mapping, and one LP
# row per row of the equation's domain mapping.
#
# This is what makes the direct-matrix path viable at scale: the expensive
# question - which of the full Cartesian product actually exists - was already
# answered by energyRt's interpolation, and is sitting in data.tables.
#
# Two asymmetries to watch:
#   * `variable$domain` is a character (mapping name)
#   * `equation$domain` is an `ast_mapping` node (use `$name`)
#
# Symbols with no domain are scalars (vObjective, eqObjective) and contribute a
# single column / row.
# =============================================================================

#' Name of the mapping a symbol is gated by
#' @keywords internal
#' @noRd
.domain_name <- function(domain) {
  if (is.null(domain)) {
    return(NA_character_)
  }
  if (is.character(domain)) {
    return(if (length(domain)) domain[1] else NA_character_)
  }
  if (!is.null(domain$name)) {
    return(domain$name)
  }
  base <- .domain_maps(domain)
  if (length(base)) {
    return(base[[1]]$name)
  }
  NA_character_
}

#' The mappings of a domain that is a mapping or mappings joined by `and`
#'
#' `m(tech, year) and f(wyear, year)`: the first mapping is the base, whose
#' tuples index the symbol; each further one filters them. Any other
#' expression is not such a domain and gives `NULL`.
#' @return A list of mapping reference nodes, the base first, or `NULL`.
#' @keywords internal
#' @noRd
.domain_maps <- function(domain) {
  if (is.null(domain) || is.character(domain)) {
    return(NULL)
  }
  if (inherits(domain, "mm_mapping")) {
    return(list(domain))
  }
  if (identical(domain$op, "and")) {
    l <- .domain_maps(domain$lhs)
    r <- .domain_maps(domain$rhs)
    if (is.null(l) || is.null(r)) {
      return(NULL)
    }
    return(c(l, r))
  }
  NULL
}

#' The mapping reference that indexes a symbol: the base of its domain
#' @keywords internal
#' @noRd
.domain_base <- function(domain) {
  m <- .domain_maps(domain)
  if (length(m)) m[[1]] else domain
}

#' Keep the tuples of a symbol that a filter mapping holds
#'
#' @param tp The symbol's tuples, one column per dimension.
#' @param idx The index name of each column of `tp`.
#' @param fmap The filter mapping's name.
#' @param fdims The index names the filter binds, in its own column order.
#' @keywords internal
#' @noRd
.filter_tuples <- function(model, tp, idx, fmap, fdims, codes = NULL, name = "") {
  pos <- match(fdims, idx)
  if (anyNA(pos)) {
    stop("'", name, "': the filter '", fmap, "' binds ", paste(fdims[is.na(pos)], collapse = ", "),
      ", which is not an index of the symbol.",
      call. = FALSE
    )
  }
  ft <- .domain_tuples(model, fmap, codes)
  if (!nrow(ft) || !nrow(tp)) {
    return(tp[0])
  }
  key <- paste0(".f", seq_along(pos))
  flt <- vector("list", length(pos))
  own <- vector("list", length(pos))
  for (k in seq_along(pos)) {
    a <- tp[[pos[k]]]
    b <- ft[[k]]
    if (isTRUE(attr(a, "mx_coded"))) {
      own[[k]] <- as.integer(a)
      flt[[k]] <- as.integer(.mx_code_in(codes, b))
    } else {
      own[[k]] <- as.character(a)
      flt[[k]] <- if (isTRUE(attr(b, "mx_coded"))) codes$levels[b] else as.character(b)
    }
  }
  names(own) <- key
  names(flt) <- key
  hit <- data.table::setDT(own)[unique(data.table::setDT(flt)), on = key, which = TRUE, nomatch = NULL]
  keep <- sort(hit)
  out <- lapply(tp, function(x) {
    y <- x[keep]
    if (isTRUE(attr(x, "mx_coded"))) data.table::setattr(y, "mx_coded", TRUE)
    y
  })
  data.table::setDT(out)
  out
}

#' Tuple table for a symbol's domain mapping
#'
#' Returns a (possibly zero-row) data.table. A zero-row result means the symbol
#' is gated by a map that holds no tuples, so it contributes **nothing** to the
#' LP - which is different from having no domain at all (a scalar).
#' @keywords internal
#' @noRd
.domain_tuples <- function(model, domain_name, codes = NULL) {
  mp <- model$mappings[[domain_name]]
  if (is.null(mp)) {
    stop("Domain mapping '", domain_name, "' is not defined in the model.")
  }
  # a rule enumerated straight into the build's codes; the enumeration is
  # cached on the dictionary, so the row index and the equations reuse it
  if (!is.null(mp$rule) && !NROW(mp$data) && .mx_is_codes(codes)) {
    return(rule_tuples_coded(model, mp$rule, codes))
  }
  d <- get_data(model, domain_name, type = "mapping")
  if (is.null(d)) {
    return(data.table::data.table())
  }
  data.table::as.data.table(d)
}

#' Tuples of a symbol gated by a mapping, over all the symbol's dimensions
#'
#' A symbol may be declared over more dimensions than its mapping binds:
#' `v(tech, region, year, timeslice, wyear)` gated by
#' `m(tech, region, year, timeslice)`. The mapping binds the leading
#' dimensions, by position; each further one runs over every member of its
#' set, so the mapping's tuples are crossed with those sets. A symbol declared
#' over fewer dimensions than its mapping has is refused: its references
#' could not name a single column.
#'
#' @param sym The variable or equation node (`$dims` is its declaration).
#' @param name Its name, for the message.
#' @return The tuple table, one column per declared dimension. Zero rows when
#'   the mapping or one of the further sets is empty.
#' @keywords internal
#' @noRd
.symbol_tuples <- function(model, sym, name, domain_name, codes = NULL) {
  tp <- .domain_tuples(model, domain_name, codes)
  if (!nrow(tp)) {
    return(tp)
  }
  extra <- .extra_dims(sym, ncol(tp), name, domain_name)
  filters <- .symbol_filters(model, sym)
  if (!length(extra)) {
    return(.apply_filters(model, tp, sym, extra, filters, codes, name))
  }
  cols <- as.list(tp)
  for (s in extra) {
    d <- tryCatch(get_data(model, s, type = "set"), error = function(e) NULL)
    v <- if (is.data.frame(d)) d[[1]] else d
    if (is.null(v) || !length(v)) {
      return(data.table::data.table())
    }
    m <- length(v)
    n <- length(cols[[1]])
    cols <- lapply(cols, function(x) {
      y <- rep(x, each = m)
      # `rep()` drops the mark of a column already in the build's codes
      if (isTRUE(attr(x, "mx_coded"))) data.table::setattr(y, "mx_coded", TRUE)
      y
    })
    cols[[length(cols) + 1L]] <- rep(as.character(v), times = n)
    names(cols)[length(cols)] <- s
  }
  names(cols) <- make.unique(names(cols))
  data.table::setDT(cols)
  .apply_filters(model, cols, sym, extra, filters, codes, name)
}

#' The filters of a symbol: mappings joined to its domain by `and`, and those
#' a variable names in `domain_filter`
#' @return A list of `list(map =, dims =)`; `dims` are index names for a
#'   domain filter and set names for a `domain_filter`.
#' @keywords internal
#' @noRd
.symbol_filters <- function(model, sym) {
  out <- list()
  maps <- .domain_maps(sym$domain)
  for (m in maps[-1]) {
    out[[length(out) + 1L]] <- list(map = m$name, dims = .mx_ref_dims(m), by = "index")
  }
  for (f in as.character(sym$domain_filter)) {
    mp <- model$mappings[[f]]
    if (is.null(mp)) stop("Filter mapping '", f, "' is not defined in the model.", call. = FALSE)
    out[[length(out) + 1L]] <- list(map = f, dims = get_dim_names(mp$dims), by = "set")
  }
  out
}

#' @keywords internal
#' @noRd
.apply_filters <- function(model, tp, sym, extra, filters, codes, name) {
  if (!length(filters) || !nrow(tp)) {
    return(tp)
  }
  decl <- tryCatch(get_dim_names(sym$dims), error = function(e) character())
  base <- .domain_base(sym$domain)
  ref <- if (is.list(base)) .mx_ref_dims(base) else character()
  for (f in filters) {
    # an equation's filter names its indices as the definition does; a
    # variable's names the sets it is declared over
    idx <- if (identical(f$by, "index") && length(ref)) c(ref, extra) else decl
    if (length(idx) != ncol(tp)) idx <- decl
    tp <- .filter_tuples(model, tp, idx, f$map, f$dims, codes, name)
    if (!nrow(tp)) break
  }
  tp
}

#' The declared dimensions of a symbol that its mapping does not bind
#' @param width The number of columns of the mapping.
#' @return Their names, in declaration order; `character()` when the two agree
#'   or the symbol carries no declaration.
#' @keywords internal
#' @noRd
.extra_dims <- function(sym, width, name = "", domain_name = "") {
  decl <- tryCatch(get_dim_names(sym$dims), error = function(e) character())
  if (!length(decl) || anyNA(decl) || !all(nzchar(decl)) || length(decl) == width) {
    return(character())
  }
  if (length(decl) < width) {
    stop("'", name, "' is declared over ", length(decl), " dimension(s) but its ",
      "mapping '", domain_name, "' has ", width, ".",
      call. = FALSE
    )
  }
  decl[seq.int(width + 1L, length(decl))]
}

#' Block for a symbol with no domain: exactly one scalar row/column
#' Index tuples for a symbol declared over plain sets
#'
#' MathProg declares a symbol over sets rather than over a mapping -
#' `var x{l in L, m in M}` - so it carries `dims` and no domain, and its index
#' set is the cross product of those sets. energyRt models always supply a
#' mapping, which is the other branch in [build_col_index()].
#'
#' @param model The model holding the set members.
#' @param dims A `dims` node, or NULL.
#' @return A data.table of tuples, one column per dimension; an empty table if
#'   a set has no members; NULL when there are no usable dimensions, which
#'   means the symbol really is a scalar.
#' @keywords internal
#' @noRd
.dims_tuples <- function(model, dims) {
  nms <- tryCatch(get_dim_names(dims), error = function(e) character())
  if (!length(nms) || anyNA(nms) || !all(nzchar(nms))) {
    return(NULL)
  }

  members <- vector("list", length(nms))
  for (i in seq_along(nms)) {
    d <- tryCatch(get_data(model, nms[i], type = "set"), error = function(e) NULL)
    v <- if (is.data.frame(d)) d[[1]] else d
    if (is.null(v) || !length(v)) {
      return(data.table::data.table())
    }
    members[[i]] <- as.character(v)
  }

  # `sorted = FALSE` keeps the members in declaration order, and a set may
  # appear twice (`{r in REGION, rr in REGION}`), so the grid is built under
  # unique names and the real ones are restored on the block afterwards.
  grid <- do.call(
    data.table::CJ,
    c(
      stats::setNames(members, make.unique(nms)),
      list(sorted = FALSE, unique = FALSE)
    )
  )
  data.table::setattr(grid, "mm_dim_names", nms)
  grid
}

.scalar_block <- function(symbol, names = TRUE) {
  blk <- if (names) {
    data.table::data.table(symbol = symbol, name = symbol)
  } else {
    data.table::data.table(symbol = symbol)
  }
  data.table::setattr(blk, "dim_names", character())
  blk
}

#' Block for one symbol's tuples, plus (optionally) a readable name
#'
#' `names = FALSE` skips the `symbol.i1.i2...` name column. On a large model
#' the names are the single biggest allocation of index building — one fresh
#' string per LP row and column, pinned in R's string cache — and nothing on
#' the MPS/solution path reads them (the `.mps` uses positional names and the
#' decoder maps back by position and by the `i*` columns).
#' @keywords internal
#' @noRd
.symbol_block <- function(tuples, symbol, names = TRUE, codes = NULL) {
  # Shallow rewrap: share the mapping's column vectors instead of deep-copying
  # the table. Every later change either replaces a column pointer (`set()` on
  # a converted or new column) or renames THIS table's own names vector, so
  # the model's stored mapping is never mutated.
  dims <- data.table::copy(names(tuples))
  blk <- data.table::setDT(as.list(tuples))
  if (names) {
    nm <- do.call(paste, c(list(symbol), as.list(blk), list(sep = ".")))
  }
  # Canonicalise index members: integer codes of the build's dictionary when
  # one is given, character labels otherwise. Sets like `year` arrive as
  # integer from some sources and character from others; joining an integer
  # key against a character one is an error, and padding short symbols with
  # NA_character_ would coerce inconsistently anyway.
  for (cl in dims) {
    if (!is.null(codes)) {
      data.table::set(blk, j = cl, value = .mx_code_in(codes, blk[[cl]]))
    } else if (!is.character(blk[[cl]])) {
      data.table::set(blk, j = cl, value = as.character(blk[[cl]]))
    }
  }
  data.table::setnames(blk, dims, paste0("i", seq_along(dims)))
  data.table::set(blk, j = "symbol", value = symbol)
  if (names) data.table::set(blk, j = "name", value = nm)
  data.table::setattr(blk, "dim_names", dims)
  blk
}

#' Stack per-symbol blocks into one index table
#' @keywords internal
#' @noRd
.stack_index <- function(pieces, key_col, extra_cols, codes = NULL) {
  pieces <- pieces[!vapply(pieces, is.null, TRUE)]
  if (!length(pieces)) {
    stop(
      "No symbols contributed any ", key_col,
      ": every domain mapping was empty."
    )
  }
  arity <- max(vapply(
    pieces, function(p) sum(grepl("^i[0-9]+$", names(p))), integer(1)
  ))
  out <- data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE)
  idx <- paste0("i", seq_len(max(arity, 1L)))
  for (cl in setdiff(idx, names(out))) {
    data.table::set(out, j = cl, value = if (is.null(codes)) NA_character_ else NA_integer_)
  }
  if (!is.null(codes)) data.table::setattr(out, "codes", codes)
  data.table::set(out, j = key_col, value = seq_len(nrow(out)))
  # `name` is absent when the blocks were built with names = FALSE
  data.table::setcolorder(out, intersect(
    c(key_col, "symbol", "name", idx, extra_cols), names(out)
  ))
  out[]
}

#' Build the LP column index
#'
#' One row per LP column. Columns are enumerated per variable from the tuples of
#' the mapping named by `variable$domain`; a variable with no domain is treated
#' as a scalar and contributes a single column.
#'
#' @param model A multimod model with data attached.
#' @param verbose Logical; report per-variable column counts.
#' @param names Logical; add the readable `name` column (`symbol.i1.i2...`).
#'   `FALSE` skips it — on large models the names dominate index-building
#'   memory, and the MPS/solution path never reads them.
#' @param codes `FALSE` (the default) stores the index members as character
#'   labels. `TRUE` stores them as integer codes of a dictionary made for this
#'   table and attached to it as the `codes` attribute; passing that attribute
#'   to another call codes the other table with the same dictionary. The
#'   streaming writer builds both tables this way, so that the members are
#'   never held as strings; the files it writes carry the labels.
#' @param exclude Internal: a named list (by variable) of coded tuple tables
#'   (`i1..iN`) whose columns are left out, as a build-time substitution
#'   removes them, or `TRUE` for a variable that gets no column at all (a
#'   scalar substituted). Each tuple must be a column of its variable. Needs a
#'   dictionary (`codes`).
#'
#' @return A `data.table` with columns `j` (1-based column index), `symbol`,
#'   `name` (`symbol.i1.i2...`, when `names = TRUE`), `i1`..`iN` (index
#'   members, `NA` beyond a symbol's arity), and bounds `lo`, `up`, `vtype`.
#'   Per-symbol dimension names are kept in the `dim_names` attribute (a named
#'   list).
#' @export
#' @examples
#' cols <- build_col_index(example_models$toy)
#' table(cols$symbol)
build_col_index <- function(model, verbose = FALSE, names = TRUE, codes = FALSE,
                            exclude = NULL) {
  stopifnot(inherits(model, "multimod") || inherits(model, "mm_model"))
  vars <- model$variables
  if (!length(vars)) stop("Model has no variables.")
  codes <- .index_codes(codes)
  if (length(exclude) && is.null(codes)) {
    stop("build_col_index: `exclude` needs a dictionary (`codes`).", call. = FALSE)
  }

  dim_names <- list()
  pieces <- vector("list", length(vars))

  for (k in seq_along(vars)) {
    v <- vars[[k]]
    nm <- base::names(vars)[k]
    dn <- .domain_name(v$domain)
    if (is.na(dn)) {
      # No mapping: expand the sets the variable is declared over. Without this
      # a MathProg variable became a single scalar column.
      tp <- .dims_tuples(model, v$dims)
      if (is.null(tp)) {
        blk <- .scalar_block(nm, names = names) # genuinely scalar
      } else {
        if (!nrow(tp)) { # a set with no members
          if (verbose) message(sprintf("  %-30s %8d  (empty set)", nm, 0L))
          next
        }
        real <- attr(tp, "mm_dim_names")
        blk <- .symbol_block(tp, nm, names = names, codes = codes)
        data.table::setattr(blk, "dim_names", real)
      }
    } else {
      tp <- .symbol_tuples(model, v, nm, dn, codes)
      if (!nrow(tp)) { # empty map -> no columns at all
        if (verbose) message(sprintf("  %-30s %8d  (empty map %s)", nm, 0L, dn))
        next
      }
      blk <- .symbol_block(tp, nm, names = names, codes = codes)
    }
    dim_names[[nm]] <- attr(blk, "dim_names")
    ex <- exclude[[nm]]
    if (isTRUE(ex)) { # a scalar substituted: no column
      if (verbose) message(sprintf("  %-30s %8d  (substituted)", nm, 0L))
      next
    }
    if (!is.null(ex)) {
      n_in <- nrow(blk)
      on <- names(ex)
      blk <- blk[!ex, on = on]
      data.table::setattr(blk, "dim_names", dim_names[[nm]])
      if (n_in - nrow(blk) != nrow(ex)) {
        stop("build_col_index: ", nrow(ex) - (n_in - nrow(blk)), " tuple(s) to substitute ",
          "are not columns of '", nm, "'.",
          call. = FALSE
        )
      }
      if (verbose) message(sprintf("  %-30s %8d  (%d substituted)", nm, nrow(blk), nrow(ex)))
      if (!nrow(blk)) next
    }

    lo <- if (!is.null(v$bounds$lo)) as.numeric(v$bounds$lo)[1] else NA_real_
    up <- if (!is.null(v$bounds$up)) as.numeric(v$bounds$up)[1] else NA_real_
    vt <- if (!is.null(v$vtype) && nzchar(v$vtype[1])) v$vtype[1] else "continuous"

    # vtype implies bounds only where they are not stated explicitly
    if (is.na(lo) && vt %in% c("positive", "binary")) lo <- 0
    if (is.na(up) && vt == "binary") up <- 1
    if (is.na(lo)) lo <- -Inf
    if (is.na(up)) up <- Inf

    data.table::set(blk, j = "lo", value = lo)
    data.table::set(blk, j = "up", value = up)
    data.table::set(blk, j = "vtype", value = vt)
    pieces[[k]] <- blk
    if (verbose) message(sprintf("  %-30s %8d", nm, nrow(blk)))
  }

  out <- .stack_index(pieces, "j", c("lo", "up", "vtype"), codes)
  data.table::setattr(out, "dim_names", dim_names)
  out
}

#' The dictionary argument of the index builders, resolved
#' @keywords internal
#' @noRd
.index_codes <- function(codes) {
  if (isFALSE(codes) || is.null(codes)) {
    return(NULL)
  }
  if (isTRUE(codes)) {
    return(.mx_new_codes())
  }
  if (.mx_is_codes(codes)) {
    return(codes)
  }
  stop("codes must be FALSE, TRUE or the `codes` attribute of an index table.",
    call. = FALSE
  )
}

#' Build the LP row index
#'
#' One row per LP constraint. Rows are enumerated per equation from the tuples
#' of the mapping named by `equation$domain`; an equation with no domain is
#' treated as a scalar and contributes a single row.
#'
#' Counting is **per equation**, which is what an LP needs. energyRt's
#' `model_size()` counts per *map* and therefore undercounts whenever one
#' mapping gates several equations.
#'
#' @param model A multimod model with data attached.
#' @param verbose Logical; report per-equation row counts.
#'
#' @param names Logical; add the readable `name` column — see
#'   [build_col_index()].
#' @param codes Store the index members as integer codes of a dictionary —
#'   see [build_col_index()]. The row index of an LP is coded with the
#'   dictionary of its column index.
#' @param skip Internal: names of equations that get no rows (definitions
#'   substituted at build time), or a named list by equation of `TRUE` (no
#'   rows) or a coded tuple table (`i1..iN`, the equation's index order) of
#'   the rows left out.
#'
#' @return A `data.table` with columns `i` (1-based row index), `symbol`,
#'   `name` (when `names = TRUE`), `i1`..`iN`, `sense` (`"=="`, `"<="`,
#'   `">="`) and `rhs` (`NA_real_` until coefficient extraction fills it).
#' @export
#' @examples
#' rows <- build_row_index(example_models$toy)
#' table(rows$symbol)
build_row_index <- function(model, verbose = FALSE, names = TRUE, codes = FALSE,
                            skip = NULL) {
  stopifnot(inherits(model, "multimod") || inherits(model, "mm_model"))
  eqs <- model$equations
  if (!length(eqs)) stop("Model has no equations.")
  codes <- .index_codes(codes)

  dim_names <- list()
  pieces <- vector("list", length(eqs))

  for (k in seq_along(eqs)) {
    e <- eqs[[k]]
    nm <- base::names(eqs)[k]
    sk <- if (is.list(skip)) skip[[nm]] else if (nm %in% skip) TRUE else NULL
    if (isTRUE(sk)) {
      if (verbose) message(sprintf("  %-30s %8d  (substituted)", nm, 0L))
      next
    }
    dn <- .domain_name(e$domain)
    if (is.na(dn)) {
      tp <- .dims_tuples(model, e$dims)
      if (is.null(tp)) {
        blk <- .scalar_block(nm, names = names) # genuinely scalar
      } else {
        if (!nrow(tp)) { # a set with no members
          if (verbose) message(sprintf("  %-30s %8d  (empty set)", nm, 0L))
          next
        }
        real <- attr(tp, "mm_dim_names")
        blk <- .symbol_block(tp, nm, names = names, codes = codes)
        data.table::setattr(blk, "dim_names", real)
      }
      # A domain that is an expression rather than a mapping filters the index
      # set (MathProg's `{r in R: test}`); keep the rows that satisfy it.
      if (!is.null(e$domain)) {
        keep <- .mx_filter_rows(e, blk, model, codes)
        n_in <- nrow(blk)
        blk <- blk[keep]
        data.table::setattr(blk, "dim_names", attr(tp, "mm_dim_names"))
        if (verbose) {
          message(sprintf(
            "  %-30s %8d  (%d of %d pass the condition)",
            nm, nrow(blk), nrow(blk), n_in
          ))
        }
        if (!nrow(blk)) next
      }
    } else {
      tp <- .symbol_tuples(model, e, nm, dn, codes)
      if (!nrow(tp)) { # empty map -> no rows at all
        if (verbose) message(sprintf("  %-30s %8d  (empty map %s)", nm, 0L, dn))
        next
      }
      blk <- .symbol_block(tp, nm, names = names, codes = codes)
    }
    dim_names[[nm]] <- attr(blk, "dim_names")
    if (is.data.frame(sk)) {
      # a substitution over part of the domain: the substituted tuples go
      n_in <- nrow(blk)
      blk <- blk[!sk, on = names(sk)]
      data.table::setattr(blk, "dim_names", dim_names[[nm]])
      if (n_in - nrow(blk) != nrow(sk)) {
        stop("build_row_index: ", nrow(sk) - (n_in - nrow(blk)), " tuple(s) to substitute ",
          "are not rows of '", nm, "'.",
          call. = FALSE
        )
      }
      if (verbose) message(sprintf("  %-30s %8d  (%d substituted)", nm, nrow(blk), nrow(sk)))
      if (!nrow(blk)) next
    }

    rel <- if (!is.null(e$relation) && nzchar(e$relation[1])) e$relation[1] else NA_character_
    if (is.na(rel)) {
      stop("Equation '", nm, "' has no relation; cannot determine constraint sense.")
    }
    data.table::set(blk, j = "sense", value = rel)
    data.table::set(blk, j = "rhs", value = NA_real_)
    pieces[[k]] <- blk
    if (verbose) message(sprintf("  %-30s %8d  %s", nm, nrow(blk), rel))
  }

  out <- .stack_index(pieces, "i", c("sense", "rhs"), codes)
  data.table::setattr(out, "dim_names", dim_names)
  out
}
