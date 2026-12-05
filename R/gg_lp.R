# The LP matrix as a picture: selection of a part of it by equation, variable,
# set element or position (`.lp_select()`), the non-zeros of that part with the
# names attached (`lp_cells()`), and the plot (`gg_lp()`).
#
# `gg_lp()` builds the figure, `autoplot()` returns it, `plot()` draws it.

.lp_object <- function(object, ...) {
  if (inherits(object, "mm_lp") || (is.list(object) && !is.null(object$A) &&
    !is.null(object$row_index) && !is.null(object$col_index))) {
    return(object)
  }
  if (inherits(object, "multimod") || inherits(object, "mm_model")) {
    return(model_to_lp(object, ...))
  }
  stop("`object` must be an LP from model_to_lp() or a multimod model.",
    call. = FALSE
  )
}

# Symbols picked by name; a single string that is not a symbol is a regular
# expression.
.lp_pick_symbols <- function(pick, have, arg) {
  if (is.null(pick)) {
    return(have)
  }
  pick <- as.character(pick)
  out <- if (length(pick) == 1L && !pick %in% have) {
    grep(pick, have, value = TRUE)
  } else {
    intersect(have, pick)
  }
  if (!length(out)) {
    stop("`", arg, "` matches no symbol of the matrix.", call. = FALSE)
  }
  out
}

# Which rows of an index table hold the given elements of a set. A symbol
# indexed twice by the set (`comm`, `comm.1`) is kept when either position
# matches; a symbol without the set is kept unless `strict`.
.lp_where <- function(idx, set, values, strict) {
  dn <- attr(idx, "dim_names")
  keep <- rep(!strict, nrow(idx))
  values <- as.character(values)
  found <- FALSE
  for (sym in names(dn)) {
    pos <- which(sub("\\.[0-9]+$", "", dn[[sym]]) == set)
    if (!length(pos)) next
    found <- TRUE
    at <- which(idx$symbol == sym)
    hit <- rep(FALSE, length(at))
    for (p in pos) hit <- hit | as.character(idx[[paste0("i", p)]][at]) %in% values
    keep[at] <- hit
  }
  list(keep = keep, found = found)
}

.lp_positions <- function(pos, n, arg) {
  if (is.null(pos)) {
    return(seq_len(n))
  }
  pos <- as.integer(pos)
  if (length(pos) == 2L && pos[1L] < pos[2L]) pos <- seq.int(pos[1L], pos[2L])
  pos <- pos[pos >= 1L & pos <= n]
  if (!length(pos)) stop("`", arg, "` selects nothing in 1..", n, ".", call. = FALSE)
  pos
}

# Rows and columns of the selection, in the order they are drawn.
.lp_select <- function(lp, equations = NULL, variables = NULL, where = NULL,
                       rows = NULL, cols = NULL, where_strict = FALSE,
                       order = "declared", order_by = NULL) {
  ri <- lp$row_index
  ci <- lp$col_index
  ii <- .lp_positions(rows, nrow(ri), "rows")
  jj <- .lp_positions(cols, nrow(ci), "cols")
  eqs <- .lp_pick_symbols(equations, unique(ri$symbol), "equations")
  vars <- .lp_pick_symbols(variables, unique(ci$symbol), "variables")
  ii <- ii[ri$symbol[ii] %in% eqs]
  jj <- jj[ci$symbol[jj] %in% vars]
  if (!length(ii)) stop("`rows` and `equations` have no row in common.", call. = FALSE)
  if (!length(jj)) stop("`cols` and `variables` have no column in common.", call. = FALSE)
  if (length(where)) {
    if (is.null(names(where)) || any(!nzchar(names(where)))) {
      stop("`where` must be a named list: set name = elements.", call. = FALSE)
    }
    for (s in names(where)) {
      wr <- .lp_where(ri, s, where[[s]], where_strict)
      wc <- .lp_where(ci, s, where[[s]], where_strict)
      if (!wr$found && !wc$found) {
        stop("`where`: no equation or variable is indexed by `", s, "`.", call. = FALSE)
      }
      ii <- ii[wr$keep[ii]]
      jj <- jj[wc$keep[jj]]
      if (!length(ii) || !length(jj)) {
        stop("`where`: `", s, "` leaves no ", if (!length(ii)) "row" else "column",
          " in the selection.",
          call. = FALSE
        )
      }
    }
  }
  if (identical(order, "set")) {
    if (is.null(order_by)) stop("`order = \"set\"` needs `order_by`, a set name.", call. = FALSE)
    ii <- .lp_order_set(ri, ii, order_by)
    jj <- .lp_order_set(ci, jj, order_by)
  }
  list(ii = ii, jj = jj)
}

# Inside each symbol, sort by the elements of one set; symbols stay in place.
.lp_order_set <- function(idx, at, set) {
  dn <- attr(idx, "dim_names")
  key <- rep(NA_character_, length(at))
  sym <- idx$symbol[at]
  for (s in unique(sym)) {
    p <- which(sub("\\.[0-9]+$", "", dn[[s]]) == set)
    if (!length(p)) next
    k <- sym == s
    key[k] <- as.character(idx[[paste0("i", p[1L])]][at[k]])
  }
  fam <- match(sym, unique(sym))
  at[order(fam, key, seq_along(at), na.last = TRUE)]
}

# Families (symbols) by their number of non-zeros, largest first.
.lp_order_nnz <- function(sym, n) {
  tot <- tapply(n, sym, sum)
  fam <- names(sort(tot, decreasing = TRUE))
  order(match(sym, fam), seq_along(sym))
}

# Set elements of an index table as columns named after the sets.
.lp_set_columns <- function(idx, at, prefix) {
  dn <- attr(idx, "dim_names")
  sym <- idx$symbol[at]
  out <- list()
  for (s in unique(sym)) {
    k <- which(sym == s)
    for (p in seq_along(dn[[s]])) {
      nm <- paste0(prefix, dn[[s]][p])
      if (is.null(out[[nm]])) out[[nm]] <- rep(NA_character_, length(at))
      out[[nm]][k] <- as.character(idx[[paste0("i", p)]][at[k]])
    }
  }
  out
}

#' The non-zeros of an LP matrix, or of a part of it
#'
#' One row per non-zero coefficient of the constraint matrix, with the equation
#' and the variable it belongs to and their set elements. The selection
#' arguments are those of [gg_lp()], which plots this table.
#'
#' @inheritParams gg_lp
#' @param drop_empty Drop the rows and columns of the selection that hold no
#'   non-zero. `NULL` (default) drops them when `equations`, `variables` or
#'   `where` narrows the matrix, and keeps them otherwise.
#' @param sets If `TRUE` (default), the set elements of each row and column
#'   are added as columns `eq.<set>` and `var.<set>`.
#'
#' @return A `data.table` with `row` and `col` (positions in the selection, in
#'   drawing order), `i` and `j` (positions in the full matrix), `value`,
#'   `equation`, `variable`, and the set columns. The attributes `nrow`,
#'   `ncol` and `full` give the size of the selection and of the matrix.
#' @export
#' @examples
#' lp <- model_to_lp(example_models$toy)
#' lp_cells(lp)
#' lp_cells(lp, equations = "eqCapLim", where = list(region = "north"))
lp_cells <- function(object, equations = NULL, variables = NULL, where = NULL,
                     rows = NULL, cols = NULL, where_strict = FALSE,
                     order = c("declared", "nnz", "set"), order_by = NULL,
                     drop_empty = NULL, sets = TRUE, ...) {
  lp <- .lp_object(object, ...)
  order <- match.arg(order)
  sel <- .lp_select(lp, equations, variables, where, rows, cols, where_strict,
    order = order, order_by = order_by
  )
  ii <- sel$ii
  jj <- sel$jj
  nz <- Matrix::summary(lp$A[ii, jj, drop = FALSE])
  if (is.null(drop_empty)) {
    drop_empty <- !is.null(equations) || !is.null(variables) || length(where) > 0L
  }
  if (isTRUE(drop_empty) && length(nz$i)) {
    kr <- sort(unique(nz$i))
    kc <- sort(unique(nz$j))
    nz$i <- match(nz$i, kr)
    nz$j <- match(nz$j, kc)
    ii <- ii[kr]
    jj <- jj[kc]
  }
  if (order == "nnz" && length(nz$i)) {
    pr <- .lp_order_nnz(lp$row_index$symbol[ii], tabulate(nz$i, length(ii)))
    pc <- .lp_order_nnz(lp$col_index$symbol[jj], tabulate(nz$j, length(jj)))
    nz$i <- match(nz$i, pr)
    nz$j <- match(nz$j, pc)
    ii <- ii[pr]
    jj <- jj[pc]
  }
  out <- data.table::data.table(
    row = nz$i, col = nz$j, i = ii[nz$i], j = jj[nz$j], value = nz$x,
    equation = lp$row_index$symbol[ii[nz$i]],
    variable = lp$col_index$symbol[jj[nz$j]]
  )
  if (isTRUE(sets) && nrow(out)) {
    rs <- .lp_set_columns(lp$row_index, ii, "eq.")
    cs <- .lp_set_columns(lp$col_index, jj, "var.")
    for (nm in names(rs)) data.table::set(out, j = nm, value = rs[[nm]][nz$i])
    for (nm in names(cs)) data.table::set(out, j = nm, value = cs[[nm]][nz$j])
  }
  data.table::setattr(out, "nrow", length(ii))
  data.table::setattr(out, "ncol", length(jj))
  data.table::setattr(out, "full", c(dim(lp$A), length(lp$A@x)))
  data.table::setattr(out, "row_symbol", lp$row_index$symbol[ii])
  data.table::setattr(out, "col_symbol", lp$col_index$symbol[jj])
  out[]
}

# Runs of one symbol along an axis: where each starts, ends and is labelled.
.lp_families <- function(sym) {
  r <- rle(sym)
  end <- cumsum(r$lengths)
  start <- end - r$lengths + 1L
  data.frame(symbol = r$values, start = start, end = end, mid = (start + end) / 2)
}

# Axis breaks for the families wide enough to carry a label.
.lp_axis <- function(fam, n, share = 0.02) {
  wide <- (fam$end - fam$start + 1L) >= share * n
  list(breaks = fam$mid[wide], labels = fam$symbol[wide])
}

#' Plot the LP matrix
#'
#' Draws the constraint matrix of a model: every non-zero coefficient at its
#' row (equation) and column (variable). The whole matrix or a part of it can
#' be drawn: the selection arguments narrow it by equation, by variable, by
#' the elements of a set or by position, and a new call with a narrower
#' selection is a zoom. A matrix too large to draw cell by cell is binned to a
#' grid.
#'
#' `gg_lp()` builds the figure; `autoplot()` returns the same figure and
#' `plot()` draws it. [lp_cells()] returns the table behind it.
#'
#' @param object An LP from [model_to_lp()] (also after [lp_presolve()]), or a
#'   model, from which the LP is built.
#' @param type `"cells"`: one mark per non-zero.
#' @param equations,variables Names of the equations (rows) and variables
#'   (columns) to keep. A single string that is not a name is used as a
#'   regular expression.
#' @param where A named list `set = elements`: only rows and columns indexed
#'   by those elements are kept, for example `list(region = "R1")`.
#' @param where_strict What happens to an equation or variable that is not
#'   indexed by a set named in `where`: kept (`FALSE`, the default) or dropped.
#' @param rows,cols Positions in the full matrix; two increasing numbers are a
#'   range, `c(from, to)`.
#' @param colour What the fill shows: the `"magnitude"` of the coefficient
#'   (the decade of its absolute value), its `"sign"`, the `"equation"` or the
#'   `"variable"` it belongs to, or `"none"`.
#' @param order The order of rows and columns: as `"declared"`; families of
#'   equations and variables by their number of non-zeros (`"nnz"`); or, inside
#'   each family, by the elements of the set named in `order_by` (`"set"`).
#' @param order_by A set name, for `order = "set"`.
#' @param bins The number of tiles along the longer side when the matrix is
#'   binned. `NULL` bins only a selection with more than `max_cells`
#'   non-zeros, to 300 tiles.
#' @param drop_empty Drop the rows and columns of the selection that hold no
#'   non-zero. `NULL` (default) drops them when `equations`, `variables` or
#'   `where` narrows the matrix, and keeps them otherwise.
#' @param max_cells The number of non-zeros past which the matrix is binned.
#' @param labels If `TRUE`, the axes name the equation and variable families
#'   and thin lines separate them.
#' @param ... Passed to [model_to_lp()] when `object` is a model.
#'
#' @return A `ggplot` object.
#' @export
#' @examples
#' lp <- model_to_lp(example_models$toy)
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   gg_lp(lp)
#'   gg_lp(lp, equations = "eqCapLim", where = list(region = "north"),
#'         colour = "sign")
#' }
gg_lp <- function(object, type = c("cells"),
                  equations = NULL, variables = NULL, where = NULL,
                  rows = NULL, cols = NULL, where_strict = FALSE,
                  colour = c("magnitude", "sign", "equation", "variable", "none"),
                  order = c("declared", "nnz", "set"), order_by = NULL,
                  bins = NULL, max_cells = 2e5, labels = TRUE,
                  drop_empty = NULL, ...) {
  .need_pkg("ggplot2", "gg_lp()")
  type <- match.arg(type)
  colour <- match.arg(colour)
  order <- match.arg(order)
  cells <- lp_cells(object,
    equations = equations, variables = variables,
    where = where, rows = rows, cols = cols, where_strict = where_strict,
    order = order, order_by = order_by, drop_empty = drop_empty,
    sets = FALSE, ...
  )
  nr <- attr(cells, "nrow")
  nc <- attr(cells, "ncol")
  full <- attr(cells, "full")
  fmt <- function(x) format(x, big.mark = " ", scientific = FALSE, trim = TRUE)
  subtitle <- sprintf("%s x %s, %s non-zeros", fmt(nr), fmt(nc), fmt(nrow(cells)))
  if (nr < full[1L] || nc < full[2L]) {
    subtitle <- paste0(subtitle, sprintf(
      " (of %s x %s, %s)", fmt(full[1L]), fmt(full[2L]), fmt(full[3L])
    ))
  }

  binned <- !is.null(bins) || nrow(cells) > max_cells
  if (binned) {
    nb <- if (is.null(bins)) 300L else as.integer(bins)
    per <- max(1L, ceiling(max(nr, nc) / nb))
    br <- (cells$row - 1L) %/% per
    bc <- (cells$col - 1L) %/% per
    key <- br * (nc %/% per + 1) + bc
    first <- !duplicated(key)
    g <- match(key, key[first])
    d <- data.frame(
      row = br[first] * per + (per + 1) / 2, col = bc[first] * per + (per + 1) / 2,
      n = tabulate(g, sum(first)),
      value = as.numeric(tapply(abs(cells$value), g, max))
    )
    if (!colour %in% c("magnitude", "none")) {
      message("gg_lp(): binned, so the fill is the number of non-zeros per tile.")
      colour <- "none"
    }
    subtitle <- paste0(subtitle, sprintf("; binned, %d x %d per tile", per, per))
  } else {
    per <- 1L
    d <- data.frame(
      row = cells$row, col = cells$col, value = cells$value,
      equation = cells$equation, variable = cells$variable
    )
  }

  # A cell is a tile while tiles stay visible; past that, a point of fixed
  # size, so a sparse matrix of any dimension still shows its pattern.
  span <- max(nr, nc) / per
  as_points <- span > 200
  both <- c("fill", "colour")
  mark <- function(mapping = NULL, ...) {
    if (as_points) {
      ggplot2::geom_point(mapping, shape = 15, size = max(0.25, min(1.2, 240 / span)), stroke = 0, ...)
    } else {
      ggplot2::geom_tile(mapping, width = per, height = per, linewidth = 0, ...)
    }
  }
  d$fill <- switch(colour,
    magnitude = {
      k <- pmin(pmax(floor(log10(abs(d$value))), -6), 6)
      factor(k, levels = seq(min(k), max(k)))
    },
    sign = ifelse(d$value < 0, "negative", "positive"),
    equation = , variable = factor(d[[colour]], levels = unique(d[[colour]])),
    none = if (binned) d$n else NA
  )
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$col, y = .data$row))
  filled <- ggplot2::aes(fill = .data$fill, colour = .data$fill)
  p <- switch(colour,
    magnitude = p + mark(filled) +
      ggplot2::scale_fill_viridis_d(
        name = if (binned) "largest |a|,\ndecade" else "|a|, decade",
        drop = FALSE, direction = -1, aesthetics = both
      ),
    sign = p + mark(filled) +
      ggplot2::scale_fill_manual(
        name = "sign", aesthetics = both,
        values = c(negative = "#C0392B", positive = "#1F618D")
      ),
    equation = , variable = p + mark(filled, show.legend = nlevels(d$fill) <= 12L) +
      ggplot2::scale_fill_viridis_d(name = colour, option = "turbo", aesthetics = both),
    none = if (binned) {
      p + mark(filled) +
        ggplot2::scale_fill_viridis_c(
          name = "non-zeros", trans = "log10", direction = -1, aesthetics = both
        )
    } else {
      p + mark(fill = "#2C3E50", colour = "#2C3E50")
    }
  )

  if (as_points && colour != "none") {
    key <- ggplot2::guide_legend(override.aes = list(size = 2.6))
    p <- p + ggplot2::guides(fill = key)
  }

  rf <- .lp_families(attr(cells, "row_symbol"))
  cf <- .lp_families(attr(cells, "col_symbol"))
  xmax <- ceiling(nc / per) * per + 0.5
  ymax <- ceiling(nr / per) * per + 0.5
  if (isTRUE(labels)) {
    ax <- .lp_axis(cf, nc)
    ay <- .lp_axis(rf, nr)
    if (nrow(rf) <= 80L && nrow(cf) <= 80L) {
      p <- p +
        ggplot2::geom_hline(
          yintercept = utils::head(rf$end, -1L) + 0.5,
          colour = "grey85", linewidth = 0.15
        ) +
        ggplot2::geom_vline(
          xintercept = utils::head(cf$end, -1L) + 0.5,
          colour = "grey85", linewidth = 0.15
        )
    }
    p <- p +
      ggplot2::scale_x_continuous(
        breaks = ax$breaks, labels = ax$labels, position = "top",
        limits = c(0.5, xmax), expand = c(0, 0)
      ) +
      ggplot2::scale_y_reverse(
        breaks = ay$breaks, labels = ay$labels,
        limits = c(ymax, 0.5), expand = c(0, 0)
      )
  } else {
    p <- p +
      ggplot2::scale_x_continuous(
        position = "top", limits = c(0.5, xmax), expand = c(0, 0)
      ) +
      ggplot2::scale_y_reverse(limits = c(ymax, 0.5), expand = c(0, 0))
  }
  p +
    ggplot2::labs(
      x = if (isTRUE(labels)) "variables" else "column",
      y = if (isTRUE(labels)) "equations" else "row", subtitle = subtitle
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(colour = "grey60", fill = NA, linewidth = 0.3),
      axis.ticks = ggplot2::element_blank(),
      axis.text.x.top = ggplot2::element_text(angle = 90, hjust = 0, vjust = 0.5),
      legend.key.size = ggplot2::unit(9, "pt")
    )
}

#' @rdname gg_lp
#' @param x An LP from [model_to_lp()].
#' @export
plot.mm_lp <- function(x, ...) {
  print(gg_lp(x, ...))
  invisible(x)
}

#' @rdname gg_lp
#' @exportS3Method ggplot2::autoplot
autoplot.mm_lp <- function(object, ...) gg_lp(object, ...)

#' @export
print.mm_lp <- function(x, ...) {
  nz <- length(x$A@x)
  cat(sprintf(
    "LP matrix: %s rows x %s columns, %s non-zeros (%s)\n",
    format(nrow(x$A), big.mark = " "), format(ncol(x$A), big.mark = " "),
    format(nz, big.mark = " "), if (isTRUE(x$maximum)) "maximise" else "minimise"
  ))
  cat(sprintf(
    "  %d equation families, %d variable families; objective: %s\n",
    length(unique(x$row_index$symbol)), length(unique(x$col_index$symbol)),
    if (is.null(x$objective_symbol)) "?" else x$objective_symbol
  ))
  cat("  fields: ", paste(names(x), collapse = ", "), "\n", sep = "")
  invisible(x)
}
