#' Return a fallback value when the left-hand side is NULL.
#'
#' Shared null-coalescing operator used across the package (e.g. chaid.R,
#' build_catboost.R). Kept here rather than relying on an rlang import so the
#' definition has a single, stable home.
#'
#' @param x Value to inspect.
#' @param y Fallback value returned when `x` is NULL.
#' @return `x` unless it is NULL, otherwise `y`.
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

#' Column name parser
#' This function is from https://github.com/tidyverse/broom/blob/master/R/utilities.R
#' @export
col_name <- function(x, default = stop("Please supply column name", call. = FALSE)) {
  if (is.character(x))
    return(x)
  if (identical(x, quote(expr = )))
    return(default)
  if (is.name(x))
    return(as.character(x))
  if (is.null(x))
    return(x)
  stop("Invalid column specification", call. = FALSE)
}

#' Simple cast wrapper that spreads columns which is choosed as row and col into matrix.
#' Note that working on data frame with group_by is not supported.
#' @param data Data frame to cast
#' @param row Column name to be used as row
#' @param col Column name to be used as column
#' @param val Column name to be used as value. Default is number of rows
#' @param fun.aggregate Aggregate function for duplicated row and col
#' @param fill Values to fill NA.
#' @param time_unit Unit of time to aggregate key_col if key_col is Date or POSIXct#' @param time_unit Unit of time to aggregate key_col if key_col is Date or POSIXct. NULL doesn't aggregate.
#' @param na.rm If NA in val should be removed
#' @export
simple_cast <- function(data, row, col, val=NULL, fun.aggregate=mean, fill=0, time_unit=NULL, na.rm = FALSE) {
  loadNamespace("reshape2")
  loadNamespace("tidyr")

  if (!row %in% colnames(data)) {
    stop(paste0(row, " is not in column names"))
  }

  if (!col %in% colnames(data)) {
    stop(paste0(col, " is not in column names"))
  }

  # noraml na causes error in reshape2::acast so it has to be NA_real_
  if (is.na(fill)) {
    fill <- NA_real_
  }

  if (!is.null(val) && na.rm) {
    data <- data %>%
      dplyr::filter(!is.na(!!as.symbol(val)))
  }

  # remove NA from row and column
  data <- tidyr::drop_na(data, !!rlang::sym(row), !!rlang::sym(col))

  if ((inherits(data[[row]], "Date") ||
      inherits(data[[row]], "POSIXct")) &&
      !is.null(time_unit)) {
    data[[row]] <- lubridate::floor_date(data[[row]], unit = time_unit)
  }

  # validation
  uniq_row <- unique(data[[row]], na.rm=TRUE)
  uniq_col <- unique(data[[col]], na.rm=TRUE)
  suppressWarnings({
    # length(uniq_row)*length(uniq_col) become NA if it exceeds 2^31
    if (is.na(length(uniq_row)*length(uniq_col))) {
      # The number of data is supported under 2^31 by reshape2::acast
      stop("Data is too large to make a matrix for calculation.")
    }
  })

  fml <- as.formula(paste0("`", row, "`~`", col, "`"))
  if (is.null(val)) {
    # use sparse = TRUE and as.matrix because xtabs returns table object with occurance and it causes error in kmeans
    mat <- xtabs(as.formula(paste0("~", "`", row , "`", "+", "`", col, "`")), data = data, sparse = TRUE) %>%  as.matrix()
    mat[mat == 0] <- fill
    mat
  } else {
    if(!val %in% colnames(data)){
      stop(paste0(val, " is not in column names"))
    }
    #data %>%  reshape2::acast(fml, value.var=val, fun.aggregate=fun.aggregate, fill=fill)
    df <- data %>% dplyr::group_by(!!rlang::sym(row), !!rlang::sym(col))
    # TODO: handle name conflict with .temp_value_col and group cols.
    # NAs in val column is already filtered out, and we don't need to add na.rm = TRUE to fun.aggregate.
    df <- df %>% dplyr::summarize(.temp_value_col=fun.aggregate(!!rlang::sym(val)))
    # NAs in col column is already filtered out and we don't need to handle it.
    df <- df %>% dplyr::ungroup() %>% tidyr::spread(key = !!rlang::sym(col), value = .temp_value_col, fill=fill)

    df <- df %>% tibble::column_to_rownames(var=row)
    x <- df %>% as.matrix()
  }
}

#' Cast data to sparse matrix by choosing row and column from a data frame
#' @param count If val is NULL and count is TRUE, the value becomes count of the row and col set. Otherwise, it's binary data of row and col set.
#' @export
sparse_cast <- function(data, row, col, val=NULL, fun.aggregate=sum, count = FALSE) {
  loadNamespace("dplyr")
  loadNamespace("tidyr")
  loadNamespace("Matrix")

  if(!row %in% colnames(data)){
    stop(paste0(row, " is not in column names"))
  }

  if(!col %in% colnames(data)){
    stop(paste0(col, " is not in column names"))
  }

  # remove NA from row and col
  data <- tidyr::drop_na(data, !!rlang::sym(row), !!rlang::sym(col))

  if(is.null(val)){
    # if there's no value column, it creates binary sparse matrix.
    row_fact <- as.factor(data[[row]])
    col_fact <- as.factor(data[[col]])
    if(count){
      sparseMat <- xtabs(as.formula(paste0("~", "`", row , "`", "+", "`", col, "`")), data = data, sparse = TRUE)
    } else {
      sparseMat <- Matrix::sparseMatrix(
        i = as.integer(row_fact),
        j = as.integer(col_fact),
        dims = c(length(levels(row_fact)), length(levels(col_fact))),
        dimnames = list(levels(row_fact), levels(col_fact))
        )
    }
  } else {
    if(!val %in% colnames(data)){
      stop(paste0(val, " is not in column names"))
    }
    # Basic behaviour of Matrix::sparseMatrix is sum.
    # If fun.aggregate is different, it should be aggregated by it.
    if(!identical(fun.aggregate, sum)){
      # aggregate duplicated row and col pairs using fun.aggregate
      data <- dplyr::group_by(data, !!!rlang::syms(c(row, col))) %>%
        dplyr::summarise(!!rlang::sym(val) := fun.aggregate(!!rlang::sym(val)), .groups = "drop")
    }

    row_fact <- as.factor(data[[row]])
    col_fact <- as.factor(data[[col]])

    na_index <- is.na(data[[val]])
    zero_index <- data[[val]] == 0

    valid_index <- na_index | !zero_index

    sparseMat <- Matrix::sparseMatrix(
      i = as.integer(row_fact[valid_index]),
      j = as.integer(col_fact[valid_index]),
      x = as.numeric(data[[val]][valid_index]),
      dims = c(length(levels(row_fact)), length(levels(col_fact))),
      dimnames = list(levels(row_fact), levels(col_fact))
      )
  }

  sparseMat
}

#' as.matrix from select argument or cast by three columns
#' @export
to_matrix <- function(df, select_dots, by_col=NULL, key_col=NULL, value_col=NULL, fill=0, fun.aggregate=mean) {
  should_cast <- !(is.null(by_col) & is.null(key_col) & is.null(value_col))
  if(should_cast) {
    if(is.null(by_col) | is.null(key_col) | is.null(value_col)){
      stop("all by, key and value should be defined")
    }
    simple_cast(
      df,
      by_col,
      key_col,
      value_col,
      fun.aggregate = fun.aggregate,
      fill=fill,
      na.rm = TRUE
    )
  } else {
    loadNamespace("dplyr")
    # dplyr::select_() removed in dplyr 1.2; select column list via tidyeval
    if (is.character(select_dots)) {
      dplyr::select(df, dplyr::all_of(select_dots)) %>% as.matrix()
    } else {
      dplyr::select(df, !!!select_dots) %>% as.matrix()
    }
  }
}

#' Gather only right upper half of matrix - where row_num > col_num
#' @param mat Matrix to be converted to data frame
#' @param names Dimension names of input matrix
#' @param diag If diagonal values should be returned
#' @param cnames Column names of output
#' @param na.rm If NA should be removed from the result
#' @param zero.rm If 0 should be removed from the result
#' @export
upper_gather <- function(mat, names=NULL, diag=NULL, cnames = c("Var1", "Var2", "value"), na.rm = TRUE, zero.rm = TRUE) {
  loadNamespace("Matrix")
  if(is.vector(mat)){
    # This is basically for dist function
    # It provides numeric vector of upper half

    # Calculate the side of matrix
    dim_size <- sqrt(2*length(mat)+1/4)+1/2
    if(is.null(names)){
      names <- seq(dim_size)
    } else {
      if(length(names) != dim_size){
        stop("number of names doesn't match matrix dimension")
      }
    }

    # Build the long form directly, without ever allocating an n x n matrix.
    # The previous implementation created a dense n x n triangular matrix, its
    # row()/col() index matrices, a logical mask, a transpose, and a data frame
    # copy inside mat_to_df. That is 6 n x n allocations (about 60 * n^2 bytes),
    # which is what made this the dominant cost of the pairwise functions.
    #
    # Output contract that is reproduced here exactly:
    #   - one row per cell of the full n x n grid, in row major order, so the
    #     first name varies slowly and the second name varies fast
    #   - the value is filled only on the strict upper half (i < j); the rest
    #     stays NA unless diag is given
    #   - stats::dist stores the lower half in column major order, which is the
    #     same sequence as the upper half in row major order, so the values of
    #     mat are placed in their original order
    n <- length(names)
    names_chr <- as.character(names)

    value <- rep(NA_real_, n * n)
    if (n >= 2L) {
      # i is the slow index, j the fast one, over the strict upper half
      i <- rep.int(seq_len(n - 1L), times = (n - 1L):1L)
      j <- sequence(nvec = (n - 1L):1L, from = 2:n)
      value[(i - 1L) * n + j] <- as.numeric(mat)
    }
    if(!is.null(diag)){
      # fill diagonal elements
      value[seq.int(from = 1L, by = n + 1L, length.out = n)] <- rep(diag, length.out = n)
    }

    var1 <- rep(names_chr, each = n)
    var2 <- rep.int(names_chr, times = n)

    # mat_to_df() applies na.rm first and zero.rm after it; both keep the row
    # order, so a single combined mask gives the same result.
    keep <- NULL
    if(na.rm){
      keep <- !is.na(value)
    }
    if(zero.rm){
      not_zero <- is.na(value) | value != 0
      keep <- if(is.null(keep)) not_zero else keep & not_zero
    }
    if(!is.null(keep)){
      var1 <- var1[keep]
      var2 <- var2[keep]
      value <- value[keep]
    }

    df <- tibble::tibble(Var1 = var1, Var2 = var2, value = value)
    colnames(df) <- cnames
    df
  } else {
    # diag can be NULL or FALSE
    if(is.null(diag)){
      diag <- FALSE
    }
    # use transpose and lower tri to make output order clean
    tmat <- Matrix::t(mat)
    c_names <- colnames(tmat)
    r_names <- rownames(tmat)
    if(is.null(c_names)){
      c_names <- seq(ncol(tmat))
    }
    if(is.null(r_names)){
      r_names <- seq(nrow(tmat))
    }

    if(zero.rm){
      # remove 0. tmat != 0 keeps a sparse matrix sparse, so this stays cheap.
      ind_mat <- tmat != 0
      # preserve NA if na.rm is FALSE
      if(!na.rm){
        ind_mat <- is.na(ind_mat) | ind_mat
      }
      # get indice of matrix
      ind <- Matrix::which(ind_mat, arr.ind = TRUE)

      # remove duplicated pairs
      # by comparing indice
      filtered <- if(diag) {
        ind[ind[,2] <= ind[,1], ]
      } else {
        ind[ind[,2] < ind[,1], ]
      }

      # when there is only one index pairs,
      # filtered becomes a vector, not matrix
      # but matrix is expected later
      # so should be converted to matrix with
      # one row
      if(is.vector(filtered)){
        filtered <- t(as.matrix(filtered))
      }
    } else {
      # zero.rm FALSE means "keep the zeros too", so every cell is selected and
      # na.rm cannot remove anything either. The previous implementation spelled
      # that out as is.na(tmat) | !is.na(tmat), an all TRUE matrix of the same
      # shape, and then called which() on it, which materialises every one of
      # the n^2 cells (for a sparse input it even forces the sparse class to
      # store all of them) and builds an n^2 x 2 index matrix on top.
      # The selected indices are known in closed form, so build only the half
      # that survives the row/column comparison below.
      # Matrix::which(, arr.ind = TRUE) walks in column major order, so the
      # pairs are ordered by column and then by row, which is reproduced here.
      n_row <- nrow(tmat)
      n_col <- ncol(tmat)
      col_seq <- seq_len(n_col)
      first_row <- if(diag) col_seq else col_seq + 1L
      counts <- pmax(n_row - first_row + 1L, 0L)
      has_any <- counts > 0L
      filtered <- cbind(
        row = sequence(nvec = counts[has_any], from = first_row[has_any]),
        col = rep.int(col_seq[has_any], times = counts[has_any])
      )
    }

    # this creates pairs of row and column indices
    # make a vector of upper half of matrix
    row <- r_names[filtered[,1]]
    col <- c_names[filtered[,2]]
    val <- tmat[filtered]
    df <- data.frame(
      Var1=col,
      Var2=row,
      value=val, stringsAsFactors = F)
    colnames(df) <- cnames
    df
  }
}

#' prevent conflict of 2 character vectors and avoid it by adding .new to elements in the second
#' @export
avoid_conflict <- function(origin, new, suffix = ".new") {
  conflict <- new %in% origin
  while(any(conflict)){
    new[conflict] <- paste(new[conflict], suffix, sep="")
    conflict <- new %in% origin
  }
  new
}

#' check grouped column
#' @export
grouped_by <- function(df){
  dplyr::group_vars(df)
}

#' matrix to dataframe with gathered form
#' @param mat Matrix to be converted to data frame
#' @param cnames Column names of output
#' @param na.rm If NA should be removed from the result
#' @param zero.rm If 0 should be removed from the result
#' @param diag If diagonal values should be returned
#' @export
mat_to_df <- function(mat, cnames=NULL, na.rm=TRUE, zero.rm = TRUE, diag=TRUE) {
  # Set column names. Without it, values of the second column of the output df
  # would be "V1", "V2", ... instead of "1", "2".
  if (is.null(colnames(mat))) {
    colnames(mat) <- 1:dim(mat)[2]
  }
  df <- as.data.frame(mat) %>%
    tibble::rownames_to_column(".Var2.temp") %>% # The column name .Var2.temp is to avoid name conflict as much as possible.
    tidyr::pivot_longer(-.Var2.temp, names_to="Var1", values_to="value", values_drop_na = na.rm) %>%
    dplyr::rename(Var2 = .Var2.temp)

  if(zero.rm){
    df <- df[is.na(df[[3]]) | df[[3]] != 0, ]
  }

  if(!diag){
    df <- df[df[[1]]!=df[[2]],]
  }

  if(!is.null(cnames)){
    colnames(df) <- cnames
  }

  if (!is.character(df[[1]])) { # Can be a factor. Also can be integer if the origin column name was number.
    df[[1]] <- as.character(df[[1]])
  }

  if (!is.character(df[,2])) { # Can be a factor. Also can be integer if the origin column name was number.
    df[[2]] <- as.character(df[[2]])
  }

  df
}

#' Cast the vector to the same type as the original.
to_same_type <- function(vector, original) {
  if(is.null(original)){
    vector
  }
  else if(is.factor(original)) {
    if(all(vector[!is.na(vector)] %in% levels(original))){
      # if original is factor and vector has all values,
      # should return factor with same levels
      factor(vector, levels = levels(original))
    } else {
      as.factor(vector)
    }
  } else if(is.integer(original)) {
    as.integer(vector)
  } else if(inherits(original, "Date")) {
    # when original data is Date.
    # if the column is wrapped with lubridate function, it's possible that data is converted to numeric like year
    # and character like month name. For these cases, it fails with "character string is not in a standard unambiguous format" error
    # so fallback to original value.
    tryCatch({as.Date(vector, tz = lubridate::tz(original))},
              error = function(e){
                vector
              }
    )
  } else if(inherits(original, "POSIXct")) {
    # when original data is POSIXct
    # if the column is wrapped with lubridate function, it's possible that data is converted to numeric like year
    # and character like month name. For these cases, it fails with "character string is not in a standard unambiguous format" error
    # so fallback to original value.
    tryCatch({ as.POSIXct(vector, tz = lubridate::tz(original))},
             error = function(e) {
               vector
             }
    )
  } else if (is.numeric(original)) {
    as.numeric(vector)
  } else if(is.character(original)) {
    as.character(vector)
  } else if (is.logical(original)) {
    as.logical(vector)
  }
}

#' floor with digits argument.
#' @export
floor <- function(x, digits = 0) {
  if (digits == 0) {
    base::floor(x)
  }
  else {
    base::floor(x * 10^digits) / 10^digits
  }
}

#' ceiling with digits argument.
#' @export
ceiling <- function(x, digits = 0) {
  if (digits == 0) {
    base::ceiling(x)
  }
  else {
    base::ceiling(x * 10^digits) / 10^digits
  }
}

#' Round numbers with a configurable rule for halves.
#'
#' Masks base::round. How a value exactly halfway between two candidates is
#' rounded comes from getOption("exploratory.round_mode"):
#' \itemize{
#'   \item "half_up" (default): halves go away from zero, 2.5 -> 3, -2.5 -> -3.
#'     Same results as janitor::round_half_up, so 2.675 -> 2.68 at 2 digits.
#'   \item "half_down": halves go toward zero, 2.5 -> 2, -2.5 -> -2.
#'   \item "half_even": base::round (IEC 60559, banker's rounding).
#' }
#' Any other option value (unset, NA, NULL, length != 1, unknown name) means "half_up".
#' Negative numbers are rounded by magnitude, as base::round does.
#' Integer, Date, POSIXct, difftime and other classed or non-double input is passed to base::round.
#' @param x Numeric vector.
#' @param digits Integer number of decimal places (negative allowed, may be a vector).
#' @param ... Passed to base::round for non-double or classed input, e.g. units = "mins" for POSIXct.
#' @export
round <- function(x, digits = 0, ...) {
  mode <- .exploratory_round_mode()
  if (mode == "half_even" || !is.double(x) || is.object(x)) {
    # Call base::round the way the caller did: round.POSIXt has no `digits` formal, so passing
    # the default digits = 0 along would fail for a bare round(<POSIXct>).
    return(if (missing(digits)) base::round(x, ...) else base::round(x, digits, ...))
  }
  n <- max(length(x), length(digits))
  if (length(x) == 0 || length(digits) == 0) {
    return(base::round(x, digits))
  }
  keep_attributes <- length(x) == n
  if (!keep_attributes) {
    x <- rep_len(x, n)
  }
  # Same digits handling as base::round: nearest integer, clamped to what a double can express.
  d <- rep_len(pmax(pmin(floor(digits + 0.5), 308), -308), n)
  eps <- sqrt(.Machine$double.eps)
  # A value is rounded up when its fractional part, after scaling to whole units, reaches the
  # threshold. This is janitor::round_half_up's trunc(z + 0.5 + eps) rewritten on the fraction,
  # which is exact; adding eps to z itself loses it to float spacing once z > ~1e8.
  # half_down is the mirror image: the fudge goes the other way so exact halves round toward zero.
  threshold <- if (mode == "half_down") 0.5 + eps else 0.5 - eps
  p <- 10^abs(d)
  shrink <- d < 0
  any_shrink <- isTRUE(any(shrink))
  ax <- abs(x)
  # Negative digits divide by a power of ten instead of multiplying by 10^-k, which is not exact.
  z <- if (any_shrink) ifelse(shrink, ax / p, ax * p) else ax * p
  whole <- floor(z)
  z <- whole + ((z - whole) >= threshold)
  res <- if (any_shrink) ifelse(shrink, z * p, z / p) else z / p
  res <- res * sign(x)
  # NA, NaN, Inf, and values whose scaled form overflows are returned as they are, as base::round does.
  unscalable <- !is.finite(res)
  if (any(unscalable, na.rm = TRUE)) {
    res[unscalable] <- x[unscalable]
  }
  # NA digits give NA, like base::round.
  res[is.na(d)] <- NA_real_
  if (keep_attributes) {
    attributes(res) <- attributes(x)
  }
  res
}

# The effective rounding rule: the exploratory.round_mode option, or "half_up" when it is
# unset or not one of the supported names.
.exploratory_round_mode <- function() {
  mode <- getOption("exploratory.round_mode", "half_up")
  if (!is.character(mode) || length(mode) != 1 || is.na(mode) || !(mode %in% c("half_up", "half_down", "half_even"))) {
    mode <- "half_up"
  }
  mode
}

#' Not %in% function
#' @export
`%nin%` <- function (x, table) match(x, table, nomatch = 0L) == 0L

#' get number of elements in list data type column for each row
#' @export
list_n <- function(column) {
  sapply(column, length)
}

#' extract elements from each row of list type column or data frame type column
#' @export
list_extract <- function(column, position = 1, rownum = 1) {

  if(position==0){
    stop("position 0 is not supported")
  }

  if(is.data.frame(column[[1]])){
    if(position<0){
      sapply(column, function(column) {
        index <- ncol(column) + position + 1
        if(is.null(column[rownum, index]) | index <= 0) {
          # column[rownum, position] still returns data frame if it's minus, so position < 0 should be caught here
          NA
        } else {
          column[rownum, index][[1]]
        }
      })
    } else {
      sapply(column, function(column) {
        if(is.null(column[rownum, position])) {
          NA
        } else {
          column[rownum, position][[1]]
        }
      })
    }
  } else {
    if(position<0){
      sapply(column, function(column) {
        index <- length(column) + position + 1
        if(index <= 0){
          # column[rownum, position] still returns data frame if it's minus, so position < 0 should be caught here
          NA
        } else {
          column[index]
        }
      })
    } else {
      sapply(column, function(column) {
        column[position]
      })
    }
  }
}

#' convert list column into text column
#' @export
list_to_text <- function(column, sep = ", ") {
  loadNamespace("stringr")
  ret <- sapply(column, function(x) {
    ret <- stringr::str_c(stringr::str_replace_na(x), collapse = sep)
    if(identical(ret, character(0))){
      # if it's character(0). Not too sure if this would still happen now that we do str_replace_na first.
      NA
    } else {
      ret
    }
  })
  as.character(ret)
}

#' concatinate vectors in a list
#' @export
list_concat <- function(..., collapse = FALSE) {
  lists <- list(...)

  # size of each list
  lengths <- lapply(lists, function(arg){
    length(arg)
  })

  max_index <- which.max(lengths)

  ret <- lapply(seq(lengths[[max_index]]), function(index) {
    val <- unlist(lapply(lists, function(arg){
      arg[[index]]
    }))
  })

  if(collapse){
    ret <- list(unlist(ret))
  }

  ret
}

#' wrapper around sample_n to avoid error caused by fewer rows than size.
#' @export
sample_rows <- function(df, size, seed = NULL, ...) {
  if(!is.null(seed)) {
    set.seed(seed)
  }

  # To evaluate size for each group rather than for entire data frame, just like dplyr::sample_n does, loop through groups by nest/mutate/unnest.
  grouped_cols <- grouped_by(df)
  if (length(grouped_cols) > 0) {
    nested <- df %>% tidyr::nest(.temp.data=-(!!grouped_cols)) #TODO: avoid possibility of column name conflict between .temp.data and group_by columns.
  } else {
    nested <- df %>% tidyr::nest(.temp.data=everything()) # Without .temp.data=everything(), warning is displayed.
  }

  ret <- nested %>% dplyr::mutate(.temp.data = purrr::map(.temp.data, function(df) {
    if (!is.null(size) && nrow(df) > size) {
      slice_sample(df, n = size, ...)
    }
    else {
      df
    }
  }))

  ret <- ret %>% tidyr::unnest(cols=.temp.data)
  # For some reason, the output after unnest has group_by columns whose order is reverted.
  # ungroup, group_by is to set the order of group_by columns back to the original.
  if (length(grouped_cols) > 0) {
    ret <- ret %>% dplyr::ungroup() %>% dplyr::group_by(!!!rlang::syms(grouped_cols))
  }
  ret
}

#' replace sequence of spaces or periods with
#' single space or period, then trim spaces on both ends.
#' @export
str_clean <- function(words){
  # change \n, \t into space
  words <- stringr::str_replace_all(words, "\n|\t", " ")
  # change continuous spaces into one space
  words <- stringr::str_replace_all(words, " +", " ")
  # change continuous period into one period
  words <- stringr::str_replace_all(words, "\\.\\.+", ".")
  # remove spaces on the both side
  words <- stringr::str_trim(words)
}

#' count word patterns
#' @export
str_count_all <- function(text, patterns, remove.zero = TRUE) {
  # string count for each pattern list
  lapply(text, function(text_elem) {
    countList <- lapply(patterns, function(pattern) {
      stringr::str_count(text_elem, pattern)
    })
    count <- as.numeric(countList)
    # if remove.zero is FALSE, it returns all element
    return_elem <- (!remove.zero | count > 0)
    data.frame(.count=count[return_elem], .pattern=patterns[return_elem], stringsAsFactors = FALSE)
  })
}

#' Normalize characters in the text according to Unicode Normalization Forms.
#' This is a wrapper around stringi::stri_trans_nfkc to give it a user-friendly name.
#' @export
str_normalize <- function(text) {
  stringi::stri_trans_nfkc(text)
}

#' convert df to numeric matrix
#' @param colnames Vector of column names or lazy dot for select arg. ex:lazyeval::lazy_dots(...)
as_numeric_matrix_ <- function(df, columns) {
  loadNamespace("dplyr")

  orig_mat <- df[, columns, drop = FALSE] %>%
    as.matrix()

  ret <- orig_mat %>%
    as.numeric() %>%
    matrix(nrow = nrow(df))
  # set colnames because re-constructing matrix by as.numeric eraces column names
  colnames(ret) <- colnames(orig_mat)
  ret
}

#' evaluate select argument
#' @param dots Lazy dot for select arg. ex:lazyeval::lazy_dots(...)
#' @param excluded Excluded column names
#' @export
evaluate_select <- function(df, .dots, excluded = NULL) {
  loadNamespace("dplyr")
  tryCatch({
    exprs <- lapply(.dots, rlang::parse_expr)
    ret <- setdiff(colnames(dplyr::select(df, !!!exprs)), excluded)
    if(length(ret) == 0){
      stop("no column selected")
    }
    ret
  }, error = function(e){
    loadNamespace("stringr")
    if(any(stringr::str_detect(e$message, "not found"))) {
      stop("undefined columns selected")
    }
    stop(e$message)
  })
}

#' re-build arguments of a function as string
#' @param call This expects returned value from match.call()
#' @param exclude Argument names that should be excluded for expansion
#' @export
expand_args <- function(call, exclude = c()) {
  excluded <- call[!names(call) %in% exclude]
  args <- excluded[-1]
  if (is.null(args)) {
    ""
  } else {
    names(args) <- names(excluded[-1])
    arg_char <- paste(vapply(seq(length(args)) , function(index) {
      arg_name <- names(args)[[index]]
      arg_value <- if(is.character(args[[index]])) paste0('"', as.character(args[index]), '"') else as.character(args[index])
      if(is.null(arg_name)) {
        arg_value
      } else if(arg_name == ""){
        # this have to be separated from is.null because is.null(arg_name) | arg_name == "" returns logical(0)
        arg_value
      } else {
        paste0(arg_name, " = ", arg_value , "")
      }
    }, FUN.VALUE = ""), collapse = ", ")
  }
}

#' Number of distinct values up to which a numeric (or date) target is stratified on its own values.
#' More distinct values than this are cut into STRATIFY_NUMERIC_BINS quantile bins.
STRATIFY_MAX_DISCRETE_VALUES <- 10

#' Number of equal-count quantile bins used to stratify a numeric (or date) target with many distinct values.
STRATIFY_NUMERIC_BINS <- 5

#' Assign every element of a vector to a stratum id (1..K) for stratified sampling.
#'
#' logical / character / factor values are their own strata. numeric and date values are their own
#' strata when there are at most STRATIFY_MAX_DISCRETE_VALUES distinct values (e.g. a 0/1 status column
#' or a 1-10 rating); otherwise they are cut into STRATIFY_NUMERIC_BINS equal-count quantile bins
#' (dplyr::ntile). NA is its own stratum in every case.
#' @param y A vector to stratify on.
#' @return An integer vector of the same length as y with the stratum id of each element.
#' @noRd
stratum_ids_for_sampling <- function(y) {
  key <- as.character(y)
  if (is.numeric(y) || inherits(y, c("Date", "POSIXt"))) {
    # ntile() splits tied values across bins by position, so few-valued numerics keep their values as strata.
    if (dplyr::n_distinct(y, na.rm = TRUE) > STRATIFY_MAX_DISCRETE_VALUES) {
      key <- dplyr::ntile(y, STRATIFY_NUMERIC_BINS)
    }
  }
  # match() maps NA to NA's own position, so NA forms one stratum like any other value.
  match(key, unique(key))
}

#' Pick test row indices so that every stratum contributes in proportion to its size.
#'
#' The total test size is floor(n * rate), the same as the plain random split. Strata with a single row
#' cannot be split, so when there are two or more of them they are pooled into one combined stratum
#' first; the pool then takes its proportional share like any other stratum (a lone single-row stratum
#' is left as it is). The total is divided among strata by the largest remainder method on n_k * rate;
#' strata with equal remainders are ranked by a random priority drawn from the seed, so which of them gets
#' the extra row does not depend on the order of the rows (as in scikit-learn's stratified split).
#' While rows are being divided, every stratum keeps at least one training row (its allocation is capped
#' at n_k - 1). If the capped allocation still falls short of floor(n * rate) (only when a lone
#' single-row stratum is left, or at a very high rate), the shortfall is filled by drawing uniformly at
#' random from the rows not yet selected, lifting the cap. The size is below floor(n * rate) only if reaching it would empty the
#' training set (rate >= 1). All per-stratum work is done in one pass over the rows, so the cost is
#' linear in the number of rows plus strata.
#' @param strata Integer stratum id per row (see stratum_ids_for_sampling).
#' @param rate Fraction of rows to put in the test set.
#' @return Sorted integer vector of test row indices.
#' @noRd
sample_stratified_index <- function(strata, rate) {
  n <- length(strata)
  total <- floor(n * rate)
  # Relabel to 1..K in ascending id order, then pool the single-row strata (if there are two or more).
  strata <- match(strata, sort(unique(strata)))
  single_row <- tabulate(strata)[strata] == 1L
  if (sum(single_row) >= 2) {
    strata[single_row] <- max(strata) + 1L
    strata <- match(strata, sort(unique(strata)))
  }
  group_sizes <- tabulate(strata)
  exact <- group_sizes * rate
  # Cap at n_k - 1 so a stratum is never entirely moved to the test set.
  cap <- group_sizes - 1
  alloc <- pmin(floor(exact), cap)
  # Rounded so that remainders equal in exact arithmetic (0.6 vs 3 * 0.2) tie despite floating point noise.
  remainder <- base::round(exact - floor(exact), 9)
  # Ties on the remainder are broken uniformly at random (a random priority per stratum), never by class order.
  tie_break <- sample.int(length(group_sizes))

  # Floating point can make the sum of per-stratum floors exceed floor(n * rate) by one. Trim it.
  while (sum(alloc) > total) {
    trimmable <- which(alloc > 0)
    drop_at <- trimmable[order(remainder[trimmable], tie_break[trimmable])][1]
    alloc[drop_at] <- alloc[drop_at] - 1
  }

  # Hand out the leftover rows by largest remainder, only to strata that still have room.
  left <- total - sum(alloc)
  while (left > 0) {
    with_room <- which(alloc < cap)
    if (length(with_room) == 0) break
    by_remainder <- with_room[order(-remainder[with_room], tie_break[with_room])]
    chosen <- by_remainder[seq_len(min(left, length(by_remainder)))]
    alloc[chosen] <- alloc[chosen] + 1
    left <- left - length(chosen)
  }

  # Row indices of every stratum in one pass (ascending within a stratum, strata in id order).
  rows_by_stratum <- split(seq_len(n), strata)
  drawing <- which(alloc >= 1)
  picked <- unlist(lapply(drawing, function(k) {
    idx <- rows_by_stratum[[k]]
    # sample.int, not sample(idx, ...): sample() treats a length-1 idx as 1:idx.
    idx[sample.int(length(idx), alloc[k])]
  }))
  # A lone single-row stratum (or a very high rate) can leave the total short. Fill the shortfall with a
  # uniform draw from the unselected rows, lifting the cap. No draw happens when there is no shortfall.
  shortfall <- total - length(picked)
  if (shortfall > 0) {
    remaining <- setdiff(seq_len(n), picked)
    shortfall <- min(shortfall, length(remaining))
    # sample.int, not sample(remaining, ...): sample() treats a length-1 vector as 1:remaining.
    picked <- c(picked, remaining[sample.int(length(remaining), shortfall)])
  }
  sort(as.integer(picked))
}

#' Allowed values of test_split_type for the Analytics functions that support Test Mode.
TEST_SPLIT_TYPES <- c("random", "ordered", "stratified")

#' Stop with a clear message unless test_split_type is one of TEST_SPLIT_TYPES.
#' @param test_split_type The value to check.
#' @return The value, invisibly.
#' @noRd
validate_test_split_type <- function(test_split_type) {
  if (!is.character(test_split_type) || length(test_split_type) != 1 || is.na(test_split_type) ||
      !(test_split_type %in% TEST_SPLIT_TYPES)) {
    stop(paste0("test_split_type must be one of ", paste0('"', TEST_SPLIT_TYPES, '"', collapse = ", "), "."))
  }
  invisible(test_split_type)
}

#' get sampled indice from data frame
#' @param df Data frame to split.
#' @param rate Fraction of rows to return (the test set share).
#' @param seed Optional seed for the random draw.
#' @param ordered If TRUE, return the last rows (by order) instead of a random sample.
#' @param stratify_by Optional vector with one value per row of df. When given, the random sample is
#'   stratified on it so that each value (or, for numeric/date with more than 10 distinct values, each
#'   of 5 quantile bins) keeps about the same share in the sample as in df. NULL (default) gives the plain random sample, with exactly
#'   the same draws as before this argument existed. Ignored when ordered is TRUE. The sample size is
#'   always floor(nrow(df) * rate), as for the plain random sample: each stratum is first allocated a
#'   proportional share (leaving at least one training row per stratum). Single-row strata are pooled
#'   into one combined stratum so they take their share together; a lone remaining shortfall is
#'   filled with random rows from the rest.
#' @export
sample_df_index <- function(df, rate, seed = NULL, ordered = FALSE, stratify_by = NULL) {
  # Return NULL (empty vector) for rate 0 case. If we go on, ordered case would return the index for the last row.
  if (rate == 0) return(NULL)
  if (!ordered) {
    if(!is.null(seed)){
      set.seed(seed)
    }
    if (!is.null(stratify_by)) {
      if (length(stratify_by) != nrow(df)) {
        stop("stratify_by must have one value per row of the data frame.")
      }
      strata <- stratum_ids_for_sampling(stratify_by)
      # With fewer than 2 strata there is nothing to stratify; use the plain random sample below.
      if (length(unique(strata)) >= 2) {
        return(sample_stratified_index(strata, rate))
      }
    }
    sample(seq(nrow(df)), nrow(df) * rate)
  }
  else {
    # Return the last floor(nrow(df) * rate) rows, the same count as the random sample.
    n_test <- floor(nrow(df) * rate)
    seq_len(n_test) + (nrow(df) - n_test)
  }
}

#' Pick the rows of the inner early-stopping validation slice (the "watchlist") of a boosting model.
#'
#' A plain random draw of a small slice can miss a rare class: a one-class validation set has no AUC
#' (NaN), which makes the early-stopping callback of xgboost fail ("missing value where TRUE/FALSE
#' needed"), and for lightgbm / catboost it silently makes the validation metric meaningless. So the
#' slice is the plain random draw (`size` rows, as before) whenever both the slice and the remainder
#' still hold at least two distinct values of y. Otherwise it is redrawn so that every value of y with
#' two or more rows puts one row into the slice (and a value with exactly two rows keeps the other one
#' in the remainder), the rest of the slice being random. When even that cannot give two values on both
#' sides (the other values have a single row each), it is NULL, meaning "train without a validation slice".
#' @param y Target values (no NA) of the training rows.
#' @param rate Ratio of the validation slice, 0 < rate < 1.
#' @param size Rows in the plain random draw; ceiling(n * rate) by default (catboost has always used floor).
#' @return Integer row indices of the validation slice, or NULL when no usable slice exists.
#' @noRd
watchlist_validation_index <- function(y, rate, size = ceiling(length(y) * rate)) {
  n <- length(y)
  needed <- min(2L, dplyr::n_distinct(y))
  usable <- function(index) {
    length(index) > 0 && length(index) < n &&
      dplyr::n_distinct(y[index]) >= needed && dplyr::n_distinct(y[-index]) >= needed
  }
  index <- sample(seq(n), size)
  if (usable(index)) {
    return(index)
  }
  key <- match(as.character(y), unique(as.character(y)))
  key_sizes <- tabulate(key)
  # Pick `k` of the values of `x` at random (sample(x, k) would treat a single number as 1:x).
  pick <- function(x, k) x[sample.int(length(x), min(k, length(x)))]
  seeds <- pick(which(key_sizes >= 2), size)
  index <- vapply(seeds, function(k) pick(which(key == k), 1L), integer(1))
  spare <- setdiff(which(key_sizes[key] >= 3), index)
  index <- c(index, pick(spare, size - length(index)))
  if (usable(index)) index else NULL
}

#' Allowed values of split$method for resolve_test_index().
SPLIT_METHODS <- c("random", "stratified", "ordered", "group", "column", "row_ids")

#' Fields a split spec may have.
SPLIT_FIELDS <- c("method", "test_rate", "seed", "group_col", "split_col", "order_col", "test_row_ids")

#' Split methods whose test set size comes from test_rate.
SPLIT_RATE_METHODS <- c("random", "stratified", "ordered", "group")

#' Name of the row ID column that split$test_row_ids is matched against.
ROW_ID_COL <- ".row_id"

#' Base name of the temporary column a model uses to carry the split key through its cleanup.
SPLIT_KEY_COL <- ".split_key"

#' Check a split spec and fill in its test rate.
#' @param split NULL, or a list with method and the fields that method needs (see resolve_test_index).
#' @param test_rate Fallback test rate when split$test_rate is NULL.
#' @param data Optional data frame. When given, the columns the split needs must be in it, and for
#'   row_ids, .row_id must be unique and contain every test_row_ids value.
#' @param key_col Optional name of the column in data that carries the split key (the group, split or
#'   .row_id values) instead of the column the split names.
#' @param require_all_row_ids If TRUE and data is given, every test_row_ids value must be in data.
#' @return The split, with test_rate set for the rate methods, or NULL.
#' @noRd
validate_split <- function(split, test_rate = NULL, data = NULL, key_col = NULL, require_all_row_ids = TRUE) {
  if (is.null(split)) return(NULL)
  if (!is.list(split)) {
    stop("split must be a list with a method field, or NULL.")
  }
  unknown <- setdiff(names(split), SPLIT_FIELDS)
  if (length(unknown) > 0) {
    stop(paste0("Unknown split field(s): ", paste(unknown, collapse = ", "),
                ". Allowed fields are ", paste(SPLIT_FIELDS, collapse = ", "), "."))
  }
  method <- split$method
  if (!is.character(method) || length(method) != 1 || is.na(method) || !(method %in% SPLIT_METHODS)) {
    stop(paste0("split$method must be one of ", paste0('"', SPLIT_METHODS, '"', collapse = ", "), "."))
  }
  if (!is.null(split$seed) && (!is.numeric(split$seed) || length(split$seed) != 1 || is.na(split$seed))) {
    stop("split$seed must be a single number.")
  }
  if (method %in% SPLIT_RATE_METHODS) {
    rate <- if (is.null(split$test_rate)) test_rate else split$test_rate
    if (!is.numeric(rate) || length(rate) != 1 || is.na(rate) || rate <= 0 || rate >= 1) {
      stop(paste0("split$test_rate must be a number greater than 0 and less than 1 for the \"", method, "\" split."))
    }
    split$test_rate <- rate
  }
  check_col_field <- function(field) {
    col <- split[[field]]
    if (!is.character(col) || length(col) != 1 || is.na(col) || col == "") {
      stop(paste0("split$", field, " must name a column for the \"", method, "\" split."))
    }
    if (!is.null(data) && is.null(key_col) && !(col %in% colnames(data))) {
      stop(paste0("The split column `", col, "` is not in the data."))
    }
  }
  if (method == "group") check_col_field("group_col")
  if (method == "column") check_col_field("split_col")
  if (!is.null(split$order_col)) {
    if (method != "ordered") stop("split$order_col is only for the \"ordered\" split.")
    check_col_field("order_col")
    if (!is.null(data) && is.null(key_col)) check_order_values(data[[split$order_col]], split$order_col)
  }
  if (method == "row_ids") {
    ids <- split$test_row_ids
    if (is.null(ids) || length(ids) == 0) {
      stop("split$test_row_ids must list the .row_id values of the test rows for the \"row_ids\" split.")
    }
    if (any(is.na(ids))) {
      stop("split$test_row_ids must not contain NA.")
    }
    if (!is.null(data)) {
      id_col <- if (is.null(key_col)) ROW_ID_COL else key_col
      if (!(id_col %in% colnames(data))) {
        stop(paste0("The \"row_ids\" split needs a ", ROW_ID_COL, " column in the data."))
      }
      if (anyDuplicated(data[[id_col]]) > 0) {
        stop(paste0("The ", ROW_ID_COL, " column must have unique values."))
      }
      missing_ids <- setdiff(ids, data[[id_col]])
      if (require_all_row_ids && length(missing_ids) > 0) {
        stop(paste0("split$test_row_ids not found in the ", ROW_ID_COL, " column: ",
                    paste(utils::head(missing_ids, 5), collapse = ", "),
                    if (length(missing_ids) > 5) ", ..." else "", "."))
      }
    }
  }
  split
}

#' Evaluate expr right after set.seed(seed), then put the caller's RNG state back,
#' so that a seeded split does not change the random numbers drawn after it.
#' @param seed Seed, or NULL to evaluate expr on the current RNG stream.
#' @param expr Expression to evaluate.
#' @noRd
with_split_seed <- function(seed, expr) {
  if (is.null(seed)) return(expr)
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  })
  set.seed(seed)
  expr
}

#' Hold out whole groups: shuffle the distinct group values with the current RNG, then take the
#' first k groups, with k (1 to number of groups - 1) chosen so that their row count is closest to
#' nrow * rate (ties go to the smaller k). NA is a group of its own. The groups are sorted (radix,
#' i.e. locale-independent) before shuffling, so the result depends on neither the row order nor the
#' locale.
#' @noRd
group_test_index <- function(key, rate) {
  key <- as.character(key)
  groups <- sort(unique(key), na.last = TRUE, method = "radix")
  if (length(groups) < 2) {
    stop("The \"group\" split needs at least 2 distinct values in the group column.")
  }
  sizes <- tabulate(match(key, groups), nbins = length(groups))
  perm <- sample(length(groups))
  cum_rows <- cumsum(sizes[perm])[-length(groups)]
  k <- which.min(abs(cum_rows - length(key) * rate))
  which(key %in% groups[perm[seq_len(k)]])
}

#' Test rows marked by a column: a logical column marks test rows with TRUE; a character or factor
#' column with "test" (other allowed value: "train"; case and surrounding spaces are ignored).
#' NA is a training row.
#' @noRd
column_test_index <- function(key, col_name) {
  if (is.logical(key)) {
    is_test <- !is.na(key) & key
  } else if (is.character(key) || is.factor(key)) {
    values <- tolower(trimws(as.character(key)))
    bad <- unique(as.character(key)[!is.na(values) & !(values %in% c("test", "train"))])
    if (length(bad) > 0) {
      stop(paste0("The split column `", col_name, "` must contain only \"test\" or \"train\". Found: ",
                  paste(utils::head(bad, 5), collapse = ", "), "."))
    }
    is_test <- !is.na(values) & values == "test"
  } else {
    stop(paste0("The split column `", col_name, "` must be logical (TRUE marks a test row) or contain \"test\" / \"train\"."))
  }
  if (!any(is_test)) {
    stop(paste0("The split column `", col_name, "` marks no test rows."))
  }
  if (all(is_test)) {
    stop(paste0("The split column `", col_name, "` marks every row as test, so there are no training rows."))
  }
  which(is_test)
}

#' Check the values of an ordered split's order column: a date, date-time or number, with no NA (a row
#' without a time cannot be put before or after the others).
#' @noRd
check_order_values <- function(values, col_name) {
  if (!(inherits(values, c("Date", "POSIXct")) || is.numeric(values))) {
    stop(paste0("The order column `", col_name, "` must be a date, date-time or number column."))
  }
  n_na <- sum(is.na(values))
  if (n_na > 0) {
    stop(paste0("The order column `", col_name, "` has ", n_na, " missing values, so those rows cannot be ordered. ",
                "Filter out the rows with a missing `", col_name, "`, or use another column."))
  }
}

#' Row indices in split order: by the order column's values when one is given (ties keep the row
#' order), else the row order itself.
#' @param n Number of rows.
#' @param order_values NULL, or the order column's values, one per row.
#' @noRd
split_row_order <- function(n, order_values = NULL) {
  if (is.null(order_values)) seq_len(n) else order(order_values, seq_len(n))
}

#' Resolve which rows of the data are test rows.
#'
#' This is the one place the model functions (exp_xgboost, exp_lightgbm, exp_catboost,
#' calc_feature_imp) decide their test rows.
#'
#' @param source_data Data frame to split.
#' @param split NULL to keep the test_rate / test_split_type behavior (the call is exactly
#'   sample_df_index(source_data, rate = test_rate, ordered = ..., stratify_by = ...), drawing from
#'   the current RNG stream; seed is not used). Otherwise a list with:
#'   \itemize{
#'     \item method: "random", "stratified", "ordered", "group", "column" or "row_ids".
#'     \item test_rate: share of test rows for random, stratified, ordered and group (greater than 0,
#'       less than 1). Defaults to the test_rate argument.
#'     \item seed: seed of the random draw. Defaults to the seed argument. The draw is made right
#'       after set.seed(seed) and the caller's RNG state is restored afterwards.
#'     \item order_col: optional for "ordered": a date, date-time or number column without NA. The test
#'       rows are the last test_rate of the rows sorted by it (ties keep the row order) instead of the
#'       last rows of the data.
#'     \item group_col: for "group", the column whose values are held out together. Groups are
#'       shuffled and the first k groups whose row count is closest to nrow * test_rate are the test
#'       rows, with at least one group on each side.
#'     \item split_col: for "column", a logical column (TRUE = test row) or a character / factor
#'       column with "test" / "train" (case-insensitive). NA is a training row.
#'     \item test_row_ids: for "row_ids", the values of the .row_id column of the test rows. Rows are
#'       matched by .row_id value, never by position.
#'   }
#' @param test_rate Test rate used when split is NULL, and the fallback for split$test_rate.
#' @param test_split_type "random", "ordered" or "stratified"; used when split is NULL.
#' @param seed Fallback for split$seed. Not used when split is NULL.
#' @param target_col Target column, used to stratify.
#' @param key_col Optional column of source_data that carries the group, split column or .row_id
#'   values, for callers that renamed or copied that column during their cleanup.
#' @param require_all_row_ids If TRUE, every test_row_ids value must be in source_data. Callers that
#'   checked the ids against their input and then dropped rows (NA cleanup, sampling) pass FALSE, so
#'   the ids of dropped rows are skipped.
#' @return Integer vector of the test row indices (NULL when split is NULL and test_rate is 0).
#' @export
resolve_test_index <- function(source_data, split = NULL, test_rate = 0, test_split_type = "random",
                               seed = NULL, target_col = NULL, key_col = NULL, require_all_row_ids = TRUE) {
  if (is.null(split)) {
    return(sample_df_index(source_data, rate = test_rate,
                           ordered = (test_split_type == "ordered"),
                           stratify_by = if (test_split_type == "stratified") source_data[[target_col]] else NULL))
  }
  split <- validate_split(split, test_rate, data = source_data, key_col = key_col,
                          require_all_row_ids = require_all_row_ids)
  method <- split$method
  split_seed <- if (is.null(split$seed)) seed else split$seed
  key_of <- function(col) source_data[[if (is.null(key_col)) col else key_col]]
  switch(method,
    random = with_split_seed(split_seed, sample_df_index(source_data, rate = split$test_rate)),
    stratified = with_split_seed(split_seed, sample_df_index(source_data, rate = split$test_rate,
                                                             stratify_by = source_data[[target_col]])),
    ordered = if (is.null(split$order_col)) {
      sample_df_index(source_data, rate = split$test_rate, ordered = TRUE)
    } else {
      order_values <- key_of(split$order_col)
      if (!is.null(key_col)) check_order_values(order_values, split$order_col)
      positions <- sample_df_index(source_data, rate = split$test_rate, ordered = TRUE)
      sort(split_row_order(nrow(source_data), order_values)[positions])
    },
    group = with_split_seed(split_seed, group_test_index(key_of(split$group_col), split$test_rate)),
    column = column_test_index(key_of(split$split_col), split$split_col),
    row_ids = {
      ids <- key_of(ROW_ID_COL)
      idx <- which(ids %in% split$test_row_ids)
      if (length(idx) == length(ids)) {
        stop("split$test_row_ids covers every row, so there are no training rows.")
      }
      idx
    }
  )
}

#' Whether a model runs in test mode: test_rate > 0 without a split, always with a split.
#' @noRd
split_test_mode <- function(split, test_rate) {
  if (is.null(split)) test_rate > 0 else TRUE
}

#' Drop .row_id from the selected predictor columns, and stop when the column-split marker column is
#' a predictor: it is constant in the training rows and marks the test rows exactly. predictor_funs is
#' paired with the selected columns by position (see mutate_predictors), so the same entries are
#' dropped from it.
#' @param cols Selected predictor columns.
#' @param predictor_funs NULL, or the list of predictor functions, one per column of cols.
#' @param split Validated split spec, or NULL.
#' @return list(cols, predictor_funs).
#' @noRd
exclude_split_predictors <- function(cols, predictor_funs, split) {
  if (!is.null(split) && split$method == "column" && split$split_col %in% cols) {
    stop(paste0("The split column `", split$split_col, "` marks the test rows, so it cannot also be a predictor. ",
                "Remove it from the predictors."))
  }
  keep <- cols != ROW_ID_COL
  if (all(keep)) {
    return(list(cols = cols, predictor_funs = predictor_funs)) # Leave the inputs untouched, attributes included.
  }
  if (!is.null(predictor_funs) && length(predictor_funs) == length(cols)) {
    predictor_funs <- predictor_funs[keep]
  }
  list(cols = cols[keep], predictor_funs = predictor_funs)
}

#' Values of the column the split reads (group, split or .row_id column), taken from the input data
#' before target_fun / predictor_funs change it. NULL when the split reads no column.
#' @noRd
split_key_values <- function(df, split) {
  src <- if (is.null(split)) NULL else switch(split$method,
    group = split$group_col, column = split$split_col, row_ids = ROW_ID_COL, ordered = split$order_col, NULL)
  if (is.null(src)) NULL else df[[src]]
}

#' Add the split key values to clean_df under a private column name, so they survive the model
#' cleanup (which keeps only the target and predictors, then renames, lumps and samples them) and are
#' never mixed up with a predictor made from the same column.
#' clean_df must have the same rows, in the same order, as the data the values came from.
#' @return list(clean_df, key_col); key_col is NULL when key_values is NULL.
#' @noRd
attach_split_key <- function(clean_df, key_values) {
  if (is.null(key_values)) {
    return(list(clean_df = clean_df, key_col = NULL))
  }
  key_col <- avoid_conflict(colnames(clean_df), SPLIT_KEY_COL)
  clean_df[[key_col]] <- key_values
  list(clean_df = clean_df, key_col = key_col)
}

#' Drop a column added by attach_split_key or mark_split_test_rows.
#' @noRd
drop_split_key <- function(df, key_col) {
  if (!is.null(key_col)) df[[key_col]] <- NULL
  df
}

#' Base name of the temporary column that marks a model's test rows through its cleanup.
SPLIT_TEST_COL <- ".split_test"

#' Mark the test rows of a split spec on the rows a model function received, before its cleanup
#' drops rows (NA or Inf predictors, NA target, sampling). A random, stratified, ordered or group
#' split depends on the number of rows it draws from, so resolving it after the cleanup would pick
#' other rows than exp_auto_fit picked on the same data (tam#41427 AC4).
#' @param df The model's data before cleanup_df_per_group, with the split key column if any.
#' @param split Split spec, or NULL. NULL leaves the split to marked_test_index (test_rate draw after
#'   the cleanup, on the model's RNG stream, as before).
#' @param key_col Split key column added by attach_split_key, or NULL. It is dropped here.
#' @return list(df, flag_col); flag_col is NULL when split is NULL.
#' @noRd
mark_split_test_rows <- function(df, split, test_rate, seed, target_col, key_col) {
  if (is.null(split)) {
    return(list(df = df, flag_col = NULL))
  }
  test_index <- resolve_test_index(df, split, test_rate = test_rate, seed = seed, target_col = target_col,
                                   key_col = key_col, require_all_row_ids = FALSE)
  df <- drop_split_key(df, key_col)
  flag_col <- avoid_conflict(colnames(df), SPLIT_TEST_COL)
  df[[flag_col]] <- seq_len(nrow(df)) %in% test_index
  list(df = df, flag_col = flag_col)
}

#' Test row indices of the model's data after its cleanup: the rows mark_split_test_rows marked, or,
#' without a split, the test_rate / test_split_type draw on the rows that are left.
#' @noRd
marked_test_index <- function(source_data, flag_col, test_rate, test_split_type, target_col) {
  if (is.null(flag_col)) {
    return(resolve_test_index(source_data, NULL, test_rate = test_rate, test_split_type = test_split_type,
                              target_col = target_col))
  }
  is_test <- source_data[[flag_col]]
  if (length(is_test) > 0 && all(is_test)) {
    stop("Only test rows are left after removing rows with NA or Inf values, so there are no training rows.")
  }
  which(is_test)
}

#' Check the score_only argument of the model functions.
#' @param score_only Must be TRUE or FALSE.
#' @noRd
validate_score_only <- function(score_only) {
  if (!is.logical(score_only) || length(score_only) != 1 || is.na(score_only)) {
    stop("score_only must be TRUE or FALSE.")
  }
}

#' The imp_df a model stores when score_only = TRUE skipped variable importance.
#' The tidiers already turn an error imp_df into an empty importance table.
#' @noRd
score_only_skipped_importance <- function() {
  simpleError("Variable importance is not calculated when score_only = TRUE.")
}

#' Check the nrounds_fixed argument of the boosting model functions.
#' @param nrounds_fixed NULL, or one whole number of at least 1.
#' @noRd
validate_nrounds_fixed <- function(nrounds_fixed) {
  if (is.null(nrounds_fixed)) {
    return(invisible(NULL))
  }
  if (!is.numeric(nrounds_fixed) || length(nrounds_fixed) != 1 || !is.finite(nrounds_fixed) ||
      nrounds_fixed < 1 || nrounds_fixed != base::floor(nrounds_fixed)) {
    stop("nrounds_fixed must be NULL or one whole number of at least 1.")
  }
}

#' Whether a value is one finite whole number of at least 1.
#' @noRd
is_whole_count <- function(value) {
  is.numeric(value) && length(value) == 1 && is.finite(value) && value >= 1 && value == base::floor(value)
}

#' Stop unless a thread count argument is NULL or one whole number of at least 1.
#' @param value The argument's value.
#' @param name The argument's name, for the message.
#' @noRd
validate_thread_count <- function(value, name) {
  if (is.null(value)) return(invisible(NULL))
  if (!is_whole_count(value)) stop(name, " must be NULL or a whole number >= 1.", call. = FALSE)
  invisible(NULL)
}

#' The thread count for ranger, from the option exploratory.num.threads (tam#41427).
#'
#' tam sets the option from its system setting. A positive whole number is returned, capped at the
#' machine's cores; anything else (unset, NA, 0 or less, not whole, not one number) returns NULL,
#' and ranger then runs with its own default, as before the option existed.
#' @return An integer, or NULL.
#' @noRd
exploratory_num_threads <- function() {
  n <- getOption("exploratory.num.threads")
  if (!is_whole_count(n)) return(NULL)
  cores <- suppressWarnings(as.integer(parallel::detectCores()))
  if (length(cores) != 1 || is.na(cores) || cores < 1) cores <- 1L
  min(as.integer(n), cores)
}

#' slice of 2 dimensional data that can handle empty vector
#' @export
safe_slice <- function(data, index, remove = FALSE) {
  ret <- if(remove){
    if(is.null(index)){
      data
    } else if(length(index) == 0){
      data
    } else {
      data[-index, ]
    }
  } else {
    if(is.null(index)){
      data[c(), ]
    } else if(length(index) == 0){
      data[c(), ]
    } else {
      data[index, ]
    }
  }

  if(is.vector(ret)){
    mat <- matrix(ret, nrow = 1)
    colnames(mat) <- names(ret)
    mat
  } else {
    ret
  }
}

#' Add fitted response value to augment result in prediction functions
#' @param data Data frame to augment (expected to have ".fitted" column augmented by broom::augment)
#' @param model model that has $family$linkinv attribute (normally glm model)
#' @param response_label column to be augmented as fitted response values
add_response <- function(data, model, response_label = "predicted_response") {
  # fitted values are converted to response values through inverse link function
  # for example, inverse of logit function is used for logistic regression
  if (!is.null(data$.fitted)) {
    data[[response_label]] <- if (nrow(data) == 0) {
      numeric(0)
    } else {
      model$family$linkinv(data[[".fitted"]])
    }
  }
  data
}

#' move a column to a different index
#' @param df Data frame whose column will be moved
#' @param cname Column name to be moved
#' @param position Column index to move to
#' @export
move_col <- function(df, cname, position) {
  # get column index to move
  cname_posi = which(colnames(df) == cname)
  if(length(cname_posi) == 0){
    stop("no column matches cname")
  }else if (length(cname_posi) > 1){
    stop("duplicated cname is indicated")
  }

  if(cname_posi == position){
    # no change in this case
    ret <- df
  } else {
    # create a new index for columns
    # for example, suppose 8th column goes to 3rd column in 10 columns
    # 1, 2, 3, 4, 5, 6, 7, 8, 9, 10
    # should be
    # 1, 2, 8, 3, 4, 5, 6, 7, 9, 10
    # in this case,
    # 1, 2 are regarded as start below
    # 8, 3, 4, 5, 6, 7 are regarded as inside below
    # 9, 10 are regarded as end below

    vec = seq(ncol(df))
    n <- cname_posi
    m <- position

    start <- if(n == 1 | m == 1){
      # start should be empty in this case
      c()
    } else {
      seq(min(c(n, m)) - 1)
    }

    inside <- if (n>m) {
      # n comes to left in this case
      c(n, m:(n-1))
    } else {
      # n comes to right in this case
      c((n+1):m, n)
    }

    end <- if( n == length(vec) | m == length(vec)) {
      # end should be empty in this case
      c()
    } else {
      (max(c(n, m))+1):length(vec)
    }

    order <- c(start, inside, end)

    ret <- df[, order]
  }

  ret
}

#' Unix time numeric values to POSIXct
#' @param data Numeric vector to convert to date
#' @export
unixtime_to_datetime <- function(data){
  # referred from http://stackoverflow.com/questions/27408131/convert-unix-timestamp-into-datetime-in-r
  as.POSIXct(as.numeric(data), origin="1970-01-01", tz='GMT')
}

# get binary prediction scores
get_score <- function(act_label, pred_label) {
  tp <- pred_label & act_label
  fp <- pred_label & !act_label
  tn <- !pred_label & !act_label
  fn <- !pred_label & act_label

  true_positive <- sum(tp, na.rm = TRUE)
  false_positive <- sum(fp, na.rm = TRUE)
  true_negative <- sum(tn, na.rm = TRUE)
  false_negative <- sum(fn, na.rm = TRUE)

  test_size <- true_positive + false_positive + true_negative + false_negative

  precision <- true_positive / sum(pred_label, na.rm = TRUE)
  recall <- true_positive / sum(act_label, na.rm = TRUE)
  specificity <- true_negative / sum(!act_label, na.rm = TRUE)
  accuracy <- (true_positive + true_negative) / test_size
  misclassification_rate <- 1 - accuracy
  f_score <- 2 * (precision * recall) / (precision + recall)

  # modify the name for column name
  accuracy_rate <- accuracy

  data.frame(
    f_score,
    accuracy_rate,
    misclassification_rate,
    precision,
    recall,
    specificity,
    true_positive,
    false_positive,
    true_negative,
    false_negative,
    test_size
  )
}

# get optimized binary prediction scores
get_optimized_score <- function(actual_val, pred_prob, threshold = "f_score") {
  # accracy was changed to accuracy_rate, so should work with both
  if (threshold == "accuracy") {
    threshold <- "accuracy_rate"
  }

  # threshold can be optimized to the result below
  accept_optimize <- c(
    "f_score",
    "accuracy_rate",
    "precision",
    "recall",
    "specificity"
  )

  # try 100 threshold to search max
  max_values <- NULL
  max_value <- -1
  for (thres in ((seq(101) - 1) / 100)){

    pred_label <- pred_prob >= thres

    score <- get_score(actual_val, pred_label)

    if (!threshold %in% accept_optimize) {
      stop(paste0("threshold must be chosen from ", paste(accept_optimize, collapse = ", ")))
    } else if (is.nan(score[[threshold]])) {
      # if nan, pass to avoid error
    } else if (max_value < score[[threshold]]){
      max_values <- score
      max_values[["threshold"]] <- thres
      max_value <- score[[threshold]]
    }
  }
  max_values
}

#' Put prefix and suffix to column names
append_colnames <- function(df, prefix = "", suffix = "") {
  colnames(df) <- avoid_conflict(colnames(df), stringr::str_c(prefix, colnames(df), suffix, sep = ""))
  df
}

#' Returns half-width of confidence interval of given vector. NAs are skipped and not counted.
#' This is useful when used in dplyr::summarize().
#' It seems there is no commonly accepted name for half-width of confidence interval.
#' Reference for naming: https://ncss-wpengine.netdna-ssl.com/wp-content/themes/ncss/pdf/Procedures/PASS/Confidence_Intervals_for_One_Mean.pdf
#' Here we name it confint_radius.
#' @export
confint_radius <- function(x, level=0.95) {
  n <- sum(!is.na(x))
  s <- sd(x, na.rm = TRUE)
  error <- qt((level+1)/2, df=n-1)*s/sqrt(n)
  error
}

#' Calculate the confidence interval range (half-width of confidence interval)
#' of a given vector.
#' A synonym to confint_radius.
confint_mean <- confint_radius

#' Calculate the confidence interval range (half-width of confidence interval)
#' from a sample size and an sd values of a group.
#' See the confint_radius for the implementation detail.
#'
#` @param sd - standard deviation of the group.
#` @param n - sample size of the group.
calc_confint_mean <- function (sd, n, level=0.95) {
  error <- qt((level+1)/2, df=n-1)*sd/sqrt(n)
  error
}

#' Returns half-width of confidence interval of population proportion of the given logical vector. NAs are skipped and not counted.
#' This is useful when used in dplyr::summarize().
#' Reference: http://www.r-tutor.com/elementary-statistics/interval-estimation/interval-estimate-population-proportion
#' @export
prop_confint_radius <- function(x, level=0.95) {
  n <- sum(!is.na(x))
  t <- sum(x, na.rm = TRUE)
  p <- t/n
  error <- qnorm((level+1)/2)*sqrt(p*(1-p)/n)
  error
}


#' Calculate the confidence interval range (half-width of confidence interval)
#' of a population proportion of a given vector.
#' A synonym to prop_confint_radius.
confint_ratio <- prop_confint_radius

#' Calculate the confidence interval range (half-width of confidence interval)
#' of a population proportion from a size and a target ratio of a group.
#' See the prop_confint_radius for the implementation detail.
#'
#` @param ratio - target ratio (0-1) of the group.
#` @param n - sample size of the group.
calc_confint_ratio <- function (ratio, n, level=0.95) {
  error <- qnorm((level+1)/2)*sqrt(ratio*(1-ratio)/n)
  error
}

#' get confidence interval value
#' @param val Predicted value
#' @param conf_int Confidence interval to get
#' @export
get_confint <- function(val, se, conf_int = 0.95) {
  critval=qnorm(conf_int,0,1)
  val + critval * se
}


pivot_ <- function(df, row_cols, col_cols, row_funs = NULL, col_funs = NULL, value_col = NULL, value_condition = NULL, ...) {
  pivot(df, row_cols = row_cols, col_cols = col_cols, row_funs = row_funs, col_funs = col_funs, value = value_col, value_condition = value_condition, ...)
}

#' Calculate a pivot table.
#' @param df Data frame to pivot
#' @param row_cols - Columns to be the rows of the resulting pivot table.
#' @param col_cols - Columns to be the columns of the resulting pivot table.
#' @param row_funs - Functions to be applied on row_cols before grouping.
#' @param col_funs - Functions to be applied on col_cols before grouping.
#' @param value - Column name for value. If null, values are count
#' @param fun.aggregate - Function to aggregate duplicated columns
#' @param fill - Value to be filled for missing values
#' @param na.rm - If na should be removed from values
#' @param cols_sep - If na should be removed from values
#' @param value_condition - Optional condition passed through to a conditional
#'   aggregate function. Must be a string (e.g. "flag" or "val > 10"), which is
#'   parsed with rlang::parse_expr(). When a value column is present (value is
#'   not NULL), it is passed as the extra `...` argument to fun.aggregate (e.g.
#'   sum_if, count_if). When there is no value column (value = NULL) and
#'   fun.aggregate is count_if/count_if_ratio/count_if_pct, it is passed as
#'   that function's sole `cond` argument instead of counting all rows.
#' @export
pivot <- function(df, row_cols = NULL, col_cols = NULL, row_funs = NULL, col_funs = NULL, value = NULL, fun.aggregate = mean, fill = NA, na.rm = TRUE, cols_sep = "_", value_condition = NULL) {
  # make sure to ungroup the data frame first if the row_cols are same as grouped columns.
  grouped_col <- grouped_by(df)
  if (!is.null(row_cols) && any(grouped_col %in% row_cols)) {
    df <- df %>% dplyr::ungroup()
  }
  value_col <- if(!missing(value)){
    tidyselect::vars_select(names(df), !! rlang::enquo(value))
  }

  # Output row column names can be specified as names of row_cols. Extract them.
  if (!is.null(names(row_cols))) {
    new_row_cols <- names(row_cols)
  }
  else {
    new_row_cols <- row_cols
  }

  # Create new_col_cols, which is output column names of summarize_group.
  # Since new_col_cols are purely internal in this function, no need to look at names(col_cols) unlike row_cols.
  # Just make sure to make them unique.
  if (!is.null(col_funs)) {
    new_col_cols <- if_else(col_funs == "none", col_cols, paste0(col_cols, '_', col_funs))
  }
  else {
    new_col_cols <- col_cols
  }

  all_cols <- c(row_cols, col_cols)
  all_funs <- c(row_funs, col_funs)
  all_new_cols <- c(new_row_cols, new_col_cols)
  group_cols_arg <- all_cols
  names(group_cols_arg) <- all_new_cols

  # remove rows with NA categories. TODO: Why do we need this? Can it be an old reshape2::acast requirement?
  for(var in all_cols) {
    df <- df[!is.na(df[[var]]), ]
  }

  if(!is.null(value_col) && (is.null(fill) || is.na(fill))) {
    # in this case, values in data frame is aggregated values
    # , so default is NA and fill must be NA of the same type
    # with returned values from aggregate function

    # NA should be same type as returned type of fun.aggregate
    if (identical(fun.aggregate, all) || identical(fun.aggregate, any) ) {
      # NA is regarded as logical
      fill <- NA
    } else if (any(class(df[[value_col]]) %in% c("numeric", "integer"))) {
      # NA_real is regarded as numeric
      fill <- NA_real_
    } else if (any(class(df[[value_col]]) %in% c("character", "factor"))) {
      # when aggregate function is min, max, or get_mode, resulting data is character
      if (identical(fun.aggregate, min) || identical(fun.aggregate, max) ||
          identical(fun.aggregate, first) || identical(fun.aggregate, last) || identical(fun.aggregate, get_mode)) {
        # NA_character_ is regarded as character
        fill <- NA_character_
      } else { # for other cases such as na_count, na_ratio etc, resulting data is numeric.
        fill <- NA_real_
      }
    } else if (any(class(df[[value_col]]) %in% c("Date", "POSIXct"))) {
      if (identical(fun.aggregate, min) || identical(fun.aggregate, max) || identical(fun.aggregate, median) ||
          identical(fun.aggregate, first) || identical(fun.aggregate, last) || identical(fun.aggregate, get_mode)) {
        # Returned value is Date/POSIXct.
        fill <- NA
      } else { # for other cases such as na_count, na_ratio etc, resulting data is numeric.
        fill <- NA_real_
      }
    } else if (any(class(df[[value_col]]) %in% c("logical"))) {
      if (identical(fun.aggregate, first) || identical(fun.aggregate, last) || identical(fun.aggregate, get_mode)) {
        # Returned value is logical.
        fill <- NA
      } else { # for other cases such as na_count, na_ratio etc, resulting data is numeric.
        fill <- NA_real_
      }
    } else {
      # NA is regarded as logical for all the other data types.
      fill <- NA
    }
  } else if (is.null(fill)) {
    # this case is counting row col pairs and default is 0
    fill <- 0
  } else if (is.na(fill)) {
    # this case is counting row col pairs and
    # fill must be a numeric type of NA for data type consistency
    fill <- NA_real_
  }
  # make sure the value column name is unique and does not conflict existing columns in the source data frame.
  value_col_name = avoid_conflict(colnames(df), c("value"))
  # Parse value_condition once, outside the per-group closure, since it is the same for every cell.
  # Only a string is supported: rlang::parse_expr() produces a bare, env-less symbol that resolves
  # purely through summarize_group()'s data mask, exactly like the pre-existing rlang::sym(value_col)
  # does. An enquo()-captured quosure does NOT survive being re-forwarded through
  # summarize_group() -> dplyr::summarize() -> sum_if/aggregate_if's own dplyr_quosures(...), so it is
  # not supported here.
  if (!is.null(value_condition)) {
    stopifnot("value_condition must be a string parsed with rlang::parse_expr()" = is.character(value_condition))
  }
  value_condition_expr <- if (!is.null(value_condition)) {
    rlang::parse_expr(value_condition)
  }
  pivot_each <- function(df) {
    res <- if(is.null(value_col)) {
      # make a count matrix if value_col is NULL
      # count_if (and its ratio/pct siblings) take the condition as their only meaningful
      # argument (no separate value column), unlike sum_if(x, cond, ...) etc., so they get
      # their own branch here instead of going through the fun.aggregate(value, condition) path.
      # use glue for custom result name ref: https://www.tidyverse.org/blog/2020/02/glue-strings-and-tidy-eval/#custom-result-names
      if (!is.null(value_condition_expr) &&
          (identical(fun.aggregate, count_if) ||
           identical(fun.aggregate, count_if_ratio) ||
           identical(fun.aggregate, count_if_pct))) {
        # Use the two-argument count_if form for all three functions. The
        # one-argument ratio/pct forms use mean(cond), which drops NA
        # conditions from the denominator instead of using the full cell size.
        df %>% summarize_group(group_cols = group_cols_arg, group_funs = all_funs, "{value_col_name}" := fun.aggregate(rep(TRUE, dplyr::n()), !!value_condition_expr, na.rm = na.rm))
      } else {
        df %>% summarize_group(group_cols = group_cols_arg, group_funs = all_funs, "{value_col_name}" := dplyr::n())
      }
    } else {
      if(na.rm &&
         !identical(na_ratio, fun.aggregate) &&
         !identical(non_na_ratio, fun.aggregate) &&
         !identical(na_pct, fun.aggregate) &&
         !identical(non_na_pct, fun.aggregate) &&
         !identical(na_count, fun.aggregate) &&
         !identical(non_na_count, fun.aggregate) &&
         !identical(count_if, fun.aggregate) &&
         !identical(count_if_ratio, fun.aggregate) &&
         !identical(count_if_pct, fun.aggregate)){
        # remove NA, unless fun.aggregate function is one of the above NA related ones,
        # or one of the count_if family, whose count is based on value_condition, not on
        # the value column's own nullness (mirrors the na_*/non_na_* exclusion above).
        df <- df %>% dplyr::filter(!is.na(!!rlang::sym(value_col)))
      }
      # use glue for custom result name ref: https://www.tidyverse.org/blog/2020/02/glue-strings-and-tidy-eval/#custom-result-names
      if (!is.null(value_condition_expr)) {
        df %>% summarize_group(group_cols = group_cols_arg, group_funs = all_funs, "{value_col_name}" := fun.aggregate(!!rlang::sym(value_col), !!value_condition_expr, na.rm = na.rm))
      } else {
        df %>% summarize_group(group_cols = group_cols_arg, group_funs = all_funs, "{value_col_name}" := fun.aggregate(!!rlang::sym(value_col)))
      }
    }
    res <- res %>% dplyr::arrange(!!!rlang::syms(new_col_cols)) # arrange before pivot_wider, so that the create columns are sorted.
    # Dynamically set value column name to list passed to value_fill argument.
    res <- res %>% tidyr::pivot_wider(names_from = !!new_col_cols, values_from=!!rlang::sym(value_col_name), values_fill=setNames(list(fill), value_col_name), names_sep=cols_sep)
    res <- res %>% dplyr::arrange(!!!rlang::syms(new_row_cols)) # arrange grouping rows.
    res
  }

  grouped_col <- grouped_by(df)

  # Calculation is executed in each group.
  # Storing the result in this tmp_col and
  # unnesting the result.
  # If the original data frame is grouped by "tmp",
  # overwriting it should be avoided,
  # so avoid_conflict is used here.
  ret <- df %>%
    dplyr::group_modify(~pivot_each(.x), .keep = TRUE) %>%
    dplyr::ungroup()

  # replace NA values in new columns with fill value
  if(!is.na(fill)) {
    # exclude grouping columns and row label column
    newcols <- setdiff(colnames(ret), c(grouped_col, new_row_cols))
    # create key value with list
    # whose keys are value columns
    # and values are fill
    replace <- as.list(rep(fill, length(newcols)))
    names(replace) <- newcols
    ret <- ret %>%
      tidyr::replace_na(replace = replace)
  }

  # grouping should be kept
  if(length(grouped_col) != 0) {
    ret <- dplyr::group_by(ret, !!!rlang::syms(grouped_col))
  }
  ret
}

#' convert values to binary label
#' this is basically as.logical but this handles factor
#' and numeric vector with 2 unique values
binary_label <- function(val) {
  if(is.factor(val)){
    # Need to subtract 1 because the first level in factor is regarded as 1
    # though it should be FALSE.
    val <- as.logical(as.integer(val) - 1)
  } else {
    logi_val <- as.logical(val)
    # if the values are non-zero values,
    # larger value should be regarded as TRUE
    # this is especially for survival analysis,
    # which can take 1(FALSE) and 2(TRUE) as binary labels
    if(all(logi_val[!is.na(logi_val)])){
      # here, all values are numbers that can be regarded as TRUE (non-zero)
      unique_val <- unique(val[!is.na(val)])
      if(length(unique_val) == 2) {
        # here, val has only 2 unique values
        # larger values are regarded as TRUE
        logi_val <- val == max(unique_val)
      } else if (length(unique_val) > 2) {
        stop("binary labels can't have more than 2 unique values")
      }
      # if it is one unique value, as.logical is respected
    }
    val <- logi_val
  }
}

#' function to find column names that can be numeric values
quantifiable_cols <- function(data) {
  ret <- c()
  for (colname in colnames(data)) {
    if(is.numeric(data[[colname]])){
      ret <- c(colname, ret)
    } else if (is.logical(data[[colname]])) {
      ret <- c(colname, ret)
    }
  }
  ret
}

#' get multinomial predicted value results
get_multi_predicted_values <- function(prob_mat, actual_vals = NULL) {
  prob_label <- colnames(prob_mat)[max.col(prob_mat)]
  if(!is.null(actual_vals)){
    prob_label <- to_same_type(prob_label, actual_vals)
  }

  # get max values from each row
  max_prob <- prob_mat[(max.col(prob_mat) - 1) * nrow(prob_mat) + seq(nrow(prob_mat))]
  ret <- as.data.frame(prob_mat) %>%
    append_colnames(prefix = "predicted_probability_")
  ret$predicted_probability <- max_prob
  ret$predicted_label <- prob_label
  ret
}

#' Fill missing values with NA
#' @param indice Indice where the values should be placed in the output vector.
#' @param values Vector to be filled with NA.
#' @param max_index The size of output vector
fill_vec_NA <- function(indice, values, max_index = max(indice, na.rm = TRUE)) {
  ret <- to_same_type(rep(NA, max_index), values)
  ret[indice] <- values
  ret
}

#' Fill missing rows by NA
#' @param indice Row indice where the values should be placed in the output vector.
#' @param mat Matrix to be filled with NA.
#' @param max_index The row size of output matrix
fill_mat_NA <- function(indice, mat, max_index = max(indice, na.rm = TRUE)) {
  if(nrow(mat) != length(indice)) {
    stop("matrix must have the same length of indice")
  }
  na_val <- to_same_type(NA, as.vector(mat))
  ret <- matrix(na_val, nrow = max_index, ncol = ncol(mat))
  colnames(ret) <- colnames(mat)
  ret[indice, ] <- mat
  ret
}

# get data type to distinguish more than typeof function
get_data_type <- function(data) {
  if (is.factor(data)){
    # factor is regarded as integer by typeof
    "factor"
  } else if (inherits(data, "Date")) {
    # Date is regarded as double by typeof
    "Date"
  } else if (inherits(data, "POSIXct")) {
    # POSIXct is regarded as double by typeof
    "POSIXct"
  } else if (inherits(data, "POSIXlt")) {
    # POSIXct is regarded as list by typeof
    "POSIXlt"
  } else {
    typeof(data)
  }
}

# Add confidence interval from .fitted column and .se.fit column.
# This is about t-test for slope of a regression line, but here we estimate
# confidence interval assuming normal distribution, so that we can calculate it
# without having to know sample size.
# https://en.wikipedia.org/wiki/Student%27s_t-test#Slope_of_a_regression_line
add_confint <- function(data, conf_int) {
  # add confidence interval if conf_int is not null and there are .fitted and .se.fit
  if (!is.null(conf_int) & ".se.fit" %in% colnames(data) & ".fitted" %in% colnames(data)) {
    if (conf_int < 0 | conf_int > 1) {
      stop("conf_int must be between 0 and 1")
    }
    conf_low_colname <- avoid_conflict(colnames(data), "conf_low")
    conf_high_colname <- avoid_conflict(colnames(data), "conf_high")
    lower <- (1-conf_int)/2
    higher <- 1-lower
    data[[conf_low_colname]] <- get_confint(data[[".fitted"]], data[[".se.fit"]], conf_int = lower)
    data[[conf_high_colname]] <- get_confint(data[[".fitted"]], data[[".se.fit"]], conf_int = higher)

    # move confidece interval columns next to standard error
    data <- move_col(data, conf_low_colname, which(colnames(data) == ".se.fit") + 1)
    data <- move_col(data, conf_high_colname, which(colnames(data) == conf_low_colname) + 1)
  }
  data
}

#' validate data type of newdata for prediction
#' @param types Named vector. Values are data types and names are column names
#' @param data new data to predict
validate_data <- function(types, data) {
  if(!is.null(types)){
    message <- vapply(names(types), function(name){
      original_type <- types[[name]]
      if(is.null(data[[name]])){
        # can't find a column
        paste0(" ", name, " is NULL in new data")
      } else {
        data_type <- get_data_type(data[[name]])
        if((data_type != original_type) &&
           # difference of factor and character is acceptable
           !(all(c(data_type, original_type) %in% c("character", "factor"))) &&
           # difference of integer and double is acceptable
           !(all(c(data_type, original_type) %in% c("double", "integer")))){
          # data type is different
          paste0(name, ": ", original_type, " - ", data_type)
        } else {
          NA_character_
        }
      }
    }, FUN.VALUE = "")

    if(any(!is.na(message))) {
      stop(paste0("Data type mismatch detected for ", paste0(message[!is.na(message)], collapse = ", ")))
    }
  }
  TRUE
}

#' turn character predictor columns into factors,
#' with the same levels as training data.
#' @param flevels list. Names are column names, and values are factor levels for the columns.
#' @param data new data to predict on.
factorize_data <- function(flevels, data) {
  fcol_names <- names(flevels)
  if (length(flevels) > 0) {
    for (i in 1:length(flevels)) {
      if (class(data[[fcol_names[[i]]]]) == "character") {
        data[[fcol_names[[i]]]] <- factor(data[[fcol_names[[i]]]], levels = flevels[[i]])
      }
    }
  }
  data
}

# This is used in model building functions
# to create meta data.
# It contains terms to create model and
# column types of the variables.
# Its's used for column type validation.
# return value looks like following example.
# list(
#   types = c(col1 = "numeric", col2 = "character"),
#   terms = res ~ col1 + col2
# )
create_model_meta <- function(df, formula) {
  ret <- list()
  tryCatch({
    md_frame <- model.frame(formula, data = df)
    ret$terms <- terms(md_frame, formula)
    # To avoid saving a huge environment when caching with RDS.
    attr(ret$terms, ".Environment") <- NULL

    pred_cnames <- all.vars(ret$terms)[-1]

    # capture column data types info
    types <- vapply(pred_cnames, function(cname) {
      get_data_type(df[[cname]])
    }, FUN.VALUE = "")
    names(types) <- pred_cnames
    ret$types <- types

    # capture factor levels info so that we can use same levels
    # when we preprocess newdata.
    flevels <- list()
    for (cname in pred_cnames) {
      if (is.factor(df[[cname]])) {
        flevels[[cname]] <- levels(df[[cname]])
      }
    }
    ret$flevels <- flevels
  }, error = function(e){
    NULL
  })
  ret
}

#' NSE version of unnest_without_empty_
#' @export
unnest_without_empty <- function(data, nested) {
  nested_col <- col_name(substitute(nested))
  unnest_without_empty_(data, nested_col)
}

#' unnest with removing NULL or empty list
#' @export
unnest_without_empty_ <- function(data, nested_col) {
  validate_empty_data(data)
  empty <- list_n(data[[nested_col]]) == 0
  without_empty <- data[!empty, ]
  if(nrow(without_empty) == 0){
    # returns 0 row data frame,
    # if all values in nested_col are empty
    without_empty
  } else {
    unnest_with_drop(without_empty, !!rlang::sym(nested_col))
  }
}

#' Count TRUE in a vector
#' @param x vector
#' @export
true_count <- function(x) {
  sum(x, na.rm = TRUE)
}

#' Count FALSE in a vector
#' @param x vector
#' @export
false_count <- function(x) {
  sum(!x, na.rm = TRUE)
}

#' Percentage of TRUE in a vector
#' @param x vector
#' @export
true_pct <- function(x) {
  sum(x, na.rm =!all(is.na(x))) / length(x) * 100
}

#' Percentage of FALSE in a vector
#' @param x vector
#' @export
false_pct <- function(x) {
  sum(!x, na.rm =!all(is.na(x))) / length(x) * 100
}

#' Count NA in a vector
#' @param x vector
#' @export
na_count <- function(x) {
  sum(is.na(x))
}

#' Count Non NA in a vector
#' @param x vector
#' @export
non_na_count <- function(x) {
  sum(!is.na(x))
}

#' Percentage of NA in a vector
#' @param x vector
#' @export
na_pct <- function(x) {
  sum(is.na(x)) / length(x) * 100
}

#' Percentage of Non NA in a vector
#' @param x vector
#' @export
non_na_pct <- function(x) {
  sum(!is.na(x)) / length(x) * 100
}

#' Ratio of NA in a vector
#' @param x vector
#' @export
na_ratio <- function(x) {
  sum(is.na(x)) / length(x)
}

#' Ratio of TRUE in a vector
#' @param x vector
#' @export
true_ratio <- function(x) {
  sum(x, na.rm =!all(is.na(x))) / length(x)
}

#' Ratio of FALSE in a vector
#' @param x vector
#' @export
false_ratio <- function(x) {
  sum(!x, na.rm =!all(is.na(x))) / length(x)
}

#' Ratio of Non NA in a vector
#' @param x vector
#' @export
non_na_ratio <- function(x) {
  sum(!is.na(x)) / length(x)
}

#' This is a wrapper of tidyr::unnest
#' to change the default of .drop,
#' so that it always drops other list
#' columns, which is an expected behaviour
#' for usage in this package in most cases.
#' By default, unnest will drop other list columns
#' if unnesting the specified columns requires the
#' rows to be duplicated because of more than
#' 2 rows data frames for example.
unnest_with_drop <- function(df, ...) {
  ret <- df %>% dplyr::select_if(function(x){!is.list(x)}) %>% dplyr::bind_cols(df %>% dplyr::ungroup() %>% dplyr::select(...)) %>% tidyr::unnest(...)
  ret
}

#' validate empty data frame
validate_empty_data <- function(df) {
  if(nrow(df) == 0) {stop("Input data frame is empty.")}
  df
}

#' Execute func to each group with params
#' @param df Data frame
#' @param func Function to execute
#' @param params Parameters for func
#' @export
do_on_each_group <- function(df, func, params = quote(list()), name = "tmp", with_unnest = TRUE) {
  name <- avoid_conflict(colnames(df), name)
  # This is a list of arguments in do clause
  args <- append(list(quote(.)), rlang::call_args(params))
  call <- rlang::new_call(func, as.pairlist(args))
  eval_env <- parent.frame()
  ret <- df %>%
    dplyr::group_modify(function(.x, .y) {
      env <- rlang::new_environment(list(. = .x), parent = eval_env)
      val <- eval(call, envir = env)
      dplyr::tibble(!!rlang::sym(name) := list(val))
    }, .keep = TRUE) %>%
    dplyr::ungroup()
  if (with_unnest) {
    ret %>%
      unnest_with_drop(!!rlang::sym(name))
  } else {
    # Pass on original group_by columns via rowwise().
    # tidy_rowwise() etc. expect this info.
    grouped_cols <- grouped_by(df)
    if (length(grouped_cols) > 0) {
      ret <- ret %>% dplyr::rowwise(grouped_cols)
    } else {
      ret <- ret %>% dplyr::rowwise()
    }
    ret
  }
}

#' @export
do_on_each_group_2 <- function(df, func1, func2, params1 = quote(list()), params2 = quote(list()),
                               name1 = "model1", name2 = "model2") {
  name1 <- avoid_conflict(colnames(df), name1)
  name2 <- avoid_conflict(colnames(df), name2)
  # This is a list of arguments in do clause
  args1 <- append(list(quote(.)), rlang::call_args(params1))
  args2 <- append(list(quote(.)), rlang::call_args(params2))
  call1 <- rlang::new_call(func1, as.pairlist(args1))
  call2 <- rlang::new_call(func2, as.pairlist(args2))
  eval_env <- parent.frame()
  ret <- df %>%
    dplyr::group_modify(function(.x, .y) {
      env <- rlang::new_environment(list(. = .x), parent = eval_env)
      val1 <- eval(call1, envir = env)
      val2 <- eval(call2, envir = env)
      dplyr::tibble(!!rlang::sym(name1) := list(val1), !!rlang::sym(name2) := list(val2))
    }, .keep = TRUE) %>%
    dplyr::ungroup()
  # Pass on original group_by columns via rowwise().
  # tidy_rowwise() etc. expect this info.
  grouped_cols <- grouped_by(df)
  if (length(grouped_cols) > 0) {
    ret <- ret %>% dplyr::rowwise(grouped_cols)
  } else {
    ret <- ret %>% dplyr::rowwise()
  }
  ret
}

#' @export
#' Utility function that categorizes numeric column based on the type argument.
#' For example, if type argument is aschar, the column value is categorized as character.
categorize_numeric <- function(x, type = "asnum") {
  ret <- NULL
  switch(type,
     asnum = {
       ret <- as.numeric(x)
     },
     asint = {
       ret <- as.integer(x)
     },
     asintby10 = {
       ret <- floor(x/10)*10
     },
     aschar = {
       ret <- as.character(x)
     })
  ret
}

#' @export
extract_from_date <- function(x, type = "fltoyear") {
  ret <- NULL
  switch(type,
    fltoyear = {
      ret <- lubridate::floor_date(x, unit="year")
    },
    # This key is a synonym for fltoyear and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    rtoyear = {
      ret <- lubridate::floor_date(x, unit="year")
    },
    fltohalfyear = {
      ret <- lubridate::floor_date(x, unit="halfyear")
    },
    # This key is a synonym for fltohalfyear and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    rtohalfyear = {
      ret <- lubridate::floor_date(x, unit="halfyear")
    },
    fltoquarter = {
      ret <- lubridate::floor_date(x, unit="quarter")
    },
    # This key is a synonym for fltoquarter and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    rtoq = {
      ret <- lubridate::floor_date(x, unit="quarter")
    },
    fltobimonth = {
      ret <- lubridate::floor_date(x, unit="bimonth")
    },
    # This key is a synonym for fltobimonth and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    rtobimon = {
      ret <- lubridate::floor_date(x, unit="bimonth")
    },
    fltomonth = {
      ret <- lubridate::floor_date(x, unit="month")
    },
    # This key is a synonym for fltomonth and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    rtomon = {
      ret <- lubridate::floor_date(x, unit="month")
    },
    fltoweek = {
      ret <- lubridate::floor_date(x, unit="week")
    },
    # This key is a synonym for fltoweek and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    rtoweek = {
      ret <- lubridate::floor_date(x, unit="week")
    },
    fltoday = {
      ret <- lubridate::floor_date(x, unit="day")
    },
    # This key is a synonym for fltoday and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    rtoday = {
      ret <- lubridate::floor_date(x, unit="day")
    },
    # This key is required by Exploratory Desktop for Summarize Group Dialog
    rtohour = {
      ret <- lubridate::floor_date(x, unit="hour")
    },
    # This key is required by Exploratory Desktop for Summarize Group Dialog
    rtomin = {
      ret <- lubridate::floor_date(x, unit="minute")
    },
    # This key is required by Exploratory Desktop for Summarize Group Dialog
    rtosec = {
      ret <- lubridate::floor_date(x, unit="second")
    },
    year = {
      ret <- lubridate::year(x)
    },
    halfyear = {
      ret <- (lubridate::month(x)+5) %/% 6
    },
    quarter = {
      ret <- lubridate::quarter(x)
    },
    bimonth = {
      ret <- (lubridate::month(x)+1) %/% 2
    },
    # This key is a synonym for bimonth and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    bimon = {
      ret <- (lubridate::month(x)+1) %/% 2
    },
    month = {
      ret <- lubridate::month(x)
    },
    # This key is a synonym for month and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    mon = {
      ret <- lubridate::month(x)
    },
    monthname = {
      ret <- lubridate::month(x, label=TRUE)
    },
    # This key is a synonym for monthname and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    monname = {
      ret <- lubridate::month(x, label=TRUE)
    },
    monthnamelong = {
      ret <- lubridate::month(x, label=TRUE, abbr=FALSE)
    },
    # This key is a synonym for monthnamelong and is required by Exploratory Desktop for Chart and Summarize Group Dialog.
    # The reason for having the synonym is that Analytics and Chart/Summarize Group Dialog use two different keys for this function.
    monnamelong = {
      ret <- lubridate::month(x, label=TRUE, abbr=FALSE)
    },
    monthname_with_year = {
      ret <- format(x, "%Y-%m")
    },
    week = {
      ret <- lubridate::week(x)
    },
    week_of_month = {
      ret <- exploratory::week(x, unit="month")
    },
    week_of_quarter = {
      ret <- exploratory::week(x, unit="quarter")
    },
    day = {
      # Convert integer to numeric. mmpf::marginalPrediction we use for partial dependence throws assertion error, if the data is integer and specified grid points are not integer.
      ret <- as.numeric(lubridate::day(x))
    },
    # This key is required by Exploratory Desktop for Summarize Group Dialog
    dayofyear = {
      ret <- lubridate::yday(x)
    },
    # This key is required by Exploratory Desktop for Summarize Group Dialog.
    dayofquarter = {
      ret <- lubridate::qday(x)
    },
    # This key is required by Exploratory Desktop for Summarize Group Dialog.
    dayofweek = {
      ret <- lubridate::wday(x)
    },
    wday = {
      ret <- lubridate::wday(x, label=TRUE)
    },
    # This key is required by Exploratory Desktop for Summarize Group Dialog.
    wdaylong = {
      ret <- lubridate::wday(x, label=TRUE, abbr=FALSE)
    },
    # This key is required by Exploratory Desktop for Chart, Analytics, and Data Wrangling.
    weekend = {
      ret <- weekend(x)
    },
    hour = {
      ret <- lubridate::hour(x)
    },
    minute = {
      ret <- lubridate::minute(x)
    },
    second = {
      ret <- lubridate::second(x)
    })
  ret
}

#' @export
#' It returns Weekend if the provided date is weekend and Weekday if the provided date is weekday.
#' @param x - Date (or POSIXct)
weekend <- function(x){
  ret <- dplyr::if_else(is.na(x), NA_character_,
                        #if it's 1: Sun or 7: Sat, assume it's Weekend.
                        dplyr::if_else(lubridate::wday(x, label = F, week_start = 7) %in% c(1,7),  "Weekend", "Weekday"))
  factor(ret, levels = c("Weekday", "Weekend"))
}

#' @export
#' Wrapper function for zipangu::is_jholiday
#' To get correct Japanese Holiday information with zipangu's is_jholiday API,
#' week start day (i.e. lubridate.week.start) should be 7 (Sunday).
#' But there are cases that users want to use a different week start day
#' and still want to detect the correct Japanese holidays.
#' To workaround it, this wrapper function first sets the week start day to 7 (Sunday)
#' and switches it back to the original value once the process is done.
#'
is_japanese_holiday <- function(date) {
  # This API is originally from https://github.com/uribo/zipangu/blob/main/R/jholiday.R
  # With this wrapper function, we added NA handling fix as well lubridate.week.start handling fix on top of it.

  # Remember the current option so that we can restore to it once the process is done.
  current_option <- getOption("lubridate.week.start")
  result <- tryCatch({
    # Make sure to set 7 as the week start date to make the result stable.
    # This is required since zipangu calls lubridate::wday without passing wee_start argument. (see https://github.com/uribo/zipangu/issues/40 for details)
    options(lubridate.week.start = 7)
    date <-
      lubridate::as_date(date)
      # make sure to exclude NA otherwise, lubridate::as_date(unlist(zipangu::jholiday(yr, "en")))
    yr <-
      unique(lubridate::year(date[!is.na(date)]))
    jholidays <-
      unique(c(
        zipangu:::jholiday_df$date,            # Holidays from https://www8.cao.go.jp/chosei/shukujitsu/syukujitsu.csv
        lubridate::as_date(unlist(zipangu::jholiday(yr, "en")))   # Calculated holidays
      ))

    # exclude NA from jholidays then check if the date is Japanese Holiday or not.
    date %in% jholidays[!is.na(jholidays)]
  }, error=function(cond) {
    stop(cond)
  }, finally = {
    options(lubridate.week.start = current_option)
  })
  result
}

#' @export
extract_from_numeric <- function(x, type = "asdisc") {
  switch(type,
    asnum = {
      ret <- x
    },
    asint = {
      ret <- as.integer(x)
    },
    asintby10 = {
      ret <- floor(x/10) * 10
    },
    aschar = {
      ret <- as.character(x)
    })
  ret
}

#' Calculate R-Squared
#' @param null_model_mean - Mean value the basis null model gives.
#'                          To calculate R-Squared for test data, one from training data should be specified here.
#' @param is_test_data - logical vector that indicates test data portion of actual and predicted.
#' @export
r_squared <- function(actual, predicted, null_model_mean=NULL, is_test_data=NULL) {
  # https://stats.stackexchange.com/questions/230556/calculate-r-square-in-r-for-two-vectors
  # https://en.wikipedia.org/wiki/Coefficient_of_determination
  if (!is.null(is_test_data)) {
    actual <- actual[is_test_data]
    predicted <- predicted[is_test_data]
  }
  if (is.null(null_model_mean)) {
    # if null_model_mean is not specified, use mean of actual.
    null_model_mean <- mean(actual, na.rm=TRUE)
  }
  ret <- 1 - (sum((actual-predicted)^2, na.rm=TRUE)/sum((actual-null_model_mean)^2, na.rm=TRUE))
  ret
}

adjusted_r_squared <- function(rsq, n_observations, df_residual) {
  ret <- 1 - (1 - rsq) * (n_observations - 1) / df_residual
  ret
}

#' Calculate MAE.
#' @param actual - Vector that includes actual value. The part is_test_data is FALSE should be actual value.
#' @param predicted - Vector that includes predicted value. The part is_test_data is TRUE should be predicted value.
#' @param is_test_data - logical vector that indicates test data portion of actual and predicted.
#'   NULL (default) evaluates the whole vector, mirroring rmse().
#' @export
mae <- function(actual, predicted, is_test_data=NULL) {
  if (!is.null(is_test_data)) {
    actual <- actual[is_test_data]
    predicted <- predicted[is_test_data]
  }
  ret <- mean(abs(actual-predicted), na.rm=TRUE)
  ret
}

#' Calculate Mean Error (ME), a.k.a. mean bias error.
#'
#' Unlike MAE / RMSE, the errors are NOT made absolute, so the positive and the
#' negative errors cancel each other out. That is exactly the point: it measures
#' the model's average BIAS rather than its average magnitude of error.
#'   mean(actual - predicted) > 0  =>  predictions are on average too low  (under-prediction)
#'   mean(actual - predicted) < 0  =>  predictions are on average too high (over-prediction)
#' Because of the sign, the argument order matters here (rmse()/mae() are symmetric,
#' this one is not). Always pass actual first.
#' @param actual - Vector that includes actual value. The part is_test_data is FALSE should be actual value.
#' @param predicted - Vector that includes predicted value. The part is_test_data is TRUE should be predicted value.
#' @param is_test_data - logical vector that indicates test data portion of actual and predicted.
#'   NULL (default) evaluates the whole vector, mirroring rmse()/mae().
#' @export
mean_error <- function(actual, predicted, is_test_data=NULL) {
  if (!is.null(is_test_data)) {
    actual <- actual[is_test_data]
    predicted <- predicted[is_test_data]
  }
  ret <- mean(actual-predicted, na.rm=TRUE)
  ret
}

#' Calculate RMSE.
#' @param actual - Vector that includes actual value. The part is_test_data is FALSE should be actual value.
#' @param predicted - Vector that includes predicted value. The part is_test_data is TRUE should be predicted value.
#' @param is_test_data - logical vector that indicates test data portion of actual and predicted.
#' @export
rmse <- function(actual, predicted, is_test_data=NULL) {
  if (!is.null(is_test_data)) {
    actual <- actual[is_test_data]
    predicted <- predicted[is_test_data]
  }
  ret <- sqrt(mean((actual-predicted)^2, na.rm=TRUE))
  ret
}

#' Calculate MAPE.
#' @param actual - Vector that includes actual value. The part is_test_data is FALSE should be actual value.
#' @param predicted - Vector that includes predicted value. The part is_test_data is TRUE should be predicted value.
#' @param is_test_data - logical vector that indicates test data portion of actual and predicted.
#' @export
mape <- function(actual, predicted, is_test_data) {
  actual <- actual[is_test_data]
  predicted <- predicted[is_test_data]
  ret <- mean(abs((actual-predicted)/actual), na.rm=TRUE)
  ret
}

# https://stackoverflow.com/questions/11092536/forecast-accuracy-no-mase-with-two-vectors-as-arguments
computeMASE <- function(forecast, train, test, period){

  # forecast - forecasted values
  # train - data used for forecasting .. used to find scaling factor
  # test - actual data used for finding MASE.. same length as forecast
  # period - in case of seasonal data.. if not, use 1

  forecast <- as.vector(forecast)
  train <- as.vector(train)
  test <- as.vector(test)

  n <- length(train)
  scalingFactor <- mean(abs(train[(period+1):n] - train[1:(n-period)]), na.rm=TRUE)

  et <- abs(test-forecast)
  qt <- et/scalingFactor
  meanMASE <- mean(qt, na.rm=TRUE)
  return(meanMASE)
}

#' Calculate MASE.
#' @param actual - Vector that includes actual value. The part is_test_data is FALSE should be actual value.
#' @param predicted - Vector that includes predicted value. The part is_test_data is TRUE should be predicted value.
#' @param is_test_data - logical vector that indicates test data portion of actual and predicted.
#' @export
mase <- function(actual, predicted, is_test_data, period = 1) {
  train <- actual[!is_test_data]
  test <- actual[is_test_data]
  forecast <- predicted[is_test_data]
  ret <- computeMASE(forecast, train, test, period)
  ret
}


#' Return result of %in% if y is not empty or NULL. Otherwise return TRUE.
#' We use this for filter condition controlled by a variable so that filtering is effectively
#' skipped when the variable is empty or NULL.
#' @export
`%in_or_all%` <- function(x,y) {
  if (length(y) == 0) {
    return(!(x %in% y))
  }
  else {
    return(x %in% y)
  }
}

#' Return result of "==" if y is a single value and not empty or NULL.
#' If y is not a single value, use `%in_or_all%`.
#' If y is empty or NULL, return TRUE.
#' This is used for filter conditions controlled by a variable, so that filtering
#' is effectively skipped when the variable is empty or NULL.
#' @export
`%equal_or_all%` <- function(x, y) {
  # Zero-length y (e.g. an empty numeric/Date parameter with no selection) means "all".
  if (length(y) == 0) {
    return(TRUE)
  }
  # Use %in_or_all% if y has more than one element
  else if (length(y) > 1) {
    return(x %in_or_all% y)
  }
  # Check if y is NULL or empty
  else if (is.null(y) || (is.character(y) && all(y == ""))) {
    return(TRUE)
  }
  # Otherwise, perform equality comparison
  else {
    return(x == y)
  }
}

#' Return result of "!=" if y is a single value and not empty or NULL.
#' If y is not a single value, use `x %nin% y`.
#' If y is empty or NULL, return TRUE.
#' This is used for filter conditions controlled by a variable, so that filtering
#' is effectively skipped when the variable is empty or NULL.
#' @export
`%not_equal_or_all%` <- function(x, y) {
  # Zero-length y (e.g. an empty numeric/Date parameter with no selection) means "all".
  if (length(y) == 0) {
    return(TRUE)
  }
  # Use x %nin% y if y has more than one element
  else if (length(y) > 1) {
    return(x %nin% y)
  }
  # Check if y is NULL or empty
  else if (is.null(y) || (is.character(y) && y == "")) {
    return(TRUE)
  }
  # Otherwise, perform inequality comparison
  else {
    return(x != y)
  }
}

#' Return result of ">" if y is not empty or NULL. Otherwise return TRUE.
#' We use this for filter condition controlled by a variable so that filtering is effectively
#' skipped when the variable is empty or NULL.
#' @export
`%greater_or_all%` <- function(x,y) {
  if (length(y) == 0 || is.null(y) || (is.character(y) && y == "")) {
    return (TRUE)
  }
  else {
    return(x > y)
  }
}

#' Return result of ">=" if y is not empty or NULL. Otherwise return TRUE.
#' We use this for filter condition controlled by a variable so that filtering is effectively
#' skipped when the variable is empty or NULL.
#' @export
`%greater_or_equal_or_all%` <- function(x,y) {
  if (length(y) == 0 || is.null(y) || (is.character(y) && y == "")) {
    return (TRUE)
  }
  else {
    return(x >= y)
  }
}

#' Return result of ">" if y is not empty or NULL. Otherwise return TRUE.
#' We use this for filter condition controlled by a variable so that filtering is effectively
#' skipped when the variable is empty or NULL.
#' @export
`%less_or_all%` <- function(x,y) {
  if (length(y) == 0 || is.null(y) || (is.character(y) && y == "")) {
    return (TRUE)
  }
  else {
    return(x < y)
  }
}

#' Return result of "<=" if y is not empty or NULL. Otherwise return TRUE.
#' We use this for filter condition controlled by a variable so that filtering is effectively
#' skipped when the variable is empty or NULL.
#' @export
`%less_or_equal_or_all%` <- function(x,y) {
  if (length(y) == 0 || is.null(y) || (is.character(y) && y == "")) {
    return (TRUE)
  }
  else {
    return(x <= y)
  }
}


#' Column reorder function we use from Reorder steps of Exploratory.
#' @export
reorder_cols <- function(df, ...) {
  # use any_of to make it work even if the columns in the arguments do not exist.
  dplyr::select(df, dplyr::any_of(!!purrr::flatten_chr(purrr::map(rlang::quos(...), rlang::as_name))), dplyr::everything())
}

#' @export
excel_numeric_to_date <- function(date_num, date_system = "modern",
                                  include_time = FALSE, round_seconds = TRUE) {
  # working around https://github.com/sfirke/janitor/issues/241
  # by applying as.numeric on the input in case it is integer.
  janitor::excel_numeric_to_date(as.numeric(date_num), date_system = date_system,
                                 include_time = include_time, round_seconds = round_seconds)
}

#' @export
excel_numeric_to_datetime <- function(datetime_num, tz = "", ...) {
  res <- openxlsx::convertToDateTime(as.numeric(datetime_num), tz = tz, ...)
  # Convert output timezone to the specified tz, in addition to reading the number with the tz.
  res <- lubridate::with_tz(res, tz = tz)
  res
}

#' A utility function for One-hot encoding
#' @export
one_hot <- function(df, key) {
  key_quo <- rlang::enquo(key)
  key_name <- rlang::as_name(key_quo)

  # Use pivot_wider in one-hot encoding mode with column name prefix.
  df %>%
    pivot_wider(
      names_from = !!key_quo,
      names_prefix = paste0(key_name, "_")
    )
}

# API to get a list of argument names
extract_argument_names <- function(...) {
  q <- rlang::quos(...)
  purrr::map(q, function(x){rlang::quo_name(x)})
}

#'Wrapper function for dplyr::bind_rows to support named data frames when it's called inside dplyr chain.
#'@export
bind_rows <- function(..., id_column_name = NULL, current_df_name = '', force_data_type = FALSE, .id = NULL, encoding = NULL, use_col_index_as_col_name = FALSE) {
  # for compatiblity with dply::bind_rows
  # if dplyr::bind_rows' .id argument is passed and id_column_name is NA
  # use dplyr::bind_rows' .id argumetn value as id_column_name
  if(!is.null(.id) && is.null(id_column_name)) {
    id_column_name = .id
  }
  # get a list of argument names to resolve data frame names passed to this bind_rows.
  # only exception is the current data frame which is passed via dplyr pipe operation (%>%).
  # it becomes period (.) instead of actual df name.
  args <- extract_argument_names(...)
  # If the dplyr::bind_rows is called within a dplyr chain like df1 %>% dplyr::bind_rows(list(df_2 = df2, df_3 = df3), .id="id"),
  # since df1 does not have a name, the "id" column of the resulting data frame does not have the data frame name for rows from df1.
  # To workaround this issue, set a name to the first data frame with the value specified by fistLabel argument as a pre-process
  # then pass the updated list to dplyr::bind_rows.
  dataframes_updated <- list()
  # Create a list of data frames from arguments passed to bind_rows.
  dataframes <- list()
  # In order to avoid unexpected data structure change by flattening,
  # we call dots_values here instead of dots_list.
  # Since return from dots_values can be a nested list, let's flatten it here.
  purrr::map(rlang::dots_values(...), function(x) {
    if ('data.frame' %in% class(x)) {
      # If x is a data frame, need to enclose it with list() to add to a list. https://stackoverflow.com/questions/33177118/append-a-data-frame-to-a-list
      dataframes <<- c(dataframes, list(x))
    }
    else {
      # Here we assume that x is a list of data frames.
      dataframes <<- c(dataframes, x)
    }
  })

  if(force_data_type || stringr::str_length(current_df_name) >0) {
    index <- 1;
    # for the case where a user passes a list that contains key (data frame name) and value (data frame) pair.
    if(!is.null(names(dataframes))) {
      # iterate data frames list by name as a key.
      for (name in names(dataframes)) {
        # for the first item, it's the data frame passed via %>% operator, so it does not have a key (data frame name) yet.
        # so populate the key with the value passed by first_id argument.
        if(stringr::str_length(current_df_name) > 0 && index == 1) {
          # if force_data_type is set, force character as column data types
          if(force_data_type) {
            dataframes_updated[[current_df_name]] <- dplyr::mutate_all(dataframes[[1]], list(as.character=as.character))
          } else {
            dataframes_updated[[current_df_name]] <- dataframes[[1]]
          }
        } else {
          # if the key (data frame name) is empty, use index instead.
          if(name == "") {
            name = index;
          }
          # force character as column data types
          if(force_data_type) {
            dataframes_updated[[name]] <- dplyr::mutate_all(dataframes[[name]], list(as.character=as.character))
          } else {
            dataframes_updated[[name]] <- dataframes[[name]]
          }
        }
        index <- index + 1
      }
    } else { # for the case that list does not have key (data frame name), use index number.
      for(i in 1:length(dataframes)) {
        # check if we can get each data frame name from the arguments
        df_name <- args[[i]]
        if(is.na(df_name) || df_name == "") {
          # if we cannot find data fram name, use index i instead.
          df_name = i
        }
        # if force_data_type is set, force character as column data types
        if(force_data_type) {
          if(stringr::str_length(current_df_name) > 0) {
            if(i == 1) {  # for the first item, use current_df_name
              dataframes_updated[[current_df_name]] <- dplyr::mutate_all(dataframes[[i]], as.character)
            } else {
              dataframes_updated[[df_name]] <- dplyr::mutate_all(dataframes[[i]], as.character)
            }
          } else {
            dataframes_updated[[i]] <- dplyr::mutate_all(dataframes[[i]], as.character)
          }
        } else {
          # if we need to set data frame name to each row as a new column
          if(stringr::str_length(current_df_name) > 0) {
            if(i == 1) { # for the first item, use current_df_name
              dataframes_updated[[current_df_name]] <- dataframes[[i]]
            } else {
              dataframes_updated[[df_name]] <- dataframes[[i]]
            }
          } else { # otherwise, keep using index
            dataframes_updated[[i]] <- dataframes[[i]]
          }
        }
      }
    }
    # if use_col_index_as_col_name is set as TRUE
    # Set X1, X2, ... as column names
    if (use_col_index_as_col_name) {
      dataframes_updated <- lapply(dataframes_updated, function(df) {
        colnames(df) <- stringr::str_c("X", c(1:ncol(df)))
        df
      })
    }
    # create a name for the column that holds data frame name.
    # and make sure to make the column name uniqe with avoid_conflict API.
    if(!is.null(id_column_name)) {
      new_id <- avoid_conflict(colnames(dataframes_updated[[1]]), id_column_name)
    } else {
      new_id  = id_column_name
    }
    #re-evaluate column data types
    if(force_data_type) {
      # If encoding is passed, use it to set locale argument of readr::type_convert to avoid unwanted garbled character on Windows for non-ascii data with 'unknown' encoding.
      # 'unknown' encoding can happen with dplyr::recode and dplyr::case_when.
      # We are already working them around by having wrappers for those functions in the first place, but we keep this encoding
      # argument so that we can work it around if we find new cases.
      if(!is.null(encoding)) {
        readr::type_convert(dplyr::bind_rows(dataframes_updated, .id = new_id), locale = readr::locale(encoding = encoding))
      } else {
        readr::type_convert(dplyr::bind_rows(dataframes_updated, .id = new_id))
      }
    } else {
      dplyr::bind_rows(dataframes_updated, .id = new_id)
    }
  } else {
    # if .id argument is passed, create a name for the column that holds data frame name.
    # and make sure to make the column name unique with avoid_conflict API.
    if(!is.null(id_column_name)) {
      new_id <- avoid_conflict(colnames(dataframes[[1]]), id_column_name)
    } else {
      new_id <- id_column_name
    }
    # if use_col_index_as_col_name is set as TRUE
    # Set X1, X2, ... as column names
    if (use_col_index_as_col_name) {
      dataframes <- lapply(dataframes, function(df) {
        colnames(df) <- stringr::str_c("X", c(1:ncol(df)))
        df
      })
    }
    dplyr::bind_rows(dataframes, .id = new_id)
  }
}

# bind_rows wrapper to avoid the issue that column names like "a...1" is reduced to "a".
# We use this internally in functions like prediction() to avoid such an issue.
bind_rows_safe <- function(df1, df2) {
  colnames1 <- colnames(df1)
  colnames2 <- colnames(df2)
  colnames_unique <- unique(c(colnames1, colnames2))
  safe_names <- paste('c', 1:length(colnames_unique), sep = '')
  names(colnames_unique) <- safe_names
  names(safe_names) <- colnames_unique
  names(df1) <- safe_names[colnames1]
  names(df2) <- safe_names[colnames2]
  ret <- dplyr::bind_rows(df1, df2)
  names(ret) <- colnames_unique[names(ret)]
  ret
}

#'Wrapper function for dplyr's set operations to support ignoring data type difference.
set_operation_with_force_character <- function(func, x, y, ...) {
  x <- dplyr::mutate_all(x, as.character)
  y <- dplyr::mutate_all(y, as.character)
  readr::type_convert(func(x, y, ...))
}

#'Wrapper function for dplyr::union to support ignoring data type difference.
#'@export
union <- function(x, y, force_data_type = FALSE, ...) {
  if(!is.na(force_data_type) && class(force_data_type) ==  "logical" && force_data_type == FALSE)  {
    dplyr::union(x, y, ...)
  } else {
    set_operation_with_force_character(dplyr::union, x, y, ...)
  }
}

#'Wrapper function for dplyr::union_all to support ignoring data type difference.
#'@export
union_all <- function(x, y, force_data_type = FALSE, ...) {
  if(!is.na(force_data_type) && class(force_data_type) ==  "logical" && force_data_type == FALSE)  {
    dplyr::union_all(x, y, ...)
  } else {
    set_operation_with_force_character(dplyr::union_all, x, y, ...)
  }
}

#'Wrapper function for dplyr::intersect to support ignoring data type difference.
#'@export
intersect <- function(x, y, force_data_type = FALSE, ...) {
  if(!is.na(force_data_type) && class(force_data_type) ==  "logical" && force_data_type == FALSE)  {
    dplyr::intersect(x, y, ...)
  } else {
    set_operation_with_force_character(dplyr::intersect, x, y, ...)
  }
}

#'Wrapper function for dplyr::setdiff to support ignoring data type difference.
#'@export
setdiff <- function(x, y, force_data_type = FALSE, ...) {
  if(!is.na(force_data_type) && class(force_data_type) ==  "logical" && force_data_type == FALSE)  {
    dplyr::setdiff(x, y, ...)
  } else {
    set_operation_with_force_character(dplyr::setdiff, x, y, ...)
  }
}

#'Wrapper function for dplyr::recode to workaround encoding info getting lost.
#'@export
recode <- function(x, ..., type_convert = FALSE, .default = NULL, .missing = NULL) {
  # Recreate the dynamic dots. Without it recoding a single dot (".") leads to an error when called from inside mutate().
  map <- list(...)
  ret <- dplyr::recode(x, !!!map, .default = .default, .missing = .missing)
  # Workaround for the issue that Encoding of recoded values becomes 'unknown' on Windows.
  # Such values are displayed fine on the spot, but later if bind_row is applied,
  # they get garbled. Working it around by converting to UTF-8.
  if (Sys.info()['sysname'] == 'Windows' &&
      ((is.character(x) && is.character(ret) &&
        all(Encoding(x) == 'UTF-8') && # Do it only when all values were originally UTF-8, and some turned into 'unknown'.
        all(Encoding(ret) %in% c('UTF-8', 'unknown'))) ||
       (!is.character(x) || is.character(ret)))) { # If original is non-character column like numeric, the resulting column's encoding seems to become 'unknown' too.
    ret <- tryCatch({
      enc2utf8(ret)
    }, error = function(e) { # In case of error, just use the original.
      ret
    })
  }
  if (type_convert && is.character(ret)) {
    # try to guess the data type for recoded value.
    tryCatch({
      ret <- readr::type_convert(tibble::tibble(x = ret))$x
    })
  }
  ret
}

# Get the unique values. Used for recode_factor.
get_unique_values<-function (x, limit) {
  if (is.factor(x)) {
    # Do not sort to keep the level order.
    return (utils::head(levels(x), limit))
  } else {
    return (sort(utils::head(unique(x), limit)))
  }
}

#'Wrapper function for dplyr::recode_factor to workaround encoding info getting lost and to handle levels.
#'@export
recode_factor <- function(x, ..., reverse_order = FALSE, .default = NULL, .missing = NULL, .ordered = TRUE) {
  current_levels = NULL;
  num_of_unique_value = NULL;
  # if input is factor, remember original levels and number of unique values.
  if (is.factor(x)) {
    current_levels <- levels(x)
    num_of_unique_value <- length(current_levels)
  } else { # if input is not factor, get unique values sorted by count and remember it as current level.
    if (!is.character(x)) {
      x <- as.character(x) # to make forcats::fct_relevel works, convert it to character.
    }
    current_levels <- get_unique_values(x, length(x))
    num_of_unique_value <- length(current_levels)
  }
  replacements <- dplyr:::dplyr_quosures(...)
  argumentLength = length(replacements)

  # Recreate the dynamic dots. Without it recoding a single dot (".") leads to an error when called from inside mutate().
  map <- list(...)
  # check if all the unique values are recoded
  if (argumentLength == num_of_unique_value) { # if all the values are recoded, just call recode_factor so that level is automatically adjusted.
      ret <- dplyr::recode_factor(x, !!!map, .default = .default, .missing = .missing, .ordered = .ordered)
  } else { # if not all the unique values are recoded, need to adjust ordering manually.
    if (!is.factor(x)) { # check if input is factor.
      # make sure to apply current_levels before doing recode, so that current levels is honored.
      x <- forcats::fct_relevel(x, current_levels)
    }
    if (is.null(.default)) {
      # pass current_levels to .default argument to keep the levels in the input.
      ret <- dplyr::recode(x, !!!map, .default = current_levels, .missing = .missing)
    } else {
      ret <- dplyr::recode(x, !!!map, .default = .default, .missing = .missing)
    }
  }
  # Workaround for the issue that Encoding of recoded values becomes 'unknown' on Windows.
  # Such values are displayed fine on the spot, but later if bind_row is applied,
  # they get garbled. Working it around by converting to UTF-8.
  if (Sys.info()['sysname'] == 'Windows' &&
      ((is.character(x) && is.character(ret) &&
        all(Encoding(x) == 'UTF-8') && # Do it only when all values were originally UTF-8, and some turned into 'unknown'.
        !all(Encoding(ret) == 'UTF-8') && # If all the return values are UTF-8, ignore it.
        all(Encoding(ret) %in% c('UTF-8', 'unknown'))) ||
       (!is.character(x) || is.character(ret)))) { # If original is non-character column like numeric, the resulting column's encoding seems to become 'unknown' too.
    ret <- tryCatch({
      enc2utf8(ret)
    }, error = function(e) { # In case of error, just use the original.
      ret
    })
  }
  if (reverse_order) { # if need to reverse the order, call forcats::fct_rev
    forcats::fct_rev(ret)
  } else{
    ret
  }
}

#'Wrapper function for tidyr::pivot_longer to support type_convert argument.
#'@export
pivot_longer <- function(data,
                         cols,
                         ...,
                         cols_vary = "fastest",
                         names_to = "name",
                         names_prefix = NULL,
                         names_sep = NULL,
                         names_pattern = NULL,
                         names_ptypes = NULL,
                         names_transform = NULL,
                         names_repair = "check_unique",
                         values_to = "value",
                         values_drop_na = FALSE,
                         values_ptypes = NULL,
                         values_transform = NULL,
                         type_convert = FALSE) {
   ret <- tidyr::pivot_longer(data = data,
                              cols = {{ cols }},
                              ...,
                              cols_vary = cols_vary,
                              names_to = names_to,
                              names_prefix = names_prefix,
                              names_sep = names_sep,
                              names_pattern = names_pattern,
                              names_ptypes = names_ptypes,
                              names_repair = names_repair,
                              values_to = values_to,
                              values_drop_na = values_drop_na,
                              values_ptypes = values_ptypes,
                              values_transform = values_transform
                            )
   # if type_convert argument is TRUE and names_to column is character, auto-detect data types.
   # if type_convert argument is TRUE, auto-detect data types for each names_to column.
   if (type_convert) {
     names_to_cols <- if (is.character(names_to)) {
       names_to
     } else {
       rlang::eval_tidy(names_to)
     }

     for (name_col in names_to_cols) {
       if (is.character(ret[[name_col]])) {
         ret[[name_col]] <- readr::type_convert(data.frame(x = ret[[name_col]]))$x
       }
     }
   }
   ret
}

#'Wrapper function for dplyr::case_when to workaround encoding info getting lost.
#'@export
case_when <- function(x, ..., type_convert = FALSE) {
  ret <- dplyr::case_when(x, ...)
  # Workaround for the issue that Encoding of recoded values becomes 'unknown' on Windows.
  # Such values are displayed fine on the spot, but later if bind_row is applied,
  # they get garbled. Working it around by converting to UTF-8.
  if (Sys.info()['sysname'] == 'Windows' &&
      (is.character(ret))) { # The resulting character column's encoding seems to become 'unknown'.
    ret <- tryCatch({
      enc2utf8(ret)
    }, error = function(e) { # In case of error, just use the original.
      ret
    })
  }
  if (type_convert && is.character(ret)) {
    # try to guess the data type for case_when result.
    tryCatch({
      ret <- readr::type_convert(tibble::tibble(x = ret))$x
    })
  }
  ret
}

# This is written by removing unnecessary part from calculate_cohens_d.
#'Calculate common standard deviation.
#'@export
calculate_common_sd <- function(var1, var2) {
  df <- data.frame(var1=var1, var2=var2)
  summarized <- df %>% dplyr::group_by(var2) %>%
    dplyr::summarize(n=n(), v=var(var1, na.rm=TRUE))

  lx <- summarized$n[[1]] - 1
  ly <- summarized$n[[2]] - 1
  vx <- summarized$v[[1]]
  vy <- summarized$v[[2]]
  csd <- lx * vx + ly * vy
  csd <- csd/(lx + ly)
  csd <- sqrt(csd) # common sd computation
}

#'Calculate common standard deviation from aggregated data.
calculate_common_sd_aggregated <- function(N1, N2, s1, s2) {
  lx <- N1 - 1
  ly <- N2 - 1
  vx <- s1^2
  vy <- s2^2
  csd <- lx * vx + ly * vy
  csd <- csd/(lx + ly)
  csd <- sqrt(csd) # common sd computation
}

# Reference: https://stackoverflow.com/questions/15436702/estimate-cohens-d-for-effect-size
#'Calculate Cohen's d
#'@export
calculate_cohens_d <- function(var1, var2) {
  df <- data.frame(var1=var1, var2=var2)
  summarized <- df %>% dplyr::group_by(var2) %>%
    dplyr::summarize(n=n(), m=mean(var1, na.rm=TRUE), v=var(var1, na.rm=TRUE))

  lx <- summarized$n[[1]] - 1
  ly <- summarized$n[[2]] - 1
  mx <- summarized$m[[1]]
  my <- summarized$m[[2]]
  vx <- summarized$v[[1]]
  vy <- summarized$v[[2]]
  md  <- abs(mx - my) # mean difference (numerator)
  csd <- lx * vx + ly * vy
  csd <- csd/(lx + ly)
  csd <- sqrt(csd) # common sd computation
  cd  <- md/csd # cohen's d
}

#'Calculate Cohen's d basd on aggregated data.
calculate_cohens_d_aggregated <- function(N1, N2, X1, X2, s1, s2) {
  lx <- N1 - 1
  ly <- N2 - 1
  mx <- X1
  my <- X2
  vx <- s1^2
  vy <- s2^2
  md  <- abs(mx - my) # mean difference (numerator)
  csd <- lx * vx + ly * vy
  csd <- csd/(lx + ly)
  csd <- sqrt(csd) # common sd computation
  cd  <- md/csd # cohen's d
}

# References:
# SSb, SSt, eta squared definition: https://learningstatisticswithr.com/lsr-0.6.pdf
# Cohen's f definition: https://en.wikipedia.org/wiki/Effect_size
# Compared results with sjstats::cohens_f(), and powerAnalysis::ES.anova.oneway()
# Did not use sjstats::cohens_f() to avoid requiring entire sjstats and its dependencies.
# Did not use powerAnalysis::ES.anova.oneway() because it only works for the case all categories
# have same number of observations.
#'Calculate Cohen's f
#'@export
calculate_cohens_f <- function(var1, var2) {
  m <- mean(var1, na.rm = TRUE)
  df <- data.frame(var1=var1, var2=var2)
  summarized <- df %>% dplyr::group_by(var2) %>%
    dplyr::mutate(diff_between = mean(var1, na.rm=TRUE) - m, diff_total = var1 - m) %>% dplyr::ungroup() %>%
    dplyr::summarize(ssb=sum(diff_between^2, na.rm=TRUE), sst=sum(diff_total^2, na.rm=TRUE))
  ssb <- summarized$ssb # Sum of squares between groups
  sst <- summarized$sst # Total sum of squares
  f <- sqrt(ssb/(sst - ssb))
  f
}

# Reference: https://rdrr.io/github/markushuff/PsychHelperFunctions/src/R/cohens_w.R
#'Calculate Cohen's w from Chi-Square value and total number of observations.
#'@export
calculate_cohens_w <- function(chi_sq, N) {
  sqrt(chi_sq/N)
}

# Calculate Cohen's w from the following input for 2x2 AB test case.
# - Ratio of sample size between A and B
# - Expected overall conversion rate
# - Conversion rate difference to detect. i.e. conversion(A) - conversion(B)
calculate_cohens_w_for_ab_test <- function(a_ratio, conversion_rate, diff) {
  expected <- matrix(c(a_ratio, 1-a_ratio)) %*% matrix(c(conversion_rate, 1-conversion_rate), nrow = 1)
  # Divide the diff into a_up and b_down, without changing the overall mean conversion rate.
  a_up <- diff*(1-a_ratio)*a_ratio
  # b_down <- diff*a_ratio*(1-a_ratio) # Actually this is same as a_up
  b_down <- a_up
  # Calculate Cohen's w.
  res <- a_up^2/expected[1,1] + a_up^2/expected[1,2] + b_down^2/expected[2,1] + b_down^2/expected[2,2]
  res <- sqrt(res)
  res
}

# References:
# Cohen's f2 definition: https://en.wikipedia.org/wiki/Effect_size

calculate_cohens_f_squared <- function(r2) {
  f2 <- r2 / (1 - r2)
  f2
}

# References:
# https://stats.stackexchange.com/questions/415037/effect-size-calculation-for-kruskal-wallis-mean-rank-test
# https://rcompanion.org/handbook/F_08.html
#'Calculate epsilon squared, which is an effect size of Kruskal-Wallis test.
#'@export
calculate_epsilon_squared <- function(KW, N) {
  H = KW$statistic
  Epsilon2 = H / (N-1)
  Epsilon2
}

#'Calculates mode. Function name is capitalized to avoid conflict with base::mode(), which does something other than calculating mode.
# Reference: https://stackoverflow.com/questions/2547402/is-there-a-built-in-function-for-finding-the-mode
#'@export
get_mode <- function(x, na.rm = FALSE) {
  if(na.rm){
    x = x[!is.na(x)]
  }
  ux <- unique(x)
  return(ux[which.max(tabulate(match(x, ux)))])
}

# Returns logical vector that indicates the position of rows in df that has categorical values
# that does not appear in training_df. TRUE means such a row with unknown categorical value.
# Used to remove such rows from test/new data before predicting with the model, to avoid error.
get_unknown_category_rows_index_vector <- function(df, training_df) {
  # list of unique values of each column of training_df.
  uniq_index <- purrr::map(training_df, function(x){
    if(is.character(x) || is.factor(x) || is.logical(x)) {
      unique(x)
    }
    else {
      NULL
    }
  })

  # list of vectors each of which is logical vector indicating location of unknown values.
  # TRUE means unknown value at the row position.
  unknown_indexes <- purrr::map2(uniq_index, names(uniq_index), function(unique_values, col_name) {
    if (is.null(unique_values)) {
      FALSE
    }
    else {
      df[[col_name]] %nin% unique_values
    }
  })

  # Combine unknown_indexes into one logical vector that indicates location of rows with unknown values.
  ret <- purrr::reduce(unknown_indexes,function(x,y){x|y})
  ret
}

#' Stop with a clear message when cleanup_df_for_test left no test rows, because every test row has
#' a missing predictor value or a category value the training rows lack. Without this the model
#' library fails on the empty test set with its own error.
#' @param df_test_clean Output of cleanup_df_for_test.
#' @param df_test Test rows before cleanup_df_for_test.
#' @param df_train Training rows.
#' @param c_cols Cleaned predictor column names.
#' @param name_map Named vector (original name -> cleaned name) used to report the original names.
#' @noRd
stop_if_no_test_rows <- function(df_test_clean, df_test, df_train, c_cols, name_map) {
  if (nrow(df_test_clean) > 0) return(invisible(NULL))
  unseen <- Filter(function(col) {
    x <- df_train[[col]]
    (is.character(x) || is.factor(x) || is.logical(x)) && any(df_test[[col]] %nin% unique(x))
  }, unname(c_cols))
  orig <- names(name_map)[match(unseen, name_map)]
  orig[is.na(orig)] <- unseen[is.na(orig)]
  if (length(orig) == 0) {
    stop("No test rows are left to evaluate: every test row has a missing predictor value.")
  }
  stop(paste0("No test rows are left to evaluate: every test row has a missing predictor value or a category ",
              "value that is not in the training rows (", paste0("`", orig, "`", collapse = ", "), "). ",
              "Use a split that puts each category in the training rows, or remove the column from the predictors."))
}

# Converts logical vector such as the output from get_unknown_category_rows_index_vector into
# vector of index integer of TRUE rows.
get_row_numbers_from_index_vector <- function(index_vector) {
  seq(length(index_vector))[index_vector]
}

# Calculates average moving range of a vector.
get_average_moving_range <- function(x) {
  # Remove NAs
  x <- x[!is.na(x)]
  if (length(x) < 2) {
    return(NA)
  }
  # Calculate diffs
  diffs <- diff(x)
  diffs <- abs(diffs)
  sum_diffs <- sum(diffs)
  return(sum_diffs/length(diffs))
}

#' Returns NA value included in prediction result excluding NA
#' @param value - prediction results without NA
#' @param n_data - original data length
#' @param na_row_numbers - row numbers containing the NA value of data
restore_na <- function(value, na_row_numbers){
  n_data <- length(value) + length(na_row_numbers)
  na_at <- if (!is.null(na_row_numbers)) {
    seq_len(n_data) %in% as.integer(na_row_numbers)
  } else {
    NULL
  }
  return_value <- rep(NA, time = n_data)

  if(length(na_at) > 0){
    return_value[!na_at] <- value
    return_value
    if (is.factor(value)) {
      return_value <- levels(value)[return_value]
      return_value <- factor(return_value, levels=levels(value))
      return_value
    } else {
      return_value
    }
  } else {
    value
  }
}

# Returns a quosure that can be used as right-hand-side of arguments of mutate. Used in mutate_predictors and group_by arguments for summarize_group.
column_mutate_quosure <- function(func, cname) {
  if("call" %in% class(func)) { # TODO: better way to detect expr. Note that rlang::is_expression() returns TRUE for any expression not limited to output from rlang::expr().
    # func is an expression with . representing the column to be mutated. e.g. rlang::expr(log(., base=2))
    rlang::quo(eval(func, envir=list(.=UQ(rlang::sym(cname)))))
  } else if(is.function(func)) { # func is already a function. Use it as is.
    rlang::quo(UQ(func)(UQ(rlang::sym(cname))))
  } else if(is.na(func) || length(func)==0 || func == "none"){
    rlang::quo((UQ(rlang::sym(cname))))
  } else if (func %in% c("fltoyear","rtoyear",
      "fltohalfyear",
      "rtohalfyear",
      "fltoquarter",
      "rtoq",
      "fltobimonth",
      "rtobimon",
      "fltomonth",
      "rtomon",
      "fltoweek",
      "rtoweek",
      "fltoday",
      "rtoday",
      "rtohour",
      "rtomin",
      "rtosec",
      "year",
      "halfyear",
      "quarter",
      "bimonth",
      "bimon",
      "month",
      "mon",
      "monthname",
      "monname",
      "monthnamelong",
      "monnamelong",
      "monthname_with_year",
      "week",
      "week_of_month",
      "week_of_quarter",
      "dayofyear",
      "dayofquarter",
      "dayofweek",
      "day",
      "wday",
      "wdaylong",
      "weekend",
      "hour",
      "minute",
      "second")) {
    # For date column, call extract_from_date
    rlang::quo(extract_from_date(UQ(rlang::sym(cname)), type = UQ(func)))
  } else if (func %in% c("asnum","asint","asintby10","aschar")) {
    # For numeric column, call categorize_numeric
    rlang::quo(categorize_numeric(UQ(rlang::sym(cname)), type = UQ(func)))
  } else { # For non-numeric and non-date related function case.
    rlang::quo(UQ(func)(UQ(rlang::sym(cname))))
  }
}

# Wrapper function that takes care of dplyr::group_by and dplyr::summarize as a single step.
#' @param .data - data frame
#' @param group_cols - Columns to group_by
#' @param group_funs - Functions to apply to group_by columns
#' @param ... - Name-value pairs of summary functions. The name will be the name of the variable in the result. The value should be an expression that returns a single value like min(x), n(), or sum(is.na(y)).
#' @export
summarize_group <- function(.data, group_cols = NULL, group_funs = NULL, ...) {
  ret <- if(length(group_cols) == 0) {
    .data %>% dplyr::summarize(...)
  } else {
    # if group_cols argument is passed, make sure to ungroup first so that it won't throw an error
    # when group_cols conflict with group columns in previous steps.
    .data <- .data %>% dplyr::ungroup()
    groupby_args <- list() # default empty list
    name_list <- list()
    name_index = 1
    # If group_by columns and associated categorizing functionts are provided,
    # quote the columns/functions with rlang::quo so that dplyr can understand them.
    if (!is.null(group_cols) && !is.null(group_funs)) {
      groupby_args <- purrr::map2(group_funs, group_cols, column_mutate_quosure)
      # Set names of group_by columns in the output.
      name_list <- names(group_cols) # If names are specified in group_cols, use them for output.
      if (is.null(name_list)) { # If name is not specified, use original column names.
        name_list <- group_cols
      }
      names(groupby_args) <- name_list
      # make sure to ungroup result
      .data %>% dplyr::group_by(!!!groupby_args) %>% summarize(...) %>% dplyr::ungroup()
    } else {
      if(!is.null(group_cols)) { # In case only group_by columns are provied, group_by with the columns
        # make sure to ungroup result
        .data %>% dplyr::group_by(!!!rlang::syms(group_cols)) %>% summarize(...) %>% dplyr::ungroup()
      } else { # In case no group_by columns are provided,skip group_by
        .data %>% dplyr::summarize(...)
      }
    }
  }
  # For integer columns (like # of rows, unique), change them to numeric columns for better usability.
  # Without this, when the next transform step is a mutate using case_when that contains the # of rows as a condition,
  # case_when command fails due to data type mismatch (integer vs numeric).
  # For example, the below command fails with: Error : Problem with `mutate()` input `count`. must be a double vector, not an integer vector.
  #
  #   activities %>%
  #      summarize_group(group_cols = c(`userid` = "userid"), group_funs = c("none"), count = n()) %>%
  #         mutate(count = case_when(count > 10 ~ 10, TRUE ~ count))
  #
  ret %>% dplyr::mutate(across(where(is.integer), as.numeric))
}

# Wrapper function that takes care of dplyr::group_by and dplyr::mutate as a single step.
#' @param .data - data frame
#' @param group_cols - Columns to group_by
#' @param group_funs - Functions to apply to group_by columns
#' @param sort_cols - Columns to sort
#' @param sort_funs - Either desc or none and none means asc.
#' @param ... - Name-value pairs of mutate functions. The name will be the name of the variable in the result. The value should be an expression that returns a single value like min(x), n(), or sum(is.na(y)).
#' @export
mutate_group <- function(.data, keep_group = FALSE, group_cols = NULL, group_funs = NULL, sort_cols = NULL, sort_funs = NULL, ...) {
  ret <- if(length(group_cols) == 0) {
    if (!is.null(sort_cols) && !is.null(sort_funs)) {
      # If sort_cols and associated sort functions are provided,
      # quote the columns/functions with rlang::quo so that dplyr can understand them.
      sort_args <- purrr::map2(sort_funs, sort_cols, column_mutate_quosure)
      .data %>% dplyr::arrange(!!!sort_args) %>% dplyr::mutate(.data = .data, ...)
    } else {
      .data %>% dplyr::mutate(.data = .data, ...)
    }
  } else {
    # if group_cols argument is passed, make sure to ungroup first so that it won't throw an error
    # when group_cols conflict with group columns in previous steps.
    .data <- .data %>% dplyr::ungroup()
    groupby_args <- list() # default empty list
    name_list <- list()
    name_index = 1
    # If group_by columns and associated categorizing functionts are provided,
    # quote the columns/functions with rlang::quo so that dplyr can understand them.
    if (!is.null(group_funs)) {
      groupby_args <- purrr::map2(group_funs, group_cols, column_mutate_quosure)
      # Set names of group_by columns in the output.
      name_list <- names(group_cols) # If names are specified in group_cols, use them for output.
      if (is.null(name_list)) { # If name is not specified, use original column names.
        name_list <- group_cols
      }
      names(groupby_args) <- name_list
      # If sort_cols and associated sort functions are provided,
      # quote the columns/functions with rlang::quo so that dplyr can understand them.
      if (!is.null(sort_cols) && !is.null(sort_funs)) {
        sort_args <- purrr::map2(sort_funs, sort_cols, column_mutate_quosure)
        .data %>% dplyr::group_by(!!!groupby_args) %>% dplyr::arrange(!!!sort_args) %>% dplyr::mutate(...) %>% dplyr::arrange(!!!groupby_args)
      } else {
        # make sure to sort result by group by columns
        .data %>% dplyr::group_by(!!!groupby_args) %>% dplyr::mutate(...) %>% dplyr::arrange(!!!groupby_args)
      }
    } else {
      # If sort_cols and associated sort functions are provided,
      # quote the columns/functions with rlang::quo so that dplyr can understand them.
      if (!is.null(sort_cols) && !is.null(sort_funs)) {
        sort_args <- purrr::map2(sort_funs, sort_cols, column_mutate_quosure)
        # make sure to sort result by group by columns
        .data %>% dplyr::group_by(!!!rlang::syms(group_cols)) %>% dplyr::arrange(!!!sort_args) %>% dplyr::mutate(...) %>% dplyr::arrange(!!!groupby_args)
      } else {
        # make sure to sort result by group by columns
        .data %>% dplyr::group_by(!!!rlang::syms(group_cols)) %>% dplyr::mutate(...) %>% dplyr::arrange(!!!groupby_args)
      }
    }
  }
  # For integer columns (like # of rows, unique), change them to numeric columns for better usability.
  # Without this, when the next transform step is a mutate using case_when that contains the # of rows as a condition,
  # case_when command fails due to data type mismatch (integer vs numeric).
  #
  ret <- ret %>% dplyr::mutate(across(where(is.integer), as.numeric))
  if (keep_group) {
    ret
  } else { # if keep_group is FALSE, make sure to ungroup result but move the columns used for grouping at the beginning.
    if (!is.null(group_cols) && !is.null(group_funs)) {
      ret %>% dplyr::ungroup() %>% dplyr::relocate(name_list)
    } else {
      ret
    }
  }
}

bind_expr <- function(expr1, expr2) {
  rlang::expr(!!expr1 & !!expr2)
}

aggregate_if <- function(x, aggregateFunc, ..., na.rm = T) {
  conditions <- dplyr:::dplyr_quosures(...)
  # iterate the if conditions and creates consolidated conditions connected with &
  flatten_conditions_exprs <- conditions %>% purrr::reduce(bind_expr)
  # Evaluate the combined condition expression directly with tidy eval, using the
  # quosure's own captured data mask (the per-group data inside summarize()/mutate()).
  # Do NOT route this through a throwaway tibble(x = x) %>% mutate(...): when the
  # value column is (intentionally) re-used as the output name of an EARLIER
  # expression in the same summarize_group()/summarize() call -- e.g.
  # `col = sum(col, na.rm = TRUE)` followed later by `new_col = count_if(col, cond)` --
  # dplyr's sequential-summarise semantics replace later references to `col` with the
  # already-computed scalar. That silently shrinks `x` to length 1 while `cond`
  # (referencing a different, non-shadowed column) still evaluates to the full
  # per-group length, and `tibble(x = x) %>% mutate(exp_internal_condition_col = cond)`
  # then throws "exp_internal_condition_col must be size 1, not N" even though the
  # condition itself is perfectly valid (tam#37945). Evaluating the condition on its
  # own sidesteps x's (possibly stale) length entirely.
  condition <- rlang::eval_tidy(flatten_conditions_exprs)
  # Preserve mutate()'s recycling behavior for scalar conditions. Conditions
  # that refer to group columns already have the full group length and must
  # remain independent of x, which may be a scalar after summarize() shadowing.
  if (length(condition) == 1L) {
    condition <- rep(condition, length(x))
  }

  if (aggregateFunc == "sum") {
    sum(x[condition], na.rm = na.rm)
  } else if (aggregateFunc == "mean" || aggregateFunc == "average") {
    mean(x[condition], na.rm = na.rm)
  } else if (aggregateFunc == "count") {
    sum(condition, na.rm = na.rm)
  } else if (aggregateFunc == "median") {
    median(x[condition], na.rm = na.rm)
  } else if (aggregateFunc == "min") {
    min(x[condition], na.rm = na.rm)
  } else if (aggregateFunc == "max") {
    max(x[condition], na.rm = na.rm)
  } else if (aggregateFunc == "n_distinct" || aggregateFunc == "count_unique") { # count_unique is our alias for n_distinct.
    n_distinct(x[condition], na.rm = na.rm)
  } else if (aggregateFunc == "sum_ratio") {
    sum(x[condition], na.rm = na.rm) / sum(x, na.rm = na.rm)
  } else if (aggregateFunc == "sum_pct") {
    100 * sum(x[condition], na.rm = na.rm) / sum(x, na.rm = na.rm)
  } else if (aggregateFunc == "count_ratio") {
    sum(condition, na.rm = na.rm) / length(condition)
  } else if (aggregateFunc == "count_pct") {
    100 * sum(condition, na.rm = na.rm) / length(condition)
  } else if (aggregateFunc == "mean_ratio" || aggregateFunc == "average_ratio") {
    mean(x[condition], na.rm = na.rm) / mean(x, na.rm = na.rm)
  } else if (aggregateFunc == "mean_pct" || aggregateFunc == "average_pct") {
    100 * mean(x[condition], na.rm = na.rm) / mean(x, na.rm = na.rm)
  } else if (aggregateFunc == "median_ratio") {
    median(x[condition], na.rm = na.rm) / median(x, na.rm = na.rm)
  } else if (aggregateFunc == "median_pct") {
    100 * median(x[condition], na.rm = na.rm) / median(x, na.rm = na.rm)
  } else if (aggregateFunc == "min_ratio") {
    min(x[condition], na.rm = na.rm) / min(x, na.rm = na.rm)
  } else if (aggregateFunc == "min_pct") {
    100 * min(x[condition], na.rm = na.rm) / min(x, na.rm = na.rm)
  } else if (aggregateFunc == "max_ratio") {
    max(x[condition], na.rm = na.rm) / max(x, na.rm = na.rm)
  } else if (aggregateFunc == "max_pct") {
    100 * max(x[condition], na.rm = na.rm) / max(x, na.rm = na.rm)
  } else if (aggregateFunc == "n_distinct_ratio" || aggregateFunc == "count_unique_ratio") {
    n_distinct(x[condition], na.rm = na.rm) / n_distinct(x, na.rm = na.rm)
  } else if (aggregateFunc == "n_distinct_pct" || aggregateFunc == "count_unique_pct") {
    100 * n_distinct(x[condition], na.rm = na.rm) / n_distinct(x, na.rm = na.rm)
  }

}

#' export
sum_if <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "sum", ..., na.rm = na.rm)
}

#' export
sum_if_ratio <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "sum_ratio", ..., na.rm = na.rm)
}

#' export
sum_if_pct <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "sum_pct", ..., na.rm = na.rm)
}

#' export
count_if <- function(cond, ..., na.rm = TRUE) {
  if (...length() == 0) {
    sum(cond, na.rm = na.rm)
  } else {
    aggregate_if(cond, "count", ..., na.rm = na.rm)
  }
}

#' export
count_if_ratio <- function(cond, ..., na.rm = TRUE) {
  if (...length() == 0) {
    mean(cond, na.rm = na.rm)
  } else {
    aggregate_if(cond, "count_ratio", ..., na.rm = na.rm)
  }
}

#' export
count_if_pct <- function(cond, ..., na.rm = TRUE) {
  if (...length() == 0) {
    mean(cond, na.rm = na.rm) * 100
  } else {
    aggregate_if(cond, "count_pct", ..., na.rm = na.rm)
  }
}

#' export
average_if <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "average", ..., na.rm = na.rm)
}

#' export
average_if_ratio <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "average_ratio", ..., na.rm = na.rm)
}

#' export
average_if_pct <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "average_pct", ..., na.rm = na.rm)
}

#' export
mean_if <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "mean", ..., na.rm = na.rm)
}

#' export
mean_if_ratio <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "mean_ratio", ..., na.rm = na.rm)
}

#' export
mean_if_pct <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "mean_pct", ..., na.rm = na.rm)
}

#' export
median_if <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "median", ..., na.rm = na.rm)
}

#' export
median_if_ratio <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "median_ratio", ..., na.rm = na.rm)
}

#' export
median_if_pct <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "median_pct", ..., na.rm = na.rm)
}

#' export
min_if <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "min", ..., na.rm = na.rm)
}

#' export
min_if_ratio <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "min_ratio", ..., na.rm = na.rm)
}

#' export
min_if_pct <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "min_pct", ..., na.rm = na.rm)
}

#' export
max_if <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "max", ..., na.rm = na.rm)
}

#' export
max_if_ratio <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "max_ratio", ..., na.rm = na.rm)
}

#' export
max_if_pct <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "max_pct", ..., na.rm = na.rm)
}

#' export
count_unique_if <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "n_distinct", ..., na.rm = na.rm)
}

#' export
count_unique_if_ratio <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "n_distinct_ratio", ..., na.rm = na.rm)
}

#' export
count_unique_if_pct <- function(x, ..., na.rm = TRUE) {
  aggregate_if(x, "n_distinct_pct", ..., na.rm = na.rm)
}

#' Alias for n()
#' export
count_rows <- function(...) { # Discard arguments and keep going rather than throwing an error.
  dplyr::n()
}

#' Alias for n_distinct()
#' export
count_unique <- dplyr::n_distinct


# Wrapper function around apply to apply aggregation function across columns for each row.
# Example Usage:
# airquality %>% mutate(total = summarize_row(across(where(is.numeric)), median, na.rm=TRUE))
#' @param x - data frame
#' @param f - function
#' @export
summarize_row <- function(x, f = mean, ...) {
  if (is.null(dim(x))) {
    # Without across(), e.g. summarize_row(c(col1, col2)), dplyr::mutate() evaluates
    # c(col1, col2) as a plain concatenated vector with no dim, which used to reach
    # apply() and fail with the opaque "dim(X) must have a positive length" (#35964).
    stop("summarize_row: the column(s) must be selected with across(), e.g. summarize_row(across(c(col1, col2)), sum). Without across(), c(col1, col2) concatenates the column values into a single vector instead of selecting the columns.")
  }
  apply(x, 1, f, ...)
}

# Maps locale across platforms. e.g. From Japanese_Japan.932 on Windows to ja_JP.UTF-8 on unix.
# We keep LC_TIME locale with models created by Analytics View, so that preprocessor function like wday
# should produce the same results as when the model was created, when the model is used for prediction with new data.
# This function is used for the cases when model creation and prediction are done on different platforms.
# from/to can take values of "windows" or "unix".
map_platform_locale <- function(locale, from, to) {
  locale_lang <- stringr::str_split(locale, "\\.")[[1]][[1]] # Extract lang part of the locale. e.g. en_US from en_US.UTF-8, English_United States from English_United States.1252
  if (from == "windows" && to == "unix") {
    # platform_locale_mapping data was generated by joining our Locale LOV JSON files we use for Exploratory Desktop UI. (Locales_lov.json and LocalesWin_lov.json)
    ret <- platform_locale_mapping$locale[platform_locale_mapping$locale_windows==locale_lang & !is.na(platform_locale_mapping$locale_windows)]
    # We add .UTF-8, since Sys.setlocale() does not accept locale without encoding, unlike Mac or Windows.
    ret <- paste0(ret, '.UTF-8')
  }
  else if (from == "unix" && to == "windows") {
    ret <- platform_locale_mapping$locale_windows[platform_locale_mapping$locale==locale_lang & !is.na(platform_locale_mapping$locale)]
    # On Windows, we return lang without encoding since Sys.setlocale() accepts lang only, e.g. English_United States, as opposed to English_United States.1252.
  }
  else if (to == "unix") { # No need for locale conversion, but make sure to add .UTF-8, since Sys.setlocale() does not accept locale without encoding, unlike Mac or Windows.
    if (length(stringr::str_split(locale, "\\.")[[1]]) == 1) { # Encoding is not included in the locale string. Add one so that it is accepted on linux.
      ret <- paste0(locale, '.UTF-8')
    }
    else {
      ret <- locale
    }
  }
  else { # Handle same platform. No conversion is necessary.
    ret <- locale
  }
  ret
}

# Mutate predictor columns for preprocessing before feeding to a model. Functions are expressed by tokens we use in our JSON metadata.
# e.g. mutate_predictors(df, cols = c("col1","col2"), funs=list("col1"="log", list("col2_day"="day", "col2_mon"="month")))
mutate_predictors <- function(df, cols, funs) {
  orig_LC_TIME <- Sys.getlocale("LC_TIME")
  orig_lubridate.week.start <- getOption("lubridate.week.start")
  model_LC_TIME <- attr(funs, "LC_TIME")
  model_sysname <- attr(funs, "sysname")
  model_lubridate.week.start <- attr(funs, "lubridate.week.start")
  tryCatch({
    if (!is.null(model_LC_TIME)) {
      if (model_sysname == "Windows") {
        model_platform <- "windows"
      }
      else {
        model_platform <- "unix"
      }
      if (Sys.info()[["sysname"]] == "Windows") {
        this_platform <- "windows"
      }
      else {
        this_platform <- "unix"
      }
      mapped_model_locale <- map_platform_locale(model_LC_TIME, from=model_platform, to=this_platform)
      Sys.setlocale("LC_TIME", mapped_model_locale)
    }
    if (!is.null(model_lubridate.week.start)) {
      options(lubridate.week.start = model_lubridate.week.start)
    }

    missing_cols <- cols[cols %nin% colnames(df)]
    if (length(missing_cols) > 0) {
      stop(paste0("EXP-ANA-1 :: ", jsonlite::toJSON(paste0(missing_cols, collapse=", ")), " :: Columns are required for the model, but do not exist."))
    }
    mutate_args <- purrr::map2(funs, cols, function(func, cname) {
      if (is.list(func)) {
        purrr::map(func, function(func) {
          column_mutate_quosure(func, cname)
        })
      }
      else {
        column_mutate_quosure(func, cname)
      }
    })
    mutate_args <- unlist(mutate_args)
    ret <- df %>% dplyr::mutate(!!!mutate_args)
    ret
  }, finally = {
    Sys.setlocale("LC_TIME", orig_LC_TIME)
    options(lubridate.week.start = orig_lubridate.week.start)
  })
}

#' calc_feature_imp (Random Forest) or exp_rpart (Decision Tree) converts logical columns into factor
#' with level of "TRUE" and "FALSE". This function reverts such columns back to logical.
#' @export
revert_factor_cols_to_logical <- function(df) {
  dplyr::mutate(df, across(where(function(col) {
    is.factor(col) && length(levels(col)) == 2 && (all(levels(col) == c("TRUE", "FALSE")) || all(levels(col) == c("FALSE", "TRUE")))
  }), as.logical))
}

# Checks if a vector has only integer values.
is_integer <- function(x) {
  # isTRUE is necessary since all.equal does not return FALSE for FALSE case. See ?all.equal.
  is.integer(x) || (is.numeric(x) && isTRUE(all.equal(x, as.integer(x))))
}

# Wrapper function for sample_n
# obsoleted. use slice_sample instead.
sample_n <- function(..., seed = NULL) {
  if(!is.null(seed)) {
    set.seed(seed)
  }
  dplyr::sample_n(...);
}

# Wrapper function for slice_sample
slice_sample <- function(..., seed = NULL) {
  if(!is.null(seed)) {
    set.seed(seed)
  }
  dplyr::slice_sample(...);
}

# Wrapper function for sample_frac
# obsoleted. use sample_slie instead.
sample_frac <- function(..., seed = NULL){
  if(!is.null(seed)) {
    set.seed(seed)
  }
  dplyr::sample_frac(...)
}

# Get the week number of month https://stackoverflow.com/a/58370031
# @deprecated Leave it for a while for Desktop 5.4.0.12 support.
get_week_of_month <- function(date) {
  (5 + lubridate::day(date) + lubridate::wday(lubridate::floor_date(date, "month"))) %/% 7;
}

#' Wrapper function for lubridate::week
#' @export
#' @param date - Date value
#' @param unit - Either "year", "querter" or "month". Default is "year".
week <- function(date, unit="year") {
  if (unit=="month") {
    ceiling(lubridate::day(date) / 7)
  } else if (unit=="quarter") {
    ceiling(lubridate::qday(date) / 7)
  } else {
    # Default: year
    lubridate::week(date)
  }
}

#' Wrapper function for between.
#' if both left and right are NULL, return TRUE for all
between <- function(x, left, right) {
  if (is.null(left) && is.null(right)) {
    return(rep(TRUE, length(x)))
  }
  return(dplyr::between(x, left, right))

}

#' API to calculate duration between the start_date and the end_date in the provided time unit.
time_between <- function(start_date, end_date, unit = "years") {
  lubridate::time_length(lubridate::interval(start_date, end_date), unit = unit)
}

#' API to calculate duration between the start_date and the end_date in years.
years_between <- function(start_date, end_date=lubridate::today()) {
  time_between(start_date, end_date)
}

#' API to calculate duration between the start_date and the end_date in months.
months_between <- function(start_date, end_date=lubridate::today()) {
  time_between(start_date, end_date, unit = "months")
}

#' API to calculate duration between the start_date and the end_date in weeks.
weeks_between <- function(start_date, end_date=lubridate::today()) {
  time_between(start_date, end_date, unit = "weeks")
}

#' API to calculate duration between the start_date and the end_date in days.
days_between <- function(start_date, end_date=lubridate::today()) {
  time_between(start_date, end_date, unit = "days")
}

#' API to calculate duration between the start_date and the end_date in hours
hours_between <- function(start_date, end_date=lubridate::now()) {
  time_between(start_date, end_date, unit = "hours")
}

#' API to calculate duration between the start_date and the end_date in minutes
minutes_between <- function(start_date, end_date=lubridate::now()) {
  time_between(start_date, end_date, unit = "minutes")
}

#' API to calculate duration between the start_date and the end_date in seconds
seconds_between <- function(start_date, end_date=lubridate::now()) {
  time_between(start_date, end_date, unit = "seconds")
}

#' Returns the last day of the specified time period (e.g. month) that the original date belongs to.
last_date <- function(x, unit = "month", previous = FALSE,
                      week_start = getOption("lubridate.week.start", 7)) {
  if (previous) { # The last date of the previous period.
    lubridate::floor_date(x, unit = unit,
                          week_start = week_start) - lubridate::days(1);
  }
  else { # The last date of the current period.
    lubridate::ceiling_date(x, unit = unit,
                            week_start = week_start) - lubridate::days(1);
  }
}

#' Calculates area under ROC. (AUC)
#' @export
#' Reference: https://blog.mbq.me/augh-roc/
auroc <- function(score, bool) {
  not_na <- !(is.na(score) | is.na(bool)) # Index to filter out score-bool pairs with NA in either of them.
  bool <- bool[not_na]
  score <- score[not_na]
  n1 <- sum(!bool)
  n2 <- sum(bool)
  U  <- sum(rank(score)[!bool]) - n1 * (n1 + 1) / 2
  return(1 - U / n1 / n2)
}

#' Calculates area under the Precision-Recall curve. (PR AUC)
#' Unlike ROC AUC, the PR AUC baseline is the positive rate itself, which makes it
#' a better discrimination measure than ROC AUC when the positive class is rare.
#' @param score - Vector of predicted score/probability for the positive class.
#' @param bool - Logical vector. TRUE is the positive class.
#' @return Area under the PR curve, or NA when it is undefined (no positive or no
#'   negative case, or nothing left after removing NAs).
#' @export
aupr <- function(score, bool) {
  not_na <- !(is.na(score) | is.na(bool)) # Index to filter out score-bool pairs with NA in either of them.
  bool <- bool[not_na]
  score <- score[not_na]
  # PR AUC is undefined without both classes present.
  if (length(bool) == 0 || !any(bool) || all(bool)) {
    return(NA_real_)
  }
  ordered <- order(score, decreasing = TRUE)
  bool <- bool[ordered]
  tp <- cumsum(bool)
  fp <- cumsum(!bool)
  recall <- tp / sum(bool)
  precision <- tp / (tp + fp)
  # Trapezoid over the PR curve. The curve starts at recall 0 with precision 1
  # by convention, so that the first step is measured from there.
  previous_recall <- c(0, recall[-length(recall)])
  previous_precision <- c(1, precision[-length(precision)])
  sum((recall - previous_recall) * (precision + previous_precision) / 2)
}

#' Calculates Average Precision, the same as scikit-learn's average_precision_score.
#' Unlike aupr(), which takes the trapezoid area under the PR curve, this is the
#' step sum of (R_n - R_(n-1)) * P_n over the distinct score thresholds. Cases with
#' the same score are grouped into one threshold.
#' @param score - Vector of predicted score/probability for the positive class.
#' @param bool - Logical vector. TRUE is the positive class.
#' @return Average Precision, or NA when it is undefined (no positive or no
#'   negative case, or nothing left after removing NAs).
#' @noRd
average_precision_score <- function(score, bool) {
  not_na <- !(is.na(score) | is.na(bool)) # Index to filter out score-bool pairs with NA in either of them.
  bool <- as.logical(bool[not_na])
  score <- score[not_na]
  if (length(bool) == 0 || !any(bool) || all(bool)) {
    return(NA_real_)
  }
  ordered <- order(score, decreasing = TRUE)
  bool <- bool[ordered]
  score <- score[ordered]
  tp <- cumsum(bool)
  fp <- cumsum(!bool)
  # Keep only the last case of each group of tied scores, so that ties form one threshold.
  last_of_tie <- c(score[-1] != score[-length(score)], TRUE)
  tp <- tp[last_of_tie]
  fp <- fp[last_of_tie]
  recall <- tp / sum(bool)
  precision <- tp / (tp + fp)
  sum(diff(c(0, recall)) * precision)
}

#' Returns an XGBoost custom_metric function that calculates Average Precision.
#' XGBoost has the built-in "aucpr" (PR AUC) but no Average Precision.
#' It is for xgb.train(custom_metric = , maximize = TRUE) with
#' disable_default_eval_metric = TRUE. The name shows up in the evaluation log
#' as e.g. "validation_average_precision".
#' @noRd
xgb_custom_binary_metric <- function(name = "average_precision") {
  force(name)
  function(preds, dmatrix) {
    label <- xgboost::getinfo(dmatrix, "label")
    list(metric = name, value = average_precision_score(preds, label == 1))
  }
}

#' Returns a LightGBM eval function that calculates PR AUC (trapezoid) with aupr().
#' LightGBM has the built-in "average_precision" but no PR AUC.
#' It is for lgb.train(eval = ) with params metric = "None".
#' @noRd
lgb_custom_binary_metric <- function(name = "pr_auc") {
  force(name)
  function(preds, dataset) {
    label <- lightgbm::get_field(dataset, "label")
    list(name = name, value = aupr(preds, label == 1), higher_better = TRUE)
  }
}

#' Calculates time-dependent AUC for survival prediction.
#' score - Vector of predicted risk of event
#' time - Vector of survival time
#' status - logical vector of event status. TRUE: event, FALSE: censor.
#' at - The time at which the time-dependent AUC is calculated.
survival_auroc <- function(score, time, status, at, revert=FALSE) {
  if (revert) {
    score <- -score
  }
  df <- tibble::tibble(score=score, time=time, status=status)
  df <- df %>% filter(!(time < !!at & !status)) %>% mutate(dead = time < !!at | (time == !!at & status))
  auroc(df$score, df$dead)
}

# Our time_unit argument is based on floor_date, but we also need to
# pass down the same info to seq.Date/seq.POSIXct, and to do so,
# some values needs to be converted.
to_time_unit_for_seq <- function(time_unit) {
  if (time_unit == "minute") {
    "min"
  }
  else if (time_unit == "second") {
    "sec"
  }
  else {
    time_unit
  }
}

# Completes a Date/POSIXct column by inserting rows with the skipped Date/POSIXct values with the specified time unit.
complete_date <- function(df, date_col, time_unit = "day") {
  if(inherits(df[[date_col]], "Date")){
    ret <- df %>%
      tidyr::complete(!!rlang::sym(date_col) := seq.Date(min(!!rlang::sym(date_col)), max(!!rlang::sym(date_col)), by = to_time_unit_for_seq(time_unit)))
  } else if(inherits(df[[date_col]], "POSIXct")) {
    ret <- df %>%
      tidyr::complete(!!rlang::sym(date_col) := seq.POSIXt(min(!!rlang::sym(date_col)), max(!!rlang::sym(date_col)), by = to_time_unit_for_seq(time_unit)))
  } else {
    stop("time must be Date or POSIXct.")
  }
  ret
}

#' @param na_fill_type - "previous", "next", or "none".
ts_lag <- function(time, x, unit = "year", n = 1, na_fill_type = "previous") {
  if (unit == "day") {
    time_unit_func <- lubridate::days
  }
  else if (unit == "week") {
    time_unit_func <- lubridate::weeks
  }
  else if (unit == "month") {
    time_unit_func <- base::months
  }
  else if (unit == "quarter") {
    time_unit_func <- function(x) {
      base::months(3 * x)
    }
  }
  else { # assuming it is year.
    time_unit_func <- lubridate::years
  }

  # Use add_with_rollback to avoid null such as a month ago of 2024-03-31.
  base_time <- lubridate::add_with_rollback(time, time_unit_func(-n))
  tmp_df <- tibble::tibble(t=time, x=x)
  join_df <- tmp_df %>% tidyr::complete(t=base_time) %>% dplyr::arrange(t)
  if (na_fill_type == "none") {
    join_df <- join_df %>% dplyr::mutate(y = x)
  }
  else {
    join_df <- join_df %>% dplyr::mutate(y = fill_ts_na(x, t, type = c("value", na_fill_type, "value"), val = c(NA, 0, NA)))
  }
  join_df <- join_df %>% dplyr::select(-x)
  tmp_df <- tmp_df %>% dplyr::mutate(bt = !!base_time)
  tmp_df <- tmp_df %>% dplyr::left_join(join_df, by=c("bt"="t"))
  tmp_df$y
}

#' @param na_fill_type - "previous", "next", or "none".
ts_diff <- function(time, x, unit = "year", n = 1, na_fill_type = "previous") {
  x_lag <- ts_lag(time, x, unit = unit, n = n, na_fill_type = na_fill_type)
  res <- x - x_lag
  res
}

#' @param na_fill_type - "previous", "next", or "none".
ts_diff_ratio <- function(time, x, unit = "year", n = 1, na_fill_type = "previous") {
  x_lag <- ts_lag(time, x, unit = unit, n = n, na_fill_type = na_fill_type)
  res <- (x - x_lag)/x_lag
  res
}

# Caluculates cumulative sum of decaying effects.
# It is same as cumsum when r is 1.
#' @param r - After n periods, original effect a decays down to a*r^n.
#' @export
cumsum_decayed <- function(x, r) {
  purrr::accumulate(x, function(x, y){x*r + y})
}

# Caluculates intra group population variance. Used by merge_vars.
#' @param population_vars
#' @param sizes
#' @return variance
intra_group_population_var <- function(population_vars, sizes) {
  weighted.mean(population_vars, sizes)
}

# Caluculates inter group population variance. Used by merge_vars.
#' @param means
#' @param sizes
#' @return variance
inter_group_population_var <- function(means, sizes) {
  tot_mean <- weighted.mean(means, sizes)
  weighted.mean((means - tot_mean)^2, sizes)
}

# Caluculates a variance by merging variances from multiple groups.
#' @param vars - Variances of groups.
#' @param means - Means of groups.
#' @param sizes - Sizes of groups.
#' @return Variance
#' @export
merge_vars <- function(vars, means, sizes) {
  tot_size <- sum(sizes)
  population_vars <- vars * (sizes - 1) / sizes
  population_var <- intra_group_population_var(population_vars, sizes) + inter_group_population_var(means, sizes)
  res <- population_var * tot_size / (tot_size - 1)
  res
}

# Calculates an SD by merging SDs from multiple groups.
#' @param sds - SDs of groups.
#' @param means - Means of groups.
#' @param sizes - Sizes of groups.
#' @return SD
#' @export
merge_sds <- function(sds, means, sizes) {
  vars <- sds^2
  var_merged <- merge_vars(vars, means, sizes)
  res <- sqrt(var_merged)
  res
}

# Wrapper function for zipangu's separate_address
#' @param df - data frame
#' @param address - column that contains address text data
#' @param prefecture_col - new column name for prefecture
#' @param city_col - new column name for city
#' @param street_col - new column name for street
#' @export
separate_japanese_address <- function(df, address, prefecture_col = "prefecture", city_col = "city", street_col = "street"){
  # get column name from address.
  address_col <- tidyselect::vars_pull(names(df), !! rlang::enquo(address))
  # prepare new column names for the result data frame.
  prefecture_col <- avoid_conflict(colnames(df), prefecture_col)
  city_col <- avoid_conflict(colnames(df), city_col)
  street_col <- avoid_conflict(colnames(df), street_col)
  new_names <- c(names(df), prefecture_col, city_col, street_col)
  # create a new column with a dummy column name and store the separated address elements.
  # Use purrr::possibly to gracefully handle non-Japanese strings that cause zipangu to error.
  # In R 4.5 / stringr 1.5, str_replace() now errors on NA patterns (previously returned NA silently).
  safe_separate_address <- purrr::possibly(zipangu::separate_address, otherwise = list(prefecture = NA_character_, city = NA_character_, street = NA_character_))
  df <- df %>% dplyr::mutate(.exploratory_dummy_column_for_japanese_address = purrr::map(!!rlang::sym(address_col), safe_separate_address))
  # since the .exploratory_dummy_column_for_japanese_address column is a list that contains address elements,
  # call tidyr::unnest_wider so that each element becomes dedicated column like prefecture, city, and street.
  df %>% tidyr::unnest_wider(.exploratory_dummy_column_for_japanese_address, names_repair = ~new_names)
}

# Wrapper function for dplyr::rename_with
# See https://github.com/tidyverse/dplyr/blob/main/R/rename.R for the original code.
# This API has the repair argument where as original dplyr's rename_with does not provide such argument.
# By default this API returns unique column names when the result columns are duplicated.
rename_with <- function(.data, .fn, .cols = everything(), repair = "unique", ...) {
  .fn <- rlang::as_function(.fn)
  cols <- tidyselect::eval_select(enquo(.cols), .data, allow_rename = FALSE)

  names <- names(.data)

  sel <- vctrs::vec_slice(names, cols)
  new <- .fn(sel, ...)

  if (!rlang::is_character(new)) {
    cli::cli_abort(
      "{.arg .fn} must return a character vector, not {.obj_type_friendly {new}}."
    )
  }
  if (length(new) != length(sel)) {
    cli::cli_abort(
      "{.arg .fn} must return a vector of length {length(sel)}, not {length(new)}."
    )
  }

  names <- vctrs::vec_assign(names, cols, new)
  names <- vctrs::vec_as_names(names, repair = repair)

  rlang::set_names(.data, names)
}

# Constructs a new vector string for the levels.
# It generates a new character vector based on the base.labels
# and overrides it with new.labels. The return value has the same
# length as the base.labels.
#
#  new.labels <- c("a", "b", "c")
#  base.labels <- c("1", "2", "3", "4", "5")
#  construct_new_labels (base.labels, new.labels)
#  [1] "a" "b" "c" "4" "5"
#
#  new.labels <- c("a", "b", "c", "d", "e", "f")
#  base.labels <- c("1", "2", "3", "4", "5")
#  construct_new_labels (base.labels, new.labels)
#  [1] "a" "b" "c" "d" "e"
construct_new_labels <- function(base.labels, new.labels) {
  if (is.null(new.labels)) {
    base.labels
  }
  # If the length of new.labels and base.labels are the same,
  # new.labels is ready to use. Just return it.
  else if (length(new.labels) == length(base.labels)) {
    dplyr::coalesce(new.labels, base.labels)
  }

  # If new.labels is longer than the base.labels, chop it to make them
  # in the same length and return it.
  else if (length(new.labels) > length(base.labels)) {
    length(new.labels) <- length(base.labels)
    dplyr::coalesce(new.labels, base.labels)
  }
  else {
    # If new.labels is shorter than the base.labels, pad NAs at the end
    # of the vector to make them in the same length.
    v <- c(new.labels, rep(NA, length(base.labels) - length(new.labels)))
    dplyr::coalesce(v, base.labels)
  }
}
# Format the values generated by cut function nicely.
#
# Example
# Input: "(0.996,2.33]", "(2.33,3.67]", "(3.67,5]"
# Output: "0.996 - 2.33", "2.33 - 3.67", "3.67 - 5"
format_cut_output <- function(x, decimal.digits=2, big.mark=",", small.mark=".", new.labels=NULL, prefix="", suffix="", right=TRUE) {
  # Exit if the length is 0.
  if (length(x) == 0 || all(is.na(x))) {
    return (x)
  }
  # Get levels
  x.levels <- levels(x)
  # Format the text.
  new.names <- format_cut_output_levels(x.levels, decimal.digits, big.mark, small.mark, prefix, suffix, right)

  if (!is.null(new.labels)) {
    new.names <- construct_new_labels(new.names, new.labels)
  }

  # Make it a named vector with the original values.
  names(new.names) <- x.levels
  # Recode the original strings with the formatted strings.
  # Use a named character vector for unquote splicing with !!!.
  # https://www.rdocumentation.org/packages/dplyr/versions/0.7.8/topics/recode
  dplyr::recode(x, !!!new.names)
}

# It formats a given character vector generated by cut function.
#
# Example:
# Input: [1] "(0.996,2.333333333]"       "(2.333333333,3.666666667]" "(3.666666667,5.004]"
# Output: [1] "1.00 - 2.33" "2.33 - 3.67" "3.67 - 5.00"
#
format_cut_output_levels <- function(x, decimal.digits=2, big.mark=",", small.mark=".", prefix="", suffix="", right=TRUE) {
  # Split the text by ",". It will breaks the vector like this.
  # [[1]]
  # [1] "(0.996"       "2.333333333]"
  #
  # [[2]]
  # [1] "(2.333333333" "3.666666667]"
  #
  # [[3]]
  # [1] "(3.666666667" "5.004]"
  v <- stringr::str_split(x, ",")
  # Result vector.
  res <- c()
  # Process each element in vector.
  for (i in 1:length(v)) {
    # The element looks like
    # [1] "(0.996"       "2.333333333]"
    vi <- v[[i]]
    # If the source string is separated by ",", starts with either "(" or "["
    # and ends with ")" or "]", then it is in the format that we expect.
    if (length(vi) == 2 & stringr::str_detect(vi[1], "^(\\[|\\()") & stringr::str_detect(vi[2], "(\\]|\\))$")) {

      # Parse it as numbers. It will ignore punctuation characters like '[]'.
      # Treat "-Inf/Inf" special because those cannot be parsed by parse_number.
      range <- ifelse(stringr::str_detect(vi, "-Inf"), -Inf,  ifelse(str_detect(vi, "Inf"), Inf, exploratory::parse_number(vi)))

      # If either side is infinite or not.
      is.infinite.on.one.side <- FALSE
      if (any(is.infinite(range)) && !all(is.infinite(range))) {
        is.infinite.on.one.side <- TRUE
      }
      # Format the number.
      range <- format(round(range, decimal.digits), nsmall = decimal.digits, big.mark=big.mark, small.mark=small.mark, trim=TRUE)

      # String to connect 2 values.
      # We want to format the range string in the following way.
      #
      # Both are finite: "[5, 20]" ->  "5.00 - 20.00"
      # Left is -Inf: "(-Inf, 20]" ->  "<= 20.00"
      # Right is Inf: "(20, Inf]" ->  "20.00 <"
      # Both are infinite: "(-Inf, Inf]" ->  "-Inf - Inf"
      connect.str <- " - "
      if (is.infinite.on.one.side) {
        # Add prefix/suffix. Do not add prefix/suffix to infinites.
        sign.negative.inf <- "<"
        sign.positive.inf <- "<="
        if (right) {
          sign.negative.inf <- "<="
          sign.positive.inf <- "<"
        }

        range <- if_else(range == "-Inf", sign.negative.inf, if_else(range == "Inf", sign.positive.inf, paste0(prefix, range, suffix)))
        connect.str <- " "
      } else {
        # Add prefix/suffix. Do not add prefix/suffix to infinites.
        range <- if_else(range == "-Inf" | range == "Inf", range, paste0(prefix, range, suffix))
        connect.str <- " - "
      }

      # Connect 2 formatted numbers.
      range <- stringr::str_c(range, collapse = connect.str)
      # Add it as the result.
      res <- c(res, range)
    } else {
      # If the string is not in a range format generated by cut,
      # we don't do the formatting but use it as is.
      res <- c(res, vi)
    }
  }
  res
}

# Calculates Likert sigma values.
# Input - Discrete values which can work as ranking but may not have contiguous meaning.
# Output - Likert sigma values.
likert_sigma <- function(x) {
  # Convert the input into a factor, so that the actual numeric input values would not matter
  # when mapping them into the output sigma values. Note that factor() assigns the levels to the distinct values in ascending sorted order.
  if (!is.factor(x)) {
    x0 <- factor(x)
  }
  else {
    x0 <- x
  }
  # Remove NA before calculating the mapping.
  x1 <- x[!is.na(x0)]
  ratios <- as.numeric(table(x1))/length(x1) # as.numeric is to convert table class object to numeric.
  p1 <- cumsum(ratios)
  # If the ratios do not exactly add up to 1, qnorm(p1) can return NaN instead of Inf, which leads to unexpected NAs in the output.
  # Set 1 to avoid it.
  p1[length(p1)] <- 1
  p0 <- lag(p1)
  p0[is.na(p0)] <- 0
  # Reference: https://stats.stackexchange.com/questions/237828/how-did-likert-calculate-sigma-values-in-his-original-1932-paper
  # Note that weighted mean of x in each segment can be calculated this way since integral of x*dnorm(x) is -dnorm(x),
  mapping <- (dnorm(qnorm(p0)) - dnorm(qnorm(p1)))/ratios
  res <- mapping[x0] # Note that factor levels of x0 rather than the face value of x is used for the mapping here.
  res
}

#' cumsum wrapper function. It skips NA values in the calculation by default.
#' @param x vector
#' @param skip.na logical. If TRUE, NA values are skipped. If FALSE, it respects NA values. Default is TRUE.
cumsum <- function(x, skip.na = TRUE) {
  if (skip.na) {
    x[!is.na(x)] <- base::cumsum(x[!is.na(x)])
    x
  } else {
    base::cumsum(x)
  }
}

#' cummean wrapper function. It skips NA values in the calculation by default.
#' @param x vector
#' @param skip.na logical. If TRUE, NA values are skipped. If FALSE, it respects NA values. Default is TRUE.
cummean <- function(x, skip.na = TRUE) {
  if (skip.na) {
    x[!is.na(x)] <- dplyr::cummean(x[!is.na(x)])
    x
  } else {
    dplyr::cummean(x)
  }
}

#' cummin wrapper function. It skips NA values in the calculation by default.
#' @param x vector
#' @param skip.na logical. If TRUE, NA values are skipped. If FALSE, it respects NA values. Default is TRUE.
cummin <- function(x, skip.na = TRUE) {
  if (skip.na) {
    x[!is.na(x)] <- base::cummin(x[!is.na(x)])
    x
  } else {
    base::cummin(x)
  }
}

#' cummax wrapper function. It skips NA values in the calculation by default.
#' @param x vector
#' @param skip.na logical. If TRUE, NA values are skipped. If FALSE, it respects NA values. Default is TRUE.
cummax <- function(x, skip.na = TRUE) {
  if (skip.na) {
    x[!is.na(x)] <- base::cummax(x[!is.na(x)])
    x
  } else {
    base::cummax(x)
  }
}

#' cumprod wrapper function. It skips NA values in the calculation by default.
#' @param x vector
#' @param skip.na logical. If TRUE, NA values are skipped. If FALSE, it respects NA values. Default is TRUE.
cumprod <- function(x, skip.na = TRUE) {
  if (skip.na) {
    x[!is.na(x)] <- base::cumprod(x[!is.na(x)])
    x
  } else {
    base::cumprod(x)
  }
}

#' cumall wrapper function. It skips NA values in the calculation by default.
#' @param x vector
#' @param skip.na logical. If TRUE, NA values are skipped. If FALSE, it respects NA values. Default is TRUE.
cumall <- function(x, skip.na = TRUE) {
  if (skip.na) {
    x[!is.na(x)] <- dplyr::cumall(x[!is.na(x)])
    x
  } else {
    dplyr::cumall(x)
  }
}

#' cumany wrapper function. It skips NA values in the calculation by default.
#' @param x vector
#' @param skip.na logical. If TRUE, NA values are skipped. If FALSE, it respects NA values. Default is TRUE.
cumany <- function(x, skip.na = TRUE) {
  if (skip.na) {
    x[!is.na(x)] <- dplyr::cumany(x[!is.na(x)])
    x
  } else {
    dplyr::cumany(x)
  }
}

#' extract_numeric wrapper function. It overrides the tidyr::extract_numeric function.
#' @param x vector
#' @return numeric vector
extract_numeric <- function(x) {
  exploratory::parse_number(x)
}

#' Wrapper for tidyr::pivot_wider with one-hot encoding support
#'
#' When values_from is NULL or not specified, enables one-hot encoding mode
#' where the names_from column is used as values_from with values of 1 for
#' present values and 0 for missing values.
#'
#' @param data A data frame
#' @param names_from Column(s) to get the name of the output columns
#' @param values_from Column to get the values from. If NULL or missing,
#'        enables one-hot encoding mode using names_from column with 1/0 values.
#' @param ... Additional arguments passed to tidyr::pivot_wider
#' @return A data frame with pivoted columns
#' @export
pivot_wider <- function(data, names_from, values_from = NULL, ...) {
  # Capture arguments as quosures immediately
  names_from_quo <- rlang::enquo(names_from)
  values_from_quo <- rlang::enquo(values_from)

  # Check if values_from is NULL (one-hot encoding mode)
  is_onehot_mode <- rlang::quo_is_null(values_from_quo)

  names_from_cols <- tidyselect::eval_select(names_from_quo, data)

  # Convert empty strings to NA in names_from columns
  # This prevents tidyr error: "Subscript can't contain the empty string"
  for (col_name in names(names_from_cols)) {
    if (is.character(data[[col_name]])) {
      data[[col_name]] <- ifelse(data[[col_name]] == "", NA_character_, data[[col_name]])
    }
  }

  # Helper function to strip specified arguments from ... and warn
  strip_onehot_conflicting_args <- function(dots, arg_names) {
    stripped <- list()
    for (name in arg_names) {
      if (name %in% names(dots)) {
        stripped[[name]] <- dots[[name]]
        dots[[name]] <- NULL
      }
    }
    list(dots = dots, stripped = stripped)
  }

  if (is_onehot_mode) {
    # One-hot encoding mode

    # Validate: only single column allowed in one-hot encoding mode
    if (length(names_from_cols) > 1) {
      stop("One-hot encoding mode (values_from not specified) requires exactly one column in names_from") # nolint
    }

    # Capture ... arguments and strip conflicting ones
    dots <- rlang::list2(...)
    conflicting_args <- c("values_fn", "values_fill")
    result <- strip_onehot_conflicting_args(dots, conflicting_args)
    dots <- result$dots
    stripped <- result$stripped

    # Warn if user passed conflicting arguments
    if (length(stripped) > 0) {
      stripped_names <- paste(names(stripped), collapse = ", ")
      warning(paste0(
        stripped_names,
        " argument(s) ignored in one-hot encoding mode (when values_from is not specified). ",
        "These are automatically set to values_fn = ~ 1 and values_fill = 0."
      ))
    }

    # Use names_from as values_from, with values_fn returning 1 (numeric)
    rlang::inject(
      tidyr::pivot_wider(
        data,
        names_from = !!names_from_quo,
        values_from = !!names_from_quo,
        values_fn = ~ 1,
        values_fill = 0,
        !!!dots
      )
    )
  } else {
    # Normal mode - pass through to tidyr::pivot_wider
    tidyr::pivot_wider(
      data,
      names_from = !!names_from_quo,
      values_from = !!values_from_quo,
      ...
    )
  }
}

#' Transform one or more "multiple answer" (delimited choice) columns into a
#' single long-format table keyed by Question/Answer.
#'
#' Each target column is independently split on `sep` and stacked (not
#' joined/cross-tabulated) into the result, tagged with the original column
#' name in `question_col`. Because columns are stacked rather than joined,
#' the row count grows additively across questions (sum of selections per
#' question) instead of multiplying (the cartesian blow-up that chaining
#' `separate_rows()` column by column would produce).
#'
#' @param df A data frame.
#' @param ... One or more target columns holding delimited multiple answers.
#' @param sep Literal separator between choices within a cell (e.g. "|" splits
#'   on a literal pipe character, not a regex alternation). Default ",".
#' @param question_col Name of the output column holding the original
#'   target column name. Default "Question".
#' @param answer_col Name of the output column holding the split value.
#'   Default "Answer".
#' @param trim_ws Trim leading/trailing whitespace around each split choice.
#'   Default TRUE.
#' @param exclude_empty Drop blank-token choices produced by splitting a
#'   non-empty cell (e.g. the middle "" of "A,,B") instead of emitting an
#'   empty-string row. Does NOT drop a row whose original cell is genuinely
#'   NA (no answer at all) -- that row is always kept, with `NA` in
#'   `answer_col`, regardless of this option (#37922). Default TRUE.
#' @param dedupe_within_row Collapse a choice repeated within the same
#'   original cell (e.g. "A,A,B") down to one row. Default TRUE.
#' @param add_row_id Add a column identifying which original row each output
#'   row came from. Default TRUE.
#' @param row_id_col Name of the row-id column when `add_row_id` is TRUE.
#'   Default "Original Row ID".
#' Escape every regex metacharacter in `x` so it can be used as a literal
#' match/split pattern (e.g. with `tidyr::separate_rows()`, whose own `sep`
#' argument is otherwise treated as a regex).
#' @param x character scalar.
#' @return character scalar.
escape_regex_literal <- function(x) {
  gsub("([\\\\^$.|?*+()\\[\\]{}])", "\\\\\\1", x, perl = TRUE)
}

#' @param keep_other_columns Keep the passthrough (non-target) columns from
#'   the original data. Default TRUE.
#' @export
#'
#' @details `sep` is used as a LITERAL delimiter, not a regular expression --
#'   internally it is regex-escaped before being handed to
#'   `tidyr::separate_rows()` (which otherwise treats its own `sep` argument
#'   as a regex, e.g. `sep = "|"` would split on every character and
#'   `sep = "+"` would throw an invalid-regex error).
exp_multiple_answers_to_longer <- function(df, ...,
                                            sep = ",",
                                            question_col = "Question",
                                            answer_col = "Answer",
                                            trim_ws = TRUE,
                                            exclude_empty = TRUE,
                                            dedupe_within_row = TRUE,
                                            add_row_id = TRUE,
                                            row_id_col = "Original Row ID",
                                            keep_other_columns = TRUE) {
  target_cols <- tidyselect::eval_select(rlang::expr(c(...)), df)
  target_names <- names(target_cols)

  if (length(target_names) == 0) {
    stop("At least one column must be selected to transform into rows.")
  }

  sep_regex <- escape_regex_literal(sep)

  output_col_names <- c(question_col, answer_col)
  if (add_row_id) {
    output_col_names <- c(output_col_names, row_id_col)
  }
  if (length(unique(output_col_names)) != length(output_col_names)) {
    stop("Question, Answer, and row-id column names must be distinct.")
  }
  if (keep_other_columns) {
    passthrough_names <- setdiff(names(df), target_names)
    colliding <- intersect(output_col_names, passthrough_names)
    if (length(colliding) > 0) {
      stop(paste0(
        "Column name(s) already exist in the data and would collide with the ",
        "requested output column names: ", paste(colliding, collapse = ", ")
      ))
    }
  }

  # Internal row id, guaranteed not to collide with any existing column name.
  row_id_col_internal <- ".exp_multiple_answers_row_id"
  while (row_id_col_internal %in% names(df)) {
    row_id_col_internal <- paste0(row_id_col_internal, "_")
  }
  base <- df
  base[[row_id_col_internal]] <- seq_len(nrow(df))

  pieces <- list()
  for (col_name in target_names) {
    col_values <- base[[col_name]]
    if (trim_ws && is.character(col_values)) {
      col_values <- trimws(col_values)
    }

    piece <- data.frame(
      row_id = base[[row_id_col_internal]],
      value = col_values,
      stringsAsFactors = FALSE
    )
    names(piece)[1] <- row_id_col_internal

    piece <- piece %>% tidyr::separate_rows(value, sep = sep_regex)
    if (trim_ws) {
      piece$value <- trimws(piece$value)
    }
    if (exclude_empty) {
      # A genuine NA (a cell with no answer at all) was never split by
      # separate_rows() -- it survives as its own single-row piece. Only
      # drop blank *tokens* produced by splitting an otherwise-answered
      # cell (e.g. the middle "" of "A,,B"); a genuinely missing cell must
      # still produce a row so the original row is not silently dropped
      # from the output (#37922).
      piece <- piece[is.na(piece$value) | piece$value != "", , drop = FALSE]
    }
    if (dedupe_within_row) {
      piece <- piece[!duplicated(piece[c(row_id_col_internal, "value")]), , drop = FALSE]
    }

    piece[[question_col]] <- col_name
    names(piece)[names(piece) == "value"] <- answer_col
    pieces[[col_name]] <- piece[, c(row_id_col_internal, question_col, answer_col), drop = FALSE]
  }

  stacked <- dplyr::bind_rows(pieces)

  if (keep_other_columns) {
    passthrough_names <- setdiff(names(df), target_names)
    passthrough <- base[, c(row_id_col_internal, passthrough_names), drop = FALSE]
    result <- dplyr::left_join(stacked, passthrough, by = row_id_col_internal)
  } else {
    result <- stacked
  }

  if (add_row_id) {
    names(result)[names(result) == row_id_col_internal] <- row_id_col
  } else {
    result[[row_id_col_internal]] <- NULL
  }

  result
}

#' Returns the target values that mmpf::permutationImportance passes to loss.fun as y.
#' It passes data[, target]: a one-column tibble when data is a tibble, but the bare column
#' when data is a plain data.frame, where y[[1]] would be only the first row's value (#41427).
#' @param y The y argument of a loss.fun.
#' @return The target column as a vector.
#' @noRd
permutation_importance_target <- function(y) {
  if (is.data.frame(y)) y[[1]] else y
}
