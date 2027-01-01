# Runtime structural, invariance, information-loss and counterfactual
# verification on the independently verified reference calculation.
# No task-specific rules or untrusted model code ever run on the host.

review_structural_profile <- function(data, target, group) {
  total_rows <- nrow(data)
  keys <- target$group
  parts <- review_partitions(data, group, keys)
  raw_rows <- lengths(parts)
  qualified_raw <- sum(raw_rows)
  all_in_qualified <- !is.null(group) && identical(as.integer(qualified_raw), as.integer(total_rows))
  all_rows_equal_n <- all_in_qualified &&
    identical(as.integer(target$n), as.integer(raw_rows))

  non_group <- setdiff(names(data), group)
  exhaustive_splits <- list()
  crosstabs <- list()
  subgroups <- character()
  discrete_cols <- character()

  for (col in non_group) {
    v <- data[[col]]
    vals <- v[!is.na(v)]
    uvals <- unique(vals)
    nu <- length(uvals)

    # Check whether a numeric column exhaustively separates groups into
    # contiguous disjoint intervals covering all original rows.
    if (all_in_qualified && length(keys) >= 2L && is.numeric(v) && !anyNA(v) && nu >= 2L) {
      mins <- vapply(parts, function(idx) min(v[idx]), 0)
      maxs <- vapply(parts, function(idx) max(v[idx]), 0)
      ord <- order(mins, maxs)
      if (all(maxs[ord[-length(ord)]] < mins[ord[-1L]])) {
        ranges <- lapply(seq_along(keys), function(i) {
          list(group = keys[i], min = mins[i], max = maxs[i])
        })
        exhaustive_splits[[col]] <- list(
          field = col, exhaustive = TRUE, total_rows = total_rows,
          unassigned_rows = 0L, ranges = ranges
        )
      }
    }

    # Within-group discrete cross-tabulations (2..8 distinct levels).
    if (!is.null(group) && nu >= 2L && nu <= 8L &&
        (is.character(v) || is.factor(v) || (is.numeric(v) && all(vals == floor(vals))))) {
      tab <- lapply(seq_along(parts), function(i) {
        sub_v <- as.character(v[parts[[i]]])
        sub_v <- sub_v[!is.na(sub_v)]
        if (!length(sub_v)) return(list())
        cnt <- table(sub_v)
        as.list(stats::setNames(as.integer(cnt), names(cnt)))
      })
      names(tab) <- as.character(keys)
      multi <- keys[vapply(tab, function(x) length(x) >= 2L, TRUE)]
      if (length(multi)) {
        crosstabs[[col]] <- list(
          field = col,
          levels = sort(as.character(uvals)),
          by_group = tab,
          crossed_groups = as.list(multi)
        )
        discrete_cols <- c(discrete_cols, col)
      }
    }

    # Identify subgroup columns (repeated values inside at least one group,
    # with at least 2 distinct levels inside that group).
    if (!is.null(group) &&
        (is.character(v) || is.factor(v) || (is.numeric(v) && all(vals == floor(vals))))) {
      has_sub <- any(vapply(parts, function(idx) {
        sv <- v[idx]
        sv <- sv[!is.na(sv)]
        du <- length(unique(sv))
        du >= 2L && du < length(sv)
      }, TRUE))
      if (has_sub) subgroups <- c(subgroups, col)
    }
  }

  per_group <- lapply(seq_along(keys), function(i) {
    list(group = keys[i], raw_rows = as.integer(raw_rows[i]),
         output_n = as.integer(target$n[i]))
  })

  list(
    total_rows = as.integer(total_rows),
    qualified_raw_rows = as.integer(qualified_raw),
    all_rows_in_qualified = isTRUE(all_in_qualified),
    all_rows_equal_n = isTRUE(all_rows_equal_n),
    per_group = per_group,
    exhaustive_splits = exhaustive_splits,
    crosstabs = crosstabs,
    discrete_cols = discrete_cols,
    subgroups = unique(c(discrete_cols, subgroups))
  )
}

review_is_prob_col <- function(x) {
  is.numeric(x) && !anyNA(x) && length(x) > 0L && all(x > 0 & x < 1) &&
    !all(x == floor(x))
}

review_is_id_like <- function(x, col, structure) {
  if (!is.numeric(x) || anyNA(x)) return(TRUE)
  if (col %in% structure$subgroups || col %in% structure$discrete_cols) return(TRUE)
  u <- sort(unique(x))
  length(u) < 2L
}

review_safe_prob_power <- function(x, power = 10) {
  for (p in c(power, 5, 2, 1.5)) {
    y <- x^p
    if (all(is.finite(y) & y > 0 & y < 1)) return(list(values = y, power = p))
  }
  list(values = sqrt(x), power = 0.5)
}

# Build a compact, schema-driven battery of mathematical perturbations.
# Every perturbation is constructed purely from data types and values.
review_build_perturbations <- function(data, target, group, structure) {
  keys <- target$group
  parts <- review_partitions(data, group, keys)
  if (!length(parts) || any(!lengths(parts))) return(list())
  non_group <- setdiff(names(data), group)
  num_cols <- non_group[vapply(non_group, function(c) {
    v <- data[[c]]
    is.numeric(v) && !anyNA(v) && length(unique(v)) >= 2L
  }, TRUE)]
  split_cols <- names(structure$exhaustive_splits)
  measure_cols <- setdiff(num_cols, c(structure$discrete_cols, structure$subgroups))
  if (!length(measure_cols)) measure_cols <- setdiff(num_cols, structure$discrete_cols)
  # Prefer non-partition columns first for scaling/perturbation so group
  # membership stays intact even if code re-derives groups from thresholds.
  ordered_measures <- c(setdiff(measure_cols, split_cols), intersect(measure_cols, split_cols))

  probes <- list()
  add_probe <- function(kind, spec, df, meta = list()) {
    if (length(probes) >= 12L) return(invisible(NULL))
    if (!is.data.frame(df) || !nrow(df) || identical(as.list(df), as.list(data))) {
      return(invisible(NULL))
    }
    probes[[length(probes) + 1L]] <<- list(
      id = sprintf("k%d", length(probes) + 1L),
      kind = kind,
      spec = spec,
      data = df,
      meta = meta
    )
  }

  # P1: Duplicate one row per group (multiplicity / idempotence test).
  dup_idx <- vapply(parts, function(idx) idx[ceiling(length(idx) / 2L)], 1L)
  add_probe("duplicate_row", list(op = "duplicate_row"),
            data[c(seq_len(nrow(data)), dup_idx), , drop = FALSE],
            list(rows_added = length(dup_idx)))

  # P2: Within-subgroup scaling (information loss across subgroups).
  for (sub in utils::head(structure$discrete_cols, 2L)) {
    sub_vals <- sort(unique(data[[sub]][!is.na(data[[sub]])]))
    if (length(sub_vals) < 2L) next
    s1 <- sub_vals[[1L]]
    cand_cols <- setdiff(ordered_measures, sub)
    for (col in utils::head(cand_cols, 2L)) {
      v <- data[[col]]
      mask <- !is.na(data[[sub]]) & as.character(data[[sub]]) == as.character(s1)
      if (!any(mask)) next
      if (review_is_prob_col(v)) {
        pw <- review_safe_prob_power(v[mask], 10)
        df <- data
        df[[col]][mask] <- pw$values
        shares <- vapply(parts, function(idx) {
          m <- mask[idx]
          w0 <- -log10(v[idx])
          w1 <- -log10(df[[col]][idx])
          if (!any(m) || sum(w0) <= 0 || sum(w1) <= 0) return(c(NA_real_, NA_real_))
          c(100 * sum(w0[m]) / sum(w0), 100 * sum(w1[m]) / sum(w1))
        }, numeric(2L))
        valid <- which(is.finite(shares[1L, ]) & is.finite(shares[2L, ]))
        if (length(valid)) {
          i0 <- valid[[1L]]
          add_probe("scale_subgroup",
            list(sub_col = sub, sub_val = s1, col = col, transform = paste0("p^", pw$power)),
            df,
            list(sub_col = sub, sub_val = s1, col = col, factor = pw$power,
                 mode = "prob_power",
                 share_group = keys[i0],
                 share_before = round(shares[1L, i0], 2),
                 share_after = round(shares[2L, i0], 2)))
        }
      } else if (all(v > 0) && !col %in% split_cols) {
        df <- data
        df[[col]][mask] <- v[mask] * 10
        shares <- vapply(parts, function(idx) {
          m <- mask[idx]
          if (!any(m) || sum(v[idx]) <= 0) return(c(NA_real_, NA_real_))
          c(100 * sum(v[idx][m]) / sum(v[idx]),
            100 * sum(df[[col]][idx][m]) / sum(df[[col]][idx]))
        }, numeric(2L))
        valid <- which(is.finite(shares[1L, ]) & is.finite(shares[2L, ]))
        if (length(valid)) {
          i0 <- valid[[1L]]
          add_probe("scale_subgroup",
            list(sub_col = sub, sub_val = s1, col = col, factor = 10),
            df,
            list(sub_col = sub, sub_val = s1, col = col, factor = 10,
                 mode = "linear",
                 share_group = keys[i0],
                 share_before = round(shares[1L, i0], 2),
                 share_after = round(shares[2L, i0], 2)))
        }
      }
    }
  }

  # P3: Within-subgroup row duplication (subgroup size / equal-weighting test).
  for (sub in utils::head(structure$subgroups, 2L)) {
    add_idx <- integer()
    for (idx in parts) {
      sv <- data[[sub]][idx]
      u <- unique(sv[!is.na(sv)])
      if (length(u) >= 2L) add_idx <- c(add_idx, idx[which(sv == u[[1L]])])
    }
    if (length(add_idx)) {
      add_probe("duplicate_subgroup", list(sub_col = sub),
                data[c(seq_len(nrow(data)), add_idx), , drop = FALSE],
                list(sub_col = sub, rows_added = length(add_idx)))
    }
  }

  # P4: Drop unshared keys across a 2-level discrete column (denominator dependence).
  two_level <- structure$discrete_cols[vapply(structure$discrete_cols, function(c) {
    length(unique(data[[c]][!is.na(data[[c]])])) == 2L
  }, TRUE)]
  key_cands <- setdiff(non_group, c(two_level, split_cols))
  for (lvl_col in utils::head(two_level, 1L)) {
    lvls <- sort(unique(data[[lvl_col]][!is.na(data[[lvl_col]])]))
    for (kcol in key_cands) {
      keep <- rep(FALSE, nrow(data))
      dropped <- 0L
      shared_any <- FALSE
      for (idx in parts) {
        a <- unique(data[[kcol]][idx[data[[lvl_col]][idx] == lvls[[1L]]]])
        b <- unique(data[[kcol]][idx[data[[lvl_col]][idx] == lvls[[2L]]]])
        sh <- intersect(a, b)
        if (length(sh) >= 2L) {
          m <- data[[kcol]][idx] %in% sh
          if (any(!m)) {
            keep[idx[m]] <- TRUE
            dropped <- dropped + sum(!m)
            shared_any <- TRUE
          } else {
            keep[idx] <- TRUE
          }
        } else {
          keep[idx] <- TRUE
        }
      }
      if (shared_any && dropped > 0L && sum(keep) >= length(keys) * 2L) {
        add_probe("drop_unshared", list(level_col = lvl_col, key_col = kcol),
                  data[keep, , drop = FALSE],
                  list(level_col = lvl_col, key_col = kcol, dropped_rows = dropped))
        break
      }
    }
  }

  # P5: Extreme-tail row perturbation (dependence on rows beyond a cutoff).
  # Test up to two (order_col, weight_col) pairings so we do not guess which
  # column is the sort key vs weight (including constant positive weight cols).
  all_num <- non_group[vapply(non_group, function(c) is.numeric(data[[c]]) && !anyNA(data[[c]]), TRUE)]
  tail_pool <- setdiff(all_num, c(structure$discrete_cols, structure$subgroups))
  if (!length(tail_pool)) tail_pool <- setdiff(all_num, structure$discrete_cols)
  tail_ord_cands <- tail_pool[vapply(tail_pool, function(c) {
    all(vapply(parts, function(idx) length(unique(abs(data[[c]][idx]))) >= 4L, TRUE))
  }, TRUE)]
  # Prefer continuous/signed magnitude columns alongside probability/weight columns.
  for (ord_col in utils::head(tail_ord_cands, 2L)) {
    other_cols <- setdiff(tail_pool, ord_col)
    weight_col <- if (length(other_cols)) {
      probs <- other_cols[vapply(other_cols, function(c) review_is_prob_col(data[[c]]), TRUE)]
      if (length(probs)) probs[[1L]] else other_cols[[1L]]
    } else ord_col
    df <- data
    changed <- FALSE
    for (idx in parts) {
      tail_row <- idx[which.max(abs(data[[ord_col]][idx]))]
      v <- df[[weight_col]][tail_row]
      if (review_is_prob_col(data[[weight_col]])) {
        pw <- review_safe_prob_power(v, 5)
        df[[weight_col]][tail_row] <- pw$values
        changed <- TRUE
      } else if (v > 0) {
        df[[weight_col]][tail_row] <- v * 10
        changed <- TRUE
      } else if (v != 0) {
        df[[weight_col]][tail_row] <- v * 2
        changed <- TRUE
      }
    }
    if (changed) {
      add_probe("perturb_tail", list(order_col = ord_col, weight_col = weight_col),
                df, list(order_col = ord_col, weight_col = weight_col))
    }
  }

  # P6: Asymmetric residual perturbation (positive-part truncation invariance).
  # Skip integer ID/key columns (subgroups / sequential keys).
  pos_cols <- ordered_measures[vapply(ordered_measures, function(c) {
    v <- data[[c]]
    all(v > 0) && !review_is_prob_col(v) && !c %in% structure$subgroups
  }, TRUE)]
  if (length(pos_cols) >= 2L) {
    done_asym <- FALSE
    for (i in seq_len(min(length(pos_cols), 3L))) {
      for (j in seq_len(min(length(pos_cols), 3L))) {
        if (i == j || done_asym) next
        c1 <- pos_cols[[i]]
        c2 <- pos_cols[[j]]
        if (c2 %in% split_cols) next
        # Require at least one non-integer column or distinct non-ID ranges.
        if (all(data[[c1]] == floor(data[[c1]])) && all(data[[c2]] == floor(data[[c2]])) &&
            all(sort(unique(data[[c1]])) == seq_along(unique(data[[c1]])))) next
        below <- data[[c1]] < data[[c2]]
        above <- data[[c1]] > data[[c2]]
        if (any(below) && any(above) && sum(below) < nrow(data)) {
          df <- data
          df[[c2]][below] <- df[[c2]][below] * 2
          add_probe("perturb_negative_side", list(col_a = c1, col_b = c2),
                    df, list(col_a = c1, col_b = c2, perturbed_rows = sum(below)))
          done_asym <- TRUE
        }
      }
    }
  }

  # P7: Single-row joint scaling (implicit row-magnitude weighting at fixed ratio).
  non_split_pos <- setdiff(pos_cols, split_cols)
  if (length(pos_cols) >= 2L) {
    # Prefer two non-split positive columns; if one is a split column, scale by 1.5
    # only if scaling preserves group assignment.
    pair <- if (length(non_split_pos) >= 2L) non_split_pos[1:2] else pos_cols[1:2]
    df <- data
    ok_joint <- TRUE
    for (idx in parts) {
      r1 <- idx[[1L]]
      factor <- 10
      for (pc in pair) {
        if (pc %in% split_cols) {
          # Keep within the same group's observed range if possible.
          gvals <- data[[pc]][idx]
          if (max(gvals) > gvals[1L]) {
            factor <- min(factor, max(gvals) / gvals[1L])
          } else {
            ok_joint <- FALSE
          }
        }
      }
      if (ok_joint && is.finite(factor) && factor > 1.05) {
        for (pc in pair) df[[pc]][r1] <- df[[pc]][r1] * factor
      } else {
        ok_joint <- FALSE
      }
    }
    if (ok_joint) {
      add_probe("single_row_joint_scale", list(cols = pair),
                df, list(cols = pair))
    }
  }

  # P8: Sign-flip invariance (direction loss).
  signed_cols <- num_cols[vapply(num_cols, function(c) any(data[[c]] < 0), TRUE)]
  if (length(signed_cols)) {
    # If two signed columns always share the same sign, flip them together;
    # otherwise flip the first signed column.
    same_sign <- character()
    if (length(signed_cols) >= 2L) {
      c1 <- signed_cols[[1L]]
      for (c2 in signed_cols[-1L]) {
        if (all(data[[c1]] * data[[c2]] >= 0) && any(data[[c1]] * data[[c2]] > 0)) {
          same_sign <- c(c1, c2)
          break
        }
      }
    }
    flip_set <- if (length(same_sign)) same_sign else signed_cols[[1L]]
    df <- data
    for (fc in flip_set) df[[fc]] <- -df[[fc]]
    add_probe("flip_sign", list(cols = flip_set), df, list(cols = flip_set))
  }

  # P9: Global scale invariance on non-split numeric column(s).
  if (length(non_split_pos) >= 2L) {
    df <- data
    for (pc in non_split_pos[1:2]) df[[pc]] <- df[[pc]] * 10
    add_probe("scale_pair", list(cols = non_split_pos[1:2], factor = 10),
              df, list(cols = non_split_pos[1:2], factor = 10))
  } else if (length(ordered_measures)) {
    col <- ordered_measures[[1L]]
    v <- data[[col]]
    if (review_is_prob_col(v)) {
      pw <- review_safe_prob_power(v, 2)
      df <- data
      df[[col]] <- pw$values
      add_probe("scale_col", list(col = col, transform = paste0("p^", pw$power)),
                df, list(col = col, factor = pw$power, mode = "prob_power"))
    } else if (all(v > 0) && !col %in% split_cols) {
      df <- data
      df[[col]] <- v * 10
      add_probe("scale_col", list(col = col, factor = 10),
                df, list(col = col, factor = 10, mode = "linear"))
    }
  }

  probes
}

# Execute a list of perturbations in ONE isolated container call when the
# runner supports Docker execution, or safely one-by-one for local/mock runners.
review_run_perturbations <- function(code, data, perturbations, target, runner,
                                     columns = c("group", "n", "value")) {
  if (!length(perturbations) || !review_string(code) || !is.function(runner)) return(list())
  # For docker_reference (real sandbox), batch all perturbations into a single
  # container execution so all ~10 probes finish in ~1 second total.
  if (isTRUE(attr(runner, "aisdk_capture", exact = TRUE))) {
    frames <- lapply(seq_along(perturbations), function(i) {
      df <- perturbations[[i]]$data
      df[[".ais_probe_id"]] <- as.integer(i)
      df
    })
    stacked <- do.call(rbind, frames)
    harness <- paste(
      'all_dat <- read.csv("input.csv", check.names = FALSE, stringsAsFactors = FALSE)',
      'ref_raw <- rawToChar(as.raw(strtoi(unlist(strsplit(',
      paste0('"', paste(as.character(charToRaw(code)), collapse = " "), '"'),
      ', " ", fixed = TRUE)), 16L)))',
      'orig_wd <- getwd()',
      'pids <- sort(unique(all_dat[[".ais_probe_id"]]))',
      'out_list <- list()',
      'for (pid in pids) {',
      '  sub <- all_dat[all_dat[[".ais_probe_id"]] == pid, setdiff(names(all_dat), ".ais_probe_id"), drop = FALSE]',
      '  dir_i <- file.path("/tmp", paste0("ais_p_", pid))',
      '  dir.create(dir_i, showWarnings = FALSE, recursive = TRUE)',
      '  write.csv(sub, file.path(dir_i, "input.csv"), row.names = FALSE)',
      '  writeLines(ref_raw, file.path(dir_i, "reference.R"), useBytes = TRUE)',
      '  res <- tryCatch({',
      '    setwd(dir_i)',
      '    env <- new.env(parent = globalenv())',
      '    sys.source("reference.R", envir = env)',
      '    tab <- read.csv("result.csv", check.names = FALSE, stringsAsFactors = FALSE)',
      '    tab',
      '  }, error = function(e) NULL, finally = setwd(orig_wd))',
      '  if (is.data.frame(res) && nrow(res) && all(c("group","n","value") %in% names(res))) {',
      '    res <- res[, c("group", "n", "value"), drop = FALSE]',
      '    res$probe <- pid',
      '    out_list[[length(out_list) + 1L]] <- res',
      '  }',
      '}',
      'if (length(out_list)) {',
      '  final <- do.call(rbind, out_list)',
      '} else {',
      '  final <- data.frame(probe = integer(), group = numeric(), n = integer(), value = numeric())',
      '}',
      'write.csv(final, "result.csv", row.names = FALSE)',
      sep = "\n"
    )
    # Guard byte size of harness; fallback to sequential if script is huge.
    if (nchar(harness, type = "bytes") <= 64000L && nrow(stacked) <= 15000L) {
      batch <- tryCatch(runner(harness, stacked), error = function(e) NULL)
      if (is.data.frame(batch) && all(c("probe", "group", "n", "value") %in% names(batch))) {
        results <- list()
        for (i in seq_along(perturbations)) {
          sub <- batch[batch$probe == i, c("group", "n", "value"), drop = FALSE]
          tab <- tryCatch(review_table(sub, columns), error = function(e) NULL)
          if (!is.null(tab)) results[[perturbations[[i]]$id]] <- tab
        }
        return(results)
      }
    }
  }
  # Fallback for mock or non-Docker runners (and oversized harnesses).
  results <- list()
  for (p in perturbations) {
    tab <- tryCatch(review_table(runner(code, p$data), columns), error = function(e) NULL)
    if (!is.null(tab)) results[[p$id]] <- tab
  }
  results
}

review_describe_property <- function(p, target, actual, outcome) {
  m <- p$meta
  fmt <- function(x) sprintf("%.4g", x)
  # Pick the group with the largest absolute change (or first group if invariant).
  idx <- 1L
  if (nrow(actual) == nrow(target) && identical(as.character(actual$group), as.character(target$group))) {
    diffs <- abs(actual$value - target$value)
    idx <- which.max(diffs)
  }
  g <- target$group[idx]
  v0 <- target$value[idx]
  v1 <- if (idx <= nrow(actual)) actual$value[idx] else NA_real_
  n0 <- target$n[idx]
  n1 <- if (idx <= nrow(actual)) actual$n[idx] else NA_integer_
  change_str <- if (outcome == "invariant") {
    sprintf("group %s stayed %s -> %s (delta=0, n=%d)", g, fmt(v0), fmt(v1), n0)
  } else if (!identical(as.integer(n0), as.integer(n1))) {
    sprintf("group %s changed n %d -> %d, value %s -> %s", g, n0, n1, fmt(v0), fmt(v1))
  } else {
    sprintf("group %s changed %s -> %s (delta=%s)", g, fmt(v0), fmt(v1), fmt(v1 - v0))
  }
  switch(p$kind,
    scale_subgroup = if (outcome == "invariant") {
      sprintf("INVARIANT (information loss): Scaling %s inside %s=%s shifted %s=%s share of group %s total from %.2f%% to %.2f%%, yet %s. Output CANNOT identify between-%s weight shares or totals.",
              m$col, m$sub_col, m$sub_val, m$sub_col, m$sub_val, m$share_group,
              m$share_before, m$share_after, change_str, m$sub_col)
    } else {
      sprintf("SENSITIVE: Scaling %s inside %s=%s: %s.", m$col, m$sub_col, m$sub_val, change_str)
    },
    duplicate_subgroup = if (outcome == "invariant") {
      sprintf("INVARIANT: Duplicating all rows of one %s level left output unchanged (%s). Larger row multiplicity inside a %s does not increase its weight.",
              m$sub_col, change_str, m$sub_col)
    } else {
      sprintf("SENSITIVE: Duplicating all rows of one %s level changed output (%s).", m$sub_col, change_str)
    },
    duplicate_row = if (outcome == "invariant") {
      sprintf("INVARIANT: Duplicating existing records left output unchanged (%s). Repeated identical rows do not alter the statistic.", change_str)
    } else {
      sprintf("SENSITIVE: Duplicating existing records changed output (%s).", change_str)
    },
    drop_unshared = if (outcome == "sensitive") {
      sprintf("SENSITIVE: Dropping rows whose %s appears in only one %s (keeping all shared rows and positions intact) changed output (%s). Unshared rows DO enter the calculation.",
              m$key_col, m$level_col, change_str)
    } else {
      sprintf("INVARIANT: Dropping rows whose %s appears in only one %s left output unchanged (%s). Only shared %s affect the calculation.",
              m$key_col, m$level_col, change_str, m$key_col)
    },
    perturb_tail = if (outcome == "sensitive") {
      sprintf("SENSITIVE: Perturbing %s on ONLY the extreme-tail (max |%s|) row changed output (%s). Tail rows beyond any cutoff DO affect the result.",
              m$weight_col, m$order_col, change_str)
    } else {
      sprintf("INVARIANT: Perturbing %s on ONLY the extreme-tail (max |%s|) row left output unchanged (%s).",
              m$weight_col, m$order_col, change_str)
    },
    perturb_negative_side = if (outcome == "invariant") {
      sprintf("INVARIANT: Doubling %s on rows where %s < %s left output unchanged (%s). Rows with %s < %s do not offset positive residuals.",
              m$col_b, m$col_a, m$col_b, change_str, m$col_a, m$col_b)
    } else {
      sprintf("SENSITIVE: Doubling %s on rows where %s < %s changed output (%s).",
              m$col_b, m$col_a, m$col_b, change_str)
    },
    single_row_joint_scale = if (outcome == "sensitive") {
      sprintf("SENSITIVE: Scaling (%s) jointly on a single row (keeping their ratio fixed) changed output (%s). Row magnitude acts as an implicit weight.",
              paste(m$cols, collapse = ", "), change_str)
    } else {
      sprintf("INVARIANT: Scaling (%s) jointly on a single row (keeping their ratio fixed) left output unchanged (%s). Only the per-row ratio matters.",
              paste(m$cols, collapse = ", "), change_str)
    },
    flip_sign = if (outcome == "invariant") {
      sprintf("INVARIANT (direction lost): Negating (%s) left output unchanged (%s). Output cannot establish the sign/direction of (%s).",
              paste(m$cols, collapse = ", "), change_str, paste(m$cols, collapse = ", "))
    } else {
      sprintf("SENSITIVE: Negating (%s) changed output (%s).", paste(m$cols, collapse = ", "), change_str)
    },
    scale_pair = if (outcome == "invariant") {
      sprintf("INVARIANT (scale lost): Multiplying (%s) by %g left output unchanged (%s).",
              paste(m$cols, collapse = ", "), m$factor, change_str)
    } else {
      sprintf("SENSITIVE: Multiplying (%s) by %g changed output (%s).",
              paste(m$cols, collapse = ", "), m$factor, change_str)
    },
    scale_col = if (outcome == "invariant") {
      sprintf("INVARIANT (scale lost): Rescaling %s left output unchanged (%s).", m$col, change_str)
    } else {
      sprintf("SENSITIVE: Rescaling %s changed output (%s).", m$col, change_str)
    },
    sprintf("%s: %s", toupper(outcome), change_str)
  )
}

review_compute_properties <- function(data, code, target, group, runner,
                                      tolerance = 1e-7, columns = c("group", "n", "value")) {
  structure <- review_structural_profile(data, target, group)
  entries <- list()
  next_id <- function() paste0("p", length(entries) + 1L)

  # Structural partition certificate (always present).
  pid_part <- next_id()
  has_split <- length(structure$exhaustive_splits) > 0L
  split_note <- if (has_split) {
    sp <- structure$exhaustive_splits[[1L]]
    sprintf(" Exhaustive contiguous split on %s (0 unassigned rows, no excluded gap).", sp$field)
  } else ""
  part_summary <- if (structure$all_rows_equal_n && has_split) {
    sprintf("EXHAUSTIVE PARTITION: All %d/%d original rows are included 1-to-1 in output n (0 rows excluded or filtered).%s",
            structure$qualified_raw_rows, structure$total_rows, split_note)
  } else if (structure$all_rows_equal_n) {
    sprintf("OBSERVED INCLUSION: All %d/%d rows in this dataset fall in qualifying groups 1-to-1 in output n (conditional eligibility rules in the task may still restrict other groups).",
            structure$qualified_raw_rows, structure$total_rows)
  } else if (structure$all_rows_in_qualified) {
    counts <- paste(vapply(structure$per_group, function(x) {
      sprintf("group %s: %d raw rows -> n=%d", x$group, x$raw_rows, x$output_n)
    }, ""), collapse = "; ")
    out_total <- sum(vapply(structure$per_group, function(x) x$output_n, 0L))
    sprintf("WITHIN-GROUP REDUCTION: %d raw rows -> %d output units (%s). Output n differs from raw row count due to filtering or aggregation.",
            structure$total_rows, out_total, counts)
  } else {
    sprintf("PARTIAL COVERAGE: %d of %d original rows fall in qualified groups.",
            structure$qualified_raw_rows, structure$total_rows)
  }
  entries[[pid_part]] <- list(
    id = pid_part, kind = "partition",
    outcome = if (structure$all_rows_equal_n && has_split) "exhaustive" else if (structure$all_rows_equal_n) "observed_all" else "partial",
    summary = part_summary, receipt = review_hash(list("partition", structure$per_group, structure$total_rows))
  )

  # Cross-tabulation certificates for non-constant discrete columns.
  for (col in names(structure$crosstabs)) {
    ct <- structure$crosstabs[[col]]
    pid <- next_id()
    desc <- paste(vapply(names(ct$by_group), function(g) {
      lv <- ct$by_group[[g]]
      paste0("group ", g, " {", paste(paste0(names(lv), ":", unlist(lv)), collapse = ", "), "}")
    }, ""), collapse = "; ")
    entries[[pid]] <- list(
      id = pid, kind = "crosstab", outcome = "crossed",
      meta = ct,
      summary = sprintf("CROSSED FACTOR: Column %s is NOT 1-to-1 with group (%s).", col, desc),
      receipt = review_hash(list("crosstab", col, ct$by_group))
    )
  }

  # Executable mathematical perturbation battery on verified reference code.
  if (review_string(code) && is.function(runner)) {
    perturbations <- review_build_perturbations(data, target, group, structure)
    outputs <- review_run_perturbations(code, data, perturbations, target, runner, columns)
    tol <- max(tolerance, 1e-6)
    for (p in perturbations) {
      out <- outputs[[p$id]]
      if (is.null(out)) next
      same_keys <- nrow(out) == nrow(target) &&
        identical(as.character(out$group), as.character(target$group))
      same_n <- same_keys && identical(as.integer(out$n), as.integer(target$n))
      max_rel <- if (same_keys) {
        max(abs(out$value - target$value) / pmax(1, abs(target$value)))
      } else Inf
      outcome <- if (same_n && max_rel <= tol) "invariant" else "sensitive"
      # Skip uninformative sensitivities when a cleaner invariant/sensitivity
      # already speaks directly; keep all invariants and key sensitivities.
      pid <- next_id()
      entries[[pid]] <- list(
        id = pid,
        kind = p$kind,
        outcome = outcome,
        meta = p$meta,
        original = as.list(stats::setNames(target$value, as.character(target$group))),
        perturbed = as.list(stats::setNames(out$value, as.character(out$group))),
        delta = if (same_keys) max(abs(out$value - target$value)) else NA_real_,
        summary = review_describe_property(p, target, out, outcome),
        receipt = review_hash(list(p$kind, p$spec, target, out))
      )
    }
  }

  list(
    structure = structure,
    entries = entries,
    index = stats::setNames(lapply(entries, `[[`, "summary"), names(entries)),
    digest = review_hash(list(structure, lapply(entries, `[[`, "receipt")))
  )
}

# Execute one reader-proposed counterfactual perturbation safely from a
# closed grammar. Never accepts model-supplied R code.
review_execute_counterfactual <- function(probe, code, data, target, group, runner,
                                          tolerance = 1e-7, columns = c("group", "n", "value")) {
  if (!is.list(probe) || !review_string(probe$kind) || !review_string(code) ||
      !is.function(runner)) return(NULL)
  kind <- probe$kind
  df <- data
  if (kind == "scale_subgroup") {
    if (!review_string(probe$sub_col) || !probe$sub_col %in% names(data) ||
        !review_string(probe$col) || !probe$col %in% names(data) ||
        is.null(probe$sub_val) || !is.numeric(data[[probe$col]])) return(NULL)
    mask <- !is.na(data[[probe$sub_col]]) &
      as.character(data[[probe$sub_col]]) == as.character(probe$sub_val)
    if (!is.null(probe$group) && !is.null(group)) {
      mask <- mask & as.character(data[[group]]) == as.character(probe$group)
    }
    if (!any(mask)) return(NULL)
    factor <- if (is.numeric(probe$factor) && length(probe$factor) == 1L &&
                  is.finite(probe$factor) && probe$factor > 0 && probe$factor != 1) {
      probe$factor
    } else 10
    v <- df[[probe$col]]
    if (review_is_prob_col(v)) {
      pw <- review_safe_prob_power(v[mask], factor)
      df[[probe$col]][mask] <- pw$values
    } else {
      df[[probe$col]][mask] <- v[mask] * factor
    }
  } else if (kind == "scale_col") {
    if (!review_string(probe$col) || !probe$col %in% names(data) ||
        !is.numeric(data[[probe$col]])) return(NULL)
    factor <- if (is.numeric(probe$factor) && length(probe$factor) == 1L &&
                  is.finite(probe$factor) && probe$factor > 0 && probe$factor != 1) {
      probe$factor
    } else 10
    v <- df[[probe$col]]
    if (review_is_prob_col(v)) {
      pw <- review_safe_prob_power(v, factor)
      df[[probe$col]] <- pw$values
    } else {
      df[[probe$col]] <- v * factor
    }
  } else if (kind == "flip_sign") {
    cols <- as.character(unlist(probe$cols %||% probe$col))
    if (!length(cols) || !all(cols %in% names(data)) ||
        !all(vapply(cols, function(c) is.numeric(data[[c]]), TRUE))) return(NULL)
    for (c in cols) df[[c]] <- -df[[c]]
  } else if (kind == "duplicate_row") {
    parts <- review_partitions(data, group, target$group)
    idx <- vapply(parts, function(p) p[ceiling(length(p) / 2L)], 1L)
    df <- data[c(seq_len(nrow(data)), idx), , drop = FALSE]
  } else if (kind == "duplicate_subgroup") {
    if (!review_string(probe$sub_col) || !probe$sub_col %in% names(data)) return(NULL)
    parts <- review_partitions(data, group, target$group)
    add_idx <- integer()
    for (idx in parts) {
      sv <- data[[probe$sub_col]][idx]
      u <- unique(sv[!is.na(sv)])
      val <- if (!is.null(probe$sub_val)) probe$sub_val else if (length(u)) u[[1L]] else NULL
      if (!is.null(val)) add_idx <- c(add_idx, idx[which(as.character(sv) == as.character(val))])
    }
    if (!length(add_idx)) return(NULL)
    df <- data[c(seq_len(nrow(data)), add_idx), , drop = FALSE]
  } else if (kind == "drop_unshared") {
    if (!review_string(probe$level_col) || !probe$level_col %in% names(data) ||
        !review_string(probe$key_col) || !probe$key_col %in% names(data)) return(NULL)
    lvls <- unique(data[[probe$level_col]][!is.na(data[[probe$level_col]])])
    if (length(lvls) != 2L) return(NULL)
    parts <- review_partitions(data, group, target$group)
    keep <- rep(FALSE, nrow(data))
    for (idx in parts) {
      a <- unique(data[[probe$key_col]][idx[data[[probe$level_col]][idx] == lvls[[1L]]]])
      b <- unique(data[[probe$key_col]][idx[data[[probe$level_col]][idx] == lvls[[2L]]]])
      sh <- intersect(a, b)
      if (length(sh)) keep[idx[data[[probe$key_col]][idx] %in% sh]] <- TRUE
    }
    if (!any(keep) || all(keep)) return(NULL)
    df <- data[keep, , drop = FALSE]
  } else if (kind == "perturb_tail") {
    if (!review_string(probe$order_col) || !probe$order_col %in% names(data) ||
        !is.numeric(data[[probe$order_col]])) return(NULL)
    wcol <- if (review_string(probe$weight_col) && probe$weight_col %in% names(data)) {
      probe$weight_col
    } else probe$order_col
    if (!is.numeric(data[[wcol]])) return(NULL)
    parts <- review_partitions(data, group, target$group)
    for (idx in parts) {
      r <- idx[which.max(abs(data[[probe$order_col]][idx]))]
      if (review_is_prob_col(data[[wcol]])) {
        df[[wcol]][r] <- review_safe_prob_power(df[[wcol]][r], 5)$values
      } else {
        df[[wcol]][r] <- df[[wcol]][r] * 10
      }
    }
  } else {
    return(NULL)
  }
  if (identical(as.list(df), as.list(data))) return(NULL)
  out <- tryCatch(review_table(runner(code, df), columns), error = function(e) NULL)
  if (is.null(out)) return(NULL)
  same_keys <- nrow(out) == nrow(target) &&
    identical(as.character(out$group), as.character(target$group))
  same_n <- same_keys && identical(as.integer(out$n), as.integer(target$n))
  tol <- max(tolerance, 1e-6)
  max_rel <- if (same_keys) max(abs(out$value - target$value) / pmax(1, abs(target$value))) else Inf
  outcome <- if (same_n && max_rel <= tol) "invariant" else "sensitive"
  holds <- if (review_string(probe$expect) && probe$expect %in% c("invariant", "sensitive")) {
    identical(outcome, probe$expect)
  } else TRUE
  list(
    kind = kind, outcome = outcome, holds = holds,
    delta = if (same_keys) max(abs(out$value - target$value)) else NA_real_,
    receipt = review_hash(list("cf", probe, target, out))
  )
}

# Host-side deterministic contradiction checks against executed properties.
# Returns NULL when no host-proven contradiction exists, or a structured
# counterexample record with exact property ID, closed kind and receipt.
proposition_property_check <- function(span, properties, question) {
  if (is.null(properties) || !length(properties$entries)) return(NULL)
  st <- properties$structure
  # Split on standard clause boundaries AND trailing "and/so cannot ..." consequences
  # so a negated consequence never masks a false positive premise earlier in the span.
  clauses <- unlist(lapply(review_clauses(span), function(cl) {
    strsplit(cl, "(?i)\\s+(?:and|so)\\s+(?=(?:it|this|the result|they)?\\s*(?:cannot|does not|do not|never)\\b)",
             perl = TRUE)[[1L]]
  }))
  neg <- "\\b(?:not|never|cannot|can't|does not|do not|doesn't|don't|no|neither|nor|rather than|instead of|without)\\b"

  # 1. Exhaustive-partition false-exclusion, vacuous scope, or fabricated ranking-filter check.
  if (isTRUE(st$all_rows_equal_n)) {
    part_entry <- properties$entries[[1L]]
    for (cl in clauses) {
      s <- tolower(trimws(cl))
      if (grepl("\\b(?:if|unless|would|could|might|hypothetical)\\b", s, perl = TRUE)) next
      # Claiming an unobserved gap BETWEEN the exhaustively split groups.
      if (length(st$exhaustive_splits) &&
          grepl("\\b(?:unobserved|excluded|missing|omitted)\\b[^.,;]{0,40}\\bbetween (?:the )?(?:two |these )?groups\\b",
                s, perl = TRUE)) {
        return(list(code = "scope", property_id = part_entry$id,
                    property_kind = "partition_exhaustive", receipt = part_entry$receipt))
      }
      # Claiming the grouping rule restricts calculation to "ranked rows" when
      # the task defines no ranking filter and all input rows are included.
      if (grepl("\\b(?:limits?|restricts?|confines?)\\b[^.,;]{0,45}\\branked rows\\b", s, perl = TRUE) &&
          !grepl("\\branked\\b", question, ignore.case = TRUE, perl = TRUE)) {
        return(list(code = "scope", property_id = part_entry$id,
                    property_kind = "partition_exhaustive", receipt = part_entry$receipt))
      }
      # Claiming an exhaustive contiguous threshold partition excludes rows or leaves
      # items outside its complementary intervals.
      if (length(st$exhaustive_splits) &&
          grepl("\\b(?:excludes?|omits?|drops?|removes?|discards?|filters? out)\\b[^.,;]{0,45}\\b(?:rows|records|observations|entries|sets|genes|pathways|proteins)\\b",
                s, perl = TRUE) &&
          !grepl(neg, s, perl = TRUE) &&
          !grepl("\\b(?:unlisted|undisplayed|unreported|outside the (?:table|display|input)|not (?:displayed|listed|shown|reported)|other|different)\\b",
                 s, perl = TRUE)) {
        return(list(code = "scope", property_id = part_entry$id,
                    property_kind = "partition_exhaustive", receipt = part_entry$receipt))
      }
    }
    # Full-span vacuous exhaustive-partition limitation check: restating both
    # complementary halves of a complete split (< t and >= t) as "limiting"
    # the comparison and concluding nothing about items "outside that scope".
    if (length(st$exhaustive_splits)) {
      full_s <- tolower(trimws(span))
      if (grepl("\\b(?:limits?|restricts?|confines?)\\b", full_s, perl = TRUE) &&
          grepl("\\b(?:below|under|less than|<)\\b", full_s, perl = TRUE) &&
          grepl("\\b(?:at least|above|greater than|>=)\\b", full_s, perl = TRUE) &&
          grepl("\\boutside (?:that|this) (?:scope|range|rule|partition)\\b", full_s, perl = TRUE) &&
          !grepl("\\b(?:unlisted|undisplayed|unreported|outside the (?:table|display|input)|not (?:displayed|listed|shown|reported)|different (?:cutoff|threshold))\\b",
                 full_s, perl = TRUE)) {
        return(list(code = "scope", property_id = part_entry$id,
                    property_kind = "partition_exhaustive", receipt = part_entry$receipt))
      }
    }
  }

  # 2. Subgroup-scale invariance contradiction (e.g. inferring dominant branch
  # or between-branch weight distribution from within-branch normalized metric).
  denies_measure <- paste0("\\b(?:cannot|does not|do not|doesn't|don't|never|not)\\s+",
    "(?:measure|establish|indicate|identify|reflect|capture|tell|show|imply|mean|",
    "distinguish|rule out|determine|compare|prove|demonstrate|assess)\\b")
  for (entry in properties$entries) {
    if (identical(entry$kind, "scale_subgroup") && identical(entry$outcome, "invariant") &&
        is.numeric(entry$meta$share_before) && is.numeric(entry$meta$share_after) &&
        abs(entry$meta$share_after - entry$meta$share_before) >= 15) {
      sub_word <- tolower(entry$meta$sub_col)
      sub_stem <- sub("(ch|sh|s|x|z)$", "\\1(?:es)?", sub_word, perl = TRUE)
      if (identical(sub_stem, sub_word)) sub_stem <- paste0(sub_word, "s?")
      for (cl in clauses) {
        s <- tolower(trimws(cl))
        if (grepl(denies_measure, s, perl = TRUE)) next
        pat1 <- paste0("\\b(?:dominant|dominat(?:es?|ing)|hold(?:s|ing)? most of the weight)\\b[^.,;]{0,35}\\b", sub_stem, "\\b")
        pat2 <- paste0("\\b", sub_stem, "\\b[^.,;]{0,35}\\b(?:dominant|hold(?:s|ing)? most of the weight|larger total weight)\\b")
        pat3 <- paste0("\\b(?:concentration|weight(?:s)?|distribution|share)\\s+(?:of\\s+[a-z0-9_-]+\\s+){0,2}(?:across|between|among)\\s+(?:the\\s+)?(?:[a-z0-9_-]+\\s+){0,2}", sub_stem, "\\b")
        if (grepl(pat1, s, perl = TRUE) || grepl(pat2, s, perl = TRUE) ||
            (grepl(pat3, s, perl = TRUE) &&
             !grepl("\\b(?:within each|within |per |equally weighted mean across|averaged? across|mean across)\\b", s, perl = TRUE))) {
          return(list(code = "subject", property_id = entry$id,
                      property_kind = "scale_subgroup_invariant", receipt = entry$receipt))
        }
      }
    }
  }

  # 3. Tail-sensitivity contradiction (claiming calculation only involves/limits
  # to the leading subset when perturbing the extreme tail row changes output).
  for (entry in properties$entries) {
    if (identical(entry$kind, "perturb_tail") && identical(entry$outcome, "sensitive")) {
      for (cl in clauses) {
        s <- tolower(trimws(cl))
        if (grepl(neg, s, perl = TRUE)) next
        if (grepl("\\b(?:limits?|restricts?|confines?|only (?:involves?|uses?|depends? on))\\b[^.,;]{0,45}\\b(?:leading|first|front|below[- ]cutoff|lower)\\s+(?:subset|rows|entries|observations|values)\\b",
                  s, perl = TRUE)) {
          return(list(code = "scope", property_id = entry$id,
                      property_kind = "tail_sensitive", receipt = entry$receipt))
        }
      }
    }
  }

  # 4. Unshared-row-sensitivity contradiction (claiming calculation restricts
  # scope only to shared keys when dropping unshared rows changes output).
  for (entry in properties$entries) {
    if (identical(entry$kind, "drop_unshared") && identical(entry$outcome, "sensitive")) {
      for (cl in clauses) {
        s <- tolower(trimws(cl))
        if (grepl(neg, s, perl = TRUE)) next
        if (grepl("\\b(?:restrict(?:s|ing)?|limit(?:s|ing)?|confin(?:es?|ing)|only uses?)\\b[^.,;]{0,45}\\b(?:to\\s+)?(?:the\\s+)?shared\\s+(?:keys?|pathways?|terms?|entries|rows|items)\\b",
                  s, perl = TRUE) &&
            !grepl("\\b(?:unshared|all pathways|denominator|both)\\b", s, perl = TRUE)) {
          return(list(code = "scope", property_id = entry$id,
                      property_kind = "unshared_sensitive", receipt = entry$receipt))
        }
      }
    }
  }

  # 5. Sign-invariance contradiction (claiming an unsigned metric measures sign/direction).
  for (entry in properties$entries) {
    if (identical(entry$kind, "flip_sign") && identical(entry$outcome, "invariant")) {
      for (cl in clauses) {
        s <- tolower(trimws(cl))
        if (grepl(neg, s, perl = TRUE)) next
        if (grepl("\\b(?:measures?|captures?|reflects?|identifies?|compares?|shows?)\\b[^.,;]{0,35}\\b(?:typical |overall |average )?(?:direction|sign)\\b",
                  s, perl = TRUE)) {
          return(list(code = "direction", property_id = entry$id,
                      property_kind = "sign_invariant", receipt = entry$receipt))
        }
      }
    }
  }

  NULL
}
