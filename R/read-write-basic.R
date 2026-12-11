#' @include utils.R
NULL

write_basic <- function(data, path, technique) {
  check_generator_output(data, technique)

  check_single(path, "character")

  # Translate "." to the user's working directory. If the path was manually
  # given, `trimws()` removes leading or trailing whitespace, e.g., linebreaks.
  path <- path_sanitize(path)

  # Refuse to rewrite data that were already saved to disk
  if (
    has_reading_class(data$inputs) &&
      any(names(data) == "directory") &&
      any(names(data$directory) == "path")
  ) {
    abort_in_export(
      "Results were already saved to disk.",
      "x" = "Folder with {technique} results is (or was) present at:",
      "x" = data$directory$path
    )
  }

  if (!has_counts(data)) {
    abort_in_export(
      "{technique} list must include a full `results` tibble.",
      "!" = "Results include the samples (as counts of each scale value) \
      and horns index values."
    )
  }

  slash <- .Platform$file.sep

  # Prepare the name of the new directory to which `data` will be written.
  # Create a string where all the inputs (mean, SD, etc.) are connected through
  # dashes. Then, replace the decimal periods by underscores.
  name_new_dir <- data$inputs |>
    paste(collapse = "-") |>
    gsub("\\.", "_", x = _)

  # Full path of the new directory, not just the name
  path_new_dir <- paste0(
    path,
    slash,
    name_new_dir,
    slash
  )

  create_results_folder(path_new_dir)

  data_names <- names(data)

  # Write the small tibbles: those persisted as a Parquet file of their own.
  # "results" is written further below, and "modality_conclusion" and
  # "directory" are not persisted at all, so that `write_basic()` produces the
  # same files as streaming to disk from Rust.
  names_on_disk <- FILES_EXPECTED |>
    setdiff(c(
      "info.md",
      "counts.parquet",
      "scale_values.parquet",
      "format.parquet"
    )) |>
    sub("\\.parquet$", "", x = _)

  for (name in intersect(data_names, names_on_disk)) {
    nanoparquet::write_parquet(
      data[[name]],
      file = paste0(path_new_dir, name, ".parquet")
    )
  }

  # Write the results in closure-core's counts layout: counts.parquet has the
  # count columns and `horns` (the ID is the row number), scale_values.parquet
  # maps the count columns to scale values, and format.parquet describes both.
  nanoparquet::write_parquet(
    data$results[-1L],
    file = paste0(path_new_dir, "counts.parquet")
  )

  values <- grid_values(data)
  grid_length <- length(values)

  nanoparquet::write_parquet(
    tibble::new_tibble(
      list(
        index = seq_len(grid_length) - 1L,
        column = count_col_names(values),
        value = values,
        value_hundredths = as.integer(to_hundredths(values))
      ),
      nrow = grid_length
    ),
    file = paste0(path_new_dir, "scale_values.parquet")
  )

  nanoparquet::write_parquet(
    tibble::new_tibble(
      list(
        format = "counts",
        version = 2L,
        technique = technique,
        n = as.integer(data$inputs$n),
        k = grid_length,
        items = as.integer(data$inputs$items_averaged),
        scale_min = as.integer(data$inputs$scale_min),
        scale_max = as.integer(data$inputs$scale_max),
        # CLOSURE samples are in whole scale points, SPRITE's in hundredths
        sample_scale_factor = if (technique == "CLOSURE") 100L else 1L
      ),
      nrow = 1L
    ),
    file = paste0(path_new_dir, "format.parquet")
  )

  # Create info.md and issue an alert. Leave an empty line before.
  message()
  write_final_info_md(path_new_dir, technique)

  path_new_dir
}


# # Example inputs:
# include <- "stats_only"
# samples_cap <- NULL

read_basic <- function(
  path,
  technique,
  include = c("stats_only", "stats_and_horns", "capped_error", "all"),
  samples_cap = NULL
) {
  include <- arg_match_in_export(include)

  check_type(path, "character")
  check_type(samples_cap, "double", allow_null = TRUE)

  # "CLOSURE" --> "closure" etc.
  lowtech <- tolower(technique)

  # Prevent errors of accidentally included spaces or line breaks by removing
  # any such pattern from the start or end of the path. Breaks in particular can
  # be insidious because double-clicking on a path in the console and then
  # copying it will include a spurious trailing line break. However, this would
  # be invisible to the user because it is not printed in an error message.
  path <- trimws(path)

  # Check whether the `samples` and `samples_cap` arguments are consistent -- if
  # the former has either of these two values, the latter must be specified.
  if (include == "capped_error" && is.null(samples_cap)) {
    abort_in_export(
      "If `include` is \"{include}\", `samples_cap` must be specified.",
      "i" = "Use `samples_cap` to state a threshold -- if there are \
        more than this many samples, there will be an error."
    )
  }

  if (include != "capped_error" && !is.null(samples_cap)) {
    abort_in_export(
      "If `samples_cap` is specified, `include` must be \"capped_error\".",
      "x" = "`include` is: \"{include}\"",
      "x" = "`samples_cap` is: `{samples_cap}`"
    )
  }

  if (!dir.exists(path)) {
    abort_in_export(
      "Must choose an existing folder.",
      "x" = "Chosen folder does not exist:",
      "x" = path
    )
  }

  slash <- .Platform$file.sep

  # `basename()` also splits on backslashes on Windows, unlike `file.sep`
  name_dir <- basename(path)

  files_actual <- dir(path)

  # Error if the folder contains other files than those needed, or if it does
  # not contain all of those needed. A bespoke message is shown in each case.
  # This also holds for empty results: closure-core writes every file anyway.
  if (!setequal(files_actual, FILES_EXPECTED)) {
    msg_files_expected <- sort(FILES_EXPECTED)
    files_actual <- sort(files_actual)

    offenders_missing <- setdiff(msg_files_expected, files_actual)
    offenders_unexpected <- setdiff(files_actual, msg_files_expected)

    msg_missing <- if (length(offenders_missing) == 0) {
      NULL
    } else {
      c("x" = "Missing files: {offenders_missing}")
    }

    msg_not_needed <- if (length(offenders_unexpected) == 0) {
      NULL
    } else {
      c("x" = "Unexpected files: {offenders_unexpected}")
    }

    abort_in_export(
      "Folder must contain all correct files (and no others).",
      "!" = "Expected files: {msg_files_expected}",
      msg_missing,
      msg_not_needed
    )
  }

  # See comment right below
  parquet_opts <- nanoparquet::parquet_options(
    class = c("tbl_df", "tbl")
  )

  # Function to read the small Parquet files into tibbles. Since tibbles usually
  # have the "tbl_df" class but `read_parquet()` does not currently add it
  # (although it does add "tbl"), tweak nanoparquet's options just to be sure.
  read_file <- function(name) {
    path |>
      paste0(slash, name, ".parquet") |>
      nanoparquet::read_parquet(options = parquet_opts)
  }

  # The following two component tibbles will be needed even with empty results
  inputs <- "inputs" |>
    read_file() |>
    add_class(c(
      paste0(lowtech, "_read_include_", include),
      paste0(lowtech, "_generate")
    ))

  directory <- tibble::new_tibble(
    list(path = path),
    nrow = 1L
  )

  # Check that the files read from disk belong to the folder: its name must be
  # the one that `prepare_folder_mean_sd_n()` or `write_basic()` derive from the
  # inputs. (Reconstructing the name rather than parsing it keeps negative
  # numbers, whose minus sign is also the separator, from breaking the check.)
  name_expected <- inputs |>
    paste(collapse = "-") |>
    gsub("\\.", "_", x = _)

  if (!identical(name_dir, name_expected)) {
    abort_in_export(
      "Inputs in inputs.parquet must match those in the folder's name.",
      "x" = "Folder name: {.val {name_dir}}",
      "x" = "Expected from inputs.parquet: {.val {name_expected}}"
    )
  }

  # Read all the small files into a list. At this point, `out` corresponds to
  # `include == "stats_only"` because all of the additions further below
  # correspond to other variants of `include`.
  modality_summary <- "modality_summary" |> read_file()

  out <- list(
    inputs = inputs,
    metrics_main = "metrics_main" |> read_file(),
    metrics_horns = "metrics_horns" |> read_file(),
    modality_counts = "modality_counts" |> read_file(),
    modality_pairs = "modality_pairs" |> read_file(),
    modality_conclusion = modality_conclusion_from_summary(modality_summary),
    modality_shapes = "modality_shapes" |> read_file(),
    modality_summary = modality_summary,
    modality_prominence = "modality_prominence" |> read_file(),
    frequency = "frequency" |> read_file(),
    frequency_dist = "frequency_dist" |> read_file(),
    directory = directory
  )

  n_samples_all <- out$metrics_main$samples_all
  path_counts <- paste0(path, slash, "counts.parquet")

  # Adjudicate which additional parts of the results to read from disk, if any
  if (include == "stats_and_horns") {
    out$results <- tibble::new_tibble(
      x = list(
        id = as.double(seq_len(n_samples_all)),
        horns = nanoparquet::read_parquet(path_counts, col_select = "horns")[[
          1
        ]]
      ),
      nrow = n_samples_all
    )
  } else if (include == "capped_error" && n_samples_all > samples_cap) {
    abort_in_export(
      "Number of samples exceeds the cap.",
      "x" = "`samples_cap` is: {samples_cap}",
      "x" = "Number of samples is: {n_samples_all}"
    )
  } else if (include %in% c("all", "capped_error")) {
    # Each sample is stored as the count of each scale value, one column per
    # value, followed by the horns index. The counts are unsigned integers on
    # disk, so convert them to R integers; then prepend the ID numbers.
    counts <- path_counts |>
      nanoparquet::read_parquet() |>
      tryCatch(
        error = function(e) {
          abort_in_export(
            "Reading counts.parquet from disk failed.",
            "x" = "Original error:",
            "x" = "{e}",
            "i" = "If memory is lacking, try\
              `include = \"stats_and_horns\"`.\
              In case even this takes up too much memory, use\
              `include = \"stats_only\"`."
          )
        }
      )

    counts <- unclass(counts)
    is_count <- names(counts) != "horns"
    counts[is_count] <- lapply(counts[is_count], as.integer)

    out$results <- tibble::new_tibble(
      x = c(list(id = as.double(seq_len(n_samples_all))), counts),
      nrow = n_samples_all
    )
  } else if (include == "stats_only") {
    # The S7 result object always has `results`, so samples that were not read
    # are an empty tibble
    out$results <- tibble::new_tibble(list(), nrow = 0L)
  } else {
    cli::cli_abort("Internal error: invalid `include` variant \"{include}\"")
  }

  # Build the same S7 result object as `closure_generate()` etc. do in memory.
  # Its validator checks the reconstructed list.
  .s7_constructing$active <- TRUE
  on.exit(.s7_constructing$active <- FALSE, add = TRUE)

  tryCatch(
    do.call(
      switch(technique, CLOSURE = ClosureResult, SPRITE = SpriteResult),
      out
    ),
    error = function(e) {
      abort_in_export(
        "Something went wrong when reading from disk.",
        "x" = "Original error:",
        "x" = "{e}"
      )
    }
  )
}


# Rebuild the `modality_conclusion` tibble from `modality_summary`, which is
# what closure-core persists. A shape is possible (`TRUE`) if any sample has it
# at some mode threshold in the prominence band, impossible (`FALSE`) if none
# has it and the search was exhaustive, and unknown (`NA`) otherwise. This
# mirrors `ModalityShapes::can_be()` in closure-core.
modality_conclusion_from_summary <- function(summary) {
  can_be <- function(classes) {
    if (sum(unlist(summary[paste0("band_n_", classes)])) > 0) {
      TRUE
    } else if (isTRUE(summary$exhaustive)) {
      FALSE
    } else {
      NA
    }
  }

  tibble::new_tibble(
    list(
      can_be_unimodal = can_be(
        c("one_mode_interior", "one_mode_low_edge", "one_mode_high_edge")
      ),
      can_be_bimodal = can_be(c("two_modes", "three_or_more_modes")),
      j_shape_low = can_be("one_mode_low_edge"),
      j_shape_high = can_be("one_mode_high_edge")
    ),
    nrow = 1L
  )
}
