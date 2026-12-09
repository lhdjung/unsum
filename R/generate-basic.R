# Note: don't define anything here other than `generate_from_mean_sd_n()`.
# During the package build process, this file is manually sourced one extra time
# to determine the arguments of its one function, and creating any other objects
# in the file would make this less reliable.

# Note: some helper functions called here can be found in the R/utils.R file.
# The most notable exception, `create_combinations()`, is in
# R/extendr-wrappers.R, but all it does is to call into Rust code in
# scr/rust/src/lib.rs which, in turn, accesses closure-core. The latter is a
# Rust crate (roughly analogous to an R package) that contains the actual
# implementation of CLOSURE:
# https://github.com/lhdjung/closure-core/blob/master/src/lib.rs

# # For interactive testing:
# mean <- "5.00"
# sd <- "2.78"
# n <- 30
# scale_min <- 1
# scale_max <- 8
# items_averaged <- 1
# technique <- "CLOSURE"
# path <- NULL
# stop_after <- NULL
# include <- "stats_and_horns"
# rounding = "up_or_down"
# threshold = 5
# ask_to_proceed <- TRUE
# prominence <- 0.05
# prominence_band <- c(0.02, 0.05, 0.10)
# rounding_error_mean <- NULL
# rounding_error_sd <- NULL

generate_from_mean_sd_n <- function(
  mean,
  sd,
  n,
  scale_min,
  scale_max,
  items_averaged,
  technique,
  path = NULL,
  stop_after = NULL,
  include = c("stats_and_horns", "stats_only", "all"),
  rounding = "up_or_down",
  threshold = 5,
  ask_to_proceed = TRUE,
  prominence = 0.05,
  prominence_band = c(0.02, 0.05, 0.10),
  rounding_error_mean = NULL,
  rounding_error_sd = NULL
) {
  # Like scrutiny's `items_averaged`, this has no default, so every call states
  # whether the mean is one of a single item or of several items averaged
  if (missing(items_averaged)) {
    error_items_missing()
  }

  # Comprehensive checks make sure that each argument is of the right type, has
  # length 1, and is not `NA`.
  check_single(mean, "character")
  check_single(sd, "character")
  check_single(n, c("double", "integer"))
  check_single(scale_min, c("double", "integer"))
  check_single(scale_max, c("double", "integer"))
  check_single(path, "character", allow_null = TRUE)
  check_single(stop_after, c("double", "integer"), allow_null = TRUE)
  check_single(rounding, "character")
  check_single(threshold, c("double", "integer"))
  check_single(ask_to_proceed, "logical")
  check_single(items_averaged, c("double", "integer"))
  check_single(prominence, c("double", "integer"))

  # closure-core checks that each cutoff is a fraction of `n`
  if (
    !is.numeric(prominence_band) ||
      length(prominence_band) == 0L ||
      anyNA(prominence_band)
  ) {
    abort_in_export(
      "`prominence_band` must be a numeric vector without `NA`s.",
      "x" = "It is {.val {prominence_band}}."
    )
  }

  check_whole_number(n)
  check_whole_number(scale_min)
  check_whole_number(scale_max)
  if (!is.null(stop_after)) {
    check_whole_number(stop_after)
    # With 0, no samples would be found, which would falsely look like the
    # summary statistics were inconsistent
    if (stop_after < 1) {
      abort_in_export(
        "`stop_after` must be at least 1.",
        "x" = "It is {.val {stop_after}}."
      )
    }
  }
  check_whole_number(items_averaged)
  if (items_averaged < 1) {
    abort_in_export(
      "`items_averaged` must be at least 1.",
      "x" = "It is {.val {items_averaged}}."
    )
  }

  check_numeric_string(mean)
  check_numeric_string(sd)

  mean_num <- as.numeric(mean)
  sd_num <- as.numeric(sd)

  check_scale(scale_min, scale_max, mean_num, allow_one_point = FALSE)

  if (sd_num < 0) {
    abort_in_export(
      "Standard deviation cannot be negative.",
      "x" = "`sd` was specified as {.val {sd}}."
    )
  }

  items_val <- as.integer(items_averaged)

  # closure-core only implements CLOSURE for single-item scales. Passing
  # anything else through would be silently ignored, so error instead.
  if (technique == "CLOSURE" && items_val != 1L) {
    abort_in_export(
      "CLOSURE requires `items_averaged = 1`.",
      "x" = "`items_averaged` is {.val {items_averaged}}.",
      "i" = "For multi-item scales, use `sprite_generate()`."
    )
  }

  # SPRITE-specific validation
  if (technique == "SPRITE") {
    # Prevent overflow crashes - multi-item SPRITE is prone to overflow
    # Be very conservative and require stop_after in most cases
    if (items_val > 1L && is.null(stop_after)) {
      abort_in_export(
        "`stop_after` is required when using SPRITE with multi-item scales.",
        "x" = "Currently using: `items_averaged = {items_averaged}`",
        "i" = "Add `stop_after` to limit results and prevent overflow.",
        "i" = "For example: `stop_after = 1000` will stop after SPRITE found
        the first 1000 results.",
        "i" = "This is a known limitation of the current SPRITE implementation."
      )
    }
  }

  include <- arg_match_in_export(include)

  # Should results be directly loaded into memory rather than written to disk?
  in_memory_mode <- is.null(path)

  # TODO: Maybe take `scale_min` and `scale_max` into account; they might
  # further confine the results of `unround()`!

  # Reconstruct the interval of possible values of the unknown original numbers
  # that were later rounded to the reported mean and SD. closure-core searches
  # symmetrically around the values it is given, so use the center of each
  # interval (identical to the reported value unless `rounding` is asymmetric,
  # e.g., "floor") and half the interval's width as the rounding error.
  mean_sd_unrounded <- unround_center_error(
    x = c(mean, sd),
    rounding = rounding,
    threshold = threshold
  )

  mean_num <- mean_sd_unrounded$center[1]
  sd_num <- mean_sd_unrounded$center[2]

  if (is.null(rounding_error_mean)) {
    rounding_error_mean <- mean_sd_unrounded$error[1]
  }

  if (is.null(rounding_error_sd)) {
    rounding_error_sd <- mean_sd_unrounded$error[2]
  }

  # Error if `include` was specified even though `path` was not
  if (in_memory_mode && include != "stats_and_horns") {
    abort_in_export(
      "Need to specify `path` when using `include`.",
      # "`include` requires `path` to be specified.",
      "x" = "`include` is {.val {include}}.",
      "x" = "`path` is not provided.",
      "i" = "The purpose of `include` is to choose which files \
      to read from a folder chosen via `path` into R.",
      "i" = "Specify `path` as a string that points to a folder \
      on your computer, or as {.val {\".\"}} for your current \
      working directory."
    )
  }

  # Make an educated guess about the complexity, and hence the runtime duration
  complexity <- switch(
    technique,
    "CLOSURE" = closure_gauge_complexity(
      mean = mean_num,
      sd = sd_num,
      n = n,
      scale_min = scale_min,
      scale_max = scale_max
    ),
    0 # default case
  )

  # This might be set to `TRUE` below
  need_to_ask <- FALSE

  msg_wait <- if (complexity < 1) {
    NULL
  } else if (complexity < 2) {
    "Just a second..."
  } else if (complexity < 3) {
    "This could take a minute..."
  } else {
    # With very high complexity, the user may be asked whether to proceed. The
    # need to ask will then depend on the `ask_to_proceed` argument, but there
    # will be no prompt unless the setting is interactive.
    need_to_ask <- ask_to_proceed && interactive()
    "ATTENTION: Long runtime ahead!"
  }

  if (!is.null(msg_wait)) {
    if (need_to_ask) {
      cli::cli_alert_warning(paste(msg_wait, "Do you wish to proceed?"))

      # In memory mode, make sure the user knows there is also the option to
      # write large results to disk.
      if (in_memory_mode) {
        cli::cli_alert_info(paste0(
          "Consider safely writing results to disk by specifying `path` in `",
          caller_fn_name(),
          "()`."
        ))
        cli::cli_alert_info("You would still obtain summary statistics in R.")
      }

      selection <- utils::menu(
        choices = c("Yes, wait", "No, abort"),
        title = "Please enter 1 or 2:"
      )

      if (selection == 1L) {
        cli::cli_alert_info("Running {technique}, please wait...")
      } else {
        fn_name <- caller_fn_name()
        cli::cli_alert_info("Aborting {.fn {fn_name}}.")
        return(invisible(NULL))
      }
    } else {
      # If the user should not be asked, just issue the alert
      cli::cli_alert(msg_wait)
    }
  }

  # If files should be written to disk, prepare a new folder for them, write
  # info.md and inputs.parquet into it, and record the new path. This comes
  # after the prompt above so that aborting there leaves no folder behind.
  parquet_config <- NULL

  if (!in_memory_mode) {
    path_new_dir <- prepare_folder_mean_sd_n(
      inputs = list(
        technique = technique,
        mean = mean,
        sd = sd,
        n = n,
        scale_min = scale_min,
        scale_max = scale_max,
        items_averaged = items_val,
        rounding = rounding,
        threshold = threshold
      ),
      path = path
    )
    parquet_config <- list(
      file_path = path_new_dir,
      batch_size = 1000
    )
  }

  # Compute CLOSURE samples by calling into pre-compiled Rust code.
  out <- create_combinations(
    mean = mean_num,
    sd = sd_num,
    n = n,
    scale_min = scale_min,
    scale_max = scale_max,
    technique = technique,
    rounding_error_mean = rounding_error_mean,
    rounding_error_sd = rounding_error_sd,
    items = items_val,
    restrict_exact = NULL,
    restrict_min = NULL,
    write = parquet_config,
    stop_after = stop_after,
    prominence = as.numeric(prominence),
    prominence_band = as.numeric(prominence_band)
  )

  # The Rust side signals failure by returning an error message as a string
  if (is.character(out)) {
    if (!in_memory_mode) {
      unlink(path_new_dir, recursive = TRUE)
    }
    abort_in_export(
      "{technique} failed on the Rust level.",
      "x" = "{out}"
    )
  }

  # Count samples found; the place of this number depends on the output type
  n_samples_all <- if (in_memory_mode) {
    out$metrics_main$samples_all
  } else {
    out$total_combinations
  }

  # By default, raise a warning if no results were found. If some were found but
  # more had been requested via `stop_after`, raise a different warning.
  if (n_samples_all == 0) {
    # CLOSURE is exhaustive. SPRITE is only when it proved up front that no
    # sample exists, which in memory mode `modality_summary` says.
    proven_empty <- technique == "CLOSURE" ||
      isTRUE(out$modality_summary$exhaustive)
    msg_after <- if (proven_empty) {
      c(
        "x" = "Summary statistics are internally inconsistent.",
        "x" = "These numbers cannot describe the same sample."
      )
    }
    cli::cli_warn(c(
      "{technique} found no samples compatible with these inputs.",
      msg_after
    ))
  } else if (!is.null(stop_after) && n_samples_all < stop_after) {
    cli::cli_warn(c(
      "{technique} found fewer samples than requested via `stop_after`.",
      "!" = "`stop_after` is: {.val {stop_after}}",
      "!" = "Samples found: {.val {n_samples_all}}"
    ))
  }

  # Assemble the summary statistics that make up much of the output's structure.
  # In memory mode (i.e., without writing to disk), this is done manually here.
  # An S3 class like "closure_generate" is added -- it will be recognized by
  # downstream functions, such as `closure_plot_bar()`. All elements here are
  # created using the low-level `new_tibble()` instead of `tibble()`: once for
  # passing the S3 class, and three times for performance and consistency.
  if (in_memory_mode) {
    # In memory mode (i.e., without writing to disk), a message about successful
    # completion is left to display after the rest of the function has finished.
    # Exception: no message is shown if no results were found.
    on.exit({
      .s7_constructing$active <- FALSE
      if (n_samples_all != 0) {
        # Empty line before the alert
        message()
        cli::cli_alert_success("All {technique} results found")
      }
    })

    .s7_constructing$active <- TRUE

    # Build the result list using the appropriate S7 constructor corresponding
    # to `"technique"`, then return it. The `switch()` that returns the
    # constructor is inlined because these constructors are memory-heavy.
    switch(
      technique,
      CLOSURE = ClosureResult,
      SPRITE = SpriteResult,
      cli::cli_abort("Internal error: invalid `technique`; no S7 class given")
    )(
      inputs = tibble::new_tibble(
        x = list(
          technique = technique,
          mean = mean,
          sd = sd,
          n = n,
          scale_min = scale_min,
          scale_max = scale_max,
          items_averaged = items_val,
          rounding = rounding,
          threshold = threshold
        ),
        nrow = 1L,
        # The class is, e.g., "closure_generate"
        class = technique |> tolower() |> paste0("_generate")
      ),

      metrics_main = out$metrics_main |>
        as.list() |>
        tibble::new_tibble(nrow = 1L),

      metrics_horns = out$metrics_horns |>
        as.list() |>
        tibble::new_tibble(nrow = 1L),

      modality_counts = out$modality_counts |>
        tibble::as_tibble(),

      modality_pairs = out$modality_pairs |>
        tibble::as_tibble(),

      modality_conclusion = out$modality_conclusion |>
        as.list() |>
        tibble::new_tibble(nrow = 1L),

      modality_shapes = out$modality_shapes |>
        tibble::as_tibble(),

      modality_summary = out$modality_summary |>
        as.list() |>
        tibble::new_tibble(nrow = 1L),

      modality_prominence = out$modality_prominence |>
        tibble::as_tibble(),

      frequency = out$frequency |>
        as.list() |>
        tibble::new_tibble(nrow = nrow(out$frequency)),

      frequency_dist = out$frequency_dist |>
        tibble::as_tibble(),

      directory = tibble::new_tibble(list(path = NA_character_)),
      results = tibble::new_tibble(x = out$results, nrow = n_samples_all)
    )
  } else {
    # In writing mode, read the statistics -- and, optionally, results -- that
    # were just written to disk into R. Note that R never held them in memory
    # before this point; they were created on the Rust level. The `include`
    # argument controls which parts of the results are loaded. This is to
    # prevent out-of-memory errors and long read times due to large data.
    out <- switch(
      technique,
      "CLOSURE" = closure_read(path_new_dir, include = include),
      "SPRITE" = sprite_read(path_new_dir, include = include),

      # Error if `technique` is allowed but file reading is not supported yet
      cli::cli_abort(
        "Internal error: File reading not supported for {technique}."
      )
    )

    # Overwrite info.md which now contains instructions for importing the files,
    # etc.; and issue an alert. As both steps give confirmatory signals to the
    # user, this is only done after reading the data successfully.
    write_final_info_md(path_new_dir, technique)

    # Return the list
    out
  }
}
