# CLOSURE -----------------------------------------------------------------

# Use R wrapper around Rust implementation
data_r_1 <- closure_generate(
  mean = "3.5",
  sd = "0.5",
  n = 52,
  scale_min = 1,
  scale_max = 5,
  items_averaged = 1
)


data_r_2 <- closure_generate(
  mean = "3.7",
  sd = "1.2",
  n = 120,
  scale_min = 1,
  scale_max = 5,
  items_averaged = 1,
)


test_that("The results pass unsum's internal check for `closure_generate()` output", {
  data_r_1 |> check_generator_output("CLOSURE") |> expect_no_error()
  data_r_2 |> check_generator_output("CLOSURE") |> expect_no_error()
})


maybe_wrong_1 <- data_r_1 |> count_wrong_stats()
maybe_wrong_2 <- data_r_2 |> count_wrong_stats()

test_that("All samples yield the original mean and SD", {
  maybe_wrong_1 |> any_wrong_stats() |> expect_false()
  maybe_wrong_2 |> any_wrong_stats() |> expect_false()
})


# Adjust results of R wrapper to format of data saved on disk
wide_n_1 <- data_r_1 |> results_samples() |> as_wide_n_tibble()
wide_n_2 <- data_r_2 |> results_samples() |> as_wide_n_tibble()


# Check results for identity after sorting columns. Different CLOSURE
# implementations may yield results in different order (even though the samples
# are pairwise identical) because of the details of how parallel processing
# works in each implementation. In other words, the columns must be identical
# when ordered, but only then. Spurious differences arising from such ordering
# effects are ignored below.

ok <- test_that("All implementations return identical results (after sorting the columns)", {
  .data_rust_1 |> identical_sorted_cols(wide_n_1) |> expect_true()
  .data_rust_2 |> identical_sorted_cols(wide_n_2) |> expect_true()
})


# If any differences occur, display them in detail
if (!ok) {
  .data_rust_1 <- sort_cols(.data_rust_1)
  .data_python_1 <- sort_cols(.data_python_1)
  wide_n_1 <- sort_cols(wide_n_1)

  all.equal(.data_rust_1, .data_python_1, x_arg = "rust", y_arg = "python")
  all.equal(.data_rust_1, wide_n_1, x_arg = "rust", y_arg = "r")
  all.equal(.data_python_1, wide_n_1, x_arg = "python", y_arg = "r")
}


test_that("f_representative and f_expected sum to n for each samples group", {
  freq_centered <- closure_generate(
    mean = "4.0",
    sd = "1.0",
    n = 50,
    scale_min = 1,
    scale_max = 7,
    items_averaged = 1
  )$frequency

  # Each samples group's medoid is a single sample of size n=50, and so is the
  # group's average sample
  for (grp in c("all", "horns_min", "horns_max")) {
    freq_group <- freq_centered[freq_centered$samples == grp, ]
    freq_group$f_representative |> sum() |> expect_equal(50)
    freq_group$f_expected |> sum() |> expect_equal(50)
  }
})


# SPRITE ------------------------------------------------------------------

# Fixed inputs that span the three regimes, instead of random ones: a failure
# names its case and can be rerun. SPRITE samples at random even so, but these
# checks hold for any sample it finds. CLOSURE's sample counts are given.
sprite_closure_cases <- list(
  # 3,591 samples, more than `stop_after`
  many = list(mean = "3.5", sd = "1.7", n = 75),
  # 7 samples, so SPRITE always finds fewer than `stop_after`
  few = list(mean = "2.5", sd = "1.1", n = 14),
  # No sample: the SD is too wide for a mean at the scale minimum
  none = list(mean = "1.0", sd = "1.5", n = 20)
)

for (case in names(sprite_closure_cases)) {
  inputs <- c(
    sprite_closure_cases[[case]],
    scale_min = 1,
    scale_max = 5,
    items_averaged = 1
  )

  test_that(paste0("SPRITE results are a subset of CLOSURE results (", case, ")"), {
    generate_sprite <- function() {
      rlang::inject(sprite_generate(!!!inputs, stop_after = 100))
    }
    generate_closure <- function() rlang::inject(closure_generate(!!!inputs))

    # `expect_warning()` returns the warning, so assign inside it
    if (case == "many") {
      expect_no_warning(subset <- generate_sprite())
    } else {
      # "found fewer samples than requested" or "found no samples"
      expect_warning(subset <- generate_sprite(), "SPRITE found")
    }
    if (case == "none") {
      expect_warning(superset <- generate_closure(), "CLOSURE found no samples")
    } else {
      expect_no_warning(superset <- generate_closure())
    }

    subset |> check_generator_output("SPRITE", allow_empty = TRUE) |> expect_no_error()
    superset |> check_generator_output("CLOSURE", allow_empty = TRUE) |> expect_no_error()

    subset |> count_wrong_stats() |> any_wrong_stats() |> expect_false()
    superset |> count_wrong_stats() |> any_wrong_stats() |> expect_false()

    subset |> is_contained_in(superset) |> expect_true()

    # Build the plots without drawing them, which would write Rplots.pdf
    if (!is_empty(subset) && !is_empty(superset)) {
      subset |> sprite_plot_bar() |> ggplot2::ggplot_build() |> expect_no_error()
      superset |> closure_plot_bar() |> ggplot2::ggplot_build() |> expect_no_error()
    }
  })
}
