library(dplyr)

forecast_data <- readRDS(
  testthat::test_path(
    "testdata/for-split_data_by_task/flu_example_qntl_model_output.rds"
  )
) |>
  dplyr::filter(
    .data$output_type == "quantile",
    .data$location == "25",
    .data$horizon == 1
  )

target_data <- readRDS(
  testthat::test_path(
    "testdata/for-split_data_by_task/flu_example_target_data.rds"
  )
) |>
  dplyr::filter(
    .data$target_end_date %in% unique(forecast_data$target_end_date),
    .data$location == "25"
  )

valid_tbl <- validate_input_data(forecast_data, target_data)

test_that("filter_valid_tasks() works as expected", {
  # Case 1: All tasks valid
  df_list_by_task <- split_data_by_task(valid_tbl)
  messages_all_valid <- capture_messages(
    result_all_valid <- filter_valid_tasks(df_list_by_task, min_models = 2)
  )
  expect_equal(length(result_all_valid), length(df_list_by_task))
  expect_equal(length(df_list_by_task) - length(result_all_valid), 0)
  expect_equal(
    messages_all_valid,
    "\nAll tasks meet the minimum model requirement of 2 models.\n"
  )

  # Case 2: Some tasks invalid
  # Create a modified df_list_by_task with two tasks having only one model
  modified_tbl_some_invalid <- valid_tbl |>
    filter(.data$model_id != "PSI-DICE") |>
    filter(
      .data$model_id != "MOBS-GLEAM_FLUH" |
        .data$target_end_date != "2022-12-24"
    )
  modified_df_list_some_invalid <- split_data_by_task(
    modified_tbl_some_invalid
  )
  messages_some_invalid <- capture_messages(
    result_some_invalid <- filter_valid_tasks(
      modified_df_list_some_invalid,
      min_models = 2
    )
  )
  expect_equal(
    length(result_some_invalid),
    length(modified_df_list_some_invalid) - 2
  )
  expect_equal(
    length(modified_df_list_some_invalid) - length(result_some_invalid),
    2
  )
  expected_messages_some_invalid <- c(
    paste0(
      "\nNote: The following tasks do not meet the minimum model ",
      "requirement of 2 models:\n",
      "  location reference_date horizon target_end_date",
      "          target output_type\n",
      "1       25     2022-10-22       1      2022-10-29",
      " wk inc flu hosp    quantile\n",
      "2       25     2022-12-17       1      2022-12-24",
      " wk inc flu hosp    quantile\n"
    ),
    paste0(
      "\nModel evaluation will proceed with only the valid tasks.\n",
      "  Number of tasks before filtering: 4\n",
      "  Number of valid tasks after filtering: 2\n\n"
    )
  )
  expect_equal(messages_some_invalid, expected_messages_some_invalid)

  # Case 3: All tasks invalid
  # Create a modified df_list_by_task with all tasks having only one model
  # remove forecasts for MOBS-GLEAM_FLUH on 2022-12-24 and
  # Flusight-baseline on 2022-11-26 and 2023-01-21
  forecast_to_remove <- tibble(
    model_id = c("MOBS-GLEAM_FLUH", "Flusight-baseline", "Flusight-baseline"),
    target_end_date = as.Date(c("2022-12-24", "2022-11-26", "2023-01-21"))
  )
  modified_tbl_all_invalid <- valid_tbl |>
    filter(.data$model_id != "PSI-DICE") |>
    anti_join(forecast_to_remove, by = c("model_id", "target_end_date"))

  modified_df_list_all_invalid <- split_data_by_task(modified_tbl_all_invalid)
  expect_equal(length(modified_df_list_all_invalid), 4)
  messages_all_invalid <- capture_messages(
    expect_error(
      filter_valid_tasks(modified_df_list_all_invalid, min_models = 2),
      "No valid tasks with at least 2 distinct models to evaluate.",
      fixed = TRUE
    )
  )
  expected_messages_all_invalid <- paste0(
    "\nNote: The following tasks do not meet the minimum model ",
    "requirement of 2 models:\n",
    "  location reference_date horizon target_end_date",
    "          target output_type\n",
    "1       25     2022-10-22       1      2022-10-29",
    " wk inc flu hosp    quantile\n",
    "2       25     2022-11-19       1      2022-11-26",
    " wk inc flu hosp    quantile\n",
    "3       25     2022-12-17       1      2022-12-24",
    " wk inc flu hosp    quantile\n",
    "4       25     2023-01-14       1      2023-01-21",
    " wk inc flu hosp    quantile\n"
  )
  expect_equal(messages_all_invalid, expected_messages_all_invalid)
})
