#' Harmonize FIPS codes across time periods
#'
#' @param df A dataframe containing FIPS codes
#' @param fips_col The name of the column containing FIPS codes
#' @param year The year the FIPS codes in the data are from. Each code uses the
#'   latest crosswalk starting in or before this year. If the data already
#'   reflect a change made since the last census (e.g. 2005 data that include
#'   Broomfield, CO), pass the next census year instead (2010).
#' @param target_year The year to convert FIPS codes to (defaults to most recent)
#' @param weight_vars Optional vector of column names containing values to be weighted during aggregation
#' @param agg_vars Optional vector of column names to be aggregated. Numeric
#'   columns are treated as counts (split by weight, then summed, like
#'   `weight_vars`); others keep the county's own value. Rates must be converted to
#'   counts before harmonizing.
#' @param group_vars Optional vector of column names to group by (besides FIPS) when aggregating
#' @param crosswalk A dataframe containing FIPS code changes (must be provided):
#'   the output of `build_crosswalk()` with one weight column renamed to
#'   `weight` (`m2_weight` is a good default; `m5_weight` and `m6_weight`
#'   misplace some counties), or `data/input/fips2county/fips_crosswalk.csv`,
#'   which covers data from any year since 1970 (Alaska since 1993) and
#'   Connecticut's planning regions but not small boundary changes.
#' @param weight_type Only "provided" (use weights in crosswalk) is supported
#' @param handle_special_cases Logical; whether to warn when Connecticut
#'   counties are converted to planning regions (default TRUE)
#' @param output_format The format for the output FIPS column, either "standard" or "nhgis".
#' @param na.rm Whether to remove NAs in weighting, by default "TRUE". A county
#'   whose own value is missing stays missing, even if neighbors contribute
#'   small pieces. A new county formed from several others is the sum of the
#'   ones that are not missing.
#'
#' @return A dataframe with harmonized FIPS codes and appropriately weighted/aggregated values
#'
#' @importFrom dplyr %>% any_of bind_rows filter if_else n ungroup union mutate across all_of case_when left_join coalesce group_by summarise rename select first distinct
#' @importFrom rlang .data :=
#' @importFrom stringr str_c str_sub str_pad str_starts
#'
#' @export
harmonize_fips <- function(df, 
                          fips_col,
                          year,
                          target_year = NULL,
                          weight_vars = NULL,
                          agg_vars = NULL,
                          group_vars = NULL,
                          crosswalk = NULL,
                          weight_type = "provided",
                          handle_special_cases = TRUE,
                          output_format = "standard",
                          na.rm = T) {
  
  # Input validation
  if (length(year) != 1) {
    stop("'year' must be a single year. Harmonize each year separately.")
  }

  if (is.null(crosswalk)) {
    stop("A crosswalk dataframe must be provided")
  }
  
  if (!"weight" %in% names(crosswalk)) {
    stop("The crosswalk needs a 'weight' column, e.g. rename(weight = m2_weight)")
  }

  if (weight_type != "provided") {
    stop("Only weight_type = \"provided\" is supported")
  }

  if (!fips_col %in% names(df)) {
    stop(sprintf("Column '%s' not found in input dataframe", fips_col))
  }
  
  if (!is.null(weight_vars)) {
    missing_weights <- weight_vars[!weight_vars %in% names(df)]
    if (length(missing_weights) > 0) {
      stop(sprintf("Weight columns not found: %s", paste(missing_weights, collapse = ", ")))
    }
  }
  
  if (!is.null(agg_vars)) {
    missing_aggs <- agg_vars[!agg_vars %in% names(df)]
    if (length(missing_aggs) > 0) {
      stop(sprintf("Aggregation columns not found: %s", paste(missing_aggs, collapse = ", ")))
    }
  }
  
  if (!is.null(group_vars)) {
    missing_groups <- group_vars[!group_vars %in% names(df)]
    if (length(missing_groups) > 0) {
      stop(sprintf("Grouping columns not found: %s", paste(missing_groups, collapse = ", ")))
    }
  }
  
  # If target_year is NULL, use the most recent year in the crosswalk
  if (is.null(target_year)) {
    target_year <- max(crosswalk$year_to)
  }
  
  if (any(startsWith(names(df), ".xw_"))) {
    stop("Column names starting with '.xw_' are reserved")
  }

  # Ensure FIPS codes are properly formatted character strings
  df <- df %>% 
    ungroup() %>%
    mutate(
      across(all_of(fips_col), ~reformat_fips(.))
    )
  crosswalk <- crosswalk %>%
    mutate(across(all_of(c("fips_from", "fips_to")), ~reformat_fips(.)))
  
  # Use one crosswalk per code: the one ending closest to `target_year`, then
  # the latest starting in or before `year`. Joining every decade would count
  # each county once per decade.
  data_year <- year
  xw <- crosswalk %>%
    filter(year_from <= data_year, year_to >= target_year,
           fips_from %in% df[[fips_col]])
  if (nrow(xw) > 0) {
    xw <- xw %>%
      group_by(fips_from) %>%
      filter(year_to == min(year_to)) %>%
      filter(year_from == max(year_from)) %>%
      ungroup()

    # Data from the target year or later already use the target's boundaries,
    # so codes that exist there are kept, not converted again. Crosswalks that
    # run backward in time (year_from > year_to) still apply.
    targets <- crosswalk$fips_to[crosswalk$year_to <= data_year &
                                   crosswalk$year_to >= target_year]
    done <- xw$year_from < xw$year_to & xw$year_to <= data_year &
      xw$fips_from %in% targets
    xw <- xw %>%
      filter(!done) %>%
      bind_rows(xw[done, ] %>%
                  distinct(fips_from, .keep_all = TRUE) %>%
                  mutate(fips_to = fips_from, weight = 1))
  }

  # Population weights are missing for some counties (mostly in Alaska and
  # Hawaii). Fall back on the area weight for all pieces of those counties.
  no_weight <- unique(xw$fips_from[is.na(xw$weight)])
  if (length(no_weight) > 0 && "m1_weight" %in% names(xw)) {
    warning(length(no_weight), " source codes have missing weights; using area weights (m1_weight) for them")
    xw <- xw %>%
      mutate(weight = if_else(fips_from %in% no_weight, m1_weight, weight))
  }

  # One row per source-target pair
  xw <- xw %>%
    group_by(fips_from, fips_to) %>%
    summarise(weight = sum(weight), .groups = "drop") %>%
    group_by(fips_from) %>%
    mutate(weight = if_else(is.na(weight) & n() == 1, 1, weight)) %>%
    ungroup()
  if (anyNA(xw$weight)) {
    stop("Missing weights for source codes that split: ",
         paste(unique(xw$fips_from[is.na(xw$weight)]), collapse = ", "))
  }

  # Drop zero-weight pairs, which would turn missing counties into zeros, and
  # rescale so each source's weights sum to one
  xw <- xw %>%
    filter(weight != 0) %>%
    group_by(fips_from) %>%
    mutate(total = sum(weight), weight = weight / total) %>%
    ungroup()
  off <- unique(xw$fips_from[abs(xw$total - 1) > 0.02])
  if (length(off) > 0) {
    warning("Weights did not sum to 1 and were rescaled for: ",
            paste(utils::head(off, 10), collapse = ", "))
  }

  if (handle_special_cases &&
      any(xw$fips_from %in% sprintf("%05d", seq(9001, 9015, 2)) &
          xw$fips_to %in% sprintf("%05d", seq(9110, 9190, 10)))) {
    warning("Converting Connecticut counties to planning regions. Consider handling this transition separately.")
  }

  unmatched <- setdiff(df[[fips_col]], xw$fips_from)
  if (length(unmatched) > 0) {
    warning(length(unmatched), " codes are not in the crosswalk and were left unchanged: ",
            paste(utils::head(unmatched, 10), collapse = ", "))
  }

  # Merge with crosswalk to get the new FIPS codes. Dotted names keep the
  # crosswalk's columns apart from the user's.
  xw <- xw %>%
    select(.xw_from = fips_from, .xw_to = fips_to, .xw_weight = weight)
  df_harmonized <- df %>%
    left_join(xw, by = setNames(".xw_from", fips_col), relationship = "many-to-many")
  
  # For FIPS codes that didn't change, keep the original
  df_harmonized <- df_harmonized %>%
    mutate(
      .xw_to = coalesce(.xw_to, .data[[fips_col]]),
      .xw_weight = coalesce(.xw_weight, 1),
      .xw_same = .xw_to == .data[[fips_col]]
    )
  
  # Handle weighted variables and aggregation
  if (!is.null(weight_vars) || !is.null(agg_vars)) {
    # Prepare grouping variables
    group_cols <- c(".xw_to", group_vars)
    
    # Numeric variables are counts: split them by weight so totals are kept
    count_vars <- union(weight_vars, agg_vars[vapply(df[agg_vars], is.numeric, logical(1))])
    first_vars <- setdiff(agg_vars, count_vars)
    df_harmonized <- df_harmonized %>%
      mutate(across(all_of(count_vars), ~ .x * .xw_weight))

    # Aggregate by new FIPS code
    df_harmonized <- df_harmonized %>%
      group_by(across(all_of(group_cols))) %>%
      summarise(
        # Take non-numeric values from the county itself if present, otherwise
        # from the source giving it the largest share
        across(all_of(first_vars), ~ .x[order(!.xw_same, -.xw_weight)][1]),
        across(all_of(count_vars),
               ~ sum_counts(.x, .xw_same, na.rm)),
        .groups = "drop"
      )
  }
  
  # Rename the FIPS column back to original name
  df_harmonized <- df_harmonized %>%
    select(-any_of(c(fips_col, ".xw_weight", ".xw_same"))) %>%
    rename(!!fips_col := .xw_to)

  # Format output FIPS based on user request
  df_harmonized <- df_harmonized %>% 
    mutate(
      across(all_of(fips_col), ~reformat_fips(., output_format = output_format))
    )
  
  return(df_harmonized)
}

# Sum a target county's pieces. Missing if every piece is, or if the county's
# own value is: a sliver from a neighbor should not stand in for it.
sum_counts <- function(x, same, na.rm) {
  x <- as.numeric(x)
  same <- same %in% TRUE
  if (all(is.na(x)) || (any(same) && all(is.na(x[same])))) return(NA_real_)
  sum(x, na.rm = na.rm)
}

# Example usage:
#' @examples
#' # Example with numeric FIPS codes
#' df <- data.frame(
#'   fips = c(9001, 9003, 9005),  # Numeric FIPS without leading zeros
#'   population = c(1000, 2000, 3000),
#'   county_name = c("Fairfield", "Hartford", "Litchfield"),
#'   state = c("CT", "CT", "CT")
#' )
#' 
#' result <- harmonize_fips(
#'   df = df,
#'   fips_col = "fips",
#'   year = 2019,
#'   target_year = 2023,
#'   weight_vars = "population",
#'   agg_vars = c("population", "county_name"),
#'   group_vars = "state",
#'   crosswalk = crosswalk
#' ) 