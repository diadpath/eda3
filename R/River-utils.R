

#' Translate country ("France", "Spain", "Portugal", "all") into country codes (internal)
#' @return character vector of country codes, or character(0) for "all"
#' @noRd
.eda_country <- function(country) {
  if (length(country) == 0L || any(country == "all")) {
    return(character(0L))
  }
  level_key <- c("France" = "FR",
                 "Spain" = "SP",
                 "Portugal" = "PT",
                 "Germany" ="DE")
  unsupported <- setdiff(country, names(level_key))
  if (length(unsupported)) {
    stop(paste(unsupported, collapse = ", "), " not supported yet", call. = FALSE)
  }
  unname(level_key[country])
}


#' Translates the columns from different river_networks to the EDA format (internal)
#' @param con The DBI connection
#' @param selected_eda_columns A vector of selected columns to build the river datasets
#' @param river_network The river network
#' @return a select statement that will translate names to the new format
#' @importFrom purrr map_chr
#' @noRd
.build_select_mapping <- function(
    con,
    selected_eda_columns,
    river_network
) {
  # eda3 river_network
  # river

  if (!river_network %in% eda3::column_mapping$dataset)
    stop(sprintf("river_network %s not in column mapping, current available river_networks %s",
                 river_network,
                 unique(eda3::column_mapping$dataset)))

  # Restrict to requested columns and river_network
  mapping_subset <- eda3::column_mapping[eda3::column_mapping$dataset == river_network &
                                           eda3::column_mapping$eda_name %in% selected_eda_columns,]
  # fix error when using data
  mapping_subset <- mapping_subset[!is.na(mapping_subset$dataset), ]

  # check if some are missing
  unmatched <-  selected_eda_columns[!selected_eda_columns %in% mapping_subset$eda_name]
  if (length(unmatched) >0 )
    warning(sprintf("columns %s from selected_eda_column are not common names
                    used in the package you should see ? column_mapping",
              paste(unmatched, collapse = ", ")))
  # Build the select part of the query with aliases
  select_query <- purrr::map_chr(
    seq_len(nrow(mapping_subset)),
    \(i) glue::glue_sql(
      "{`mapping_subset$source_column[i]`} AS {`mapping_subset$eda_name[i]`}",
      .con = con
    )
  )
  select_query <- glue::glue_sql_collapse(select_query, sep = ", \n")
  select_query <- glue::glue_sql("SELECT {select_query}", .con = con)
  return(select_query)
}

#' Finds next segments (active segment) when coming from the upper levels
#' function for two vectors of the same length  which returns the index of active segments in the dataset
#' argument keep the index removing all segments with problems (sea, frontier or NA)
#' @param rios The river dataset because it's more fun to name it in Spanish
#' @param mtchup A logical index indicating which segments are referenced from upstream
#' @param keep A logical indicating which segments to keep, must be of the same length as matchup
#' @param checksegment An idsegment to be checked when running the algorithm
#' @return A vector with active idx
#' @export
fn_idx_active <- function(rios, mtchup, keep, checksegment) {
  # segments upstream from checksegment
  # first filter downstream segments
  downstream_segments <- rios$nextdownidsegment[mtchup][keep]
  uk_downstream_segments <- unique(downstream_segments)
  upstream_segments_all <-
    rios$idsegment[rios$nextdownidsegment %in% uk_downstream_segments] # 72
  downstream_segments_all <-
    rios$nextdownidsegment[rios$nextdownidsegment %in% uk_downstream_segments]
  count_all <-
    data.frame(
      "Ntot" = as.numeric(
        tapply(upstream_segments_all, downstream_segments_all, length)
      ),
      "nextdownidsegment" = names(
        tapply(upstream_segments_all, downstream_segments_all, length)
      )
    )
  count_current <-
    data.frame(
      "Ncurrent" = as.numeric(tapply(
        rios$idsegment[mtchup][keep], downstream_segments, length
      )),
      "nextdownidsegment" = names(tapply(
        rios$idsegment[mtchup][keep], downstream_segments, length
      ))
    )
  count <- merge(count_all, count_current)
  if (!is.null(checksegment)) {
    if (checksegment %in% count$nextdownidsegment) {
      cat(paste(count[count$nextdownidsegment == checksegment, ], collapse = "||", "\n"))
    }
  }
  # we only keep the segments that are actually run
  if (nrow(count) > 0) {
    downstream_segments_active <-
      count$nextdownidsegment[count$Ntot == count$Ncurrent]
  } else {
    return(rep(FALSE, nrow(rios)))
  }
  activeidx <-
    rios$nextdownidsegment %in% downstream_segments_active
  return(activeidx)
}


#' Calculates the strahler rang from a vector of values
#'
#' @param x A vector of values coming from the upstream branches
#' @examples
#'  sumstrahler(c(1,1)) #2
#'  sumstrahler(c(1,3)) #3
#'  sumstrahler(1) #1
#' @returns The Strahler rank
#' @export
sumstrahler <- function(x) {
  maxstrahler <- max(x, na.rm = TRUE)
  # if there are two number at the max rank strahler change order
  strahler <- maxstrahler
  if (sum(x == maxstrahler) > 1) {
    strahler <- maxstrahler + 1
  }
  return(strahler)
}
