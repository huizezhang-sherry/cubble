#' Print methods
#' @inheritParams base::format
#' @inheritParams base::print
#' @importFrom  tibble tbl_sum
#' @rdname cubble-print
#' @export
#' @examples
#' climate_mel # a nested/spatial cubble
#' face_temporal(climate_mel) # a long/temporal cubble
print.cubble_df <- function(x, width = NULL, ...){
  # ref: https://github.com/r-lib/pillar/blob/main/R/tbl-format.R
  writeLines(format(x, width = width, ...))
}

#' @rdname cubble-print
#' @export
tbl_sum.spatial_cubble_df <- function(x){
  key <- key_vars(x)
  key_n <- nrow(key_data(x))
  index <- index(x)

  # header line 1
  line1 <- glue::glue("key: {key} [{key_n}], index: {index}, nested form")
  if ("rowwise_df" %in% class(x)){
    line1 <- glue::glue("{line1}, groups: rowwise")
  } else if ("groups" %in% names(attributes(x))){
    group_var <- head(names(x %@% groups), -1)
    group_n <- nrow(x %@% groups)
    if (all(group_var != key))
      line1 <- glue::glue("{line1}, groups: {group_var} [{group_n}]")
  }
  if (is_sf(x)) line1 <- glue::glue("{line1}, [sf]")


  # header line 2 - print bbox
  if (is_empty(x$ts)){
    line2 <- NULL
  } else{
    x_is_sf <- is_sf(x)
    if (!x_is_sf) {
      coord_vars <- coords(x)
      x <- as_tibble(x) |> sf::st_as_sf(coords = coord_vars)
    }

    line2 <- glue::glue("[", paste0(round(sf::st_bbox(x), 2), collapse = ", "), "]")
    if (x_is_sf) {
      line2 <- glue::glue(line2, ", {sf::st_crs(x, parameters = TRUE)$Name}")
    } else if (!is.null(attr(x, "dimensions"))){
      line2 <- glue::glue(line2, ", {sf::st_crs(attr(x, 'dimensions'))$Name}")
    } else{
      line2 <- glue::glue(line2, ", Missing CRS!")
    }
  }





  # header line 3: temporal variables
  if (is_empty(x$ts)) {
    line3 <- NULL
  } else{
    all <- map(x$ts[[1]], tibble::type_sum)
    line3 <- fit_header_vars(all, "temporal")
  }


  c("cubble" = line1, "spatial" = line2, "temporal" = line3)

}

#' @rdname cubble-print
#' @export
tbl_sum.temporal_cubble_df <- function(x){

  key <- key_vars(x)[1]
  key_n <- nrow(spatial(x))
  index <- index(x)

  # header line 1
  line1 <- glue::glue("key: {key} [{key_n}], index: {index}, long form")
  if ("rowwise_df" %in% class(x)){
    line1 <- glue::glue("{line1}, groups: rowwise")
  } else if ("groups" %in% names(attributes(x))){
    group_var <- head(names(x %@% groups), -1)
    group_n <- nrow(x %@% groups)
    if (!key %in% group_var) {
      group_var <- paste0(group_var, collapse = ", ")
      line1 <- glue::glue("{line1}, groups: {group_var} [{group_n}]")
    }
  }
  if (is_tsibble(x)) line1 <- glue::glue("{line1}, [tsibble]")

  # line 2: FROM -- TO [BY] HAS_GAP
  if (!is_tsibble(x)) {
    xx <- x # a wired issue raised in issue 21
    x_tsibble <- as_tsibble(as_tibble(x), key = key_vars(x), index = index(xx))
  } else{
    x_tsibble <- x
  }
  from_to <- range(as_tibble(x)[[cubble::index(x)]])
  by <- tsibble::interval(x_tsibble)
  gaps <- tsibble::scan_gaps(x_tsibble)
  if (nrow(gaps) == 0) gap_msg <- "no gaps" else gap_msg <- "has gaps!"
  line2 <- glue::glue(
    paste0(from_to, collapse = " -- "), " [", {format(by)}, "], ", {gap_msg})


  # line 3: spatial variables
  all <- map(spatial(x), tibble::type_sum)
  spatial_vars <- all[names(all) != key]
  line3 <- fit_header_vars(spatial_vars, "spatial")

  c("cubble" = line1, "temporal" = line2, "spatial" = line3)

}


#' Predicate functions on the object class
#' @param data an object to test for the class
#' @return a logical value of TRUE/FALSE
#' @rdname check-class
#' @export
#' @examples
#' is_cubble(stations)
#' is_cubble(meteo)
#' is_cubble(climate_flat)
#' is_cubble(climate_mel)
#' is_cubble(climate_aus)
#' is_cubble_spatial(climate_aus)
#' is_cubble_temporal(climate_aus)
is_cubble <- function(data) inherits(data, "cubble_df")

#' @rdname check-class
#' @export
is_cubble_spatial <- function(data) inherits(data, "spatial_cubble_df")

#' @rdname check-class
#' @export
is_cubble_temporal <- function(data) inherits(data, "temporal_cubble_df")

#' @rdname check-class
#' @export
is_sf <- function(data) inherits(data, "sf")

#' @rdname check-class
#' @export
is_tsibble <- function(data) inherits(data, "tbl_ts")




# Collapse "name [type]" pairs into one header line that fits the console
# width, so pillar does not wrap it onto a second line. Variables that do not
# fit are summarised as "... and N more".
fit_header_vars <- function(vars, label, width = getOption("width")) {
  items <- as.character(glue::glue("{names(vars)} [{vars}]"))
  n <- length(items)
  if (n == 0) return(NULL)
  # pillar prints the header as "# <label>: <value>", padding labels to align
  avail <- width - nchar("# ") - nchar("temporal: ") - 1
  full <- paste0(items, collapse = ", ")
  if (cli::ansi_nchar(full, type = "width") <= avail) return(full)

  for (k in rev(seq_len(n - 1))) {
    more <- paste0(cli::symbol$ellipsis, " and ", n - k, " more")
    out <- paste0(c(items[seq_len(k)], more), collapse = ", ")
    if (cli::ansi_nchar(out, type = "width") <= avail) return(out)
  }
  paste0(cli::symbol$ellipsis, " ", n, " variables")
}
