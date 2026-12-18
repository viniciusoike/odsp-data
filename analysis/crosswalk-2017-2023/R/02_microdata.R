# 02. Microdata points -----------------------------------------------------
# Builds one long table of weighted items per wave: households, persons,
# family income, jobs (1st and 2nd workplace) and trips. Each item carries its
# declared zone (src) and the 2017 and 2023 zones its coordinates fall in.
# Writes output/items.rds (record level, not committed), crs_check.csv and
# numbers_02.csv.

source(here::here("analysis", "crosswalk-2017-2023", "R", "_common.R"))

z17 <- read_zones(2017)
z23 <- read_zones(2023)

cols_microdata <- c(
  "zona",
  "id_dom",
  "fe_dom",
  "co_dom_x",
  "co_dom_y",
  "id_fam",
  "fe_fam",
  "renda_fa",
  "id_pess",
  "fe_pess",
  "zonatra1",
  "co_tr1_x",
  "co_tr1_y",
  "zonatra2",
  "co_tr2_x",
  "co_tr2_y",
  "n_viag",
  "fe_via",
  "zona_o",
  "co_o_x",
  "co_o_y"
)

# Import --------------------------------------------------------------------

read_microdata <- function(year) {
  pattern <- paste0("^(", paste(cols_microdata, collapse = "|"), ")$")
  dat <- haven::read_sav(
    microdata_path(year),
    col_select = tidyselect::matches(pattern, ignore.case = TRUE)
  )
  names(dat) <- tolower(names(dat))
  dat <- haven::zap_labels(dat)

  # 2023 leaves id_dom blank on some rows; it is id_pess without the
  # 3-digit family and person suffix.
  dat$id_pess <- as.character(dat$id_pess)
  dat$id_dom <- as.character(dat$id_dom)
  blank <- is.na(dat$id_dom) | dat$id_dom == ""
  dat$id_dom[blank] <- sprintf(
    "%08.0f",
    as.numeric(dat$id_pess[blank]) %/% 1000
  )
  return(dat)
}

valid_xy <- function(x, y) {
  return(!is.na(x) & !is.na(y) & x > 1e5 & y > 7e6)
}

to_points <- function(x, y, crs = crs_microdata) {
  pts <- sf::st_as_sf(data.frame(x, y), coords = c("x", "y"), crs = crs) |>
    sf::st_transform(crs_utm)
  return(pts)
}

# Items ---------------------------------------------------------------------

build_items <- function(dat, n_zones) {
  dom <- distinct(dat, id_dom, .keep_all = TRUE)
  fam <- distinct(dat, id_dom, id_fam, .keep_all = TRUE)
  per <- distinct(dat, id_pess, .keep_all = TRUE)

  hh_xy <- select(dom, id_dom, x = co_dom_x, y = co_dom_y)

  residents <- bind_rows(
    hh = select(dom, id_dom, src = zona, value = fe_dom),
    pop = select(per, id_dom, src = zona, value = fe_pess),
    income = fam |>
      filter(!is.na(renda_fa), renda_fa >= 0) |>
      mutate(value = renda_fa * fe_fam) |>
      select(id_dom, src = zona, value),
    .id = "var"
  ) |>
    left_join(hh_xy, by = "id_dom")

  job_slot <- function(k) {
    per |>
      select(
        id_dom,
        src = all_of(paste0("zonatra", k)),
        x = all_of(paste0("co_tr", k, "_x")),
        y = all_of(paste0("co_tr", k, "_y")),
        value = fe_pess
      )
  }
  jobs <- bind_rows(job_slot(1), job_slot(2)) |>
    mutate(var = "jobs") |>
    filter(!is.na(src), src >= 1, src <= n_zones)

  trips <- dat |>
    filter(!is.na(n_viag), n_viag > 0, !is.na(fe_via), fe_via > 0) |>
    distinct(id_pess, n_viag, .keep_all = TRUE) |>
    select(id_dom, src = zona_o, value = fe_via, x = co_o_x, y = co_o_y) |>
    mutate(var = "trips") |>
    filter(!is.na(src), src >= 1, src <= n_zones)

  items <- bind_rows(residents, jobs, trips) |>
    select(id_dom, var, src, value, x, y)
  return(items)
}

locate_items <- function(items) {
  xy <- distinct(items, x, y)
  pts <- to_points(xy$x, xy$y)
  xy$z17 <- locate(pts, z17)
  xy$z23 <- locate(pts, z23)
  items <- left_join(items, xy, by = c("x", "y"))
  return(items)
}

# Coordinate reference check ------------------------------------------------
# The microdata do not state their CRS. The candidate whose household points
# land in the declared zone most often is the right one.

check_crs <- function(dat, year, zones) {
  dom <- distinct(dat, id_dom, .keep_all = TRUE) |>
    filter(valid_xy(co_dom_x, co_dom_y))
  crs_candidates <- c(
    "Corrego Alegre / UTM 23S" = 22523,
    "SIRGAS 2000 / UTM 23S" = 31983,
    "SAD69 / UTM 23S" = 29193
  )
  res <- lapply(crs_candidates, \(crs) {
    zone <- locate(to_points(dom$co_dom_x, dom$co_dom_y, crs), zones)
    data.frame(
      share_in_declared = mean(zone == dom$zona, na.rm = TRUE),
      share_outside = mean(is.na(zone))
    )
  })
  res <- bind_rows(res, .id = "crs_name") |>
    mutate(epsg = crs_candidates, year = year, .before = 1)
  return(res)
}

# Run -----------------------------------------------------------------------

items <- list()
crs_check <- list()
dropped <- list()

for (year in c(2017, 2023)) {
  cli::cli_h2("{year}")
  dat <- read_microdata(year)
  zones <- if (year == 2017) z17 else z23

  crs_check[[as.character(year)]] <- check_crs(dat, year, zones)

  it <- build_items(dat, nrow(zones))
  ok <- valid_xy(it$x, it$y)
  dropped[[as.character(year)]] <- it |>
    mutate(ok = ok) |>
    summarise(share_dropped = sum(value[!ok]) / sum(value), .by = var) |>
    mutate(year = year)

  it <- locate_items(it[ok, ]) |> mutate(wave = as.integer(year))
  cli::cli_inform(
    "{nrow(it)} items; {sum(is.na(it$z17))} outside the study area."
  )
  items[[as.character(year)]] <- it
}

items <- bind_rows(items)
crs_check <- bind_rows(crs_check)
dropped <- bind_rows(dropped)
print(crs_check)
print(dropped)

# Consistency with the published tables ------------------------------------
# Items summed by declared zone should reproduce read_od_table() hh and pop.

table_gap <- function(year) {
  tb <- odsp::read_od_table(year)
  by_zone <- items |>
    filter(wave == year, var %in% c("hh", "pop")) |>
    summarise(value = sum(value), .by = c(var, src)) |>
    tidyr::pivot_wider(names_from = var, values_from = value)
  cmp <- left_join(
    by_zone,
    tb,
    by = c(src = "code_zone"),
    suffix = c("", "_tb")
  )
  return(max(abs(c(cmp$hh - cmp$hh_tb, cmp$pop - cmp$pop_tb)), na.rm = TRUE))
}

# Outputs -------------------------------------------------------------------

saveRDS(items, out_path("items.rds"))
write_out(crs_check, "crs_check.csv")
write_out(dropped, "items_dropped.csv")

hh17 <- filter(items, wave == 2017, var == "hh")

save_numbers(
  list(
    hh17_sampled = nrow(hh17),
    hh23_sampled = sum(items$wave == 2023 & items$var == "hh"),
    crs_share_in_declared_2017 = crs_check$share_in_declared[
      crs_check$year == 2017 & crs_check$epsg == crs_microdata
    ],
    crs_share_in_declared_2023 = crs_check$share_in_declared[
      crs_check$year == 2023 & crs_check$epsg == crs_microdata
    ],
    max_gap_vs_table_2017 = table_gap(2017),
    max_gap_vs_table_2023 = table_gap(2023)
  ),
  "02"
)
