# Run from the odsp-data root. Pass --metadata-only to skip the raw files.
source(here::here("analysis", "panel-dictionary-2017-2023", "dictionary.R"))

testthat::test_that("keys, domains and links are valid", {
  testthat::expect_identical(anyDuplicated(variables$variable), 0L)
  testthat::expect_identical(
    anyDuplicated(categories[c("domain", "category")]),
    0L
  )
  referenced <- variables$domain[nzchar(variables$domain)]
  testthat::expect_true(all(referenced %in% categories$domain))
  links <- categories[nzchar(categories$parent_domain), ]
  testthat::expect_true(all(
    paste(links$parent_domain, links$parent) %in%
      paste(categories$domain, categories$category)
  ))
  testthat::expect_equal(prices$wave, c(2017L, 2023L))
  testthat::expect_equal(
    prices$factor,
    prices$target_index / prices$source_index
  )
})

testthat::test_that("age and income thresholds assign boundaries once", {
  age <- get_domain("age_band")
  testthat::expect_equal(nrow(age), 11L)
  testthat::expect_equal(age$lower[-1], head(age$upper, -1) + 1)
  testthat::expect_equal(
    bin_values(c(-1, 0, 3, 4, 14, 15, 59, 60, NA), "age_band", TRUE),
    c(
      NA,
      "age_00_03",
      "age_00_03",
      "age_04_06",
      "age_11_14",
      "age_15_17",
      "age_50_59",
      "age_60_plus",
      NA
    )
  )
  income <- get_domain("income_band")
  testthat::expect_equal(income$lower[-1], head(income$upper, -1))
  testthat::expect_equal(
    bin_values(
      c(-1, 0, 2640, 2640.01, 5280, 10560, 15840, 15840.01, NA),
      "income_band",
      FALSE
    ),
    c(
      NA,
      "income_1",
      "income_1",
      "income_2",
      "income_2",
      "income_3",
      "income_4",
      "income_5",
      NA
    )
  )
})

testthat::test_that("wave-specific mode codes retain their meanings", {
  testthat::expect_equal(
    recode_category(15:18, "mode_detail", 2017),
    c("bicycle", "walk", "other", NA)
  )
  testthat::expect_equal(
    recode_category(15:18, "mode_detail", 2023),
    c("motorcycle", "bicycle", "walk", "other")
  )
  testthat::expect_equal(
    recode_category(c(8, 42, NA), "purpose_detail", 2023),
    rep(NA_character_, 3)
  )
})

if ("--metadata-only" %in% commandArgs(trailingOnly = TRUE)) {
  quit(save = "no")
}

source(here::here("build", "raw_dir.R"))
source_files <- c(
  odsp_raw_dir("metro", "od_2017", "Banco de Dados-OD2017", "OD_2017_v1.sav"),
  odsp_raw_dir("2023", "rev_190225", "Banco2023_divulgacao_190225.sav")
)
income_workbooks <- c(
  odsp_raw_dir("metro", "od_2017", "Tabelas-OD2017", "Tab05_OD2017.xlsx"),
  odsp_raw_dir("2023", "rev_190225", "Tabelas_Site_OD2023_REV_190225.xlsx")
)
input_files <- c(source_files, income_workbooks)
available <- file.exists(input_files)
if (!all(available)) {
  cli::cli_abort("Missing source files {.file {input_files[!available]}}.")
}

get_income_benchmark <- function(path, sheet) {
  tab <- readxl::read_excel(
    path,
    sheet = sheet,
    col_types = "text",
    col_names = FALSE,
    .name_repair = "minimal"
  )
  total_row <- which(toupper(tab[[1]]) == "TOTAL RMSP")
  testthat::expect_length(total_row, 1L)
  return(as.numeric(unlist(tab[total_row, 2:6], use.names = FALSE)))
}

for (i in seq_along(source_files)) {
  wave <- prices$wave[i]
  zone_max <- c(517L, 527L)[i]
  x <- haven::read_sav(
    source_files[i],
    col_select = tidyselect::matches(
      "^(id_pess|id_fam|fe_pess|fe_fam|fe_via|idade|renda_fa|zona|zona_[od]|tipvg|modoprin|motivo(_[od])?|mot_sres)$",
      ignore.case = TRUE
    )
  )
  names(x) <- tolower(names(x))
  person <- unique(x[c("id_pess", "zona", "idade", "renda_fa", "fe_pess")])
  family <- unique(x[c("id_fam", "zona", "renda_fa", "fe_fam")])
  testthat::test_that(
    paste(wave, "repeated records agree within resident and family keys"),
    {
      testthat::expect_true(all(
        !is.na(person$id_pess) & nzchar(person$id_pess)
      ))
      testthat::expect_true(all(!is.na(family$id_fam) & nzchar(family$id_fam)))
      testthat::expect_identical(anyDuplicated(person$id_pess), 0L)
      testthat::expect_identical(anyDuplicated(family$id_fam), 0L)
    }
  )
  trip <- x[
    is.finite(x$fe_via) &
      x$fe_via > 0 &
      x$zona_o %in% seq_len(zone_max) &
      x$zona_d %in% seq_len(zone_max),
  ]

  testthat::test_that(
    paste(wave, "age and income cover the released resident records"),
    {
      testthat::expect_true(all(is.finite(person$fe_pess) & person$fe_pess > 0))
      testthat::expect_true(all(is.finite(family$fe_fam) & family$fe_fam > 0))
      testthat::expect_false(anyNA(bin_values(person$idade, "age_band", TRUE)))
      testthat::expect_false(anyNA(bin_values(
        person$renda_fa * prices$factor[i],
        "income_band",
        FALSE
      )))
      testthat::expect_false(anyNA(bin_values(
        family$renda_fa * prices$factor[i],
        "income_band",
        FALSE
      )))
    }
  )

  testthat::test_that(
    paste(wave, "mode mapping reproduces TIPVG in every internal trip"),
    {
      mode <- recode_category(trip$modoprin, "mode_detail", wave)
      from_main <- parent_category(mode, "mode_detail")
      from_type <- recode_category(trip$tipvg, "mode_group", wave)
      testthat::expect_false(anyNA(from_main))
      testthat::expect_identical(from_main, from_type)
    }
  )

  testthat::test_that(
    paste(wave, "purpose matches the released derived field"),
    {
      expected <- if (wave == 2017L) trip$mot_sres else trip$motivo
      derived <- ifelse(trip$motivo_d == 8, trip$motivo_o, trip$motivo_d)
      testthat::expect_false(anyNA(recode_category(
        derived,
        "purpose_detail",
        wave
      )))
      testthat::expect_equal(as.numeric(derived), as.numeric(expected))
    }
  )
  nominal_breaks <- if (wave == 2017L) {
    c(1908, 3816, 7632, 11448)
  } else {
    c(2640, 5280, 10560, 15840)
  }
  nominal_band <- cut(
    person$renda_fa,
    c(0, nominal_breaks, Inf),
    include.lowest = TRUE
  )
  observed <- as.numeric(tapply(person$fe_pess, nominal_band, sum))
  expected <- get_income_benchmark(
    income_workbooks[i],
    c("Tabela 5", "Tab5")[i]
  )
  testthat::test_that(
    paste(wave, "income counts preserve the published total"),
    {
      testthat::expect_length(observed, length(expected))
      testthat::expect_true(abs(sum(observed) - sum(expected)) < 1e-4)
      if (wave == 2017L) {
        testthat::expect_true(max(abs(observed - expected)) < 1e-4)
      }
    }
  )
  maximum_deviation <- max(abs(observed - expected))
  cli::cli_inform(
    "{wave}: largest nominal-band difference from Table 5 = {round(maximum_deviation, 2)}."
  )
  cli::cli_inform(
    "{wave}: checked {nrow(person)} people, {nrow(family)} families and {nrow(trip)} trips."
  )
}
