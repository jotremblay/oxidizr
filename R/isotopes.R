#' Isotope Tracer Functions
#'
#' @name isotopes
#' @description Functions for 13C stable isotope tracer analysis
NULL

#' Calculate Reference Enrichment (Rref)
#'
#' Calculate baseline 13C enrichment from control/placebo condition.
#' This represents the natural 13C abundance in expired CO2.
#'
#' @param isotopes An IsotopeData object
#' @param control_protocol Name of the control/placebo protocol
#' @param by_time Logical, calculate Rref at each time point (default: TRUE)
#' @param by_subject Logical, calculate one Rref for each subject from their
#'   own control trial (default: FALSE). Use it in crossover studies: it
#'   removes the between-subject spread of the background enrichment from the
#'   error of each subject. With FALSE, every subject gets the control-group
#'   mean.
#'
#' @return A tibble with Rref values: `rref`, `rref_sd` (SD over the control
#'   observations of each group) and `n` (number of non-missing values), with the time column and, if
#'   `by_subject`, the ID column.
#' @export
calc_rref <- function(isotopes, control_protocol, by_time = TRUE, by_subject = FALSE) {

  if (!S7_inherits(isotopes, IsotopeData)) {
    cli::cli_abort("isotopes must be an IsotopeData object")
  }

  rexp_df <- isotopes@rexp
  protocol_col <- isotopes@protocol_col
  time_col <- isotopes@time_col
  rexp_col <- isotopes@rexp_col

  if (is.null(protocol_col)) {
    cli::cli_abort("Protocol column must be specified in IsotopeData")
  }

  # Filter to control condition
  control_data <- rexp_df |>
    dplyr::filter(.data[[protocol_col]] == control_protocol)

  if (nrow(control_data) == 0) {
    cli::cli_abort("No data found for control protocol '{control_protocol}'")
  }

  # Calculate Rref for each group (subject and/or time, or all)
  groups <- c(if (by_subject) isotopes@id_col, if (by_time) time_col)
  rref <- control_data |>
    dplyr::summarise(
      rref = mean(.data[[rexp_col]], na.rm = TRUE),
      rref_sd = sd(.data[[rexp_col]], na.rm = TRUE),
      n = sum(!is.na(.data[[rexp_col]])),
      .by = dplyr::all_of(groups)
    )

  tibble::as_tibble(rref)
}

#' Calculate Exogenous CHO Oxidation
#'
#' Calculate the rate of exogenous (ingested) carbohydrate oxidation
#' using 13C isotope enrichment data.
#'
#' @param calo A CalorimetryData object
#' @param isotopes An IsotopeData object
#' @param rref Reference enrichment (from calc_rref or data frame with rref column)
#' @param co2_cho_ratio L CO2 produced per g glucose oxidized (default:
#'   `stoich_coefficients$co2_cho_ratio`, 0.7465 L/g)
#' @param co2_recovery Fraction of the CO2 produced in the tissues that is
#'   recovered in expired gas (default: 1). Burelle et al. (1999) use 1 during
#'   exercise and 0.8 at rest, where the bicarbonate pool retains about 20
#'   percent of the 13CO2 produced.
#'
#' @return A tibble with exogenous CHO oxidation rates (g/min)
#' @export
#'
#' @details
#' The calculation uses the formula:
#' CHOexo = VCO2 * ((Rexp - Rref) / (Rexo - Rref)) / k
#'
#' Where:
#' - Rexp = 13C enrichment of expired CO2
#' - Rref = background 13C enrichment of expired CO2, from the control trial
#' - Rexo = 13C enrichment of the ingested substrate
#' - k = L CO2 per g glucose oxidized, from the glucose reaction
#'   C6H12O6 + 6 O2 -> 6 CO2 + 6 H2O: 6 x 22.414 / 180.16 = 0.7465
#'
#' This is the Mosora equation, from a 13C mass balance on expired CO2
#' (Telmosse, 2022, pp. 66-68). Telmosse uses k = 0.747 (6 x 22.4 / 180).
#' Taking Rref from an exercise trial without exogenous glucose limits the
#' overestimation caused by the rise of background enrichment during exercise
#' (Telmosse, 2022, pp. 70-71). See `vignette("stoichiometry")`.
#'
#' Péronnet et al. (1990, Eq. 7) show that this equation is valid only when
#' the background composition does not change between the reference and the
#' experimental condition. With an exercise control trial as the reference
#' and glucose of low enrichment, the equation still overestimated exogenous
#' glucose oxidation by 10 to 20 percent. Two remedies exist: a substrate of
#' high enrichment (Péronnet et al., 1993), or two trials with different
#' enrichments ([calc_exogenous_cho_dual()]). VCO2 is the measured value, not
#' corrected for protein oxidation (Couture et al., 2002). The labelled CO2
#' needs 30 to 40 min of exercise to equilibrate with the bicarbonate pool,
#' so Péronnet and co-authors compute the rates only after that delay. See
#' `vignette("peronnet-methods")`.
#'
#' @references
#'   Burelle, Y., Péronnet, F., Charpentier, S., Lavoie, C., Hillaire-Marcel,
#'   C., & Massicotte, D. (1999). Oxidation of an oral \[13C\]glucose load at
#'   rest and prolonged exercise in trained and sedentary subjects. *Journal
#'   of Applied Physiology*, *86*(1), 52-60. \doi{10.1152/jappl.1999.86.1.52}
#'
#'   Couture, S., Massicotte, D., Lavoie, C., Hillaire-Marcel, C., &
#'   Péronnet, F. (2002). Oral \[13C\]glucose and endogenous energy substrate
#'   oxidation during prolonged treadmill running. *Journal of Applied
#'   Physiology*, *92*(3), 1255-1260.
#'   \doi{10.1152/japplphysiol.00437.2001}
#'
#'   Péronnet, F., Massicotte, D., Brisson, G., & Hillaire-Marcel, C. (1990).
#'   Use of 13C substrates for metabolic studies in exercise: methodological
#'   considerations. *Journal of Applied Physiology*, *69*(3), 1047-1052.
#'   \doi{10.1152/jappl.1990.69.3.1047}
#'
#'   Péronnet, F., Adopo, E., Massicotte, D., Brisson, G., &
#'   Hillaire-Marcel, C. (1993). Comparison of two methods for computing
#'   exogenous substrate oxidation using 13C-labeling. *Medicine and Science
#'   in Sports and Exercise*, *25*(2), 297-302.
calc_exogenous_cho <- function(calo,
                               isotopes,
                               rref,
                               co2_cho_ratio = stoich_coefficients$co2_cho_ratio,
                               co2_recovery = 1) {

  if (!S7_inherits(calo, CalorimetryData)) {
    cli::cli_abort("calo must be a CalorimetryData object")
  }
  if (!S7_inherits(isotopes, IsotopeData)) {
    cli::cli_abort("isotopes must be an IsotopeData object")
  }

  # Extract data
  calo_df <- calo@data
  rexp_df <- isotopes@rexp
  rexo_df <- isotopes@rexo

  id_col <- calo@id_col
  time_col <- calo@time_col
  vco2_col <- calo@vco2_col
  vo2_unit <- calo@vo2_unit
  protocol_col <- calo@protocol_col

  iso_id_col <- isotopes@id_col
  iso_time_col <- isotopes@time_col
  iso_protocol_col <- isotopes@protocol_col
  rexp_col <- isotopes@rexp_col
  rexo_col <- isotopes@rexo_col

  # Unit conversion
  unit_factor <- if (vo2_unit == "mL/min") 1 / 1000 else 1

  # Start with calorimetry data
  result <- calo_df |>
    dplyr::mutate(vco2_lmin = .data[[vco2_col]] * unit_factor)

  # Join Rexp on ID and time, plus protocol when both tables have it
  keys <- iso_keys(calo, isotopes, rexp_df)
  result <- result |>
    dplyr::left_join(
      rexp_df |> dplyr::select(dplyr::all_of(c(keys, rexp_col))),
      by = keys,
      relationship = "many-to-one"
    )

  # Join Rexo (by protocol)
  if (!is.null(protocol_col) && !is.null(iso_protocol_col)) {
    result <- result |>
      dplyr::left_join(
        rexo_df |> dplyr::select(dplyr::all_of(c(iso_protocol_col, rexo_col))),
        by = stats::setNames(iso_protocol_col, protocol_col)
      )
  } else if (is.null(protocol_col) && nrow(rexo_df) == 1) {
    # No protocol column: one enrichment applies to all rows
    result[[rexo_col]] <- rexo_df[[rexo_col]]
  }

  # Join or assign Rref
  result <- join_rref(result, rref, iso_id_col, iso_time_col, id_col, time_col,
                      iso_protocol_col, protocol_col)

  # Calculate exogenous CHO oxidation
  result <- result |>
    dplyr::mutate(
      cho_exo = .data$vco2_lmin *
        ((.data[[rexp_col]] - .data$rref) / (.data[[rexo_col]] - .data$rref)) /
        (co2_cho_ratio * co2_recovery)
    ) |>
    dplyr::select(dplyr::all_of(c(id_col, time_col, protocol_col)),
                  cho_exo, rexp = dplyr::all_of(rexp_col), rexo = dplyr::all_of(rexo_col), rref)

  tibble::as_tibble(result)
}

#' Calculate Fraction Exogenous (Fexo)
#'
#' Calculate the fraction of plasma glucose derived from exogenous sources.
#'
#' @param isotopes An IsotopeData object (must include rpla)
#' @param rref Reference enrichment value or data frame
#'
#' @return A tibble with Fexo values (%)
#' @export
#'
#' @details
#' Fexo = ((Rpla - Rref) / (Rexo - Rref)) * 100
#'
#' Where Rpla is the 13C enrichment of plasma glucose.
#'
#' Péronnet et al. (1998, Eq. 4) and Burelle et al. (1999, Eq. 4) take, as
#' the reference of this equation, the composition of plasma glucose at rest
#' before ingestion, not the background of expired CO2. The two values did
#' not differ significantly in their subjects. To follow the papers, give
#' the plasma glucose baseline as `rref`.
calc_fexo <- function(isotopes, rref) {

  if (!S7_inherits(isotopes, IsotopeData)) {
    cli::cli_abort("isotopes must be an IsotopeData object")
  }

  if (is.null(isotopes@rpla)) {
    cli::cli_abort("Plasma glucose enrichment (rpla) required for Fexo calculation")
  }

  rpla_df <- isotopes@rpla
  rexo_df <- isotopes@rexo

  time_col <- isotopes@time_col
  protocol_col <- isotopes@protocol_col
  rpla_col <- isotopes@rpla_col
  rexo_col <- isotopes@rexo_col

  result <- rpla_df

  # Join Rexo
  if (!is.null(protocol_col)) {
    result <- result |>
      dplyr::left_join(
        rexo_df |> dplyr::select(dplyr::all_of(c(protocol_col, rexo_col))),
        by = protocol_col
      )
  } else if (nrow(rexo_df) == 1) {
    # No protocol column: one enrichment applies to all rows
    result[[rexo_col]] <- rexo_df[[rexo_col]]
  }

  # Add Rref
  result <- join_rref(result, rref, isotopes@id_col, time_col,
                      iso_protocol_col = protocol_col)

  # Calculate Fexo
  result <- result |>
    dplyr::mutate(
      fexo = ((.data[[rpla_col]] - .data$rref) / (.data[[rexo_col]] - .data$rref)) * 100
    )

  tibble::as_tibble(result)
}

#' Calculate Plasma CHO Oxidation
#'
#' Calculate plasma-derived carbohydrate oxidation using Rpla enrichment.
#'
#' @param calo A CalorimetryData object
#' @param isotopes An IsotopeData object (must include rpla)
#' @param rref Reference enrichment
#' @param co2_cho_ratio L CO2 produced per g glucose oxidized (default:
#'   `stoich_coefficients$co2_cho_ratio`, 0.7465 L/g)
#' @param co2_recovery Fraction of the CO2 produced in the tissues that is
#'   recovered in expired gas (default: 1; see [calc_exogenous_cho()]).
#'
#' @return A tibble with plasma CHO oxidation rates
#' @export
#'
#' @details
#' CHOpla = VCO2 * ((Rexp - Rref) / (Rpla - Rref)) / k
#'
#' This represents total CHO oxidation from plasma glucose pool.
#' k is the L CO2 produced per g glucose (see [calc_exogenous_cho()]).
#'
#' This is Eq. 5 of Péronnet et al. (1998). Rref is the background
#' composition of expired CO2, in the numerator and in the denominator; it is
#' not the baseline composition of plasma glucose. The equation assumes that
#' oxidation is the main fate of plasma glucose during exercise and that
#' little circulating 13C-glucose is recycled.
#'
#' @references
#'   Péronnet, F., Rhéaume, N., Lavoie, C., Hillaire-Marcel, C., &
#'   Massicotte, D. (1998). Oral \[13C\]glucose oxidation during prolonged
#'   exercise after high- and low-carbohydrate diets. *Journal of Applied
#'   Physiology*, *85*(2), 723-730. \doi{10.1152/jappl.1998.85.2.723}
calc_plasma_cho <- function(calo,
                            isotopes,
                            rref,
                            co2_cho_ratio = stoich_coefficients$co2_cho_ratio,
                            co2_recovery = 1) {

  if (!S7_inherits(calo, CalorimetryData)) {
    cli::cli_abort("calo must be a CalorimetryData object")
  }
  if (!S7_inherits(isotopes, IsotopeData)) {
    cli::cli_abort("isotopes must be an IsotopeData object")
  }
  if (is.null(isotopes@rpla)) {
    cli::cli_abort("Plasma enrichment (rpla) required for CHOpla calculation")
  }

  calo_df <- calo@data
  rexp_df <- isotopes@rexp
  rpla_df <- isotopes@rpla

  id_col <- calo@id_col
  time_col <- calo@time_col
  vco2_col <- calo@vco2_col
  vo2_unit <- calo@vo2_unit
  protocol_col <- calo@protocol_col

  iso_id_col <- isotopes@id_col
  iso_time_col <- isotopes@time_col
  iso_protocol_col <- isotopes@protocol_col
  rexp_col <- isotopes@rexp_col
  rpla_col <- isotopes@rpla_col

  unit_factor <- if (vo2_unit == "mL/min") 1 / 1000 else 1

  result <- calo_df |>
    dplyr::mutate(vco2_lmin = .data[[vco2_col]] * unit_factor)

  # Join Rexp on ID and time, plus protocol when both tables have it
  keys <- iso_keys(calo, isotopes, rexp_df)
  result <- result |>
    dplyr::left_join(
      rexp_df |> dplyr::select(dplyr::all_of(c(keys, rexp_col))),
      by = keys,
      relationship = "many-to-one"
    )

  # Join Rpla on ID and time, plus protocol when both tables have it
  keys <- iso_keys(calo, isotopes, rpla_df)
  result <- result |>
    dplyr::left_join(
      rpla_df |> dplyr::select(dplyr::all_of(c(keys, rpla_col))),
      by = keys,
      relationship = "many-to-one"
    )

  # Add Rref
  result <- join_rref(result, rref, iso_id_col, iso_time_col, id_col, time_col,
                      iso_protocol_col, protocol_col)

  # Calculate CHOpla
  result <- result |>
    dplyr::mutate(
      cho_pla = .data$vco2_lmin *
        ((.data[[rexp_col]] - .data$rref) / (.data[[rpla_col]] - .data$rref)) /
        (co2_cho_ratio * co2_recovery)
    ) |>
    dplyr::select(dplyr::all_of(c(id_col, time_col, protocol_col)), cho_pla)

  tibble::as_tibble(result)
}

# Add an rref column to `data`. `rref` is a number, or a data frame with an
# `rref` column and, as join keys, the isotope ID, time and/or protocol columns
# (from calc_rref(), or a measured reference such as IsotopeData@rref). A data
# frame with no key gives its first value to all rows.
join_rref <- function(data, rref, iso_id_col, iso_time_col,
                      id_col = iso_id_col, time_col = iso_time_col,
                      iso_protocol_col = NULL, protocol_col = iso_protocol_col) {
  if (is.numeric(rref)) {
    return(dplyr::mutate(data, rref = rref))
  }
  if (!is.data.frame(rref) || !"rref" %in% names(rref)) {
    cli::cli_abort("rref must be a number or a data frame with an {.field rref} column.")
  }
  iso_cols <- c(iso_id_col, iso_time_col)
  data_cols <- c(id_col, time_col)
  if (!is.null(iso_protocol_col) && !is.null(protocol_col) && protocol_col %in% names(data)) {
    iso_cols <- c(iso_cols, iso_protocol_col)
    data_cols <- c(data_cols, protocol_col)
  }
  keys <- intersect(iso_cols, names(rref))
  if (length(keys) == 0) {
    return(dplyr::mutate(data, rref = rref$rref[1]))
  }
  data_keys <- data_cols[match(keys, iso_cols)]
  dplyr::left_join(data, rref[c(keys, "rref")],
                   by = stats::setNames(keys, data_keys),
                   relationship = "many-to-one")
}

# Join keys from calorimetry to isotope data (calo name = isotope name): ID
# and time, plus protocol when both the calorimetry and `iso_df` have one.
iso_keys <- function(calo, isotopes, iso_df) {
  keys <- stats::setNames(c(isotopes@id_col, isotopes@time_col), c(calo@id_col, calo@time_col))
  if (!is.null(calo@protocol_col) && !is.null(isotopes@protocol_col) &&
      isotopes@protocol_col %in% names(iso_df)) {
    keys <- c(keys, stats::setNames(isotopes@protocol_col, calo@protocol_col))
  }
  keys
}

#' Exogenous Substrate Oxidation from Two Enrichments
#'
#' Compute the oxidation of an exogenous substrate from two trials that are
#' identical except for the 13C enrichment of the ingested substrate
#' (Péronnet et al., 1990, Eq. 11 and 13). The background composition of
#' expired CO2 cancels out, so the result does not depend on a reference
#' value and is not biased by the shift of the background during exercise.
#'
#' @param vco2 CO2 production: a rate (L/min) or a volume over a period (L).
#' @param rexp_1,rexp_2 13C/C of expired CO2 in trials 1 and 2 (atom percent,
#'   or delta 13C per mil PDB).
#' @param rexo_1,rexo_2 13C/C of the substrate ingested in trials 1 and 2,
#'   in the same unit.
#' @param co2_cho_ratio L CO2 produced per g of substrate oxidized (default:
#'   `stoich_coefficients$co2_cho_ratio`, 0.7465 L/g for glucose; Péronnet
#'   and co-authors use 0.7426 L/g).
#'
#' @return A tibble with `cho_exo` (g/min or g, as `vco2`) and `rendo`, the
#'   13C/C of the CO2 that comes from endogenous substrates (Eq. 13).
#' @export
#'
#' @details
#' cho_exo = VCO2 * ((Rexp1 - Rexp2) / (Rexo1 - Rexo2)) / k
#'
#' Rendo = (VCO2 * Rexp1 - cho_exo * k * Rexo1) / (VCO2 - cho_exo * k)
#'
#' The method assumes that the two trials have the same VCO2, the same mix of
#' endogenous substrates and the same exogenous oxidation; give the mean VCO2
#' of the two trials. The error of the result increases when the two
#' enrichments are close. In four subjects, Péronnet et al. (1990, Table 2)
#' found 39 g of glucose oxidized with this method, against 44 to 48 g with
#' the single-trial equation and an exercise control trial as the reference.
#'
#' @references
#'   Péronnet, F., Massicotte, D., Brisson, G., & Hillaire-Marcel, C. (1990).
#'   Use of 13C substrates for metabolic studies in exercise: methodological
#'   considerations. *Journal of Applied Physiology*, *69*(3), 1047-1052.
#'   \doi{10.1152/jappl.1990.69.3.1047}
#'
#' @seealso [calc_exogenous_cho()], `vignette("peronnet-methods")`
#' @examples
#' # Worked example of Péronnet et al. (1990, p. 1049): 27.96 g, Rendo 1.09860
#' calc_exogenous_cho_dual(
#'   vco2 = 148.9,
#'   rexp_1 = 1.09818, rexp_2 = 1.10086,
#'   rexo_1 = 1.09561, rexo_2 = 1.11482,
#'   co2_cho_ratio = 0.743
#' )
calc_exogenous_cho_dual <- function(vco2, rexp_1, rexp_2, rexo_1, rexo_2,
                                    co2_cho_ratio = stoich_coefficients$co2_cho_ratio) {
  args <- list(vco2 = vco2, rexp_1 = rexp_1, rexp_2 = rexp_2, rexo_1 = rexo_1, rexo_2 = rexo_2)
  for (nm in names(args)) {
    if (!is.numeric(args[[nm]])) cli::cli_abort("{.arg {nm}} must be numeric.")
  }
  if (any(rexo_1 == rexo_2, na.rm = TRUE)) {
    cli::cli_abort("{.arg rexo_1} and {.arg rexo_2} must differ: the method needs two enrichments.")
  }
  cho_exo <- vco2 * ((rexp_1 - rexp_2) / (rexo_1 - rexo_2)) / co2_cho_ratio
  rendo <- (vco2 * rexp_1 - cho_exo * co2_cho_ratio * rexo_1) / (vco2 - cho_exo * co2_cho_ratio)
  tibble::tibble(cho_exo = cho_exo, rendo = rendo)
}

#' Convert Between Delta 13C and Atom Percent
#'
#' Convert the 13C isotopic composition between delta 13C (per mil, relative
#' to the PDB standard) and 13C/C (atom percent, 13C atoms per 100 C atoms).
#'
#' @param delta Delta 13C (per mil PDB).
#' @param atom_percent 13C/C in atom percent.
#' @param r_standard 13C/12C of the standard (default: 0.0112372, PDB; Craig,
#'   1957), the value used by Péronnet and co-authors.
#'
#' @return A numeric vector.
#' @export
#'
#' @details
#' R = r_standard * (1 + delta / 1000) is the 13C/12C ratio, and
#' atom percent = 100 * R / (1 + R). These equations reproduce the pairs
#' printed by Péronnet et al. (1993): +291.9 per mil is 1.43096 percent and
#' -21.05 per mil is 1.08810 percent.
#'
#' The mass balance of [calc_exogenous_cho()] is exact with 13C/C. Delta
#' values are an approximation, because delta is proportional to 13C/12C.
#' The relative error of the computed oxidation is about 0.0011 percent per
#' per mil of the difference between the substrate and the expired CO2:
#' less than 0.1 percent for a substrate at +50 per mil and 0.4 to 0.5 percent
#' at +400 per mil.
#'
#' @references
#'   Craig, H. (1957). Isotopic standards for carbon and oxygen and correction
#'   factors for mass-spectrometric analysis of carbon dioxide. *Geochimica et
#'   Cosmochimica Acta*, *12*(1-2), 133-149.
#'
#'   Péronnet, F., Adopo, E., Massicotte, D., Brisson, G., &
#'   Hillaire-Marcel, C. (1993). Comparison of two methods for computing
#'   exogenous substrate oxidation using 13C-labeling. *Medicine and Science
#'   in Sports and Exercise*, *25*(2), 297-302.
#'
#' @examples
#' delta_to_atom_percent(c(-21.05, 291.9))
#' atom_percent_to_delta(1.43096)
delta_to_atom_percent <- function(delta, r_standard = 0.0112372) {
  r <- r_standard * (1 + delta / 1000)
  100 * r / (1 + r)
}

#' @rdname delta_to_atom_percent
#' @export
atom_percent_to_delta <- function(atom_percent, r_standard = 0.0112372) {
  f <- atom_percent / 100
  ((f / (1 - f)) / r_standard - 1) * 1000
}
