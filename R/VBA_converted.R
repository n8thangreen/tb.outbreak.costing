#' Adjusted hourly staff salary including employer on-costs
#'
#' Calculates the effective hourly staff cost by adding employer pension,
#' National Insurance, and levy on-costs above the annual NI threshold
#' (`NI_min`), divided by actual annual working hours (`d_actual_hrs`).
#'
#' @param c_jobtitle_hr Base hourly salary (GBP/hour).
#' @param c_jobtitle_yr Base annual salary (GBP/year).
#'
#' @return Numeric adjusted hourly salary (GBP/hour).
#' @export
ADJUSTED_SALARY <- function(c_jobtitle_hr, c_jobtitle_yr) {
  excess_salary <- pmax(0, c_jobtitle_yr - NI_min) / d_actual_hrs * p_pensionNI
  c_jobtitle_hr + excess_salary
}


#' Invite-to-clinic screening pathway cost (Birmingham)
#'
#' Computes the expected incident cost when initial screening is conducted via
#' clinic invitation, including Stage 1–2 Risk Assessment (`c_RA_BIRM`),
#' clinic screening (`CINVITE_SCREEN`), LTBI follow-up (`CFUP`), Outcome Review
#' Meeting, and optional Stage 6 Extended Screening (2nd review meeting under
#' Option A total-split accounting, since clinic invite costs are linear in
#' contact counts).
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#' @param n_latent Number of contacts testing LTBI positive.
#' @param p_onsite_ra Marginal probability of an on-site risk assessment.
#' @param p_second_visit_given_phone Conditional probability of an on-site risk
#'   assessment following a phone assessment (must be `<= p_onsite_ra`).
#' @param p_extended_screen Probability that an Outcome Review Meeting triggers
#'   an Extended Screening round via clinic invite.
#'
#' @return Numeric cost (GBP).
#' @export
PATH_INVITE_BIRM <- function(
  n_id,
  n_screen,
  n_latent,
  p_onsite_ra = get_param("p_onsite_ra"),
  p_second_visit_given_phone = get_param("p_second_visit_given_phone"),
  p_extended_screen = get_param("p_extended_screen")
) {
  RA <- c_RA_BIRM(
    p_onsite_ra = p_onsite_ra,
    p_second_visit_given_phone = p_second_visit_given_phone
  )
  screen <- CINVITE_SCREEN(n_id, n_screen) +
    CFUP(n_latent) +
    (1 + p_extended_screen) * c_meeting_review_BIRM

  RA + screen
}


#' Clinic-invite screening component cost
#'
#' Computes appointment, IGRA blood test, and Band 3 administration costs for
#' clinic-invited contact screening.
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#'
#' @return Numeric cost (GBP).
#' @export
CINVITE_SCREEN <- function(n_id, n_screen) {
  T_ADMIN <- t_admin_appt * n_id + t_admin_post * n_screen
  c_nurse_3_hr_adj <- ADJUSTED_SALARY(
    c_nurse_3_outside_hr,
    c_nurse_3_outside_yr
  )

  n_screen * (c_apptnurse + c_blood) + (T_ADMIN * c_nurse_3_hr_adj)
}


#' Treatment cost for LTBI-positive contacts
#'
#' Computes the total treatment cost across LTBI-positive contacts using `c_Tx`.
#'
#' @param n_latent Number of contacts testing LTBI positive.
#'
#' @return Numeric cost (GBP).
#' @export
CALLTX <- function(n_latent) {
  c_Tx * n_latent
}


# Internal helper selecting nurse vs. external phlebotomy on-site screening
site_screen_component <- function(n_id, n_screen, phleb_thresh = 25) {
  if (n_screen > phleb_thresh) {
    CSITE_SCREEN_PHLEB(n_id, n_screen)
  } else if (n_screen <= phleb_thresh) {
    CSITE_SCREEN_NURSE(n_id, n_screen)
  } else {
    stop("error in PATH_SITE_BIRM() phleb_thresh", call. = FALSE)
  }
}


#' On-site screening pathway cost (Birmingham)
#'
#' Computes the expected incident cost when initial screening is conducted
#' on-site, switching from TB nurses to external phlebotomy when the round-1
#' screened count exceeds `phleb_thresh`.
#'
#' When Stage 6 Extended Screening occurs (probability `p_extended_screen`),
#' fraction `ext_round_share` of the incident's contacts are routed to a Round 2
#' clinic invitation screen (`CINVITE_SCREEN`) with a second Outcome Review
#' Meeting, while `(1 - ext_round_share)` are screened on-site in Round 1.
#' IGRA blood tests and LTBI follow-ups are counted once per total person.
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#' @param n_latent Number of contacts testing LTBI positive.
#' @param phleb_thresh Threshold number screened above which external
#'   phlebotomy services are used (default: `25`).
#' @param p_onsite_ra Marginal probability of an on-site risk assessment.
#' @param p_second_visit_given_phone Conditional probability of an on-site risk
#'   assessment following a phone assessment (must be `<= p_onsite_ra`).
#' @param p_extended_screen Probability that an Outcome Review Meeting triggers
#'   an Extended Screening round via clinic invite.
#' @param ext_round_share Share of incident contacts screened via clinic invite
#'   in Round 2 when extended screening occurs (defaults to `p_ext_round_share`).
#'
#' @return Numeric cost (GBP).
#' @export
PATH_SITE_BIRM <- function(
  n_id,
  n_screen,
  n_latent,
  phleb_thresh = 25,
  p_onsite_ra = get_param("p_onsite_ra"),
  p_second_visit_given_phone = get_param("p_second_visit_given_phone"),
  p_extended_screen = get_param("p_extended_screen"),
  ext_round_share = get_param("p_ext_round_share")
) {
  if (p_extended_screen < 0 || p_extended_screen > 1) {
    stop("p_extended_screen must lie in [0, 1]", call. = FALSE)
  }
  if (ext_round_share < 0 || ext_round_share > 1) {
    stop("ext_round_share must lie in [0, 1]", call. = FALSE)
  }

  RA <- c_RA_BIRM(
    p_onsite_ra = p_onsite_ra,
    p_second_visit_given_phone = p_second_visit_given_phone
  )

  # Single-round on-site screening cost (no extended screening)
  cost_single <- site_screen_component(n_id, n_screen, phleb_thresh) +
    c_meeting_review_BIRM

  # Split-round cost when extended screening triggers:
  # Round 1 on-site for (1 - ext_round_share), Round 2 clinic invite for ext_round_share
  if (p_extended_screen > 0) {
    r1_share <- 1 - ext_round_share
    cost_extended <- site_screen_component(
      r1_share * n_id,
      r1_share * n_screen,
      phleb_thresh
    ) +
      CINVITE_SCREEN(ext_round_share * n_id, ext_round_share * n_screen) +
      2 * c_meeting_review_BIRM
  } else {
    cost_extended <- cost_single
  }

  screen_and_review <- (1 - p_extended_screen) * cost_single +
    p_extended_screen * cost_extended

  RA + screen_and_review + CFUP(n_latent)
}


#' On-site screening component cost using external phlebotomy
#'
#' Computes staff, administration, IGRA test, phlebotomy, and travel costs for
#' on-site screening above the phlebotomy threshold. Note that the initial
#' incident meeting cost (`c_inc_meet_BIRM`) is accounted for once in
#' [PATH_SITE_BIRM()].
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#'
#' @return Numeric cost (GBP).
#' @export
CSITE_SCREEN_PHLEB <- function(n_id, n_screen) {
  C_TESTS <- c_blood * n_screen
  T_ADMIN <- t_admin_id * n_id + t_admin_post * n_screen
  DUR <- n_screen / max_screen
  n_days <- ceiling(DUR)
  TSITE <- t_site_screen * n_days

  c_nurse_7_hr_adj <- ADJUSTED_SALARY(
    c_nurse_7_outside_hr,
    c_nurse_7_outside_yr
  )
  c_nurse_3_hr_adj <- ADJUSTED_SALARY(
    c_nurse_3_outside_hr,
    c_nurse_3_outside_yr
  )
  c_hpp_hr_adj <- ADJUSTED_SALARY(c_hpp_outside_hr, c_hpp_outside_yr)

  n_phleb <- 3
  n_drive <- 2

  C_PEOPLE <- (c_nurse_7_hr_adj + c_hpp_hr_adj) * TSITE +
    c_nurse_3_hr_adj * T_ADMIN
  C_OTHER <- C_TESTS + (n_phleb * c_phleb + n_drive * c_drive * d_site) * n_days

  C_PEOPLE + C_OTHER
}


#' Follow-up appointment cost for LTBI-positive contacts
#'
#' @param n_latent Number of contacts testing LTBI positive.
#'
#' @return Numeric cost (GBP).
#' @export
CFUP <- function(n_latent) {
  c_fup_appt * n_latent
}


#' Inform-and-advise pathway cost
#'
#' Computes administration cost for an inform-and-advise incident response
#' without screening, combining fixed setup duration (`t_inform`) and
#' per-contact time (`t_inform_pp * n_id`).
#'
#' @param n_id Number of contacts identified.
#'
#' @return Numeric cost (GBP).
#' @export
PATH_INFORM <- function(n_id) {
  c_nurse_3_hr_adj <- ADJUSTED_SALARY(
    c_nurse_3_outside_hr,
    c_nurse_3_outside_yr
  )

  c_nurse_3_hr_adj * (t_inform + t_inform_pp * n_id)
}


#' On-site screening component cost using TB nurses
#'
#' Computes staff, administration, IGRA test, and travel costs for on-site
#' screening at or below the phlebotomy threshold. Note that the initial
#' incident meeting cost (`c_inc_meet_BIRM`) is accounted for once in
#' [PATH_SITE_BIRM()].
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#'
#' @return Numeric cost (GBP).
#' @export
CSITE_SCREEN_NURSE <- function(n_id, n_screen) {
  C_TESTS <- c_blood * n_screen
  T_ADMIN <- t_admin_id * n_id + t_admin_post * n_screen
  TSITE <- t_site_screen

  c_nurse_7_hr_adj <- ADJUSTED_SALARY(
    c_nurse_7_outside_hr,
    c_nurse_7_outside_yr
  )
  c_nurse_3_hr_adj <- ADJUSTED_SALARY(
    c_nurse_3_outside_hr,
    c_nurse_3_outside_yr
  )
  c_hpp_hr_adj <- ADJUSTED_SALARY(c_hpp_outside_hr, c_hpp_outside_yr)

  n_nurse <- 4
  n_drive <- 5

  C_PEOPLE <- (n_nurse * c_nurse_7_hr_adj + c_hpp_hr_adj) * TSITE +
    c_nurse_3_hr_adj * T_ADMIN
  C_OTHER <- C_TESTS + (n_drive * c_drive * d_site)

  C_PEOPLE + C_OTHER
}


#' Total TB incident contact investigation cost
#'
#' Main overall costing function combining weighted clinic-invite vs. on-site
#' screening costs (including Stage 1–2 Risk Assessment branching and Stage 6
#' Extended Screening via clinic invite) and expected inform-and-advise costs
#' across `inc_sample` screening incidents.
#'
#' Optional pathway probability arguments allow passing setting-specific
#' elicited probabilities or Monte Carlo draws directly; when omitted, package
#' defaults (with `.GlobalEnv` override support) are used.
#'
#' @param inc_sample Number of incidents.
#' @param id_per_inc Number of contacts identified per incident.
#' @param screen_per_inc Number of contacts screened per incident.
#' @param ltbi_per_inc Number of contacts testing LTBI positive per incident.
#' @param p_onsite_ra Optional marginal probability of on-site RA.
#' @param p_second_visit_given_phone Optional conditional probability of
#'   on-site RA after phone RA (`<= p_onsite_ra`).
#' @param p_screen_incid_val Optional probability that an incident leads to
#'   screening (`P(Screen | Incident)`).
#' @param p_onsite_screen Optional probability that initial screening is
#'   conducted on-site (`P(Onsite Screen | Screen)`).
#' @param p_extended_screen Optional probability that an outcome review meeting
#'   triggers extended clinic-invite screening (`P(Extended Screen | Review)`).
#' @param ext_round_share Optional share of incident contacts screened in
#'   Round 2 when extended screening occurs (defaults to `p_ext_round_share`).
#' @param setting Optional setting name (`"Education"`, `"Commercial"`,
#'   `"Factory/workplace"`, or `"Other"`). When supplied, any pathway
#'   probability argument left `NULL` automatically uses that setting's
#'   elicited mean from [get_pathway_means()].
#'
#' @return Numeric total cost (GBP).
#' @export
#'
#' @examples
#' total_year_cost(10, 10, 5, 1)
#' total_year_cost(1, 50, 40, 2, setting = "Education")
total_year_cost <- function(
  inc_sample,
  id_per_inc,
  screen_per_inc,
  ltbi_per_inc,
  p_onsite_ra = NULL,
  p_second_visit_given_phone = NULL,
  p_screen_incid_val = NULL,
  p_onsite_screen = NULL,
  p_extended_screen = NULL,
  ext_round_share = NULL,
  setting = NULL
) {
  if (id_per_inc < screen_per_inc) {
    stop("can't have more screened than identified", call. = FALSE)
  }
  if (screen_per_inc < ltbi_per_inc) {
    stop("can't have more ltbi than screened", call. = FALSE)
  }

  setting_means <- if (!is.null(setting)) get_pathway_means(setting) else NULL

  ra_site <- if (!is.null(p_onsite_ra)) {
    p_onsite_ra
  } else if (!is.null(setting_means)) {
    unname(setting_means["p_onsite_ra"])
  } else {
    get_param("p_onsite_ra")
  }

  ra_2nd <- if (!is.null(p_second_visit_given_phone)) {
    p_second_visit_given_phone
  } else if (!is.null(setting_means)) {
    unname(setting_means["p_second_visit_given_phone"])
  } else {
    get_param("p_second_visit_given_phone")
  }

  p_scr <- if (!is.null(p_screen_incid_val)) {
    p_screen_incid_val
  } else if (!is.null(setting_means)) {
    unname(setting_means["p_screen_incid"])
  } else {
    get_param("p_screen_incid")
  }

  p_site <- if (!is.null(p_onsite_screen)) {
    p_onsite_screen
  } else if (!is.null(setting_means)) {
    unname(setting_means["p_onsite_screen"])
  } else {
    get_param("p_site_screen")
  }

  p_ext <- if (!is.null(p_extended_screen)) {
    p_extended_screen
  } else if (!is.null(setting_means)) {
    unname(setting_means["p_extended_screen"])
  } else {
    get_param("p_extended_screen")
  }

  f_ext <- if (is.null(ext_round_share)) get_param("p_ext_round_share") else ext_round_share

  p_inv <- 1 - p_site
  odds_adv <- (1 - p_scr) / p_scr

  invite_cost <- PATH_INVITE_BIRM(
    n_id = id_per_inc,
    n_screen = screen_per_inc,
    n_latent = ltbi_per_inc,
    p_onsite_ra = ra_site,
    p_second_visit_given_phone = ra_2nd,
    p_extended_screen = p_ext
  )
  site_cost <- PATH_SITE_BIRM(
    n_id = id_per_inc,
    n_screen = screen_per_inc,
    n_latent = ltbi_per_inc,
    p_onsite_ra = ra_site,
    p_second_visit_given_phone = ra_2nd,
    p_extended_screen = p_ext,
    ext_round_share = f_ext
  )
  screen_cost <- invite_cost * p_inv + site_cost * p_site

  inc_sample * (screen_cost + odds_adv * PATH_INFORM(id_per_inc))
}


#' Vectorised total TB incident contact investigation cost
#'
#' Vectorised wrapper around [total_year_cost()] suitable for use inside
#' `dplyr::mutate()` or over vectors of posterior and elicited draws.
#'
#' @inheritParams total_year_cost
#'
#' @return Numeric vector of total costs (GBP).
#' @export
vtotal_year_cost <- Vectorize(
  total_year_cost,
  vectorize.args = c(
    "inc_sample",
    "id_per_inc",
    "screen_per_inc",
    "ltbi_per_inc",
    "p_onsite_ra",
    "p_second_visit_given_phone",
    "p_screen_incid_val",
    "p_onsite_screen",
    "p_extended_screen",
    "ext_round_share",
    "setting"
  )
)
