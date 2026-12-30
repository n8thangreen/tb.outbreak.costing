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
#' Computes the total incident cost when contacts are invited to clinic
#' appointments for screening, including risk assessment, clinic screening,
#' follow-up of LTBI-positive individuals, and the review meeting.
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#' @param n_latent Number of contacts testing LTBI positive.
#'
#' @return Numeric cost (GBP).
#' @export
PATH_INVITE_BIRM <- function(n_id, n_screen, n_latent) {
  RA <- c_inc_meet_BIRM + c_phoneRA_BIRM() + c_siteRA_BIRM()
  screen <- CINVITE_SCREEN(n_id, n_screen) +
    CFUP(n_latent) +
    c_meeting_review_BIRM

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


#' On-site screening pathway cost (Birmingham)
#'
#' Computes the total incident cost when screening is conducted on-site,
#' switching from TB nurses to external phlebotomy when `n_screen > phleb_thresh`.
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#' @param n_latent Number of contacts testing LTBI positive.
#' @param phleb_thresh Threshold number screened above which external
#'   phlebotomy services are used (default: `25`).
#'
#' @return Numeric cost (GBP).
#' @export
PATH_SITE_BIRM <- function(n_id, n_screen, n_latent, phleb_thresh = 25) {
  RA <- c_inc_meet_BIRM + c_phoneRA_BIRM() + c_siteRA_BIRM()

  if (n_screen > phleb_thresh) {
    screen <- CSITE_SCREEN_PHLEB(n_id, n_screen)
  } else if (n_screen <= phleb_thresh) {
    screen <- CSITE_SCREEN_NURSE(n_id, n_screen)
  } else {
    stop("error in PATH_SITE_BIRM() phleb_thresh", call. = FALSE)
  }

  RA + screen + CFUP(n_latent) + c_meeting_review_BIRM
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
#' Main overall costing function combining weighted invite vs. on-site
#' screening costs and the expected inform-and-advise pathway cost across
#' `inc_sample` incidents.
#'
#' @param inc_sample Number of incidents.
#' @param id_per_inc Number of contacts identified per incident.
#' @param screen_per_inc Number of contacts screened per incident.
#' @param ltbi_per_inc Number of contacts testing LTBI positive per incident.
#'
#' @return Numeric total cost (GBP).
#' @export
#'
#' @examples
#' total_year_cost(10, 10, 5, 1)
total_year_cost <- function(
  inc_sample,
  id_per_inc,
  screen_per_inc,
  ltbi_per_inc
) {
  if (id_per_inc < screen_per_inc) {
    stop("can't have more screened than identified", call. = FALSE)
  }
  if (screen_per_inc < ltbi_per_inc) {
    stop("can't have more ltbi than screened", call. = FALSE)
  }

  invite_cost <- PATH_INVITE_BIRM(id_per_inc, screen_per_inc, ltbi_per_inc)
  site_cost <- PATH_SITE_BIRM(id_per_inc, screen_per_inc, ltbi_per_inc)
  screen_cost <- invite_cost * p_invite + site_cost * p_site_screen

  inc_sample * (screen_cost + odds_advise * PATH_INFORM(id_per_inc))
}


#' Vectorised total TB incident contact investigation cost
#'
#' Vectorised wrapper around [total_year_cost()] suitable for use inside
#' `dplyr::mutate()` or over vectors of posterior draws.
#'
#' @inheritParams total_year_cost
#'
#' @return Numeric vector of total costs (GBP).
#' @export
vtotal_year_cost <- Vectorize(total_year_cost)
