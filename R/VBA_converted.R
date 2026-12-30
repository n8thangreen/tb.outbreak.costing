# R/VBA_converted.R
# Single, natively vectorized 7-stage TB incident costing engine.
# Every function accepts an explicit `params = default_parameters()` list
# (loaded from inst/extdata/{operational_params,salaries,costs}.csv).

# ==============================================================================
# Staff Salary & Meeting Team Helpers
# ==============================================================================

#' Adjusted hourly staff salary including employer on-costs
#'
#' Calculates the effective hourly staff cost by adding employer pension,
#' National Insurance, and levy on-costs above the annual NI threshold
#' (`NI_min`), divided by actual annual working hours (`d_actual_hrs`).
#'
#' @param c_jobtitle_hr Base hourly salary (GBP/hour).
#' @param c_jobtitle_yr Base annual salary (GBP/year).
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric adjusted hourly salary (GBP/hour).
#' @export
ADJUSTED_SALARY <- function(
  c_jobtitle_hr,
  c_jobtitle_yr,
  params = default_parameters()
) {
  excess_salary <- pmax(0, c_jobtitle_yr - params$NI_min) /
    params$d_actual_hrs *
    params$p_pensionNI
  c_jobtitle_hr + excess_salary
}

# Internal helper: combined adjusted hourly cost for incident / review meetings
meeting_team_hr_cost <- function(params) {
  ADJUSTED_SALARY(params$c_TBphys_outside_hr, params$c_TBphys_outside_yr, params) +
    ADJUSTED_SALARY(params$c_hpp_outside_hr, params$c_hpp_outside_yr, params) +
    ADJUSTED_SALARY(params$c_nurse_lead_outside_hr, params$c_nurse_lead_outside_yr, params) +
    2 * ADJUSTED_SALARY(params$c_nurse_6_outside_hr, params$c_nurse_6_outside_yr, params)
}

# ==============================================================================
# Stage 1 & 2: Initial Risk Assessment & Incident Management Meeting
# ==============================================================================

# Initial pre-RA phone triage cost (t_phone_preRA, all incidents)
c_phoneRA_BIRM <- function(params = default_parameters()) {
  params$t_phone_preRA *
    ADJUSTED_SALARY(params$c_nurse_7_outside_hr, params$c_nurse_7_outside_yr, params)
}

# Full Phone Risk Assessment cost (t_phoneRA, Phone Assessment branch)
c_phoneRA_full_BIRM <- function(params = default_parameters()) {
  params$t_phoneRA *
    ADJUSTED_SALARY(params$c_nurse_7_outside_hr, params$c_nurse_7_outside_yr, params)
}

# On-site Risk Assessment cost (2 nurses * t_siteRA + round-trip mileage)
c_siteRA_BIRM <- function(params = default_parameters()) {
  2 * params$t_siteRA *
    ADJUSTED_SALARY(params$c_nurse_7_outside_hr, params$c_nurse_7_outside_yr, params) +
    2 * params$c_drive * params$d_site
}

# Expected Stage 1 (Initial Assessment) + Stage 2 (Incident Management Meeting)
# Matches flowchart-simplified.png:
#   P(Phone Assessment branch) = (1 - p_onsite_ra) / (1 - p_second_visit_given_phone)
#   P(On-Site Investigation)   = p_onsite_ra (marginal)
c_RA_BIRM <- function(
  p_onsite_ra = 1,
  p_second_visit_given_phone = 0,
  params = default_parameters()
) {
  if (
    any(p_onsite_ra < 0 | p_onsite_ra > 1) ||
      any(p_second_visit_given_phone < 0 | p_second_visit_given_phone > 1)
  ) {
    stop("RA probabilities must lie in [0, 1]", call. = FALSE)
  }
  if (any(p_second_visit_given_phone > p_onsite_ra + 1e-12)) {
    stop("p_second_visit_given_phone cannot exceed p_onsite_ra", call. = FALSE)
  }

  p_phone_branch <- ifelse(
    p_second_visit_given_phone >= 1,
    0,
    pmax(0, (1 - p_onsite_ra) / (1 - p_second_visit_given_phone))
  )

  inc_meet_cost <- params$t_inc_meet * meeting_team_hr_cost(params)

  inc_meet_cost +
    c_phoneRA_BIRM(params) +
    p_phone_branch * c_phoneRA_full_BIRM(params) +
    p_onsite_ra * c_siteRA_BIRM(params)
}

# ==============================================================================
# Stage 3: Screening Components (Clinic Invite vs. On-Site)
# ==============================================================================

#' Clinic-invite screening component cost
#'
#' Computes appointment, IGRA blood test, and Band 3 administration costs for
#' clinic-invited contact screening.
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric cost (GBP).
#' @export
CINVITE_SCREEN <- function(n_id, n_screen, params = default_parameters()) {
  t_admin <- params$t_admin_appt * n_id + params$t_admin_post * n_screen
  c_nurse_3_hr_adj <- ADJUSTED_SALARY(
    params$c_nurse_3_outside_hr,
    params$c_nurse_3_outside_yr,
    params
  )

  n_screen * (params$c_apptnurse + params$c_blood) +
    (t_admin * c_nurse_3_hr_adj)
}

#' On-site screening component cost using TB nurses
#'
#' Computes staff, administration, IGRA test, and travel costs for on-site
#' screening at or below the phlebotomy threshold. Note that the initial
#' incident meeting cost is accounted for once in [PATH_SITE_BIRM()].
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric cost (GBP).
#' @export
CSITE_SCREEN_NURSE <- function(n_id, n_screen, params = default_parameters()) {
  c_tests <- params$c_blood * n_screen
  t_admin <- params$t_admin_id * n_id + params$t_admin_post * n_screen
  t_site <- params$t_site_screen

  c_nurse_7_hr_adj <- ADJUSTED_SALARY(
    params$c_nurse_7_outside_hr,
    params$c_nurse_7_outside_yr,
    params
  )
  c_nurse_3_hr_adj <- ADJUSTED_SALARY(
    params$c_nurse_3_outside_hr,
    params$c_nurse_3_outside_yr,
    params
  )
  c_hpp_hr_adj <- ADJUSTED_SALARY(
    params$c_hpp_outside_hr,
    params$c_hpp_outside_yr,
    params
  )

  n_nurse <- 4
  n_drive <- 5

  c_people <- (n_nurse * c_nurse_7_hr_adj + c_hpp_hr_adj) * t_site +
    c_nurse_3_hr_adj * t_admin
  c_other <- c_tests + (n_drive * params$c_drive * params$d_site)

  c_people + c_other
}

#' On-site screening component cost using external phlebotomy
#'
#' Computes staff, administration, IGRA test, phlebotomy, and travel costs for
#' on-site screening above the phlebotomy threshold. Note that the initial
#' incident meeting cost is accounted for once in [PATH_SITE_BIRM()].
#'
#' @param n_id Number of contacts identified.
#' @param n_screen Number of contacts screened.
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric cost (GBP).
#' @export
CSITE_SCREEN_PHLEB <- function(n_id, n_screen, params = default_parameters()) {
  c_tests <- params$c_blood * n_screen
  t_admin <- params$t_admin_id * n_id + params$t_admin_post * n_screen
  n_days <- ceiling(n_screen / params$max_screen)
  t_site <- params$t_site_screen * n_days

  c_nurse_7_hr_adj <- ADJUSTED_SALARY(
    params$c_nurse_7_outside_hr,
    params$c_nurse_7_outside_yr,
    params
  )
  c_nurse_3_hr_adj <- ADJUSTED_SALARY(
    params$c_nurse_3_outside_hr,
    params$c_nurse_3_outside_yr,
    params
  )
  c_hpp_hr_adj <- ADJUSTED_SALARY(
    params$c_hpp_outside_hr,
    params$c_hpp_outside_yr,
    params
  )

  n_phleb <- 3
  n_drive <- 2

  c_people <- (c_nurse_7_hr_adj + c_hpp_hr_adj) * t_site +
    c_nurse_3_hr_adj * t_admin
  c_other <- c_tests +
    (n_phleb * params$c_phleb + n_drive * params$c_drive * params$d_site) * n_days

  c_people + c_other
}

# Internal vectorized helper selecting nurse vs. external phlebotomy screening
site_screen_component <- function(n_id, n_screen, phleb_thresh = 25, params = default_parameters()) {
  ifelse(
    n_screen > phleb_thresh,
    CSITE_SCREEN_PHLEB(n_id, n_screen, params),
    CSITE_SCREEN_NURSE(n_id, n_screen, params)
  )
}

# ==============================================================================
# Stage 4: LTBI Follow-Up & Treatment
# ==============================================================================

#' Follow-up appointment cost for LTBI-positive contacts
#'
#' @param n_latent Number of contacts testing LTBI positive.
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric cost (GBP).
#' @export
CFUP <- function(n_latent, params = default_parameters()) {
  params$c_fup_appt * n_latent
}

#' Treatment cost for LTBI-positive contacts
#'
#' Computes the total treatment cost across LTBI-positive contacts using `c_Tx`.
#'
#' @param n_latent Number of contacts testing LTBI positive.
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric cost (GBP).
#' @export
CALLTX <- function(n_latent, params = default_parameters()) {
  params$c_Tx * n_latent
}

# ==============================================================================
# Stages 5 & 6: Complete Screening Pathways & Inform-and-Advise
# ==============================================================================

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
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric cost (GBP).
#' @export
PATH_INVITE_BIRM <- function(
  n_id,
  n_screen,
  n_latent,
  p_onsite_ra = params$p_onsite_ra,
  p_second_visit_given_phone = params$p_second_visit_given_phone,
  p_extended_screen = params$p_extended_screen,
  params = default_parameters()
) {
  ra_cost <- c_RA_BIRM(
    p_onsite_ra = p_onsite_ra,
    p_second_visit_given_phone = p_second_visit_given_phone,
    params = params
  )
  rev_meet_cost <- params$t_rev_meet * meeting_team_hr_cost(params)

  screen_cost <- CINVITE_SCREEN(n_id, n_screen, params) +
    CFUP(n_latent, params) +
    (1 + p_extended_screen) * rev_meet_cost

  ra_cost + screen_cost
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
#'   in Round 2 when extended screening occurs (defaults to
#'   `params$p_ext_round_share`).
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric cost (GBP).
#' @export
PATH_SITE_BIRM <- function(
  n_id,
  n_screen,
  n_latent,
  phleb_thresh = 25,
  p_onsite_ra = params$p_onsite_ra,
  p_second_visit_given_phone = params$p_second_visit_given_phone,
  p_extended_screen = params$p_extended_screen,
  ext_round_share = params$p_ext_round_share,
  params = default_parameters()
) {
  if (any(p_extended_screen < 0 | p_extended_screen > 1)) {
    stop("p_extended_screen must lie in [0, 1]", call. = FALSE)
  }
  if (any(ext_round_share < 0 | ext_round_share > 1)) {
    stop("ext_round_share must lie in [0, 1]", call. = FALSE)
  }

  ra_cost <- c_RA_BIRM(
    p_onsite_ra = p_onsite_ra,
    p_second_visit_given_phone = p_second_visit_given_phone,
    params = params
  )
  rev_meet_cost <- params$t_rev_meet * meeting_team_hr_cost(params)

  # Single-round on-site screening cost (no extended screening)
  cost_single <- site_screen_component(n_id, n_screen, phleb_thresh, params) +
    rev_meet_cost

  # Split-round cost when extended screening triggers:
  # Round 1 on-site for (1 - ext_round_share), Round 2 clinic invite for ext_round_share
  r1_share <- 1 - ext_round_share
  cost_extended <- ifelse(
    p_extended_screen > 0,
    site_screen_component(r1_share * n_id, r1_share * n_screen, phleb_thresh, params) +
      CINVITE_SCREEN(ext_round_share * n_id, ext_round_share * n_screen, params) +
      2 * rev_meet_cost,
    cost_single
  )

  screen_and_review <- (1 - p_extended_screen) * cost_single +
    p_extended_screen * cost_extended

  ra_cost + screen_and_review + CFUP(n_latent, params)
}

#' Inform-and-advise pathway cost
#'
#' Computes administration cost for an inform-and-advise incident response
#' without screening, combining fixed setup duration (`t_inform`) and
#' per-contact time (`t_inform_pp * n_id`).
#'
#' @param n_id Number of contacts identified.
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric cost (GBP).
#' @export
PATH_INFORM <- function(n_id, params = default_parameters()) {
  c_nurse_3_hr_adj <- ADJUSTED_SALARY(
    params$c_nurse_3_outside_hr,
    params$c_nurse_3_outside_yr,
    params
  )

  c_nurse_3_hr_adj * (params$t_inform + params$t_inform_pp * n_id)
}

# ==============================================================================
# Overall Costing Entry Point (Natively Vectorized)
# ==============================================================================

#' Total TB incident contact investigation cost
#'
#' Main overall costing function combining weighted clinic-invite vs. on-site
#' screening costs (including Stage 1–2 Risk Assessment branching and Stage 6
#' Extended Screening via clinic invite) and expected inform-and-advise costs
#' across `inc_sample` screening incidents.
#'
#' Natively vectorized across counts and pathway probability vectors for fast
#' probabilistic sensitivity analysis and compound posterior predictive
#' simulation.
#'
#' @param inc_sample Number of incidents (scalar or vector).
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
#'   Round 2 when extended screening occurs (defaults to
#'   `params$p_ext_round_share`).
#' @param setting Optional setting name (`"Education"`, `"Commercial"`,
#'   `"Factory/workplace"`, or `"Other"`). When supplied, any pathway
#'   probability argument left `NULL` automatically uses that setting's
#'   elicited mean from [get_pathway_means()].
#' @param params Named parameter list from [load_parameters()] (defaults to
#'   [default_parameters()]).
#'
#' @return Numeric vector of total costs (GBP).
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
  setting = NULL,
  params = default_parameters()
) {
  if (any(id_per_inc < screen_per_inc)) {
    stop("can't have more screened than identified", call. = FALSE)
  }
  if (any(screen_per_inc < ltbi_per_inc)) {
    stop("can't have more ltbi than screened", call. = FALSE)
  }

  # Resolve setting-specific elicited means (supports scalar or vector setting)
  resolve_setting_prob <- function(arg_val, param_name, fallback_name = param_name) {
    if (!is.null(arg_val)) {
      return(arg_val)
    }
    if (!is.null(setting)) {
      if (length(setting) == 1L) {
        return(unname(get_pathway_means(setting)[param_name]))
      }
      uniq_s <- unique(setting)
      lookup <- vapply(
        uniq_s,
        function(st) unname(get_pathway_means(st)[param_name]),
        numeric(1)
      )
      return(unname(lookup[setting]))
    }
    params[[fallback_name]]
  }

  ra_site <- resolve_setting_prob(p_onsite_ra, "p_onsite_ra")
  ra_2nd <- resolve_setting_prob(p_second_visit_given_phone, "p_second_visit_given_phone")
  p_scr <- resolve_setting_prob(p_screen_incid_val, "p_screen_incid")
  p_site <- resolve_setting_prob(p_onsite_screen, "p_onsite_screen", "p_site_screen")
  p_ext <- resolve_setting_prob(p_extended_screen, "p_extended_screen")
  f_ext <- if (is.null(ext_round_share)) params$p_ext_round_share else ext_round_share

  p_inv <- 1 - p_site
  odds_adv <- (1 - p_scr) / p_scr

  invite_cost <- PATH_INVITE_BIRM(
    n_id = id_per_inc,
    n_screen = screen_per_inc,
    n_latent = ltbi_per_inc,
    p_onsite_ra = ra_site,
    p_second_visit_given_phone = ra_2nd,
    p_extended_screen = p_ext,
    params = params
  )
  site_cost <- PATH_SITE_BIRM(
    n_id = id_per_inc,
    n_screen = screen_per_inc,
    n_latent = ltbi_per_inc,
    p_onsite_ra = ra_site,
    p_second_visit_given_phone = ra_2nd,
    p_extended_screen = p_ext,
    ext_round_share = f_ext,
    params = params
  )
  screen_cost <- invite_cost * p_inv + site_cost * p_site

  inc_sample * (screen_cost + odds_adv * PATH_INFORM(id_per_inc, params = params))
}

#' Vectorised total TB incident contact investigation cost
#'
#' Alias for [total_year_cost()], which is natively vectorised across counts
#' and pathway probability draws.
#'
#' @inheritParams total_year_cost
#'
#' @return Numeric vector of total costs (GBP).
#' @export
vtotal_year_cost <- total_year_cost
