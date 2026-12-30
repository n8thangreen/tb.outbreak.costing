# tests/testthat/test-pathway-probs.R

test_that("load_pathway_probs returns all 15 elicited rows with valid metadata", {
  df <- load_pathway_probs()

  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 15L)
  expect_setequal(
    unique(df$setting),
    c("Education", "Commercial", "Factory/workplace")
  )
  expect_setequal(
    unique(df$parameter),
    c(
      "p_onsite_ra",
      "p_second_visit_given_phone",
      "p_screen_incid",
      "p_onsite_screen",
      "p_extended_screen"
    )
  )
  expect_true(all(df$alpha > 0 & df$beta > 0))
})

test_that("sample_pathway_probs respects bounds, ordering constraint, and elicited means", {
  for (st in c("Education", "Commercial", "Factory/workplace")) {
    draws <- sample_pathway_probs(st, n = 4000L, seed = 42L)
    expect_equal(nrow(draws), 4000L)
    expect_true(all(draws >= 0 & draws <= 1))
    expect_true(all(draws$p_second_visit_given_phone <= draws$p_onsite_ra))
  }

  edu <- sample_pathway_probs("Education", n = 8000L, seed = 101L)
  expect_equal(mean(edu$p_onsite_ra), 0.83, tolerance = 0.02)
  expect_equal(mean(edu$p_second_visit_given_phone), 0.71, tolerance = 0.02)
  expect_equal(mean(edu$p_screen_incid), 0.96, tolerance = 0.01)
  expect_equal(mean(edu$p_onsite_screen), 0.97, tolerance = 0.01)
  expect_equal(mean(edu$p_extended_screen), 0.23, tolerance = 0.01)

  comm <- sample_pathway_probs("Commercial", n = 8000L, seed = 102L)
  expect_equal(mean(comm$p_onsite_screen), 0.40, tolerance = 0.02)
  expect_equal(mean(comm$p_extended_screen), 0.15, tolerance = 0.01)
})

test_that("Other mixture has higher variability than individual settings and preserves constraint", {
  edu <- sample_pathway_probs("Education", n = 6000L, seed = 1L)
  comm <- sample_pathway_probs("Commercial", n = 6000L, seed = 2L)
  fact <- sample_pathway_probs("Factory/workplace", n = 6000L, seed = 3L)
  other <- sample_pathway_probs("Other", n = 6000L, seed = 4L)

  expect_true(all(other$p_second_visit_given_phone <= other$p_onsite_ra))

  for (col in names(other)) {
    max_sd <- max(stats::sd(edu[[col]]), stats::sd(comm[[col]]), stats::sd(fact[[col]]))
    expect_gt(stats::sd(other[[col]]), max_sd)
  }
})

test_that("Hospital/clinic/care centre is rejected for TB Service costing", {
  expect_error(
    sample_pathway_probs("Hospital/clinic/care centre", n = 10L),
    "UKHSA/IPC-led"
  )
  expect_error(
    get_pathway_means("Hospital/clinic/care centre"),
    "UKHSA/IPC-led"
  )
})

test_that("get_pathway_means and total_year_cost(setting = ...) work for point-value analysis", {
  edu_m <- get_pathway_means("Education")
  expect_equal(
    unname(edu_m),
    c(0.83, 0.71, 0.96, 0.97, 0.23),
    tolerance = 1e-10
  )

  other_m <- get_pathway_means("Other")
  expect_equal(
    unname(other_m["p_onsite_ra"]),
    mean(c(0.83, 0.36, 0.35)),
    tolerance = 1e-10
  )
  expect_equal(
    unname(other_m["p_onsite_screen"]),
    mean(c(0.97, 0.40, 0.70)),
    tolerance = 1e-10
  )

  c_setting <- total_year_cost(1, 50, 40, 2, setting = "Commercial")
  c_explicit <- total_year_cost(
    1, 50, 40, 2,
    p_onsite_ra = 0.36,
    p_second_visit_given_phone = 0.30,
    p_screen_incid_val = 0.96,
    p_onsite_screen = 0.40,
    p_extended_screen = 0.15
  )
  expect_equal(c_setting, c_explicit, tolerance = 1e-10)

  # Explicit override still takes precedence over setting means
  c_override <- total_year_cost(
    1, 50, 40, 2,
    setting = "Commercial",
    p_extended_screen = 0
  )
  expect_lt(c_override, c_setting)
})

test_that("Stage 1 RA branching and Stage 6 Extended Screening behave consistently", {
  # Lower p_onsite_ra reduces onsite RA visits while adding phone RA
  ra_high <- c_RA_BIRM(p_onsite_ra = 0.9, p_second_visit_given_phone = 0.5)
  ra_low <- c_RA_BIRM(p_onsite_ra = 0.3, p_second_visit_given_phone = 0.2)
  expect_gt(ra_high, ra_low)

  # Violating p_second_visit_given_phone > p_onsite_ra throws an error
  expect_error(
    c_RA_BIRM(p_onsite_ra = 0.3, p_second_visit_given_phone = 0.5),
    "cannot exceed"
  )

  # Extended screening (Option A split) adds review meeting + invite clinic cost
  c_no_ext <- total_year_cost(
    inc_sample = 1,
    id_per_inc = 80,
    screen_per_inc = 60,
    ltbi_per_inc = 3,
    p_onsite_ra = 0.83,
    p_second_visit_given_phone = 0.71,
    p_screen_incid_val = 0.96,
    p_onsite_screen = 0.97,
    p_extended_screen = 0,
    ext_round_share = 0.5
  )
  c_with_ext <- total_year_cost(
    inc_sample = 1,
    id_per_inc = 80,
    screen_per_inc = 60,
    ltbi_per_inc = 3,
    p_onsite_ra = 0.83,
    p_second_visit_given_phone = 0.71,
    p_screen_incid_val = 0.96,
    p_onsite_screen = 0.97,
    p_extended_screen = 0.23,
    ext_round_share = 0.5
  )
  expect_gt(c_with_ext, c_no_ext)

  # Vectorised wrapper matches scalar total_year_cost with pathway arguments
  draws <- sample_pathway_probs("Education", n = 5L, seed = 99L)
  v_out <- vtotal_year_cost(
    inc_sample = rep(1, 5L),
    id_per_inc = rep(50, 5L),
    screen_per_inc = rep(40, 5L),
    ltbi_per_inc = rep(2, 5L),
    p_onsite_ra = draws$p_onsite_ra,
    p_second_visit_given_phone = draws$p_second_visit_given_phone,
    p_screen_incid_val = draws$p_screen_incid,
    p_onsite_screen = draws$p_onsite_screen,
    p_extended_screen = draws$p_extended_screen,
    ext_round_share = rep(0.5, 5L)
  )
  s_out <- vapply(
    seq_len(5L),
    function(i) {
      total_year_cost(
        inc_sample = 1,
        id_per_inc = 50,
        screen_per_inc = 40,
        ltbi_per_inc = 2,
        p_onsite_ra = draws$p_onsite_ra[i],
        p_second_visit_given_phone = draws$p_second_visit_given_phone[i],
        p_screen_incid_val = draws$p_screen_incid[i],
        p_onsite_screen = draws$p_onsite_screen[i],
        p_extended_screen = draws$p_extended_screen[i],
        ext_round_share = 0.5
      )
    },
    numeric(1)
  )
  expect_equal(v_out, s_out, tolerance = 1e-10)
})
