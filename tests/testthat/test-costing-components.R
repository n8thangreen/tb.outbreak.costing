# tests/testthat/test-costing-components.R

test_that("ADJUSTED_SALARY uses d_actual_hrs and clamps below NI_min", {
  p <- default_parameters()
  d_hrs <- p$d_actual_hrs
  ni_min <- p$NI_min
  p_ni <- p$p_pensionNI

  yr <- 42121
  hr <- yr / d_hrs
  expected <- hr + (yr - ni_min) / d_hrs * p_ni
  expect_equal(ADJUSTED_SALARY(hr, yr, params = p), expected)

  # Below NI threshold should not produce negative on-costs
  expect_equal(ADJUSTED_SALARY(10, 5000, params = p), 10)
})

test_that("PATH_SITE_BIRM does not double-count c_inc_meet_BIRM and respects threshold", {
  p <- default_parameters()

  # At threshold (<= 25): nurse screening
  site_nurse <- PATH_SITE_BIRM(30, 25, 2, phleb_thresh = 25, params = p)
  expected_nurse <- (
    p$c_inc_meet_BIRM + c_phoneRA_BIRM(p) + c_siteRA_BIRM(p) +
      CSITE_SCREEN_NURSE(30, 25, p) + CFUP(2, p) + p$c_meeting_review_BIRM
  )
  expect_equal(site_nurse, expected_nurse)

  # Above threshold (> 25): phlebotomy screening
  site_phleb <- PATH_SITE_BIRM(40, 30, 2, phleb_thresh = 25, params = p)
  expected_phleb <- (
    p$c_inc_meet_BIRM + c_phoneRA_BIRM(p) + c_siteRA_BIRM(p) +
      CSITE_SCREEN_PHLEB(40, 30, p) + CFUP(2, p) + p$c_meeting_review_BIRM
  )
  expect_equal(site_phleb, expected_phleb)
})

test_that("PATH_INFORM scales monotonically with number identified", {
  c0 <- PATH_INFORM(0)
  c10 <- PATH_INFORM(10)
  c50 <- PATH_INFORM(50)

  expect_gt(c0, 0)
  expect_gt(c10, c0)
  expect_gt(c50, c10)
})

test_that("CALLTX and CFUP scale linearly with LTBI count", {
  p <- default_parameters()
  expect_equal(CFUP(0, p), 0)
  expect_equal(CFUP(5, p), 5 * p$c_fup_appt)
  expect_equal(CALLTX(5, p), 5 * p$c_Tx)
})
