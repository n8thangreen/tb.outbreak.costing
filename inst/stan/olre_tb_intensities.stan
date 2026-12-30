// Unified Bayesian Crossed Random-Effects + OLRE Model for TB Outbreak Cascade
// Models:
//   1. Annual incident counts per (year, setting): Poisson log-linear crossed RE
//   2. Contacts identified per incident (Y): Poisson log-linear crossed RE + OLRE
//   3. Contacts screened (SCR | Y): Binomial logit crossed RE + OLRE
//   4. Contacts LTBI positive (LTBI | SCR): Binomial logit crossed RE + OLRE

data {
  int<lower=1> M;                      // Total number of incidents
  int<lower=1> L;                      // Total number of years
  int<lower=1> J;                      // Total number of settings

  array[L, J] int<lower=0> INC;        // Annual incident counts by year x setting

  array[M] int<lower=0> Y;             // Observed identified counts
  array[M] int<lower=0> SCR;           // Observed screened counts (<= Y)
  array[M] int<lower=0> LTBI;          // Observed LTBI counts (<= SCR)
  array[M] int<lower=1, upper=J> S;    // Setting index for each incident m
  array[M] int<lower=1, upper=L> Z;    // Year index for each incident m
}

parameters {
  // 1. Annual incident frequency
  real mu_inc;
  vector[L] a_inc_raw;
  vector[J] b_inc_raw;
  real<lower=0> sigma_a_inc;
  real<lower=0> sigma_b_inc;

  // 2. Identification (Y)
  real mu;
  vector[L] a_raw;
  vector[J] b_raw;
  vector[M] epsilon_raw;
  real<lower=0> sigma_a;
  real<lower=0> sigma_b;
  real<lower=0> sigma_obs;

  // 3. Screening (SCR | Y)
  real mu_q;
  vector[L] a_q_raw;
  vector[J] b_q_raw;
  vector[M] epsilon_q_raw;
  real<lower=0> sigma_a_q;
  real<lower=0> sigma_b_q;
  real<lower=0> sigma_obs_q;

  // 4. LTBI positivity (LTBI | SCR)
  real mu_d;
  vector[L] a_d_raw;
  vector[J] b_d_raw;
  vector[M] epsilon_d_raw;
  real<lower=0> sigma_a_d;
  real<lower=0> sigma_b_d;
  real<lower=0> sigma_obs_d;
}

transformed parameters {
  // 1. Annual incident frequency
  vector[L] a_inc = a_inc_raw * sigma_a_inc;
  vector[J] b_inc = b_inc_raw * sigma_b_inc;
  matrix[L, J] log_rate_inc;

  for (l in 1:L) {
    for (j in 1:J) {
      log_rate_inc[l, j] = mu_inc + a_inc[l] + b_inc[j];
    }
  }

  // 2. Identification (Y)
  vector[L] a = a_raw * sigma_a;
  vector[J] b = b_raw * sigma_b;
  vector[M] log_lambda;

  for (m in 1:M) {
    log_lambda[m] = mu + a[Z[m]] + b[S[m]] + epsilon_raw[m] * sigma_obs;
  }

  // 3. Screening (SCR | Y)
  vector[L] a_q = a_q_raw * sigma_a_q;
  vector[J] b_q = b_q_raw * sigma_b_q;
  vector[M] logit_q;

  for (m in 1:M) {
    logit_q[m] = mu_q + a_q[Z[m]] + b_q[S[m]] + epsilon_q_raw[m] * sigma_obs_q;
  }

  // 4. LTBI positivity (LTBI | SCR)
  vector[L] a_d = a_d_raw * sigma_a_d;
  vector[J] b_d = b_d_raw * sigma_b_d;
  vector[M] logit_d;

  for (m in 1:M) {
    logit_d[m] = mu_d + a_d[Z[m]] + b_d[S[m]] + epsilon_d_raw[m] * sigma_obs_d;
  }
}

model {
  // Priors: Annual incident counts
  mu_inc ~ normal(0, 5);
  a_inc_raw ~ std_normal();
  b_inc_raw ~ std_normal();
  sigma_a_inc ~ normal(0, 1);
  sigma_b_inc ~ normal(0, 1);

  // Priors: Identification
  mu ~ normal(0, 5);
  a_raw ~ std_normal();
  b_raw ~ std_normal();
  epsilon_raw ~ std_normal();
  sigma_a ~ normal(0, 1);
  sigma_b ~ normal(0, 1);
  sigma_obs ~ normal(0, 1);

  // Priors: Screening
  mu_q ~ normal(0.94, 1.5);
  a_q_raw ~ std_normal();
  b_q_raw ~ std_normal();
  epsilon_q_raw ~ std_normal();
  sigma_a_q ~ normal(0, 1);
  sigma_b_q ~ normal(0, 1);
  sigma_obs_q ~ normal(0, 1);

  // Priors: LTBI
  mu_d ~ normal(-1.49, 1.5);
  a_d_raw ~ std_normal();
  b_d_raw ~ std_normal();
  epsilon_d_raw ~ std_normal();
  sigma_a_d ~ normal(0, 1);
  sigma_b_d ~ normal(0, 1);
  sigma_obs_d ~ normal(0, 1);

  // Likelihood
  for (l in 1:L) {
    INC[l] ~ poisson_log(log_rate_inc[l]);
  }
  Y ~ poisson_log(log_lambda);
  SCR ~ binomial_logit(Y, logit_q);
  LTBI ~ binomial_logit(SCR, logit_d);
}

generated quantities {
  // Annual incident rate predictions and PPC
  matrix[L, J] rate_inc = exp(log_rate_inc);
  array[L, J] int<lower=0> inc_rep;
  matrix[L, J] log_lik_inc;
  vector[J] srate_inc;
  array[J] int<lower=0> inc_new;

  for (l in 1:L) {
    for (j in 1:J) {
      inc_rep[l, j] = poisson_log_rng(fmin(log_rate_inc[l, j], 10.0));
      log_lik_inc[l, j] = poisson_log_lpmf(INC[l, j] | log_rate_inc[l, j]);
    }
  }

  for (j in 1:J) {
    // Marginalized expected annual incidents for setting j over year RE
    srate_inc[j] = exp(mu_inc + b_inc[j] + 0.5 * square(sigma_a_inc));
    real log_inc_new = mu_inc + normal_rng(0, sigma_a_inc) + b_inc[j];
    inc_new[j] = poisson_log_rng(fmin(log_inc_new, 10.0));
  }

  // In-sample cascade replicates, LOO log-likelihood, and NNS
  array[M] int<lower=0> Y_rep;
  array[M] int<lower=0> SCR_rep;
  array[M] int<lower=0> LTBI_rep;
  vector[M] log_lik;
  vector[M] nns_incident;

  for (m in 1:M) {
    Y_rep[m] = poisson_log_rng(fmin(log_lambda[m], 10.0));
    SCR_rep[m] = binomial_rng(Y_rep[m], inv_logit(logit_q[m]));
    LTBI_rep[m] = binomial_rng(SCR_rep[m], inv_logit(logit_d[m]));

    log_lik[m] = poisson_log_lpmf(Y[m] | log_lambda[m]) +
                 binomial_logit_lpmf(SCR[m] | Y[m], logit_q[m]) +
                 binomial_logit_lpmf(LTBI[m] | SCR[m], logit_d[m]);

    // Incident-level Number Needed to Screen (small epsilon prevents /0)
    nns_incident[m] = 1.0 / (inv_logit(logit_d[m]) + 1e-9);
  }

  // Out-of-sample single new incident predictive draws per setting
  array[J] int<lower=0> Y_new;
  array[J] int<lower=0> SCR_new;
  array[J] int<lower=0> LTBI_new;

  for (j in 1:J) {
    real log_lam_new = mu + normal_rng(0, sigma_a) + b[j] + normal_rng(0, sigma_obs);
    real lq_new = mu_q + normal_rng(0, sigma_a_q) + b_q[j] + normal_rng(0, sigma_obs_q);
    real ld_new = mu_d + normal_rng(0, sigma_a_d) + b_d[j] + normal_rng(0, sigma_obs_d);

    Y_new[j] = poisson_log_rng(fmin(log_lam_new, 10.0));
    SCR_new[j] = binomial_rng(Y_new[j], inv_logit(lq_new));
    LTBI_new[j] = binomial_rng(SCR_new[j], inv_logit(ld_new));
  }
}
