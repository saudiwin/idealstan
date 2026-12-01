// Standalone version of idealstan's non-inflated latent-space model (model 13),
// used to diagnose how well it recovers ideal points.
//
//   logit Pr(y_ij = 1) = ls_int_i + B_j - gamma |theta_i - a_j|
//
// with gamma = 1 as in idealstan, or a free gamma >= 0 (free_gamma = 1, half-normal(0, 5)
// prior), which makes the scale of the space arbitrary: the pins and the priors on
// the positions set it, and gamma converts distances into logits.
//
// With the defaults (person_int = 1, wide_items = 0) the priors are idealstan's:
// theta and ls_int ~ normal(0, legis_sd), B ~ normal(0, diff_sd), and item
// positions a ~ generalized beta(2, 2) on (-1, 1), the prior idealstan shares with
// the discriminations. Two persons are pinned, as with const_type = "persons".
//
// person_int = 0 drops the person intercepts; wide_items = 1 gives the item
// positions the same normal(0, legis_sd) prior as the persons. item_bound sets the
// range (-item_bound, item_bound) of the generalized beta prior (1 in idealstan,
// where it follows discrim_reg_lb and discrim_reg_upb). genbeta_persons = 1 gives the
// ideal points the same generalized beta prior and range as the item positions, so
// persons and items share one space (the pinned persons must then be inside it).

functions {
  real genbeta_lpdf(real y, real alpha, real beta, real lb, real lb_offset) {
    real x = (y - lb) / lb_offset;
    return (alpha - 1) * log(x) + (beta - 1) * log1m(x) - log(lb_offset) - lbeta(alpha, beta);
  }
}

data {
  int<lower=1> N;
  int<lower=1> I; // persons
  int<lower=1> J; // items
  array[N] int<lower=1, upper=I> person;
  array[N] int<lower=1, upper=J> item;
  array[N] int<lower=0, upper=1> y;
  int<lower=0, upper=1> person_int;
  int<lower=0, upper=1> wide_items;
  real<lower=0> item_bound;
  int<lower=0, upper=1> genbeta_persons;
  int<lower=0, upper=1> free_gamma;
  real<lower=0> legis_sd;
  real<lower=0> diff_sd;
  int<lower=1, upper=I> pin_high;
  int<lower=1, upper=I> pin_low;
  real fix_high;
  real fix_low;
  real<lower=0> pin_sd;
}

transformed data {
  // idealstan bounds the generalized beta parameters just inside (-1, 1)
  real a_lower = wide_items ? negative_infinity() : -0.999 * item_bound;
  real a_upper = wide_items ? positive_infinity() : 0.999 * item_bound;
  real theta_lower = genbeta_persons ? -0.999 * item_bound : negative_infinity();
  real theta_upper = genbeta_persons ? 0.999 * item_bound : positive_infinity();
}

parameters {
  vector<lower=theta_lower, upper=theta_upper>[I] theta;
  vector[person_int ? I : 0] ls_int;
  vector[J] B;
  vector<lower=a_lower, upper=a_upper>[J] a;
  vector<lower=0>[free_gamma] gamma;
}

model {
  for (i in 1:I) {
    if (i == pin_high) {
      theta[i] ~ normal(fix_high, pin_sd);
    } else if (i == pin_low) {
      theta[i] ~ normal(fix_low, pin_sd);
    } else if (genbeta_persons) {
      target += genbeta_lpdf(theta[i] | 2, 2, -item_bound, 2 * item_bound);
    } else {
      theta[i] ~ normal(0, legis_sd);
    }
  }

  ls_int ~ normal(0, legis_sd);
  gamma ~ normal(0, 5);
  B ~ normal(0, diff_sd);

  if (wide_items) {
    a ~ normal(0, legis_sd);
  } else {
    for (j in 1:J) target += genbeta_lpdf(a[j] | 2, 2, -item_bound, 2 * item_bound);
  }

  {
    vector[N] eta = B[item] - (free_gamma ? gamma[1] : 1) * abs(theta[person] - a[item]);
    if (person_int) eta += ls_int[person];
    y ~ bernoulli_logit(eta);
  }
}
