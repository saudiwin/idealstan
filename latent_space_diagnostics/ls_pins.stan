// Standalone version of idealstan's non-inflated latent-space model (model 13) with
// any number of pinned persons and item positions, to see how many pins the model
// needs for its chains to converge.
//
//   logit Pr(y_ij = 1) = ls_int_i + B_j - |theta_i - a_j|
//
// Priors are idealstan's: theta and ls_int ~ normal(0, legis_sd), B ~ normal(0, diff_sd),
// and item positions a ~ generalized beta(2, 2) on (-item_bound, item_bound). A pinned
// person or item gets normal(value, pin_sd) in place of its usual prior, as
// idealstan's id_params() does for pinned persons.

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
  real<lower=0> item_bound;
  real<lower=0> legis_sd;
  real<lower=0> diff_sd;
  int<lower=0, upper=I> n_pin_p;
  array[n_pin_p] int<lower=1, upper=I> pin_p;
  vector[n_pin_p] pin_p_val;
  int<lower=0, upper=J> n_pin_i;
  array[n_pin_i] int<lower=1, upper=J> pin_i;
  vector[n_pin_i] pin_i_val;
  real<lower=0> pin_sd;
}

transformed data {
  vector[I] theta_mu = rep_vector(0, I);
  vector[I] theta_sd = rep_vector(legis_sd, I);
  array[J] int a_pinned = rep_array(0, J);
  vector[J] a_val = rep_vector(0, J);
  theta_mu[pin_p] = pin_p_val;
  theta_sd[pin_p] = rep_vector(pin_sd, n_pin_p);
  a_pinned[pin_i] = rep_array(1, n_pin_i);
  a_val[pin_i] = pin_i_val;
}

parameters {
  vector[I] theta;
  vector[I] ls_int;
  vector[J] B;
  // idealstan bounds the generalized beta parameters just inside the range
  vector<lower=-0.999 * item_bound, upper=0.999 * item_bound>[J] a;
}

model {
  theta ~ normal(theta_mu, theta_sd);
  ls_int ~ normal(0, legis_sd);
  B ~ normal(0, diff_sd);
  for (j in 1:J) {
    if (a_pinned[j]) {
      a[j] ~ normal(a_val[j], pin_sd);
    } else {
      target += genbeta_lpdf(a[j] | 2, 2, -item_bound, 2 * item_bound);
    }
  }
  y ~ bernoulli_logit(ls_int[person] + B[item] - abs(theta[person] - a[item]));
}
