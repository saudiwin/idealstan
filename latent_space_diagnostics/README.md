# Latent-space model diagnostics

Why idealstan's latent-space models (model types 13 and 14) recover ideal points poorly, and proposed fixes. `latent_space_issues.qmd` has the write-up and results; render it with `quarto render latent_space_issues.qmd`.

Run the scripts from the root of the repository. This folder is excluded from package builds.

- `ls_model.stan`: a standalone version of model 13, with switches for the person intercepts, the prior on the item positions, and a generalized beta prior on the ideal points.
- `ls_check.R`: recovery under different data and priors, compared with `id_estimate(model_type = 13)`.
- `ls_modes.R`: chains from random and from true starting values, which show the folded local mode.
- `ls_wide_bounds.R`: idealstan with the default and with widened bounds on the item positions.
- `ls_person_prior.R`: a generalized beta prior on the ideal points, sharing the item positions' range.
- `ls_fold_rate.R`: how often chains end in the folded mode with normal and with bounded priors.
- `ls_gamma.R`: a free scale gamma >= 0 on the distance.
- `ls_small_int.R`: the current simulator design, with persons and items in one space and intercepts of SD 0.5.
- `ls_pins.stan` and `ls_pins.R`: how many pinned persons or item positions the model needs for its chains to converge.
- `ls_idealstan_pins.R`: idealstan's own fits with correct pins (needs the pin fix in `R/Helpers.R`).
