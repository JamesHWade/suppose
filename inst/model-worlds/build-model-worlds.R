# Rebuild genuine brms fits and their portable teaching snapshots.
# Install brms and suppose before running; a working Stan toolchain is needed.
# Change output_dir for a fresh set of fits if you edit the model or data.
output_dir <- 'model-world-examples'
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
library(brms)
options(mc.cores = 2)
set.seed(817)
temperature <- rep(seq(20, 40, length.out = 16), 4)
d <- data.frame(
  temperature,
  strength = 65 +
    0.8 * (temperature - 30) -
    0.08 * (temperature - 30)^2 +
    rnorm(length(temperature), 0, 4)
)
for (kind in c('linear', 'curved')) {
  path <- file.path(output_dir, paste0('world-', kind, '-fit.rds'))
  if (!file.exists(path)) {
    form <- if (kind == 'linear') {
      strength ~ temperature
    } else {
      strength ~ temperature + I((temperature - 30)^2)
    }
    fit <- brm(
      form,
      data = d,
      family = gaussian(),
      prior = c(
        prior(normal(60, 20), class = Intercept),
        prior(normal(0, 2), class = b),
        prior(exponential(0.2), class = sigma)
      ),
      chains = 4,
      iter = 2000,
      warmup = 1000,
      seed = 817,
      control = list(adapt_delta = 0.99),
      refresh = 0
    )
    saveRDS(fit, path)
  }
}
library(suppose)
for (kind in c('linear', 'curved')) {
  fit <- readRDS(file.path(output_dir, paste0('world-', kind, '-fit.rds')))
  world <- inspect_model(
    fit,
    scenarios = data.frame(temperature = seq(0, 80, by = 2)),
    varying = 'temperature',
    units = c(temperature = 'degC'),
    outcome_units = 'MPa',
    title = if (kind == 'linear') {
      'Coating strength: a straight-line world'
    } else {
      'Coating strength: a curved world'
    },
    scope = 'Fictional independent coating preparations under a fixed protocol. Fit at 20–40 degC; other temperatures explore extrapolation.',
    source = 'Synthetic teaching data: 64 preparations generated with seed 817, a quadratic mean and Gaussian SD 4 MPa. Not measurements of real coatings.',
    assumptions = if (kind == 'linear') {
      'Analyst interpretation: a constant change in mean strength per degree, with common variability. No causal interpretation has been established.'
    } else {
      'Analyst interpretation: the mean can turn downward as temperature rises, with common variability. No causal interpretation has been established.'
    },
    training_range = c(20, 40),
    threshold = 60,
    lower_bound = 0,
    draws = 400,
    seed = 47
  )
  writeLines(
    jsonlite::toJSON(
      unclass(world),
      auto_unbox = FALSE,
      null = 'null',
      digits = NA
    ),
    file.path(output_dir, paste0(kind, '.json'))
  )
}
set.seed(918)
load <- rep(seq(20, 60, length.out = 20), 3)
waiting_data <- data.frame(
  load,
  waiting = rlnorm(length(load), -.4 + .025 * load, .3)
)
waiting_path <- file.path(output_dir, 'world-waiting-fit.rds')
if (!file.exists(waiting_path)) {
  waiting_fit <- brm(
    waiting ~ load,
    data = waiting_data,
    family = lognormal(),
    prior = c(
      prior(normal(1, .8), class = Intercept),
      prior(normal(0, .1), class = b),
      prior(exponential(3), class = sigma)
    ),
    chains = 4,
    iter = 2000,
    warmup = 1000,
    seed = 918,
    control = list(adapt_delta = .99),
    refresh = 0
  )
  saveRDS(waiting_fit, waiting_path)
}
waiting_fit <- readRDS(waiting_path)
waiting_world <- inspect_model(
  waiting_fit,
  scenarios = data.frame(load = seq(0, 100, by = 2)),
  varying = 'load',
  units = c(load = 'requests/minute'),
  outcome_units = 'minutes',
  title = 'Waiting times: a positive, skewed world',
  scope = 'Fictional independent requests under a fixed service configuration. Fit at 20–60 requests/minute; other loads explore extrapolation.',
  source = 'Synthetic teaching data: 60 waits generated with seed 918 from a lognormal model. Not measurements of a real service.',
  assumptions = 'Analyst interpretation: typical waiting time changes multiplicatively with load, with positive outcomes and a long right tail. This does not establish a queuing mechanism or an intervention effect.',
  training_range = c(20, 60),
  threshold = 5,
  lower_bound = 0,
  draws = 400,
  seed = 47
)
writeLines(
  jsonlite::toJSON(
    unclass(waiting_world),
    auto_unbox = FALSE,
    null = 'null',
    digits = NA
  ),
  file.path(output_dir, 'waiting.json')
)

# 4. Overdispersed negative binomial count world
set.seed(1024)
line_speed <- rep(seq(20, 60, length.out = 18), 4)
defects_data <- data.frame(
  line_speed,
  defects = rnbinom(
    length(line_speed),
    mu = exp(0.4 + 0.045 * (line_speed - 20)),
    size = 3.5
  )
)
nb_path <- file.path(output_dir, 'world-negbinomial-fit.rds')
if (!file.exists(nb_path)) {
  nb_fit <- brm(
    defects ~ line_speed,
    data = defects_data,
    family = negbinomial(),
    prior = c(
      prior(normal(1, 1), class = Intercept),
      prior(normal(0, 0.2), class = b),
      prior(gamma(2, 0.5), class = shape)
    ),
    chains = 4,
    iter = 2000,
    warmup = 1000,
    seed = 1024,
    control = list(adapt_delta = 0.99),
    refresh = 0
  )
  saveRDS(nb_fit, nb_path)
}
nb_fit <- readRDS(nb_path)
nb_world <- inspect_model(
  nb_fit,
  scenarios = data.frame(line_speed = seq(10, 80, by = 2)),
  varying = 'line_speed',
  units = c(line_speed = 'units/minute'),
  outcome_units = 'defects',
  title = 'Line defects: an overdispersed count world',
  scope = 'Fictional independent inspection batches under a fixed tooling setup. Fit at 20–60 units/minute; other speeds explore extrapolation.',
  source = 'Synthetic teaching data: 72 batch counts generated with seed 1024 from a negative binomial model (shape 3.5). Not measurements of a real line.',
  assumptions = 'Analyst interpretation: expected defects grow exponentially with line speed and batch counts are overdispersed relative to Poisson variation. No causal intervention effect is established.',
  training_range = c(20, 60),
  threshold = 10,
  lower_bound = 0,
  draws = 400,
  seed = 47
)
writeLines(
  jsonlite::toJSON(
    unclass(nb_world),
    auto_unbox = FALSE,
    null = 'null',
    digits = NA
  ),
  file.path(output_dir, 'negbinomial.json')
)

# 5. Smooth nonlinear spline response world
set.seed(1025)
smooth_temp <- rep(seq(15, 45, length.out = 24), 3)
smooth_data <- data.frame(
  temperature = smooth_temp,
  yield = 55 +
    22 * exp(-((smooth_temp - 31) / 8)^2) +
    4 * sin((smooth_temp - 15) / 5) +
    rnorm(length(smooth_temp), 0, 2.5)
)
smooth_path <- file.path(output_dir, 'world-smooth-fit.rds')
if (!file.exists(smooth_path)) {
  smooth_fit <- brm(
    yield ~ s(temperature, k = 6),
    data = smooth_data,
    family = gaussian(),
    prior = c(
      prior(normal(65, 15), class = Intercept),
      prior(normal(0, 5), class = b),
      prior(exponential(0.5), class = sds),
      prior(exponential(0.3), class = sigma)
    ),
    chains = 4,
    iter = 2500,
    warmup = 1250,
    seed = 1025,
    control = list(adapt_delta = 0.995),
    refresh = 0
  )
  saveRDS(smooth_fit, smooth_path)
}
smooth_fit <- readRDS(smooth_path)
smooth_world <- inspect_model(
  smooth_fit,
  scenarios = data.frame(temperature = seq(10, 55, by = 1.5)),
  varying = 'temperature',
  units = c(temperature = 'degC'),
  outcome_units = '%',
  title = 'Reactor yield: a smooth spline world',
  scope = 'Fictional independent reactor runs under a fixed catalyst load. Fit at 15–45 degC; outside that range spline extrapolation widens rapidly.',
  source = 'Synthetic teaching data: 72 runs generated with seed 1025 from a peaked nonlinear mean with Gaussian SD 2.5%. Not real process measurements.',
  assumptions = 'Analyst interpretation: mean yield varies smoothly with an interior optimum and common residual variability. Extrapolating a penalized spline beyond the observed span is fragile.',
  training_range = c(15, 45),
  threshold = 70,
  lower_bound = 0,
  draws = 400,
  seed = 47
)
writeLines(
  jsonlite::toJSON(
    unclass(smooth_world),
    auto_unbox = FALSE,
    null = 'null',
    digits = NA
  ),
  file.path(output_dir, 'smooth.json')
)

# 6. Binomial cohort conversion rate world
set.seed(1026)
discount <- rep(seq(0, 20, by = 2.5), each = 5)
eligible <- sample(c(100L, 140L, 180L, 220L), length(discount), replace = TRUE)
conversion_data <- data.frame(
  discount,
  eligible,
  purchases = rbinom(
    length(discount),
    size = eligible,
    prob = plogis(-2.1 + 0.11 * discount)
  )
)
conv_path <- file.path(output_dir, 'world-conversion-fit.rds')
if (!file.exists(conv_path)) {
  conv_fit <- brm(
    purchases | trials(eligible) ~ discount,
    data = conversion_data,
    family = binomial(),
    prior = c(
      prior(normal(-2, 1), class = Intercept),
      prior(normal(0, 0.3), class = b)
    ),
    chains = 4,
    iter = 2000,
    warmup = 1000,
    seed = 1026,
    control = list(adapt_delta = 0.99),
    refresh = 0
  )
  saveRDS(conv_fit, conv_path)
}
conv_fit <- readRDS(conv_path)
conversion_world <- inspect_model(
  conv_fit,
  scenarios = data.frame(discount = seq(0, 30, by = 1), eligible = 150L),
  varying = 'discount',
  units = c(discount = '%', eligible = 'visitors'),
  outcome_units = 'conversion rate',
  title = 'Cohort conversion: a binomial rate world',
  scope = 'Fictional independent visitor cohorts of 150 eligible visitors under a fixed checkout flow. Fit at 0–20% discount; higher discounts explore extrapolation.',
  source = 'Synthetic teaching data: 45 cohorts generated with seed 1026 from a logistic binomial model. Not real customer data.',
  assumptions = 'Analyst interpretation: cohort conversion odds rise log-linearly with discount without extra-binomial overdispersion. Observational discounts do not establish a causal uplift.',
  training_range = c(0, 20),
  threshold = 0.25,
  scale = 'proportion',
  draws = 400,
  seed = 47
)
writeLines(
  jsonlite::toJSON(
    unclass(conversion_world),
    auto_unbox = FALSE,
    null = 'null',
    digits = NA
  ),
  file.path(output_dir, 'conversion.json')
)

# 7. Hierarchical grouped world with explicit Prediction level
set.seed(1027)
sites <- paste('Site', LETTERS[1:6])
site_offsets <- c(-6.2, -2.5, -0.4, 1.3, 3.1, 4.7)
grouped_temp <- rep(seq(20, 40, length.out = 15), times = length(sites))
grouped_site <- rep(sites, each = 15)
grouped_data <- data.frame(
  temperature = grouped_temp,
  site = factor(grouped_site, levels = sites),
  strength = 62 +
    site_offsets[match(grouped_site, sites)] +
    0.7 * (grouped_temp - 30) +
    rnorm(length(grouped_temp), 0, 2.5)
)
grouped_path <- file.path(output_dir, 'world-grouped-fit.rds')
if (!file.exists(grouped_path)) {
  grouped_fit <- brm(
    strength ~ temperature + (1 | site),
    data = grouped_data,
    family = gaussian(),
    prior = c(
      prior(normal(60, 15), class = Intercept),
      prior(normal(0, 2), class = b),
      prior(exponential(0.25), class = sd),
      prior(exponential(0.3), class = sigma)
    ),
    chains = 4,
    iter = 2500,
    warmup = 1250,
    seed = 1027,
    control = list(adapt_delta = 0.995),
    refresh = 0
  )
  saveRDS(grouped_fit, grouped_path)
}
grouped_fit <- readRDS(grouped_path)
grouped_world <- inspect_model(
  grouped_fit,
  scenarios = data.frame(
    temperature = seq(10, 55, by = 1.5),
    site = 'Unseen site'
  ),
  varying = 'temperature',
  units = c(temperature = 'degC', site = 'production site'),
  outcome_units = 'MPa',
  title = 'Multi-site coating strength: a new-site hierarchical world',
  scope = 'Fictional coating preparations across exchangeable production sites. Predictions target an unseen site (Prediction level: site = new_group, sample_new_levels = "gaussian").',
  source = 'Synthetic teaching data: 90 preparations across 6 sites generated with seed 1027 (between-site SD ~4 MPa, within-site SD 2.5 MPa). Not real coating data.',
  assumptions = 'Analyst interpretation: temperature slope is shared across sites while baseline strength varies normally across sites. Site exchangeability for a new site is an explicit modeling assumption.',
  training_range = c(20, 40),
  threshold = 60,
  lower_bound = 0,
  group_scope = 'new_group',
  sample_new_levels = 'gaussian',
  draws = 400,
  seed = 47
)
writeLines(
  jsonlite::toJSON(
    unclass(grouped_world),
    auto_unbox = FALSE,
    null = 'null',
    digits = NA
  ),
  file.path(output_dir, 'grouped.json')
)

# 8. Cumulative ordinal rating world (3D category probabilities)
set.seed(1028)
dose <- rep(seq(1, 10, length.out = 20), 6)
latent <- 0.55 * (dose - 5.5) + rlogis(length(dose))
rating <- ordered(
  cut(
    latent,
    breaks = c(-Inf, -1.5, 0, 1.5, Inf),
    labels = c('poor', 'fair', 'good', 'excellent')
  ),
  levels = c('poor', 'fair', 'good', 'excellent')
)
ordinal_data <- data.frame(dose, rating)
ordinal_path <- file.path(output_dir, 'world-ordinal-fit.rds')
if (!file.exists(ordinal_path)) {
  ordinal_fit <- brm(
    rating ~ dose,
    data = ordinal_data,
    family = cumulative(),
    prior = c(
      prior(normal(0, 2.5), class = Intercept),
      prior(normal(0, 1), class = b)
    ),
    chains = 4,
    iter = 2000,
    warmup = 1000,
    seed = 1028,
    control = list(adapt_delta = 0.99),
    refresh = 0
  )
  saveRDS(ordinal_fit, ordinal_path)
}
ordinal_fit <- readRDS(ordinal_path)
ordinal_world <- inspect_model(
  ordinal_fit,
  scenarios = data.frame(dose = seq(0, 12, by = 0.5)),
  varying = 'dose',
  units = c(dose = 'mg'),
  outcome_units = 'ordered rating',
  title = 'Formulation rating: a cumulative ordinal world',
  scope = 'Fictional sensory panel ratings (poor < fair < good < excellent) across independent formulation doses. Fit at 1–10 mg.',
  source = 'Synthetic teaching data: 120 ordered ratings generated with seed 1028 from a proportional-odds cumulative logit model. Not real panel ratings.',
  assumptions = 'Analyst interpretation: higher dose shifts latent acceptability linearly under proportional odds across category cutpoints. Proportional odds should be checked against category-specific behavior.',
  training_range = c(1, 10),
  threshold_category = 'good',
  draws = 400,
  seed = 47
)
writeLines(
  jsonlite::toJSON(
    unclass(ordinal_world),
    auto_unbox = FALSE,
    null = 'null',
    digits = NA
  ),
  file.path(output_dir, 'ordinal.json')
)

# 9. Submodels of a pilot process with two predictors that move together.
# This also needs projpred 3.1 or later. It refits the model once for each site.
set.seed(12)
pilot_data <- data.frame(
  site = factor(rep(paste('Site', LETTERS[1:12]), each = 8)),
  oven = 180 + 5 * rnorm(96),
  flow = 12 + 2 * rnorm(96)
)
pilot_data$probe <- pilot_data$oven + rnorm(96)
pilot_data$yield <- 50 +
  0.6 * (pilot_data$oven - 180) +
  0.15 * (pilot_data$flow - 12) +
  rnorm(12, sd = 2)[pilot_data$site] +
  rnorm(96, sd = 1.5)
pilot_path <- file.path(output_dir, 'world-pilot-fit.rds')
if (!file.exists(pilot_path)) {
  pilot_fit <- brm(
    yield ~ oven + flow + probe + (1 | site),
    data = pilot_data,
    family = gaussian(),
    prior = c(
      prior(normal(50, 20), class = Intercept),
      prior(normal(0, 1), class = b),
      prior(exponential(0.5), class = sd),
      prior(exponential(0.5), class = sigma)
    ),
    chains = 4,
    iter = 2000,
    warmup = 1000,
    seed = 12,
    control = list(adapt_delta = 0.99),
    refresh = 0
  )
  saveRDS(pilot_fit, pilot_path)
}
pilot_fit <- readRDS(pilot_path)
pilot_world <- inspect_model(
  pilot_fit,
  scenarios = data.frame(
    oven = seq(168, 192, by = 3),
    flow = 12,
    probe = 180,
    site = 'New site'
  ),
  varying = 'oven',
  units = c(oven = 'degC', flow = 'L/min', probe = 'degC', site = 'site'),
  outcome_units = 'grams',
  title = 'Pilot yield',
  scope = 'Fictional pilot runs at exchangeable sites under a fixed recipe. Predictions target an unseen site.',
  source = 'Synthetic teaching data: 96 runs at 12 sites generated with seed 12. Only the oven temperature, the flow and the site affect the yield. The probe follows the oven temperature within about 1 degC. Not measurements of a real process.',
  assumptions = 'Analyst interpretation: each predictor has a straight-line effect, and sites differ only in their average yield. No causal interpretation has been established.',
  threshold = 50,
  lower_bound = 0,
  group_scope = 'new_group',
  draws = 200,
  seed = 47
)
pilot_comparison <- compare_submodels(
  pilot_fit,
  pilot_world,
  validation_scheme = 'kfold',
  group = 'site',
  k = 12,
  predictor_costs = c(oven = 40, flow = 5, probe = 2, site = 0),
  cost_units = 'USD for each run',
  seed = 47
)
pilot_submodel <- project_submodel(
  pilot_fit,
  pilot_world,
  pilot_comparison,
  size = 2,
  seed = 47
)
pilot <- list(
  pilot = pilot_world,
  'pilot-comparison' = pilot_comparison,
  'pilot-submodel' = pilot_submodel
)
for (name in names(pilot)) {
  writeLines(
    jsonlite::toJSON(
      unclass(pilot[[name]]),
      auto_unbox = FALSE,
      null = 'null',
      digits = NA
    ),
    file.path(output_dir, paste0(name, '.json'))
  )
}

# Reopen a fitted starting model with readRDS().
# Example: fit <- readRDS(file.path(output_dir, 'world-linear-fit.rds'))
# All generated worlds are ready for suppose_app(model = ...).
