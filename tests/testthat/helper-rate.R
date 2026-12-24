adoption_claim <- function(threshold = 0.2) {
  claim(
    "At least 20% of eligible accounts will buy the migration service.",
    author = "Product lead",
    target = "Share of eligible accounts that buy within 60 days",
    scope = "Accounts on the legacy plan, offered the service at $5,000",
    threshold = threshold
  )
}

# A judgment that holds exactly the quantiles of Beta(alpha, beta).
beta_judgment <- function(
  alpha,
  beta,
  offer = "Migration at $5,000",
  probabilities = c(0.05, 0.95)
) {
  rate_judgment(
    offer,
    values = stats::qbeta(probabilities, alpha, beta),
    probabilities = probabilities,
    author = "Product lead",
    answer = "Synthetic"
  )
}

adoption_prior <- function(alpha = 8, beta = 32, ...) {
  rate_prior(adoption_claim(), beta_judgment(alpha, beta, ...))
}

two_offer_prior <- function(first = c(8, 32), second = c(9, 21)) {
  rate_prior(
    adoption_claim(),
    list(
      beta_judgment(first[1], first[2]),
      beta_judgment(second[1], second[2], offer = "Migration at $3,500")
    )
  )
}
