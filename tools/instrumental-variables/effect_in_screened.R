# Estimate the effect of screening in the screened women of a trial in which
# some invited women declined and nobody in usual care was screened.
#
# `women` has rows "screened", "declined", and "usual_care", and columns `women`
# (group size), `breast_cancer`, and `other` (deaths). Rates and effects are per
# 1,000 women. The 95% interval uses the delta method for the ratio of the
# effect of the invitation to the share screened.
effect_in_screened <- function(women) {
  invited <- colSums(women[c("screened", "declined"), ])
  usual <- unlist(women["usual_care", ])
  n <- invited[["women"]]
  risk <- invited[["breast_cancer"]] / n
  usual_risk <- usual[["breast_cancer"]] / usual[["women"]]
  share <- women["screened", "women"] / n
  effect <- (risk - usual_risk) / share
  both <- women["screened", "breast_cancer"] / n
  # Variance of (death - effect * screened) in one invited woman.
  invited_variance <- risk * (1 - risk) + effect^2 * share * (1 - share) -
    2 * effect * (both - risk * share)
  usual_variance <- usual_risk * (1 - usual_risk)
  variance <- invited_variance / n + usual_variance / usual[["women"]]
  error <- sqrt(variance) / share
  # Deaths among the women in usual care who would have accepted.
  would_come <- share * usual[["women"]]
  deaths <- usual[["breast_cancer"]] -
    women["declined", "breast_cancer"] * usual[["women"]] / n
  list(
    share = share,
    itt = 1000 * (risk - usual_risk),
    effect = 1000 * effect,
    lower = 1000 * (effect - stats::qnorm(0.975) * error),
    upper = 1000 * (effect + stats::qnorm(0.975) * error),
    would_come_deaths = deaths,
    would_come_rate = 1000 * deaths / would_come,
    screened_rate = 1000 * both / share,
    ratio = both / share / (deaths / would_come),
    other_invited = invited[["other"]] / n,
    other_usual = usual[["other"]] / usual[["women"]]
  )
}
