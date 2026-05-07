# Baserunning Run Value

An open-source metric for evaluating MLB baserunner performance on extra base opportunities, built using publicly available Statcast data.

**Authors:** Lucca Ferraz, Savan Patel — Rice University

---

## Contents

| File | Description |
|------|-------------|
| `paper.pdf` | Full write-up with methodology, figures, and results |
| `baserunning_project.r` | R source code for data processing, modeling, and analysis |

---

## Overview

Statcast maintains a proprietary Extra-Base Probability model used to evaluate baserunning value, but the inputs and methodology are not publicly available. This project approximates that model using only publicly available data, producing two interpretable metrics:

- **Total extra base run value** — how much value a runner adds relative to the average MLB baserunner, regardless of speed
- **Decision-making run value** — how well a runner maximizes his value given his physical abilities

---

## Data

All data sourced from Baseball Savant for the 2025 season:

- Statcast event-level data for all extra base opportunities (singles and doubles with a runner on first; singles with a runner on second)
- Pitch-level data: launch angle, exit velocity, ball landing location
- Baserunner sprint speed and outfielder arm strength from Baseball Savant leaderboards
- MLB average fielder positioning data as a proxy for event-level fielder location (not publicly available)

---

## Methods

Two XGBoost classifiers are trained:

1. **P(Attempt)** — probability that the runner attempts to take an extra base
2. **P(Success | Attempt)** — probability of a successful advance given an attempt

Each classifier is fit twice: once with runner sprint speed included, and once without. This produces two distinct interpretations of runner value.

The probability of a successful extra base attempt is:

```
P(SuccessfulAttempt) = P(ExtraBaseAttempt) × P(Success | ExtraBaseAttempt)
```

Run value added is computed by comparing the actual post-play run expectancy to the weighted average of three possible outcomes — the runner holds, the runner advances successfully, or the runner is thrown out — using model-estimated probabilities as weights.

**Predictor variables include:** runner sprint speed, fielder arm strength, runner starting base, base-out state, inning, exit velocity, launch angle, ball landing coordinates, ball distance to each base, and ball distance to average fielder starting position.

---

## Results

**Top performers (ignoring speed, 2025):** Otto Lopez (+10.4), Corbin Carroll (+10.4), Elly De La Cruz (+9.5), Marcus Semien (+9.4), Ernie Clement (+9.1)

**Bottom performers (ignoring speed, 2025):** Alejandro Kirk (−4.6), Nathaniel Lowe (−2.2), Alec Bohm (−2.1), Eugenio Suárez (−2.1), J.P. Crawford (−2.0)

Results are broadly consistent with Statcast's leaderboard — Carroll and De La Cruz rank near the top in both, and Kirk ranks last in both. The decision-making leaderboard (including speed) reveals that De La Cruz still has room to improve relative to his physical potential, while Kirk's poor overall ranking is driven more by speed limitations than poor instincts.

Top predictors of successful extra base attempts: runner sprint speed, ball landing location, exit velocity, arm strength, and ball distance from fielder.

---

## Limitations

- Event-level fielder positioning data is not publicly available; average positioning is used as a proxy
- Runner advancement on sacrifice flies and tag-up opportunities are not included
- Model is trained on 2025 data only; multi-year analysis could improve stability

---

## Data Source

Baseball Savant / Statcast via the `baseballr` package
