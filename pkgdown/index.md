# Suppose

<div class="suppose-hero">
<p class="suppose-eyebrow">An R package and local workbench for scientific inquiry</p>
<h2>Make beliefs explicit.<br>Explore what follows.</h2>
<p class="suppose-lead">Start with a hunch, a rate, or a fitted brms model. Put your assumptions into words and numbers, check what they imply, and keep the reasons you changed your mind.</p>
<p class="suppose-actions"><a class="btn btn-primary" href="articles/suppose.html">Get started</a>
<a class="suppose-secondary" href="articles/workbench.html">Open the workbench →</a></p>
</div>

<div class="suppose-paths">
<section><span class="suppose-step">01 / EXPRESS</span><h2>Start in your own words</h2>
<p>A belief can begin incomplete. Clarify what you would observe, what you are assuming, and what stays open before choosing a model.</p>
<a href="articles/suppose.html">Start with a belief →</a></section>
<section><span class="suppose-step">02 / INSPECT</span><h2>See what a model implies</h2>
<p>Turn expectations into predictions, or open a fitted <code>brms</code> model to step through simulated outcomes and compare smaller submodels.</p>
<a href="articles/model-worlds.html">Explore a model’s world →</a></section>
<section><span class="suppose-step">03 / REVISE</span><h2>Test without losing the trail</h2>
<p>Attach measurements or cohort results, freeze a prediction before outcomes exist, and keep every reviewed revision beside what came before.</p>
<a href="articles/rates-and-forecasts.html">Reason about a rate →</a></section>
</div>

## Start with a belief

A useful inquiry does not need a fitted model or an AI account:

```r
library(suppose)

belief <- claim(
  "A longer cure may make this coating more durable.",
  author = "Researcher",
  unresolved = "Does the improvement justify the extra time?"
)
record <- elicitation_record(belief)
```

[Continue with a revision and a portable record](articles/suppose.html),
or run `suppose_app()` to work through the question in conversation.

## Or start with a model

Explore eight bundled `brms` models and a `projpred` submodel comparison without
fitting anything or connecting a model provider:

```r
suppose_app(model = suppose_model_example("linear"))
```

All bundled models use synthetic data. [Bring your own `brms` fit or compare smaller submodels](articles/model-worlds.html).

## Choose a guide

| Your question | Guide |
|---|---|
| How do I work in chat or run sandboxed R, Python, and SQL? | [Work in conversation](articles/workbench.html) |
| What does a fitted `brms` model imply, and can it use fewer predictors? | [Explore a model’s world](articles/model-worlds.html) |
| What do my intervals imply about a difference? | [Inspect prior consequences](articles/prior-consequences.html) |
| What share of accounts will buy, and what can cohort results show? | [Reason about a rate](articles/rates-and-forecasts.html) |
| How do measurements update a belief? | [Learn from measurements](articles/measurements.html) |
| What is my first regression missing? | [Fit, check, and revise a regression](articles/regression.html) |
| Which next measurement is worth taking? | [Plan the next measurement](articles/research-design.html) |
| How do I freeze a prediction and check sensitivity? | [Continue, test, and challenge a plan](articles/research-loop.html) |
| How do I inspect bundles from the shell? | [Use the terminal](articles/terminal.html) |

Synthetic judgments and retrospective datasets are labeled explicitly in every
example. Code in the statistical guides executes during the site build.

## Install the development version

Suppose is in development and is not on CRAN. With access to the private
repository and GitHub authentication configured:

```r
pak::pak(c("JamesHWade/suppose", "ggplot2"), dependencies = NA)
```

[Workbench setup](articles/workbench.html#installation) lists the optional
Shiny, conversation, and sandboxed Console dependencies. Core record and
numerical operations work without an AI account.

<div class="suppose-principle">
<h2>A reviewed belief is a starting point</h2>
<p>Acceptance records a person's review. Predictions describe a model's consequences.
Neither establishes scientific truth. <a href="articles/methods.html">Read the methods and limits</a>.</p>
<p class="suppose-status">Development version · Intended-scientist acceptance remains open.</p>
</div>
