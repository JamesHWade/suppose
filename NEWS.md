# suppose (development version)

* Open a reviewed migration, batch or study plan in `suppose_app()` to see the choice and the reviewer's reason in chat. The assistant can show saved comparisons and corrected readings inline. Explore a different staffing assumption alongside the saved one without changing the record.

* In the migration example, open **Workspace** to see when a staffing check could change a launch decision. `compare_migration()` and `record_migration_choice()` keep the recommendation and your reasons for choosing a different course together (#22).

* Campaign owners can preview and record a new decision after a verified correction. History keeps both revisions and their evidence. The host must enable recording with `history$allow_record = TRUE` (#23).

* In a linked investigation, choose **History** and select a decision to check its original evidence and any correction. You can save the investigation and the selected review in one offline file.

* In `suppose_app()`, open a synthetic chromatography report with its separate decision receipt. Decision history shows what informed the choice and keeps it visible if a later correction fails its checks (#23).

* `record_support()` saves a synthetic blind measurement result with the frozen belief, planner choice and outcome. Each record permits one result per offer, including failed runs. `read_record()` can also reopen earlier `nmr-blind-*/1` results that predate planner approval.

* `commit_support()` freezes starting weights and per-experiment outcome probabilities for a `blind-measurement-offer/1` menu, and `update_support()` updates the weights from one `blind-measurement-outcome/1` result and retains its receipt reference. The simulator verifies approval with the planner before revealing the result. The result shows how well each candidate predicted the outcome beside its relative support. Only files marked synthetic are accepted.

* Preview synthetic coating reports and attach them to the reviewed choice. The record retains both versions of a correction and counts repeated readings separately from independent preparations (#23).

* `planner_review()` prepares a reviewed choice for a specific campaign. `inspect_planner_receipt()` checks the returned link against the original review without changing the record (#21).

* `design_regression()` now explains whether feasibility, the repeat budget, or cost ruled out a measurement. The workbench hides outdated scores when the record or settings change (#22).

* The conversation workbench now requires Deputy 0.0.0.9009 or later, up from 0.0.0.9002. Older versions could crash R in a Shiny app after a tool error. Install the current Deputy from GitHub, because the first builds numbered 0.0.0.9009 don't have the fix.

* `suppose_app()` no longer requires `ggdist` or `plotly` to start. Two-condition prior intervals, quantile dotplots, update intervals, and regression sensitivity intervals draw with ggplot2 when `ggdist` is absent, and the interactive Explore tab shows an install note when `plotly` is absent.

* Starting `suppose_app()` without a chat connection now notes on the welcome screen that it is running in local guide mode. When `OPENAI_API_KEY`, `ANTHROPIC_API_KEY`, `GOOGLE_API_KEY`, or `GEMINI_API_KEY` is set (and `ellmer` and Deputy are installed), the model picker offers direct connection buttons without restarting R.

* The Record drawer groups sections under Expectations, Data and models, Checks and plans, and Trail and files, with a status strip, section counts, a desktop Widen toggle, and a waiting-item count on the footer Record button. Downstream method panels stay hidden until their prerequisites enter the record or you open them with a slash command, a chat draft, or **Show all methods**. Worked examples open straight to their Record panel, and applied interpretation cards link directly to **Review and accept**.

* Table import lists detected CSV column names and types before preview. Chat-driven guiding questions render as selectable cards, the footer shows when sandboxed Console, R, or Shell is enabled, exported JSON files use the record name and date, and `/world`, `/import`, `/files`, and `/examples` join the slash commands. Stale system-prompt notes about regression tests and automatic saving are fixed.

* Model worlds shades each numeric predictor's fitting range on the scenario slider, marks extrapolation beside the readout, groups models from your record above bundled examples, steps through saved draws on the client with Play and Pause without resampling, and shows the active model and scenario inside the review box.

* `design_regression()` and `sensitivity_regression()` now compute exact normal/inverse-gamma contrast variance reduction and two-action expected value of sample information directly in Suppose, removing the `alloptr` dependency. `DESCRIPTION` points `mcp.console` to `github::posit-dev/mcp-console/r`.

* Added a guide for rates and forecasts (`rates-and-forecasts`), updated the pkgdown home page, README, and guides for model worlds, submodels, rates, and the sandboxed Console, and updated the workbench install recipe for `patchwork` and optional `ggdist`/`plotly`.

* Chat can also offer you a table that code prepared in the sandboxed Console. A cleaned table of measurements opens in **Import a table** with its columns mapped, and predictors for measurements you already have appear under **Files from the sandbox**. You can correct the units, the source and the mapping before you add a table. The record says whether you changed it, and which code was running when the file last changed.

* A table waiting in **Import a table** is no longer cleared when something else enters the record, such as a saved analysis.

* Chat can offer you a model snapshot, or a comparison of submodels, that code made in the sandboxed Console. It appears under **Files from the sandbox** in the Record drawer, with a plot, its limitations, and the code that was running when the file last changed. Nothing enters the record until you add it. The record then keeps where it came from: the file and its hash, the code, your words, and who added it. Suppose checks every file before it shows it, and never opens `.rds` files. Records that hold an added file use schema 19, which earlier versions of Suppose cannot read.

* Code in the sandboxed Console can now make files for you, such as a cleaned table. It writes them to one new folder under `.suppose/console` in the working folder. Your other files stay read-only. Closing the conversation removes the folder.

* Chat shows the output and plots of code that ran in the sandboxed Console, in order, with the code under **Details**. Until now it only said that code had run.

* **Saved analyses** in the workbench now keeps everything that chat runs in the sandboxed Console, in R, Python or SQL, beside what it runs with Deputy. Each entry shows the language, whether a sandbox limited the code, the code, and its output and plots in order. A cell that takes several calls is one entry. `record_analysis()` accepts these executions too, and records with earlier analyses still open.

* The Tools window says whether the sandboxed Console can run on your computer: whether it is installed, which version, and whether its sandbox starts. When it is not installed, the window shows how to install it. Turning it on turns **Run R code** off, so that code does not run outside the sandbox by accident. The **Request** form now handles Console's typed inputs, and long tool descriptions open from their first sentence.

* Opening Tools in the workbench before a model is connected no longer ends the session.

* Sandboxed code in the workbench can read the data attached to your record: measurements, predictors, cohort results and a summary of the rest. Suppose writes read-only copies to `.suppose/console` in the working folder, brings them up to date before each cell, and removes them when the conversation closes. A changed copy cannot change the record.

* Chat can run R, Python and SQL in an operating-system sandbox. Install [mcp.console](https://posit-dev.github.io/mcp-console/r/) and turn on the new `console` bundle, under Tools or in `suppose_agent()`. Code cannot change your files or use the network, the usual places for keys are blocked, and objects last until the conversation closes. The workbench stays usable while a long cell runs, and Stop interrupts it. The `r` bundle, which has no sandbox, still works without anything extra to install.

* The workbench has a panel for comparisons of submodels, opened with `/submodels`. It shows how the reference model was checked, what each smaller model loses and saves, and which predictors could stand in for each other. One button opens Model worlds with a smaller model beside the reference model. You record what you decide, with a reason. Nothing is chosen for you, not even the size that projpred suggests.

* `suppose_projection_example()` opens a comparison of submodels made with brms and projpred from synthetic pilot runs, together with the model and one of its submodels. You can plot it, compare the two models and record a decision without installing brms, projpred or Stan.

* `record_projection()` also records what you decided after a comparison of submodels: a smaller model or the reference model, why, and who decided. It can keep the smaller model's snapshot with the decision. The size that projpred suggests is never recorded for you, earlier decisions stay, and the record says when the comparison did not score the terms you chose. Chat and `record_summary()` show comparisons with the decisions about them.

* `plot_projection()` draws a comparison of submodels in three ways: how much each size loses, whether the folds agree on the order of the predictors, and what the predictors cost to measure. Each plot has a text description of everything it shows.

* `project_submodel()` shows what a smaller version of a brms model predicts. You choose its terms from a comparison made by `compare_submodels()`. The result is a snapshot of the same scenarios, so `plot_model_world()` can draw it beside the reference model and `record_model_implication()` can review it. It lists what the submodel leaves out and what that does to its predictions.

* Long captions under model-world plots now wrap instead of running off the page.

* `compare_submodels()` asks how well a checked brms model still predicts with fewer predictors, using projpred 3.1 or later. It accepts every outcome family that `inspect_model()` does, and censored outcomes. You choose what is left out: single observations, whole groups, blocks of time, or your own folds. The search is repeated in every fold. The result can add up what the predictors cost to measure, and lists predictors that could stand in for each other. `record_projection()` keeps it beside the model's snapshot. Records that hold one use schema 18, which earlier versions of Suppose cannot read.

* `inspect_model()` gives a fit the same model fingerprint after you save and load it, or add a criterion to it with `brms::add_criterion()`. The fingerprint now covers the draws, Stan program, formula, family and data, not the R object that holds them.

* `suppose_worked_example("migration")` follows an invented migration service from a belief to three tested forecasts: one with every outcome known, one with outcomes missing, and one where the offer changed. It is also under Examples in the workbench.

* Chat can fill in the forms for a belief about a rate, a scenario, and a forecast to freeze. It uses only numbers you stated, in your own words, and asks how sure you are instead of assuming it. It cannot keep, freeze or assess anything, or confirm for you that nobody has seen the outcomes. What you keep also holds the original suggestion, through the new `form_draft` argument of `record_rate()` and `commit_forecast()`.

* When chat prepares one form, the workbench no longer offers earlier suggestions for other forms again, or reports edits you did not make while chat was working.

* The workbench has a drawer for rates, opened with `/forecast`. It turns a stated range into a belief, explores scenarios, attaches cohort results from a CSV file, and learns from them. It also freezes a forecast, once you confirm that people decide independently and that nobody has seen the outcomes, and assesses it after the deadline. A CSV to fill in already holds the wording of the forecast. Each step shows a preview, and nothing enters the record until you keep it.

* `plot_rate()` shows what a belief, an update or a scenario implies: how well the underlying rate is known, and how far one cohort could fall from it by chance. `plot_forecast()` shows a frozen forecast with what happened. Unknown outcomes appear as the range from the worst to the best case, and a different cohort is marked as not compared. Every kind of result differs in shape or line as well as in color.

* `commit_forecast()` freezes a forecast of a cohort before its outcomes exist: who, what offer, how many, by when, and how it will be judged. It can rest on a belief, an update, or a model world of a yes-or-no outcome. A rate scenario cannot be frozen.

* `assess_forecast()` compares a frozen forecast with every result its source has provided, once the deadline has passed. If some outcomes are not known, it gives the exact worst and best case, and says whether the answer already holds either way. Results about a different population, offer or period are flagged, and count neither for nor against the forecast. Interviews and results seen before cannot be used. Records that hold forecasts use schema 17, which earlier versions of Suppose cannot read.

* `import_cohorts()` reads results from people or accounts, as totals for each cohort or one row for each unit, with no laboratory columns. It keeps what people did apart from what they said: interviews and surveys stay in the record but can never update a rate or test a claim about behavior.

* `update_rate()` learns from cohort results exactly and leaves the original belief unchanged. It reports results that surprise the belief, cohorts that differ by more than chance, and outcomes that are not known yet. `record_cohorts()` and `record_rate()` keep results, beliefs, updates and scenarios in the record. Records that hold them use schema 16, which earlier versions of Suppose cannot read.

* `rate_judgment()` and `rate_prior()` turn what someone expects of a rate, such as the share of accounts that buy, into a Beta distribution, and report how well it matches the answer. `predict_rate()` shows what the belief implies for a cohort of any size. It separates doubt about the rate from chance variation in the cohort, and compares two offers by difference and by relative lift. `rate_scenario()` answers a what-if question, which is kept apart from a forecast. Nothing is sampled, so results do not vary between runs.

* `inspect_model()` accepts models of several outcome categories: `cumulative()` for ordered ones and `categorical()` for unordered ones. The workbench plots each category's probability and summarizes the chance of reaching a category, or of a chosen one. `suppose_model_example("ordinal")` is an example.

* `inspect_model()` accepts `cens()` and `trunc()`. Predictions for censored data describe the outcome itself, and the plot marks which fitting observations were censored. Predictions for truncated data stay inside the bounds.

* `inspect_model()` accepts `ar()`, `ma()`, `arma()` and `cosy()` terms, once `autocor_scope` says what a prediction describes: one correlated path through the scenarios, or outcomes with the correlation left out.

* `inspect_model()` accepts group-level terms such as `(1 | site)`, once `group_scope` says whether predictions are for an observed group, a new one, or the population mean. Each simulated experiment in a new group stays in that one group. `suppose_model_example("grouped")` predicts for a new site.

* `inspect_model()` accepts categorical predictors, held fixed or varied. The plot of a varied one shows separate levels, with no line between them.

* `inspect_model()` accepts yes-or-no outcomes (`bernoulli()`) and events out of a known total (`binomial()` with `trials()`), shown as counts or proportions. For yes-or-no outcomes the workbench reports how uncertain the probability is, separately from the simulated 0s and 1s. `suppose_model_example("conversion")` is an example.

* `inspect_model()` accepts Student-t, Gamma, Beta, Poisson and negative binomial models, `s()` smooths, nonlinear formulas, and formulas for other parameters such as `sigma`. `suppose_model_example()` has two new examples, `"negbinomial"` and `"smooth"`.

* Records that contain one of these models use schema 15, which earlier versions of Suppose cannot read. Other records are saved as before.

* `outcome_transform()` fits a regression to a log, square-root or Box-Cox transform of a strictly positive outcome. Leave-one-out scores stay on the original outcome scale, so transformed and untransformed models can be compared, and predictions are reported in original units. A learned Box-Cox power is estimated again inside every leave-one-out fold.

* A fit with a learned power warns when its prior was written for another scale, because such a prior can decide the comparison by itself.

* `plan_regression_test()`, `sensitivity_regression()` and `design_regression()` accept models with derived features. Planned settings, contrasts and candidates use the original measured columns, and a setting outside a feature's domain is refused before anything is frozen.

* The regression drawer and the assistant can propose, compare and retain models with derived features, including one that replaces a predictor, such as log(duration) in place of duration.

* `plot_regression(view = "disagreement")` shows where two fitted models predict different means, and names the values at which any other predictors are held.

* Predictive checks now look for curvature and pairwise interactions that a model leaves out. Residual checks flag only a pattern stronger than the model reproduces.

* Suppose counts the regressions retained on each dataset and warns when repeated leave-one-out comparisons make the best score look better than it is.

* `regression_prior()` now takes a `baseline` model and an optional `extended` model, each built with `regression_model()`, instead of one ordered set of predictors. A model can use one to five measured predictors and up to eight terms.

* Regressions can include reviewed derived features: `feature_interaction()`, `feature_quadratic()`, `feature_log()`, `feature_sqrt()`, `feature_reciprocal()` and `feature_arrhenius()`. Each needs a scientific rationale. Their constants come from predictor values and never from outcomes, and `predict_regression()` still takes the original columns in the original units.

* `regression_prior()` reports what the priors imply at low and high values of an interacting predictor, and in each half of a curved predictor's range. When two models are not nested, it reports both.

* Regressions saved by earlier versions still open, predict, and continue in the workbench.

* The conversation workbench now requires Deputy 0.0.0.9002 or later, declared in DESCRIPTION. Suppose no longer checks at run time which Deputy functions exist, and an `agent_factory` used with an older Deputy stops with a message naming the version it needs.

* `record_analysis()` accepts a Deputy execution record with fields beyond those its version 1 format defines, and stores only the version 1 fields, so every retained analysis keeps the same shape. Before, any field Deputy added to that format would have made every analysis fail to record. A record missing a version 1 field, or with another schema version, is still refused; the error now names the missing fields.

* The workbench no longer lists Deputy's result reader on the Tools dialog's Request tab. The assistant can still read large tool results that Deputy saved outside the conversation, including after the agent is rebuilt.

* `record_summary()` returns the plain-data summary of a record that `suppose inspect --json` prints. The command-line app no longer calls internal functions.

* The workbench needs shinychat 0.5.0 or later, now on CRAN, instead of a development snapshot. Deputy is declared as a GitHub remote so a full install can resolve it. Tests skip, rather than fail, when a suggested package is missing.

* `suppose_app()` no longer keeps conversation history unless you choose a folder with `history_dir` or the `suppose.history_dir` option. It used to default to `.suppose/conversations` in the working directory, where every session of the app, including other people's sessions in a deployed app, could list and reopen every saved conversation and record.

* Inline interpretation decision cards now re-render only when their own state changes, instead of every card re-rendering whenever any card, the suggestion or the record changed. Reopening a conversation or starting a new one removes the cards it no longer shows, including their buttons and prior plots.

* A cancelled, failed or stopped response is no longer replayed to the model as its own reply. The placeholder stays in the visible transcript, but the agent's history now skips it when the workbench starts, reopens a saved record or conversation, or rebuilds the agent.

* The workbench's assistant can use its inquiry tools with current Deputy again. Deputy now lets a permission callback only narrow what a policy allows, and it treats a tool without annotations as destructive and open-world, so every inquiry tool was refused. The tools now declare their effects: reading the record and previewing a suggestion change nothing, and drafting stages a suggestion in the session without changing the record or reaching outside R.

* With a Deputy revision that provides `AskUserDeferred()`, the workbench agent can ask one to three guiding multiple-choice questions through Deputy's `ask_user` tool. They appear as an inline chat card. Selected options and the person's own words are sent as their next message, so proposals can quote them. Cards persist with conversation history and stop waiting once the conversation moves on. Without that Deputy revision the tool and its prompt guidance are omitted.

* The workbench's Model worlds walkthrough links coherent model draws, future outcomes, scenario comparisons and attributed interpretation reviews. Three synthetic examples open without brms or a model provider. Saved records support schema 14.
* `inspect_model()` creates portable prediction snapshots from supported univariate brms fits, retaining formula, priors, scientific context, scenario settings and run provenance.
* `plot_model_world()` draws coherent response curves, simulated outcomes and optional model comparisons from a saved snapshot.
* `record_model_implication()` retains a separate claim, review, proposed challenge and exact scenario predictions without creating observations or numerical test commitments.
* `record_model_world()` makes a snapshot available to the inquiry without an interpretation review. An explicit `suppose_app(model = world)` starting model is retained this way.
* `suppose_model_example()` provides straight-line and curved coating models and a lognormal waiting-time model, with reproducible fitting code.

* The workbench can resume reviewed research plans, freeze and assess regression predictions, and review regression/design sensitivity through chat-assisted forms. Saved records support schema 13 and preserve earlier reviews and measurement corrections.
* `plan_regression_test()` and `commit_regression_test()` freeze exact future IDs, settings, collection assumptions and joint Student-t predictions. `record_regression_test_data()` retains future data and corrections; `assess_regression_test()` checks complete eligible cohorts without refitting.
* `research_design_settings()` restores reviewed candidates, targets, costs, budgets and preferences for a new comparison linked to its original plan.
* `sensitivity_regression()` solves supported joint-prior and likelihood perturbations exactly, comparing contrasts, noise, predictive checks and optional design rankings. Utility changes remain separate; `record_regression_sensitivity()` retains the review.
* Opening a saved conversation with automatic history enabled now uses shinychat's supported new-conversation operation.

* `suppose_worked_example()` provides four guided learning records, also available from Examples in the workbench. Examples open in separate sessions and cover qualitative inquiry, prior draws, a retrospective PlantGrowth update, and synthetic regression comparison.

* The workbench’s Possible outcomes view links prior means, future measurements and contrasts in reproducible realizations, with manual stepping, probability dots and exact threshold probabilities.

* `suppose_app()` and `suppose_example_app()` accept an ellmer chat object or constructor through `chat`. Object templates preserve provider and model configuration while creating fresh session state; existing factory arguments remain supported.

* Documentation now includes a concise introduction, eight task-oriented guides, evaluated statistical examples, and a redesigned pkgdown site.

* The workbench adopts the hex sticker's plum, lavender and cream palette, bold typography and fox mark; prior plots use matching colors.

* Chat can retry after cancellation without inheriting the earlier stop signal.
* The numerical example uses a keyboard-accessible correlation input, and saved-record upload feedback is visible beside the upload control on small screens.
* The CLI JSON inspection includes judgments, model references and research designs.

* `check_expectations()` and the workbench compare stated expectations with prior consequences, including explicit straight-line projections beyond elicited anchors. Unsupported judgments and the difference between mean uncertainty and batch variation remain visible.

* `record_model_reference()` retains attributed many-to-many claim/prior relationships separately from fitting and acceptance. Portable records now support schema 12.

* `judgment()` identifies reference conditions for comparisons and shape expectations. The workbench can review and retain these answers, ranges and explicit quantiles without fitting them; `record_judgment()` preserves the current candidate and earlier judgments.

* `design_regression()` compares next measurements using alloptr's exact Bayesian
  design engine. Chat can prepare targets, independent replicates, budgets and
  explicit costs/preferences for review. `record_research_design()` retains the
  planning choice and model limitations without executing or freezing a test.

* Chat can prepare one reviewed import from a pasted CSV with `draft_measurements`.
  **Import a table** maps outcomes and numeric predictors together, retains the
  original table and provenance, and protects manual edits and stale previews.
* Changing tools or models preserves Deputy's archived results through session
  transfer, fixing the reserved result-reader error when enabling R. Current
  record context is supplied automatically, and validation failures return compact
  messages without captured stack frames.
* Regression prior previews show the implied mean change across each predictor's
  observed range, making overly restrictive effect scales visible before fitting.
* Chat distinguishes unknown-noise regression from the older known-SD form,
  practical improvement from economic payoff, and applying a revision from
  accepting its interpretation as reviewed.

* Chat can prepare a regression prior form with `draft_regression`. The
  `/regression` flow reviews priors, fits unknown measurement noise, inspects
  predictive discrepancies, compares an added predictor, and retains a reasoned
  model choice (including neither) without replacing earlier results.
* `fit_regression()` performs exact normal/inverse-gamma inference and exact
  leave-one-out refits. Joint predictive checks report simulation uncertainty;
  borderline checks remain distinct from clear mismatch flags.
* `regression_predictors()` and `record_predictors()` link numeric predictor
  measurements to existing outcome IDs with source and unit provenance.
  `regression_prior()`, `plot_regression()`, `predict_regression()` and
  `record_regression()` support prior inspection, new-case predictions, visual
  checks and portable reviewed results.

* Chat now fills the model-extension and sensitivity forms through real tools,
  prepares previews, and preserves existing values for omitted fields. Suggested
  defaults are labeled; newer manual edits require an explicit replacement choice.
  Retained results preserve the original chat suggestion and reviewed settings.
* `compare_extension()`, `record_extension()` and `plot_extension()` compare one
  added predictor under a raw-unit and meaningful-change coefficient prior.
  `/extend` shows aligned predictions, new assumptions, optional implausible
  outcome probabilities, and a reviewed alternative alongside the original model.

* `sensitivity_analysis()`, `record_sensitivity()` and `plot_sensitivity()` compare
  prior strength and likelihood weight using exact normal calculations. The
  `/sensitivity` workbench flow previews and retains selected outputs, failed
  computations, exploratory assessment comparisons and actionable follow-ups.

* `commit_test()`, `assess_test()` and `plot_test()` freeze a future sample-mean
  comparison and retain its later assessments. The workbench adds `/test` and
  **A future test**, with preview/confirm controls, planned CSV templates,
  exposure and protocol checks, and explicit missing/deadline outcomes.

* R execution now uses Deputy's conversation-owned persistent process. Reopening,
  switching conversations, or changing the agent configuration starts fresh.
  Code, ordered output, static plots, and scientific input references remain in
  a portable analysis journal, independently of model context compaction.
* `update_prior()`, `record_update()` and `plot_update()` support analytic normal
  updates with positive known measurement SDs and explicitly independent units.
  The workbench previews and retains updates separately from the original prior,
  with distinct computation, prior-predictive and measurement-variation checks.
* Observation times may explicitly be `unknown` when a source does not document
  them. A reproducible retrospective PlantGrowth example exercises the full path.

- Prior cards and the Record drawer offer density, interval, and interactive
  exploration tabs. Plots regenerate from saved judgments when history opens.
- `plot_prior()` returns editable ggplot2 views, patchwork compositions, ggdist
  intervals, and optional Plotly widgets, with analytic uncertainty summaries.

- Prior elicitation now guides mean-interval and variability judgments. Inline
  and Record charts distinguish mean priors from future-measurement predictions.

- Model replies offer native shinychat next-step suggestions. Draft interpretations
  have inline Apply, Correct and Decline controls with persistent decision state
  and checks against stale drafts.

- `suppose_app()` adds a Tools modal for tool requests, optional Deputy file, web,
  R and shell bundles, execution limits, context settings and run activity.

- Inquiry tools now return explicit JSON, avoiding raw-list deprecation warnings
  in ellmer 0.5 while preserving their structured internal receipts.
- The measurements drawer previews CSV imports and retains them with the exact
  claim revision. Saved conversations and CLI inspection include measurements.
- `import_observations()` retains measurement provenance, missingness, potential
  duplicate rows, exposure, and explicit unit conversion.
- `record_observations()` attaches measurements without changing accepted claims
  and prevents duplicate source/measurement reuse. Bundles now support schema 4.


## First-session quality

* CLI inspection now includes qualitative meaning and review state. Prediction
  requests explain when a record has no numerical candidate.
* `apply_assistant_proposal()` accepts attributed reviewer corrections while
  preserving the exact original suggestion. Corrections clear numerical models
  and results from the new revision.
* `suppose_app()` separates assistant ideas from user expectations and assumptions,
  retains complete source statements, and provides a direct correction form.
  Pending suggestions must be resolved before accepting a retained revision.
* `suppose_app()` gives concrete help when a user cannot define an outcome,
  preserves hypothetical questions and negative expectations, and avoids
  irrelevant numerical-model explanations. Wording checks do not replace review.
* `suppose_app()` handles unknown model fields and tool-only responses, and keeps
  an existing suggestion unchanged during discussion or cancellation.

## Initial prototype

* First local prototype includes an R API, a Shiny workbench, and a Rapp CLI.
* `claim()` and `revise_claim()` retain original wording, attribution, scope,
  assumptions, and revision ancestry without requiring numerical beliefs.
* `fit_prior()` fits explicit mean quantiles for a two-condition normal model,
  reports mismatch, and exposes correlation and batch variation assumptions.
* `judgment()` retains quantitative, ambiguous, and qualitative answers with
  their intended meaning and information basis.
* `predict_prior()` returns seeded draws and exact normal contrast summaries.
* `record_revision()`, `accept_revision()`, `write_record()`, and `read_record()`
  preserve review history and stored computations in validated JSON bundles.
* `suppose_app()` supports manual inspection, correction, review, and reopen,
  with local guidance and optional ellmer suggestions through shinychat.

* Add `suppose_muse()` for opt-in Muse Spark Contributor inference through OpenRouter.
* Add reviewable assistant proposals for claims, judgments and assumptions, with
  source-quote checks and previews computed by the statistical APIs.
* Retain conversation, model and tool receipts in schema-2 bundles and link them
  to explicit acceptance. Schema-1 records remain readable.
* Reject stale proposals and late cancelled tool calls; retain a manual workflow
  when a model is unavailable.

* `suppose_app()` now starts with an empty conversation and a general inquiry
  record, with optional examples and analytical methods.
* `suppose_agent()` supplies a Deputy Agent directly to shinychat, with bounded
  inquiry tools, execution limits and retained run provenance.
* `accept_interpretation()` records agreement about meaning without requiring
  a numerical model. Numerical candidate acceptance remains distinct.
* `claim()` can retain qualitative expectations as well as assumptions and open
  questions. A changed problem cannot inherit an unrelated numerical model.
* `suppose_example_app()` preserves the detailed temperature demonstration as an
  optional worked example.
* Schema-3 bundles retain conversation history, including conversations that
  have not produced a numerical model. Earlier bundle versions remain readable.

* Give the empty conversation a welcome and editable starting prompts. Move the
  developing record into shinychat's resizable drawer, opened from the footer,
  with a suggestion-ready indicator and model details beside it.

* `suppose_app()` adds `/record`, `/model`, and `/help` for operating the app.
* `suppose_app()` adds model search and compact pricing, with filters and output
  limits under Advanced options. Model changes retain conversation and record
  state; run receipts identify their producing model.
