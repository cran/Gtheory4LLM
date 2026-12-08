## ----library----------------------------------------------------------------------------
library(Gtheory4LLM)
hs <- gt_example("hate_speech", coding = "numeric")

## ----design-----------------------------------------------------------------------------
hs_model <- score ~ item * evaluator * prompt +
  evaluator:prompt:temp + evaluator:prompt:temp:seed +
  item:evaluator:prompt:temp
pre <- gt_preflight(hs_model, hs$data, measured = "item")
pre$fitting_feasible

## ----fit--------------------------------------------------------------------------------
fit <- gt_fit(hs_model, hs$data, measured = "item")
gt_diagnostics(fit)$numerically_accepted

## ----summary----------------------------------------------------------------------------
v <- summary(fit)$variances
v[c("source", "variance", "std_error")]

## ----reliability------------------------------------------------------------------------
cols <- c("Erho2", "Erho2_lower", "Erho2_upper", "Phi")
subset(as.data.frame(gt_reliability(fit)), kind == "outcome")[cols]
subset(as.data.frame(gt_reliability(fit, fixed = "evaluator")),
  kind == "outcome")[cols]

## ----dstudy-----------------------------------------------------------------------------
grid <- expand.grid(evaluator = 1:4, prompt = 1:3, temp = 1, seed = 1:3)
screen <- gt_dstudy_target(gt_dstudy(fit, grid), target = 0.90)
screen[screen$fewest_measurements %in% TRUE,
  c("allocation_evaluator", "allocation_prompt", "allocation_seed",
    "estimate", "Erho2_lower", "Erho2_upper")]

