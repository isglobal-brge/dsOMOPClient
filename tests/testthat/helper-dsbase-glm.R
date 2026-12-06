# dsBase 6.3.5 fits one local IRLS step (glm.control(maxit = 1)) per
# federated iteration. R reports that intentional intermediate step as
# non-convergence. Keep all other warnings; callers compare the final fit
# with an independent centralized glm.
.dsbase_test_glm <- function(...) {
  withCallingHandlers(dsBaseClient::ds.glm(...), warning = function(w) {
    if (identical(conditionMessage(w), "glm.fit: algorithm did not converge"))
      invokeRestart("muffleWarning")
  })
}
