.sim_env <- new.env(parent = emptyenv())

#onLoad необходим, чтобы оно запускалось толко при загрузке библиотеки
.onLoad <- function(libname, pkgname) {
  .sim_env$params <- list(
    mutation_rate = 0,
    survival_AA = 1,
    survival_Aa = 1,
    survival_aa = 1,
    migration_rate = 0,
    sex_ratio = 0.5
  )
  .sim_env$base_params <- NULL
  .sim_env$last_results <- NULL
}