#' @noRd
run_current_sim <- function() {
  if (is.null(.sim_env$base_params)) {
    message("Сначала запустите HW_sim()")
    return(NULL)
  }
  
  b_prms <- .sim_env$base_params
  prms <- .sim_env$params
  
  .sim_env$last_results <- HW(
    p = b_prms$p,
    population_size = b_prms$population_size,
    generations = b_prms$generations,
    mutation_rate = prms$mutation_rate,
    survival_AA = prms$survival_AA,
    survival_Aa = prms$survival_Aa,
    survival_aa = prms$survival_aa,
    migration_rate = prms$migration_rate,
    sex_ratio = prms$sex_ratio
  )
  
  plot_current_sim()
  print_last_generation(.sim_env$last_results)  
  
  invisible(.sim_env$last_results)  
}

#' @noRd
plot_current_sim <- function() {
  if (is.null(.sim_env$last_results)) {
    message("Нет результатов для отображения")
    return(NULL)
  }
  
  data <- do.call(rbind, lapply(.sim_env$last_results$results, as.data.frame))
  print(
    ggplot2::ggplot(data, ggplot2::aes(x = generation)) +
      ggplot2::geom_line(ggplot2::aes(y = AA, color = "AA"), linewidth = 1) +
      ggplot2::geom_line(ggplot2::aes(y = Aa, color = "Aa"), linewidth = 1) +
      ggplot2::geom_line(ggplot2::aes(y = aa, color = "aa"), linewidth = 1) +
      ggplot2::labs(
        title = "Динамика популяции",
        x = "Поколение",
        y = "Численность",
        color = "Генотип"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::scale_color_brewer(palette = "Dark2")
  )
}