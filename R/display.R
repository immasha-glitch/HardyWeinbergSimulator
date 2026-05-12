#' @noRd
print_last_generation <- function(results_data) {
  last_gen <- results_data$results[[length(results_data$results)]]
  
  cat("\n═══════════════════════════════════════\n")
  cat("   СТАТИСТИКА ПОСЛЕДНЕГО ПОКОЛЕНИЯ\n")
  cat("═══════════════════════════════════════\n")
  cat(sprintf("Поколение:        %d\n", last_gen$generation))
  cat(sprintf("Общая популяция:  %d особей\n\n", last_gen$total))
  
  cat("ГЕНОТИПЫ:\n")
  cat(sprintf("  AA (гомозиготы):   %d (%.1f%%)\n", 
              last_gen$AA, last_gen$AA / last_gen$total * 100))
  cat(sprintf("  Aa (гетерозиготы): %d (%.1f%%)\n", 
              last_gen$Aa, last_gen$Aa / last_gen$total * 100))
  cat(sprintf("  aa (гомозиготы):   %d (%.1f%%)\n\n", 
              last_gen$aa, last_gen$aa / last_gen$total * 100))
  
  cat("ЧАСТОТЫ АЛЛЕЛЕЙ:\n")
  cat(sprintf("  Частота A (p): %.4f\n", last_gen$p))
  cat(sprintf("  Частота a (q): %.4f\n", last_gen$q))
  cat("═══════════════════════════════════════\n")
}

# Показать текущие параметры симуляции
#' Показывает текущие параметры симуляции
#'
#' Выводит базовые параметры ( значение частоты аллеля p(A), размер популяции, число поколений) и 
#' значения всех добавленных эволюционных факторов.
#'
#' @export
show_current_params <- function() {
  if (is.null(.sim_env$base_params)) {
    message("Нет активной симуляции")
    return(invisible(NULL))
  }
  
  cat("\nТЕКУЩИЕ ПАРАМЕТРЫ:\n")
  cat("p:", .sim_env$base_params$p, "\n")
  cat("кол-во особей в популяции:", .sim_env$base_params$population_size, "\n")
  cat("Поколения:", .sim_env$base_params$generations, "\n")
  
  cat("Мутации:", .sim_env$params$mutation_rate, "\n")
  cat("Выживаемость AA:", .sim_env$params$survival_AA, "\n")
  cat("Выживаемость Aa:", .sim_env$params$survival_Aa, "\n")
  cat("Выживаемость aa:", .sim_env$params$survival_aa, "\n")
  cat("Миграция:", .sim_env$params$migration_rate, "\n")
  cat("Доля самцов:", .sim_env$params$sex_ratio, "\n")
}

# Показать динамику по всем поколениям
#' Таблица динамики генотипов и частот аллелей
#'
#' Создаёт красивую таблицу с численностями генотипов, их долями и частотами аллелей
#' для каждого поколения последней симуляции.
#'
#' @export
show_full_dynamics <- function() {
  if (is.null(.sim_env$last_results)) {
    message("Нет результатов для отображения. Сначала запустите HW_sim().")
    return(invisible(NULL))
  }
  
  data <- do.call(rbind, lapply(.sim_env$last_results$results, as.data.frame))
  
  data$AA_percent <- round(data$AA / data$total * 100, 1)
  data$Aa_percent <- round(data$Aa / data$total * 100, 1)
  data$aa_percent <- round(data$aa / data$total * 100, 1)
  
  table_data <- data[, c("generation", "AA", "Aa", "aa", "total", 
                         "AA_percent", "Aa_percent", "aa_percent", "p", "q")]
  
  colnames(table_data) <- c("Поколение", "AA", "Aa", "aa", "Всего", 
                            "AA %", "Aa %", "aa %", "p", "q")
  
  cat("\n")
  print(knitr::kable(table_data, 
                     format = "pipe",
                     align = rep("c", 10),
                     caption = "Динамика изменения генотипов и частот аллелей по поколениям"))
  cat("\n")
}