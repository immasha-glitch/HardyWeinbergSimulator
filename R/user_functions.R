#' Запуск базовой симуляции
#'
#' Пользователь вводит начальную частоту аллеля p, размер популяции и число поколений.
#' Запускается симуляция без дополнительных эволюционных факторов.
#'
#' @export
HW_sim <- function() {
  p <- check("Введите p (0–1): ", 0, 1, 0.5)
  population_size <- check("Кол-во особей в популяции: ", 1, Inf, 10000)
  generations <- check("Число поколений: ", 1, Inf, 100)
  
  .sim_env$base_params <- list(
    p = p,
    population_size = population_size,
    generations = generations
  )
  
  run_current_sim()
}

#' Добавить мутации
#'
#' Устанавливает частоту мутаций (переход аллеля a в A). После изменения параметра
#' автоматически перезапускает симуляцию с новыми условиями.
#'
#' @export
add_mutation <- function() {
  if (is.null(.sim_env$base_params)) {
    message("Сначала запустите HW_sim()")
    return(invisible(NULL))
  }
  
  cat("\n=== Воздействие мутации ===\n")
  rate <- check("Частота мутаций (q -> p / a -> A) (0–0.01): ", 0, 0.01, 0.001)
  
  .sim_env$params$mutation_rate <- rate
  run_current_sim()
}

#' Добавить отбор 
#'
#' Задаёт выживаемость каждого генотипа (AA, Aa, aa). Значение 1 — полная выживаемость,
#' 0 — все особи данного генотипа погибают. После ввода симуляция перезапускается.
#'
#' @export
add_selection <- function() {
  if (is.null(.sim_env$base_params)) {
    message("Сначала запустите HW_sim()")
    return(invisible(NULL))
  }
  
  cat("\n=== Отбор ===\n")
  
  .sim_env$params$survival_AA <- check("Выживаемость AA (0–1): ", 0, 1, 1)
  .sim_env$params$survival_Aa <- check("Выживаемость Aa (0–1): ", 0, 1, 1)
  .sim_env$params$survival_aa <- check("Выживаемость aa (0–1): ", 0, 1, 1)
  
  run_current_sim()
}

#' Добавить миграцию в симуляцию
#'
#' Задаёт долю мигрантов (от 0 до 0.01) от общей популяции. Частоты аллелей у мигрантов
#' выбираются случайно. После установки симуляция перезапускается.
#'
#' @export
add_migration <- function() {
  if (is.null(.sim_env$base_params)) {
    message("Сначала запустите HW_sim()")
    return(invisible(NULL))
  }
  
  cat("\n=== Миграция ===\n")
  rate <- check("Доля мигрантов (0–0.01): ", 0, 0.01, 0.005)
  
  .sim_env$params$migration_rate <- rate
  run_current_sim()
}

#' Изменить соотношение полов
#'
#' Устанавливает долю самцов в популяции (0 — только самки, 1 — только самцы).
#' Значение по умолчанию 0.5. После изменения симуляция перезапускается.
#'
#' @export
add_sex <- function() {
  if (is.null(.sim_env$base_params)) {
    message("Сначала запустите HW_sim()")
    return(invisible(NULL))
  }
  
  cat("\n=== Соотношение полов ===\n")
  ratio <- check("Доля самцов (0–1): ", 0, 1, 0.5)
  
  .sim_env$params$sex_ratio <- ratio
  run_current_sim()
}

#' Сброс параметров симуляции
#'
#' Удаляет все настройки (базовые и дополнительные) и возвращает параметры
#' к нейтральным значениям. Для начала новой симуляции потребуется снова вызвать
#' \code{\link{HW_sim}}.
#'
#' @export
reset_sim <- function() {
  .sim_env$base_params <- NULL
  .sim_env$params <- list(
    mutation_rate = 0,
    survival_AA = 1,
    survival_Aa = 1,
    survival_aa = 1,
    migration_rate = 0,
    sex_ratio = 0.5
  )
  .sim_env$last_results <- NULL
  message("\nСброс выполнен. Запустите HW_sim() для новой симуляции.")
}