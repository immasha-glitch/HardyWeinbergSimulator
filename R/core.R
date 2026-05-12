# Внутренняя функция симуляции (не экспортируется)
#' @noRd
HW <- function(
    p, population_size, generations,
    mutation_rate = 0,
    survival_AA = 1,
    survival_Aa = 1,
    survival_aa = 1,
    migration_rate = 0,
    sex_ratio = 0.5
) {
  K <- round(population_size * 1.2)
  reproduction_rate <- runif(1, 0.4, 0.6)
  
  results <- list()
  
  q <- 1 - p
  AA_count <- round(p^2 * population_size)
  aa_count <- round(q^2 * population_size)
  Aa_count <- population_size - AA_count - aa_count
  total_count <- population_size
  
  for (gen in 1:generations) {
    
    if (total_count == 0) break
    
    males <- rbinom(1, total_count, sex_ratio)
    females <- total_count - males
    
    if (total_count >= K) {
      offspring <- 0
    } else {
      offspring_prob <- reproduction_rate * (1 - total_count / K)
      offspring <- rpois(1, females * offspring_prob)
      offspring <- min(offspring, K - total_count)
    }
    
    offspring_AA <- rbinom(1, offspring, p^2)
    offspring_aa <- rbinom(1, offspring, q^2)
    offspring_Aa <- offspring - offspring_AA - offspring_aa
    
    migrants <- round(migration_rate * population_size)
    migrant_p <- round(runif(1, 0, 1), 3)
    migrant_q <- 1 - migrant_p
    migrant_AA <- rbinom(1, migrants, migrant_p^2)
    migrant_aa <- rbinom(1, migrants, migrant_q^2)
    migrant_Aa <- migrants - migrant_AA - migrant_aa
    
    AA_surv <- rbinom(1, AA_count + offspring_AA, survival_AA)
    Aa_surv <- rbinom(1, Aa_count + offspring_Aa, survival_Aa)
    aa_surv <- rbinom(1, aa_count + offspring_aa, survival_aa)
    
    AA_count <- AA_surv + migrant_AA
    Aa_count <- Aa_surv + migrant_Aa
    aa_count <- aa_surv + migrant_aa
    total_count <- AA_count + Aa_count + aa_count
    
    results[[gen]] <- list( generation = gen, AA = AA_count, Aa = Aa_count, 
                            aa = aa_count, total = total_count, p = round(p, 3), q = round(q, 3))
    
    p <- (2 * AA_count + Aa_count) / (2 * total_count) 
    p <- p * (1 - mutation_rate) + (q) * mutation_rate
    q <- 1 - p
  }
  
  return(list(results = results, generations = generations))
}

# Внутренняя функция проверки ввода (не экспортируется)
#' @noRd
check <- function(prompt, min = 0, max = Inf, default = NULL) {
  cat(prompt)
  
  input <- readline()
  num <- suppressWarnings(as.numeric(input))
  
  if (is.na(num)) {
    message("Ошибка: введите число")
    return(default)
  }
  
  if (num < min || num > max) {
    message("Число вне диапазона, использовано значение default: ", default)
    return(default)
  }
  
  return(num)
}