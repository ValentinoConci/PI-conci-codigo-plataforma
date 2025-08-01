#' @title Indicador Rango Etario - MySQL version
#' @description Calcula el índice de envejecimiento de un paciente usando tablas en MySQL cargadas en memoria.
#' @param id Numeric o character. ID del paciente.
#' @param tablas Lista de data.frames con las siguientes entradas:
#'   - pacientes: data.frame con columnas id y rango_etario
#'   - metadata: data.frame con columnas id y Edad
#'   - abundance_subspecies: data.frame con columnas id, subspecies y abundancia_subspecies
#'   - subspecies_rango_etario: data.frame con columnas Subespecie, Rango, Q1, Q3
#' @return Lista nombrada con:
#'   - df_rango_real: data.frame con comparación dentro del rango etario real
#'   - rango_final: string con rango etario predicho
#'   - mensaje: texto formateado para UI
#'   - barra_plot: objeto ggplot2 listo para renderPlot
#'   - dev_edad: texto con desviación de edad
#' @export


# Indicador de envejecimiento adaptado a estructura de tablas relacionales
indicador_rango_etario_db <- function(id, tablas) {
  # Asumimos que dplyr, ggplot2 y stringr ya están cargados al inicio de la app
  
  # 1. Obtener datos del paciente
  paciente_meta <- tablas$metadata %>% filter(id == !!id)
  edad <- paciente_meta$edad
  rango_real <- tablas$pacientes %>% filter(id == !!id) %>% pull(rango_etario)
  
  # 2. Subespecies biomarcadores y abundancias relativas
  biomarcadores <- tablas$subspecies_rango_etario %>% distinct(subspecies) %>% pull(subspecies)
  
  abundancias <- tablas$abundance_subspecies %>%
    filter(id == !!id, subspecies %in% biomarcadores) %>%
    group_by(subspecies) %>%
    summarise(abundancia = sum(abundancia_subspecies), .groups = 'drop') %>%
    mutate(AR = abundancia / sum(abundancia) * 100) %>%
    rename(Subespecie = subspecies) %>%
    select(Subespecie, AR)
  
  # 3. Unir con tabla de cuantiles por rango etario
  df_merged <- abundancias %>%
    left_join(
      tablas$subspecies_rango_etario %>%
        rename(Subespecie = subspecies,
               Rango      = rango_etario,
               Q1         = q1,
               Q3         = q3),
      by = "Subespecie"
    )
  
  # 4. Evaluación inicial en el rango real
  df_rango_real <- df_merged %>%
    filter(Rango == rango_real) %>%
    mutate(Resultados = case_when(
      AR < Q1 ~ "Bajo",
      AR > Q3 ~ "Alto",
      TRUE    ~ "Equilibrado"
    ))
  
  freq_real <- df_rango_real %>% count(Resultados)
  if ("Equilibrado" %in% freq_real$Resultados) {
    rango_final <- rango_real
  } else {
    # 5. Lógica para rango alternativo
    cory <- df_merged %>% filter(Subespecie == "Corynebacterium kroppenstedtii DSM 44385")
    valor_cory <- cory %>% filter(Rango == rango_real) %>% pull(AR)
    
    q3_mayor <- cory %>% filter(Rango == ">55") %>% pull(Q3)
    if (valor_cory > q3_mayor) {
      rango_final <- ">55"
    } else {
      rangos_otros <- setdiff(c("18-35","35-55",">55"),rango_real)
      evaluacion_rango <- function(r) {
        df_r <- df_merged %>% filter(Rango == r) %>%
          mutate(Resultados = case_when(
            AR < Q1 ~ "Bajo",
            AR > Q3 ~ "Alto",
            TRUE    ~ "Equilibrado"
          ))
        tibble(Rango = r, Equilibrados = sum(df_r$Resultados == "Equilibrado"))
      }
      comp <- bind_rows(lapply(rangos_otros, evaluacion_rango))
      if (max(comp$Equilibrados) == 0) {
        rango_final <- rango_real
      } else {
        rango_final <- comp %>% filter(Equilibrados == max(Equilibrados)) %>% slice(1) %>% pull(Rango)
      }
    }
  }
  
  # 6. Preparar tabla de salida para el rango real
  df_rango_real <- df_rango_real %>%
    rename(Min = Q1, Max = Q3) %>%
    mutate(Subespecie = factor(Subespecie, levels = unique(Subespecie))) %>%
    select(Subespecie, AR, Min, Max, Resultados)
  
  # 7. Análisis de subrango dentro de rango_final
  df_predicho <- df_merged %>% filter(Rango == rango_final) %>%
    mutate(
      DifQ1 = abs(AR - Q1),
      DifQ3 = abs(AR - Q3),
      SubRango = ifelse(
        (DifQ1 < DifQ3 & Subespecie == "Corynebacterium kroppenstedtii DSM 44385") |
          (DifQ1 >= DifQ3 & Subespecie != "Corynebacterium kroppenstedtii DSM 44385"),
        "Joven", "Viejo"
      )
    )
  t_predicho <- df_predicho %>% count(SubRango)
  # Asegurar que existan ambas categorías
  if (!"Joven" %in% t_predicho$SubRango) t_predicho <- bind_rows(t_predicho, tibble(SubRango = "Joven", n = 0))
  if (!"Viejo" %in% t_predicho$SubRango) t_predicho <- bind_rows(t_predicho, tibble(SubRango = "Viejo", n = 0))
  
  sub_rango <- if (t_predicho$n[t_predicho$SubRango == "Joven"] > t_predicho$n[t_predicho$SubRango == "Viejo"]) {
    "inferior"
  } else {
    "superior"
  }
  
  mensaje_sub <- ifelse(
    sub_rango == "inferior",
    "Dentro del rango etario dado, su piel se encuentra dentro de la población más joven.",
    "Dentro del rango etario dado, su piel se encuentra dentro de la población más adulta."
  )
  
  # 8. Determinar texto de resultado según rango_final y sub_rango
  resultado <- case_when(
    rango_final == ">55"   & sub_rango == "superior" ~ "mayor a 70",
    rango_final == ">55"   & sub_rango == "inferior" ~ "entre 55 y 70",
    rango_final == "35-55" & sub_rango == "superior" ~ "entre 45 y 55",
    rango_final == "35-55" & sub_rango == "inferior" ~ "entre 35 y 45",
    rango_final == "18-35" & sub_rango == "superior" ~ "entre 26 y 35",
    rango_final == "18-35" & sub_rango == "inferior" ~ "entre 18 y 25",
    TRUE                                        ~ rango_final
  )
  
  # 9. Ajustes según edad real
  if (edad < 35) {
    resultado <- ifelse(
      edad > 26 & resultado %in% c("entre 45 y 55","entre 55 y 70","mayor a 70"),
      "entre 35 y 45",
      ifelse(resultado %in% c("entre 35 y 45","entre 45 y 55","entre 55 y 70","mayor a 70"),
             "entre 26 y 35", resultado)
    )
  } else if (edad >= 35 & edad < 56) {
    resultado <- ifelse(
      edad > 45 & resultado == "mayor a 70", "entre 55 y 70",
      ifelse(
        edad > 45 & resultado %in% c("entre 26 y 35","entre 18 y 25"), "entre 35 y 45",
        ifelse(
          edad <= 45 & resultado %in% c("mayor a 70"), "entre 45 y 55",
          ifelse(edad <= 45 & resultado == "entre 18 y 25", "entre 26 y 35", resultado)
        )
      )
    )
  } else {
    resultado <- ifelse(
      edad > 70 & resultado %in% c("entre 45 y 55","entre 35 y 45","entre 26 y 35","entre 18 y 25"),
      "entre 55 y 70",
      ifelse(resultado %in% c("entre 26 y 35","entre 18 y 25","entre 35 y 45"),
             "entre 45 y 55", resultado)
    )
  }
  
  # 10. Mensajes finales y gráfica
  mensaje <- sprintf(
    "El color celeste indica que tu microbioma de piel corresponde al grupo de edad %s años.",
    resultado
  )
  numeros <- stringr::str_extract_all(resultado, "\\d+")[[1]] %>% as.numeric()
  rango_min <- if (resultado == "mayor a 70") 70 else numeros[1]
  rango_max <- if (resultado == "mayor a 70") 85 else numeros[2]
  
  barra_plot <- ggplot2::ggplot() +
    ggplot2::geom_segment(aes(x = 18, xend = 90, y = 1, yend = 1), color = "#4D4D4D", size = 3, alpha = 0.8) +
    ggplot2::geom_segment(aes(x = rango_min, xend = rango_max, y = 1, yend = 1), color = "#69B3E7", size = 6, lineend = "round", alpha = 0.9) +
    ggplot2::scale_x_continuous(limits = c(18, 90), breaks = seq(20, 90, 5)) +
    ggplot2::theme_minimal(base_size = 15) +
    ggplot2::labs(x = "Edad") +
    ggplot2::theme(
      panel.background    = element_rect(fill = "#F9F9F9", color = NA),
      plot.background     = element_rect(fill = "#F9F9F9", color = NA),
      axis.title.y        = element_blank(),
      axis.text.y         = element_blank(),
      axis.ticks.y        = element_blank(),
      axis.line.x         = element_line(color = "#A9A9A9", size = 0.8),
      axis.text.x         = element_text(color = "#4D4D4D", size = 10, face = "bold"),
      axis.title.x        = element_text(size = 10, face = "bold", color = "#4D4D4D")
    )
  
  res_text <- if (rango_min > edad) "un poco más envejecida" else if (rango_max < edad) "rejuvenecida" else "en óptimas condiciones según su rango etario"
  dev_edad <- sprintf("Además, el análisis de las bacterias indica que tu piel se encuentra %s", res_text)
  
  # 11. Retorno de resultados
  list(
    df_rango_real = df_rango_real,
    resultado     = resultado,
    mensaje       = mensaje,
    sub_mensaje   = mensaje_sub,
    barra_plot    = barra_plot,
    dev_edad      = dev_edad
  )
}

