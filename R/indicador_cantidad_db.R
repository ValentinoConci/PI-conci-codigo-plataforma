

indicador_cantidad_db <- function(id, tablas) {
  
  # 0. rango etario real
  rango_real <- tablas$pacientes %>%
    filter(id == !!id) %>%
    pull(rango_etario)
  
  # 1. Top 10 especies
  esp_masAbundantes <- tablas$abundance_species %>%
    filter(id == !!id) %>%
    filter(!grepl("virus", specie, ignore.case = TRUE)) %>%
    arrange(desc(abundancia_relativa)) %>%
    slice_head(n = 10) %>%
    rename(
      X  = specie,
      AR = abundancia_relativa
    ) %>%
    inner_join(
      tablas$species_rango_etario %>%
        rename(
          X     = specie,
          Rango = rango_etario,
          Min   = q1,
          Max   = q3
        ) %>%
        filter(Rango == rango_real),
      by = "X"
    ) %>%
    mutate(
      Resultado = case_when(
        AR < Min        ~ "Bajo",
        AR > Max        ~ "Alto",
        TRUE            ~ "Equilibrado"
      )
    )
  
  # 2. Top 5 filos
  Filos_masAbundantes <- tablas$abundance_filo %>%
    filter(id == !!id) %>%
    filter(!grepl("virus", filo, ignore.case = TRUE)) %>%
    arrange(desc(abundancia_filo)) %>%
    slice_head(n = 4) %>%
    rename(
      X  = filo,
      AR = abundancia_filo
    ) %>%
    inner_join(
      tablas$filo_rango_etario %>%
        rename(
          X     = filo,
          Rango = rango_etario,
          Min   = q1,
          Max   = q3
        ) %>%
        filter(Rango == rango_real),
      by = "X"
    ) %>%
    mutate(
      Resultado = case_when(
        AR < Min        ~ "Bajo",
        AR > Max        ~ "Alto",
        TRUE            ~ "Equilibrado"
      )
    )
  
  # 3. Top 5 géneros
  Genus_masAbundantes <- tablas$abundance_genero %>%
    filter(id == !!id) %>%
    filter(!grepl("virus", genero, ignore.case = TRUE)) %>%
    arrange(desc(abundancia_genero)) %>%
    slice_head(n = 5) %>%
    rename(
      X  = genero,
      AR = abundancia_genero
    ) %>%
    inner_join(
      tablas$genus_rango_etario %>%
        rename(
          X     = genero,
          Rango = rango_etario,
          Min   = q1,
          Max   = q3
        ) %>%
        filter(Rango == rango_real),
      by = "X"
    ) %>%
    mutate(
      Resultado = case_when(
        AR < Min        ~ "Bajo",
        AR > Max        ~ "Alto",
        TRUE            ~ "Equilibrado"
      )
    )
  
  colnames(Genus_masAbundantes)[1] <- "X"
  colnames(Filos_masAbundantes)[1] <- "X"
  colnames(esp_masAbundantes)[1] <- "X"
  
  no_equilibrados <- rbind(Genus_masAbundantes,
                           Filos_masAbundantes,
                           esp_masAbundantes
  )
  

  
  no_equilibrados <- na.omit(no_equilibrados)
  # Crear una nueva columna 'Score_normalizado' entre 0 y 1
  no_equilibrados$Score_normalizado <- ifelse(
    no_equilibrados$AR > no_equilibrados$Max,
    (no_equilibrados$AR - no_equilibrados$Max) / (no_equilibrados$AR),  # Escalar sobre Max
    ifelse(
      no_equilibrados$AR < no_equilibrados$Min,
      abs(no_equilibrados$AR - no_equilibrados$Min) / (no_equilibrados$Min),  # Escalar bajo Min
      0  # Si está dentro del rango, score es 0
    )
  )
  
  no_equilibrados$Score <- 1 - no_equilibrados$Score_normalizado
  #para debugging -> tabla completa con Score y Score_normalizado por paciente
  #print(no_equilibrados)
  
  score_final <- round(sum(no_equilibrados$Score) / nrow(no_equilibrados),2)
  
  library(ggplot2)
  
  bar_score_plot <- ggplot() +
    # Línea gris de 0 a 1
    annotate("segment",
             x    = 0,    xend = 1,
             y    = 1,    yend = 1,
             color = "#4D4D4D",
             size  = 3,
             alpha = 0.8) +
    
    # Línea azul centrada en score_final
    annotate("segment",
             x    = score_final - 0.02,
             xend = score_final + 0.02,
             y    = 1,
             yend = 1,
             color   = "#69B3E7",
             size    = 6,
             lineend = "round",
             alpha   = 0.7) +
    
    # Texto del valor numérico
    annotate("text",
             x     = score_final,
             y     = 1.01,
             label = sprintf("%.2f", score_final),
             vjust     = -1,
             size      = 5,
             color     = "#4D4D4D",
             fontface  = "bold") +
    
    # “Desequilibrado” a la izquierda
    annotate("text",
             x     = 0,
             y     = 0.95,
             label = "Desequilibrado",
             size     = 5,
             color    = "#4D4D4D",
             fontface = "bold") +
    
    # “Equilibrado” a la derecha
    annotate("text",
             x     = 1,
             y     = 0.95,
             label = "Equilibrado",
             size     = 5,
             color    = "#4D4D4D",
             fontface = "bold") +
    
    scale_x_continuous(breaks = c(0, 1), limits = c(-0.1, 1.1)) +
    scale_y_continuous(limits = c(0.9, 1.1)) +
    theme_minimal() +
    theme(
      panel.background = element_rect(fill = "#F9F9F9", color = NA),
      plot.background  = element_rect(fill = "#F9F9F9", color = NA),
      axis.title.y     = element_blank(),
      axis.text.y      = element_blank(),
      axis.ticks.y     = element_blank(),
      axis.text.x      = element_text(size = 12, face = "bold"),
      axis.title.x     = element_text(size = 1, face = "bold")
    )
  
  
  #extra <- ifelse(score_final < 1, "En la sección de recomendaciones se sugieren cambios en los hábitos que pueden colaborar a la mejora en el equilibrio de su piel." , "")
  
  
  if(score_final < 0.9 & score_final > 0.74) {
    res <- "levemente menor a la esperada"
    dev_score_gral <- sprintf("y hemos encontrado una cantidad de bacterias %s.", res)
  } else if(score_final < 0.75 ) {
    res <- "menor a la esperada"
    dev_score_gral <- sprintf("y hemos encontrado una cantidad de bacterias %s.", res)
  } else if( score_final >= 0.9) {
    res <- "la esperada"
    dev_score_gral <- sprintf("y hemos encontrado una cantidad de bacterias óptima con respecto a la esperada.")
  }
  
  mensaje_score <- sprintf("La cantidad de microorganismos detectados en tu piel es %s según tu rango etario.", res)
  
  
  return(list(mensaje_score, dev_score_gral, bar_score_plot))
  
}