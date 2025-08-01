#' @title Generador de Recomendaciones Generales
#' @description Llama a los indicadores y, según sus mensajes de desviación, arma 
#'              tres mensajes: índices, envejecimiento y tipo de piel.
#' @param id Identificador del paciente.
#' @param tablas Lista con las tablas necesarias.
#' @return Lista con:
#'   - mensaje_indices
#'   - mensaje_envejecimiento
#'   - mensaje_piel
#' @export
recomendaciones_generales <- function(id, tablas) {
  
  # 1) Llamo a cada indicador y extraigo sus mensajes de “dev…”
  res_var   <- indicador_variabilidad_db(id, tablas)
  dev_cant  <- res_var$dev_cantidades
  
  res_age   <- indicador_rango_etario_db(id, tablas)
  dev_edad  <- res_age$dev_edad
  
  res_piel  <- indicador_tipodepiel_db(id, tablas)
  dev_piel <- res_piel[[4]]
  
  res_pathways <- indicador_pathways_db(id, tablas)
  mensaje_ageing <- res_pathways$mensaje_ageing
  mensaje_antiaging <- res_pathways$mensaje_antiaging
  
  # 2) Mensaje para índices de variabilidad
  if (grepl("menor variabilidad", dev_cant)) {
    mensaje_indices <- paste(
      "<span style='font-weight:bold;'>Composición de tu Microbioma - <em>Índice Desbalanceado</em>:</span>","<br/>",
      "- <u>Cuidados de la piel:</u> Evita el exceso de productos antibacterianos o demasiado agresivos ya que pueden eliminar bacterias beneficiosas. Usa limpiadores suaves y sin sulfatos. Aplica productos con prebióticos tópicos para ayudar a equilibrar el microbioma de la piel.","<br/>",
      "- <u>Limita el uso de antibióticos:</u> Usa antibióticos solo cuando sean necesarios y según indicaciones médicas.","<br/>",
      "- <u>Nutrición:</u> Incorpora alimentos probióticos que incluyen productos fermentados como yogur, kéfir, chucrut, kimchi y kombucha, los cuales pueden ayudar a aumentar la diversidad de bacterias beneficiosas para la piel. Aumenta el consumo de fibra y prebióticos, incorporando alimentos como frutas, verduras y granos integrales para enriquecer el microbioma. Los prebióticos, como ajo, cebolla y espárragos, promueven el crecimiento de bacterias saludables. Limita el azúcar y alimentos ultraprocesados porque pueden provocar inflamación y alteraciones en el equilibrio del microbioma.","<br/>"
    )
  } else {
    mensaje_indices <- paste(
      "<span style='font-weight:bold;'>Composición de tu Microbioma - <em>Índice Balanceado</em>:</span>","<br/>",
      "- ¡Continúa con este excelente cuidado de tu piel! Limpia tu piel con productos neutros y practica una dieta balanceada para no alterar la barrera microbiana y manetner su diversidad.","<br/>"
    )
  }
  
  # 3) Mensaje para envejecimiento
  if (grepl("envejecida", dev_edad)) {
    mensaje_envejecimiento <- paste(
      "<span style='font-weight:bold;'>Envejecimiento de la Piel - <em>Envejecida</em>:</span>", "<br/>",
      "- <u>Nutrición:</u> Integra fuentes de grasas saludables como omega-3, que se encuentran en pescados grasos, nueces y aguacate, para ayudar a mantener la barrera cutánea y el equilibrio del microbioma.", "<br/>",
      "- <u>Hidratación:</u> Bebe agua diariamente para asegurar una hidratación interna adecuada, lo que mejora la salud de la piel y apoya la diversidad bacteriana.", "<br/>",
      "- <u>Mejora la piel:</u> Elige limpiadores suaves, sin sulfatos ni alcohol, y evita productos astringentes o formulados para el acné, ya que pueden deshidratar y sensibilizar la piel madura. Opta por humectantes ricos en ceramidas, ácido hialurónico y lípidos para reforzar la barrera cutánea y mantener una hidratación adecuada. También, incorpora productos con vitamina C, vitamina E o niacinamida para combatir los radicales libres, mejorar la textura y apoyar un microbioma equilibrado.", "<br/>",
      "- <u>Protector solar:</u> Aplica protector solar todos los días para prevenir el envejecimiento prematuro y proteger el microbioma de los daños solares."
    )
  } else {
    mensaje_envejecimiento <- paste(
      "<span style='font-weight:bold;'>Envejecimiento de la Piel - <em>Óptimas Condiciones</em>:</span>", "<br/>",
      "- <u>Nutrición:</u> Continúa con una dieta balanceada integrando fuentes de grasas saludables.", "<br/>",
      "- <u>Hidratación:</u> Bebe agua diariamente para asegurar una hidratación interna adecuada.", "<br/>",
      "- <u>Protector solar:</u> Aplica protector solar todos los días para prevenir el envejecimiento prematuro y proteger el microbioma de los daños solares."
    )
  }
  
  # 4) Mensaje para tipo de piel
  #   extraigo si “seca”, “mixta” o “grasa” aparece en el dev_piel
  if      (grepl("Grasa", dev_piel))  tipo <- "Grasa"
  else if (grepl("Mixta", dev_piel)) tipo <- "Mixta"
  else if (grepl("Seca", dev_piel))  tipo <- "Seca"
  else tipo <- NULL
  
  if (!is.null(tipo)) {
    recs <- switch(tipo,
                   "Grasa" = c(
                     "<span style='font-weight:bold;'>Rasgos de la piel - <em>Piel Grasa</em>:</span>", "<br/>",
                     "- <u>Nutrición:</u> Limita los alimentos ricos en azúcares y grasas saturadas y, en su lugar, incluye alimentos con antioxidantes y omega-3, que pueden ayudar a reducir la inflamación y mejorar el estado de la piel.", "<br/>",
                     "- <u>Hidratación:</u>  Beber agua regularmente ayuda a mantener la piel en equilibrio, ya que una piel hidratada puede reducir la sobreproducción de grasa.", "<br/>",
                     "- <u>Cuidados:</u> Usa limpiadores específicos para piel grasa, preferiblemente con ingredientes como ácido salicílico o niacinamida, para eliminar el exceso de sebo sin resecar. Elige hidratantes con ácido hialurónico o glicerina, que aporten hidratación sin obstruir los poros ni aumentar la producción de grasa. Aplica sueros o cremas que contengan prebióticos para nutrir las bacterias buenas en la piel y ayudar a reducir la aparición de imperfecciones. Incluye antioxidantes en tu rutina, elige productos con vitamina C o niacinamida para equilibrar el tono y mejorar la textura, ayudando a combatir el daño de radicales libres y equilibrando la producción de grasa.", "<br/>",
                     "- <u>Protector solar:</u> Aplica un protector solar libre de aceites o formulado especialmente para pieles grasas, para proteger la piel sin añadir brillo ni bloquear los poros."
                   ),
                   "Mixta" = c(
                     "<span style='font-weight:bold;'>Rasgos de la piel - <em>Piel Mixta</em>:</span>", "<br/>",
                     "- <u>Nutrición:</u> Integra fuentes de grasas saludables como omega-3 y antioxidantes en tu dieta para ayudar a mantener la barrera cutánea y el equilibrio del microbioma.", "<br/>",
                     "- <u>Hidratación:</u> Bebe agua regularmente para mantener las zonas secas hidratadas sin estimular las áreas grasas.", "<br/>",
                     "- <u>Cuidados:</u> Usa limpiadores suaves y sin sulfatos, para limpiar sin resecar las áreas secas ni aumentar la producción de grasa en las zonas oleosas. Opta por hidratantes en gel o loción, con ácido hialurónico para las zonas grasas y ceramidas para las zonas secas, manteniendo el equilibrio sin obstruir los poros. También, incorpora antioxidantes en tu rutina como vitamina C y niacinamida ayudan a mejorar el tono y la textura, combatiendo los radicales libres y equilibrando la piel. Usa cremas y sueros con prebióticos que fortalezcan la presencia de bacterias saludables en la piel.", "<br/>",
                     "- <u>Protector solar:</u> Escoge protectores solares ligeros que no obstruyan los poros y sean adecuados tanto para las áreas secas como para las zonas grasas."
                   ),
                   "Seca" = c(
                     "<span style='font-weight:bold;'>Rasgos de la piel - <em>Piel Seca</em>:</span>", "<br/>",
                     "- <u>Nutrición:</u> Consume alimentos ricos en omega-3, como pescados grasos y nueces, que ayudan a mantener la barrera cutánea y a equilibrar el microbioma en pieles secas.", "<br/>",
                     "- <u>Hidratación:</u> Beber agua de manera regular ayuda a mantener la piel hidratada desde adentro, lo cual es crucial para la piel seca.", "<br/>",
                     "- <u>Cuidados:</u> Elige limpiadores cremosos y sin sulfatos para evitar el despojo de aceites naturales y mantener la hidratación en la piel. Opta por cremas o bálsamos que contengan ceramidas, ácido hialurónico y lípidos que restauren y fortalezcan la barrera cutánea, ayudando a retener la humedad en pieles secas. También, incorpora productos con vitamina E, vitamina C o niacinamida ayudan a combatir el daño de los radicales libres y mejorar la textura, promoviendo un entorno más saludable para el microbioma.", "<br/>",
                     "- <u>Protector solar:</u> Escoge un protector solar hidratante, que también incluya ingredientes calmantes para proteger la piel seca del daño solar."
                   )
    )
    mensaje_piel <- paste(recs, collapse = "\n")
  } else {
    mensaje_piel <- ""
  }
  
  # 5) Mensaje Ageing
  # Detectamos cada caso en el mensaje de ageing
  has_NAD       <- grepl("consumo",        mensaje_ageing, ignore.case = TRUE)
  has_inflam    <- grepl("inflamatorios",  mensaje_ageing, ignore.case = TRUE)
  has_oxi       <- grepl("oxidaci",    mensaje_ageing, ignore.case = TRUE)
  
  # Armamos el vector de recomendaciones según lo detectado
  recs_ageing <- c()
  if (has_NAD)    recs_ageing <- c(recs_ageing,
                                   "<span style='font-weight:bold;'><em>Aumento de consumo de NAD:</em></span>", "<br/>",
                                   "Se recomienda el uso de Niacinamida tópica (Vitamina B3 al 4–5%).", "<br/>",
                                   "- <u>Beneficios para la piel</u>: estimula la síntesis de ceramidas y colágeno, mejorando hidratación y elasticidad. Reduce lesiones inflamatorias en acné, rosácea y dermatitis. Aclara manchas, unifica el tono y fortalece la barrera cutánea. Protege frente al fotoenvejecimiento y al daño inducido por radiación UV.", "<br/><br/>"
                                   )
  if (has_inflam) recs_ageing <- c(recs_ageing,
                                   "<span style='font-weight:bold;'><em>Aumento de Inflamación:</em></span>", "<br/>",
                                   "Se recomienda incorporar el uso de productos tópicos con:","<br/>",
                                   "- <u>Niacinamida (4–5%)</u>: Antiinflamatoria eficaz en acné, rosácea y dermatitis.","<br/>",
                                   "- <u>Vitamina C (10–15%) y Resveratrol (2%)</u>: Antioxidantes que mejoran la elasticidad y protegen del daño UV.", "<br/>",
                                   "- <u>Centella asiática y Alantoína</u>: Calman, regeneran y favorecen la cicatrización de pieles sensibles.", "<br/>",
                                   "- <u>Ceramidas y Ácido linoleico</u>: Hidratan, reducen enrojecimiento y restauran la barrera cutánea.", "<br/>",
                                   "- <u>Beneficios para la piel</u>: disminuye inflamación, enrojecimiento y lesiones; regenera, hidrata y protege frente a daño ambiental.", "<br/><br/>")
  if (has_oxi)    recs_ageing <- c(recs_ageing,
                                   "<span style='font-weight:bold;'><em>Aumento de Oxidación / Glicosilación:</em></span>","<br/>",
                                   "Se recomienda incorporar el uso de productos tópicos con:", "<br/>",
                                   "- <u>Vitamina C (10–15%) y Resveratrol (2%)</u>: Antioxidantes que protegen frente al daño UV, estimulan colágeno y mejoran elasticidad.", "<br/>",
                                   "- <u>Carnosina, Ácido alfa-lipoico y Niacinamida (4–5%)</u>: Previenen la glicación del colágeno, combaten el envejecimiento y mejoran textura y firmeza.", "<br/>",
                                   "- <u>Retinoides y Ceramidas</u>: Reparan la barrera cutánea, aumentan hidratación y previenen arrugas.", "<br/>",
                                   "- <u>Beneficios para la piel</u>: protección antioxidante, prevención del envejecimiento prematuro y mejora de firmeza, hidratación y luminosidad.", "<br/><br/>")
  
  # 6) Mensaje Anti Aging
  # --- Procesamiento de recomendaciones para Anti‐Aging‐Related ---
  has_bios     <- grepl("bios",         mensaje_antiaging, ignore.case = TRUE)
  has_longev   <- grepl("longevidad",   mensaje_antiaging, ignore.case = TRUE)
  has_antiox   <- grepl("antioxidante", mensaje_antiaging, ignore.case = TRUE)
  
  # Armamos el vector de recomendaciones según lo detectado
  recs_antiaging <- c()
  if (has_bios)   recs_antiaging <- c(recs_antiaging,
                                      "<span style='font-weight:bold;'><em>Disminución de la Biosíntesis:</em></span>", "<br/>",
                                      "Se recomienda incorporar el uso de productos tópicos con:", "<br/>",
                                      "- <u>Niacinamida (4–5%), Resveratrol (2%) y Coenzima Q10 (0.5–1%)</u>: Estimulan el metabolismo energético, la reparación celular y la síntesis de colágeno.", "<br/>",
                                      "- <u>Silicio orgánico y Aminoácidos esenciales (Hisidina, Lisina, Triptófano, entre otros)</u>: Refuerzan las proteínas estructurales como colágeno y elastina.", "<br/>",
                                      "- <u>Creatina, Ácidos grasos esenciales (Omega-6 + Omega-3) y Vitaminas del complejo B</u>: Mejoran la regeneración celular, reducen inflamación y fortalecen la barrera cutánea.", "<br/>",
                                      "- <u>Beneficios para la piel</u>: Favorece la regeneración, aumenta firmeza y elasticidad, mejora textura e hidratación.", "<br/><br/>")
  if (has_longev) recs_antiaging <- c(recs_antiaging,
                                      "<span style='font-weight:bold;'><em>Disminución de la función Anti-Aging:</em></span>", "<br/>",
                                      "Se recomienda incorporar el uso de productos tópicos con:", "<br/>",
                                      "- <u>Niacinamida (4–5%), Resveratrol (2%) y Coenzima Q10 (0.5–1%)</u>: Estimulan la regeneración celular, mejoran la energía metabólica y reparan el ADN.", "<br/>",
                                      "- <u>Vitamina C (10–15%), Retinoides y Péptidos</u>: Promueven la síntesis de colágeno, mejoran la firmeza y elasticidad de la piel.", "<br/>",
                                      "- <u>Ácido hialurónico, Ceramidas y Omega‑3</u>: Aportan hidratación, refuerzan la barrera cutánea y previenen el fotoenvejecimiento.", "<br/>",
                                      "- <u>Beneficios para la piel</u>: retrasa el envejecimiento celular, refuerza el colágeno, elastina y la barrera dérmica, mejora la textura, hidratación y elasticidad.", "<br/><br/>")
  if (has_antiox) recs_antiaging <- c(recs_antiaging,
                                      "<span style='font-weight:bold;'><em>Disminución de la función Anti-Oxidación:</em></span>", "<br/>",
                                      "Se recomienda incorporar el uso de productos tópicos con:", "<br/>",
                                      "- <u>Coenzima Q10, Resveratrol, Vitaminas C y E</u>: Refuerzan las defensas celulares, protegen del estrés oxidativo y previenen el envejecimiento prematuro.", "<br/>",
                                      "- <u>Ácido ferúlico, Polifenoles de té verde, Astaxantina y Glutatión</u>: Neutralizan radicales libres, mejoran la elasticidad y protegen del daño solar.", "<br/>",
                                      "- <u>Ácido alfa-lipoico y Selenio</u>: Antioxidantes potentes que preservan lípidos y proteínas dérmicas.", "<br/>",
                                      "- <u>Beneficios para la piel</u>: reduce el daño oxidativo y fortalece la barrera; mejora la textura, luminosidad y firmeza. Protege frente a radiación UV, contaminación y signos de envejecimiento.", "<br/><br/>")
  
    # Si no hubo ninguno de los tres casos, mensaje genérico
  if (length(recs_antiaging) == 0 & length(recs_ageing) == 0) {
    reco_pathways <- paste(
      "<span style='font-weight:bold;'>Funciones Claves para una piel Saludable - <em>Procesos relacionados con el consumo de  NAD (Niacidamina, VitB), Inflamación, Oxidación/Glicosilación, Biosíntesis, Envejecimiento y Anti-Oxidación:</em></span><br/><br/>",
      "Los valores de tus vías metabólicas son óptimos. Se encuentran balanceados y según lo esperado dentro de tu rango etario."
      )
  } else {
    # Título en negrita y párrafo aparte con cada recomendación en su línea
    reco_pathways <- paste0(
      "<span style='font-weight:bold;'>Funciones Claves para una piel Saludable - <em>Procesos relacionados con el consumo de  NAD (Niacidamina, VitB), Inflamación, Oxidación/Glicosilación, Biosíntesis, Envejecimiento y Anti-Oxidación:</em></span><br/><br/>",
      paste0(recs_ageing, collapse = "\n"),
      paste0(recs_antiaging, collapse = "\n")
    )
  }
  
  
  #  Devuelvo la lista con los mensajes
  list(
    mensaje_indices        = mensaje_indices,
    mensaje_envejecimiento = mensaje_envejecimiento,
    mensaje_piel           = mensaje_piel,
    reco_pathways          = reco_pathways
  )
}
