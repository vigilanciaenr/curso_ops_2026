



# Comprobación: ¿cuántos congénitos se vinculan con su madre en embarazadas?
# Para cada congénito, %in% responde TRUE si su DNI aparece entre los DNI de embarazadas.
# na.omit() saca los DNI vacíos, para que un NA no coincida con otro NA.
# sum() cuenta los TRUE (vinculados), length() el total y mean() la proporción.

# Chagas
vinculacion_chagas <- clas_ch_cg$dni_del_responsable_a_cargo %in% na.omit(clas_ch_emb$nro_doc)

cat("Vinculados:",
    sum(vinculacion_chagas),
    "de",
    length(vinculacion_chagas),
    paste0("(", round(100 * mean(vinculacion_chagas), 1), "%)"))

# VIH

vinculacion_vih <- clas_vih_cg$nro_doc %in% na.omit(clas_vih_emb$nro_doc)

cat("Vinculados:",
    sum(vinculacion_vih),
    "de",
    length(vinculacion_vih),
    paste0("(", round(100 * mean(vinculacion_vih), 1), "%)"))

# Sífilis
vinculacion_sf <- clas_sf_cg$nro_doc %in% na.omit(clas_sf_emb$nro_doc)

cat("Vinculados:",
    sum(vinculacion_sf),
    "de",
    length(vinculacion_sf),
    paste0("(", round(100 * mean(vinculacion_sf), 1), "%)"))
