suppressWarnings(file.remove("emi/exhaust.csv"))


# Escapamento ####
switch(language,
       "portuguese" = cat("Estimando emissões Hot Running\n"),
       "english" = cat("Estimating emissions Hot Running\n"),
       "spanish" = cat("Estimando emisiones Hot Running\n")
)
metadata_original <- metadata
  metadata <- metadata[!metadata$fuel %in% remove_fuel, ]

# fuel correction ####
source("scripts/fuel_correction.R", encoding = "UTF-8")

metadata$v_eea_old_fuel <- ifelse(metadata$v_eea_old %in% c("PC", "LCV", "Motorcycle"),
                                  paste0("LDV", metadata$fuel_eea_old),
                                  "HDV")

# deterioration, CO2 from fuel consumption (det_factor, apply_det, co2_per_fc)
source("scripts/deterioration.R", encoding = "UTF-8")

# Hot Exhaust ####

for (i in seq_along(metadata$vehicles)) {
  
  cat(
    "\n", metadata$vehicles[i],
    rep("", max(nchar(metadata$vehicles) + 1) - nchar(metadata$vehicles[i]))
  )
  
  veh <- readRDS(paste0("veh/", metadata$vehicles[i], ".rds"))
  
  # euro
  cate <- suppressWarnings(
    as.character(as.roman(gsub("Euro ", "", 
                               euro[[metadata$vehicles[i]]]))))
  cate[is.na(cate)] <- "PRE"
  
  for (j in seq_along(pol)) {
    cat(pol[j], " ")
    
    # local copies: inside fcorr[...] the names `veh` and `pol` are columns
    pj <- pol[j]
    vf <- metadata$v_eea_old_fuel[i]
    f_fcorr <- fcorr[vehpol == paste0(vf, ".", pj)]
    
    # deterioration factor, applied per age column (scripts/deterioration.R)
    efdet <- det_factor(
      pol = pj,
      cc = metadata$cc_eea_old[i],
      cate = cate[1:ncol(veh)],
      km = cumsum(mileage[[metadata$vehicles[i]]]),
      apply = metadata$v_eea_old[i] %in% det_veh &
        metadata$fuel_eea_old[i] %in% det_fuel
    )
    veh_j <- apply_det(veh, efdet)
    
    # CO2 by carbon balance from fuel consumption
    p_ef <- if (pj == "CO2") "FC" else pj
    k_ef <- if (pj == "CO2") co2_per_fc(metadata$fuel_eea_old[i]) else 1
    
    if(metadata$v_eea_old[i] %in% c("PC", "LCV", "Motorcycle")) {
      
      ef <- lapply(seq_along(cate), function(eu) {
        ef_ldv_speed(v = metadata$v_eea_old[i],
                         t = metadata$t_eea_old[i],
                         cc = metadata$cc_eea_old[i],
                         f = if(metadata$fuel_eea_old[i] == "LPG" & pj == "PM") "G" else  metadata$fuel_eea_old[i],  
                         p = p_ef,
                         eu = cate[eu],
                         k = k_ef,
                         # speed = Speed(metadata$speed[i]),
                         fcorr = if(nrow(f_fcorr) == 0) rep(1, 8) else f_fcorr$value)
      })
      
      # LPG has no PM exhaust: zero the speed functions (ef is a list of functions)
      if(metadata$fuel_eea_old[i] == "LPG" & pj == "PM") {
        ef <- lapply(ef, function(f) function(V) 0 * f(V))
      }
      
    } else {
      ef <- lapply(seq_along(cate), function(eu) {
        ef_hdv_speed(v = metadata$v_eea_old[i],
                         t = metadata$t_eea_old[i],
                         g = metadata$cc_eea_old[i],
                         eu = cate[eu],
                         gr = 0,
                         l = 0.5,
                         p = p_ef,
                         k = k_ef,
                         # speed = Speed(metadata$speed[i]), 
                         fcorr = if(nrow(f_fcorr) == 0) rep(1, 8) else f_fcorr$value)
      })
    }
    
    if(IM) {
      stop("Aun no ha sido implementado el efecto de IM :(")
      ok <- im_ok[[metadata$vehicles[i]]][1:ncol(veh)]
      nok <- 1 - ok
      if(pol[j] == "CO")fim <- im_co[[metadata$vehicles[i]]][1:ncol(veh)] 
      if(pol[j] %in% c("HC", "NMHC")) fim <- im_hc[[metadata$vehicles[i]]][1:ncol(veh)]
      if(pol[j] %in% c("NO", "NO2", "NOx")) fim <- im_nox[[metadata$vehicles[i]]][1:ncol(veh)]
      if(pol[j] %in% c("PM")) fim <- im_pm[[metadata$vehicles[i]]][1:ncol(veh)]
      # check that fim is only 1
      if(unique(fim) == 1) ok <- 1
      # veh <- veh*
      ef <- EmissionFactors(matrix(as.numeric(ef)*ok + as.numeric(ef)*fim*nok, nrow = 1))
    }
    
    array_x <- emis(
      veh = veh_j, 
      lkm = net$lkm, 
      ef = ef, 
      speed = speed, 
      agemax = 40, 
      profile = tfs[[metadata$vehicles[i]]], 
      nt = nt,
      verbose = verbose
    )
    
    x_DF <- emis_post(
      arra = array_x,
      veh = metadata$vehicles[i],
      size = metadata$size[i],
      fuel = metadata$fuel[i],
      pollutant = pol[j],
      type_emi = "Exhaust",
      by = "veh"
    )

    fwrite(x_DF, "emi/exhaust.csv", append = TRUE)
    
    x_ST <- emis_post(
      arra = array_x,
      veh = metadata$vehicles[i],
      size = metadata$size[i],
      fuel = metadata$fuel[i],
      pollutant = pol[j],
      type_emi = "Exhaust",
      by = "streets"
    )
    
    x_ST$fuel <- metadata$fuel[i]
    
  fwrite(x_ST, paste0("emi/", metadata$vehicles[i], "/", pol[j], ".csv"), append = FALSE)
    
    
    
    
  }
}


switch(language,
       "portuguese" = message("\nEmissões em: /emi/exhaust.csv:"),
       "english" = message("\nEmissions in: /emi/exhaust.csv"),
       "spanish" = message("\nEmisiones en: /emi/exhaust.csv")
)


switch(language,
       "portuguese" = message("Limpando..."),
       "english" = message("Cleaning..."),
       "spanish" = message("Limpiando...")
)
