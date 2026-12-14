# Define server logic
server <- function(input, output, session){
  
  session$allowReconnect(TRUE)
  
  # Add this at the beginning of your app script
  if (Sys.getenv("R_CONFIG_ACTIVE") == "shinyapps" || identical(Sys.getenv("CONNECT_CLOUD"), "true") || TRUE) {
    options(chromote.args = c("--no-sandbox", "--disable-gpu", "--disable-dev-shm-usage"))
  }
  
  exp_bcr <- reactiveVal(NULL)
  exp_ref <- reactiveVal(NULL)
  exp_current <- reactiveVal(NULL)
  exp_allSpec <- reactiveVal(NULL)
  exp_cell <- reactiveVal(NULL)
  spp_code <- reactiveVal(NULL)
  sector_sensitivity <- reactiveVal(NULL)
  linear_sensitivity <- reactiveVal(NULL)
  vuln_dat <- reactiveVal(NULL)
  report_version <- reactiveVal(FALSE)
  report_ready <- reactiveVal(FALSE)
  # vulnerability_report <- reactiveVal(NULL)
  risk_area <- reactiveVal(NULL)
  risk_report_ready <- reactiveVal(FALSE)
  
  # Reports are rendered in a temporary folder specific to the session (the app folder may be
  # read-only, and users must not overwrite each other's report), then served to the iframe
  report_dir <- tempfile("report_")
  dir.create(report_dir)
  report_path <- paste0("report_", session$token)
  addResourcePath(report_path, report_dir)
  session$onSessionEnded(function() {
    removeResourcePath(report_path)
    unlink(report_dir, recursive = TRUE)
  })
  ################################################################################################
  
  
  # RELOAD
  observeEvent(input$reload_btn, {
    showModal(
      modalDialog(
        title = "Confirm reload",
        tagList(
          p("You are about to reload the application."),
          p("Any unsaved work or pending downloads may be lost."),
          p("Do you want to reload the app?")
        ),
        footer = tagList(
          modalButton("No"),
          actionButton("confirm_reload", "Yes", class = "btn-danger")
        ),
        easyClose = FALSE
      )
    )
  })
  
  observeEvent(input$confirm_reload, {
    removeModal()
    session$reload()
  })
  
  # Get the pathway to Rmd file for the selected species account
  # spp_file <- reactive({paste0("Rmd/spp_accounts/text_spp_", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, ".md")}) 
  
  # Filter the exposure data to the selected species (bcr and osr), production field, and lease holder (osr) for the reference and current conditions
  observe({
    if(input$spp != "All species"){
      exp_bcr(bcr_exp |> 
                filter(spp_code == spp_tbl[spp_tbl$CommonName == input$spp, ]$speciesCode) |> 
                mutate(osr_pct = round(osr_pct*100, 2), osr_index = round(osr_index, 2))
      )
    }
  })
  
  observeEvent(input$prod_field, {
    holders <- lease_osa_matrix |>
      dplyr::filter(osa == toupper(input$prod_field)) |>
      dplyr::pull(lease_holder) |>
      unique()
    
    updateSelectInput(session, "app_holder", choices = holders, selected = holders[1])
  })
  
  observeEvent(input$spp, {
    report_ready(FALSE)
  })
  
  # Create the reference exposure map for the BCR using the BAM map or the cell map (all spp)
  
  output$map <- renderLeaflet({
    if(input$spp == "All species"){
      r <- rast("www/exposure_maps/cell_exposure_sum.tif")
      pal <- colorNumeric(palette = "Spectral", domain = values(r), na.color = "transparent")
      map <- leaflet() %>%
        addMapPane(name = "ground", zIndex=380) %>%
        addProviderTiles("Esri.WorldGrayCanvas", group="baseMap")|> 
        # Fit bounds to BCR 6S extent and add the osr area polygons
        fitBounds(lng1 = -117.91614, lat1 = 53.54062, lng2 = -110.00558, lat2 = 57.99188) |> 
        addRasterImage(r, colors = "viridis", opacity = 0.8) |> 
        addPolygons(
          data = osr, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 2, 
          color = "red", 
          dashArray = "3", 
          highlightOptions = highlightOptions(weight = 5, color = "white", bringToFront = TRUE),
          label = ~Area_Name
        )
    }else{
      r <- rast(paste0("www/bam_v5_4326/", spp_tbl[spp_tbl$CommonName == input$spp, ]$speciesCode, "_can72_2020.tif"))
      eb <- exp_bcr()
      labels_bcr6s <- sprintf(
        "<strong>BCR 6S pop: %s</strong><br/>OSR pop: %s<strong><br/>Percent of BCR pop in OSR: %s</strong><br/>OSR exposureiii index: %s",
        eb$bcr_pop, eb$osr_pop, eb$osr_pct, eb$osr_index
      ) %>% lapply(htmltools::HTML)
      
      pal <- colorNumeric(palette = "Spectral", domain = values(r), na.color = "transparent")
      map <- leaflet() %>%
        addMapPane(name = "ground", zIndex=380) %>%
        addProviderTiles("Esri.WorldGrayCanvas", group="baseMap")|> 
        # Fit bounds to BCR 6S extent and add the osr area polygons
        fitBounds(lng1 = -116.0, lat1 = 50, lng2 = -105.0, lat2 = 58) |> 
        addRasterImage(r$mean, colors = "viridis", opacity = 0.8) |> 
        addPolygons(
          data = eb, 
          fillColor = NA, 
          fillOpacity = 0, 
          weight = 1, 
          color = "black", 
          label = ~labels_bcr6s
        ) |> 
        addPolygons(
          data = osr, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 2, 
          color = "red", 
          dashArray = "3", 
          highlightOptions = highlightOptions(weight = 5, color = "white", bringToFront = TRUE),
          label = ~Area_Name
        )
      
      if(!is.null(input$prod_field)){
        osr_selected <- osr |>
          dplyr::filter(Area_Name %in% input$prod_field)
        map <- map |>
          addPolygons(data = osr_selected,  fillColor = NA, fillOpacity = 0, weight = 4, color = "red", group = "selected_osr")
      }
      map
    }
    
  })
  
  # Create the current exposure map for the OSR using the ABMI prediction map
  output$map_current <- renderLeaflet({
    if(input$spp != "All species"){
      rc <- rast(paste0("www/spp_pred_current/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_osr_current.tif"))
      pal <- colorNumeric(palette = "Spectral", domain = values(rc), na.color = "transparent")
      leaflet() %>%
        addMapPane(name = "ground", zIndex=380) %>%
        addProviderTiles("Esri.WorldGrayCanvas", group="baseMap")|> 
        # Fit bounds to BCR 6S extent
        fitBounds(lng1 = -117.91614, lat1 = 53.54062, -110.00558, lat2 = 57.99188) |> 
        addRasterImage(rc$Species, colors = "viridis", opacity = 0.8) |> 
        addPolygons(
          data = osr, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 4, 
          color = "red", 
          dashArray = "3", 
          highlightOptions = highlightOptions(weight = 5, color = "white", bringToFront = TRUE),
          label = ~Area_Name
        )
    }else{
      NULL
    }
    
  })
  
  
  # Create the updated OSR maps with selected species, production field, and lease holder
  observeEvent(input$co_prodField, {
    
    # Initialize Leaflet maps
    output$map <- renderLeaflet({
      leaflet() |>
        addMapPane(name = "ground", zIndex=380) |> 
        addProviderTiles("Esri.WorldGrayCanvas", group="baseMap") |> 
        fitBounds(lng1 = -117.91614, lat1 = 53.54062, -110.00558, lat2 = 57.99188)
    })
    
    output$map_current <- renderLeaflet({
      leaflet() |>
        addMapPane(name = "ground", zIndex=380) |> 
        addProviderTiles("Esri.WorldGrayCanvas", group="baseMap") |> 
        fitBounds(lng1 = -117.91614, lat1 = 53.54062, -110.00558, lat2 = 57.99188)
    })
    
    # Clear previous map features
    leafletProxy("map") |>
      clearMarkers() |>
      clearShapes() |>
      clearControls()
    
    leafletProxy("map_current") |>
      clearMarkers() |>
      clearShapes() |>
      clearControls()
    
    if(input$spp == "All species"){
      cop <- lease_exp_ref |> filter(osa == input$prod_field & lease_holder == input$app_holder)
      if(isTRUE(nrow(cop) == 0)){
        showModal(modalDialog(
          title = "The selected lease holders do not occur within the selected Oil Sands Area",
          "Prior to generating the data, you must confirm that the selected OSA contains leases belonging to the selected lease holder.",
          easyClose = TRUE,
          footer =  "Click anywhere on the screen to close this message.")
        )
      }
      req(isTRUE(nrow(cop) > 0))
      
      re <- rast("www/exposure_maps/cell_exposure_sum.tif")
      pf <- osr |> filter(Area_Name == input$prod_field)
      
      exp_allSpec(vulnerability_data_lease |> 
                    filter(osa == input$prod_field & lease_holder == input$app_holder))
      
      ca <- exp_allSpec()
      ca1 <- ca |> 
        group_by(lease) |> 
        summarize(tot_exp = round(sum(lease_exp), 2), geometry = st_union(geometry), lease_holder = unique(lease_holder)) |> 
        st_make_valid() |> 
        mutate(area_km = as.numeric(st_area(geometry))/1000^2) |>
        mutate(relative_exp = round(tot_exp/area_km, 2)) |> 
        st_transform(crs = 4326)
      
      ca_pt <- st_centroid(st_make_valid(ca1))
      
      # Create the labels for the leases from the data files
      labels_allSpec <- sprintf(
        "<strong>Lease holder: %s</strong><br/>Lease no: %s</strong><br/>Lease exposure: %s</strong><br/>Lease exposure per square km: %s",
        ca_pt$lease_holder, ca_pt$lease, ca_pt$tot_exp, ca_pt$relative_exp
      ) %>% lapply(htmltools::HTML)
      
      leafletProxy("map") |>
        addRasterImage(re, colors = "viridis", opacity = 0.8) |> 
        addPolygons(
          data = pf, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 4, 
          color = "red", 
          dashArray = "3"
        )  |> 
        addPolygons(
          data = ca1, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 2, 
          color = "yellow", 
          dashArray = "3", 
          label = ~lease
        ) |> 
        addMarkers(
          data = ca_pt, 
          label = ~labels_allSpec
        )
      
    }else{
      cop <- lease_exp_ref |> filter(osa == input$prod_field & lease_holder == input$app_holder)
      if(isTRUE(nrow(cop) == 0)){
        showModal(modalDialog(
          title = "The selected lease holders do not occur within the selected Oil Sands Area",
          "Prior to generating the data, you must confirm that the selected OSA contains leases belonging to the selected lease holder.",
          easyClose = TRUE,
          footer =  "Click anywhere on the screen to close this message.")
        )
      }
      req(isTRUE(nrow(cop) > 0))
      
      r1 <- rast(paste0("www/spp_pred_reference/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_osr_reference.tif"))
      rc <- rast(paste0("www/spp_pred_current/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_osr_current.tif"))
      pf <- osr |> filter(Area_Name == input$prod_field)
      
      exp_ref(lease_exp_ref |> filter(spp == spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID & osa == input$prod_field & lease_holder == input$app_holder) |> 
                mutate(common_name = input$spp))
      exp_current(lease_exp_current |> filter(spp == spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID & osa == input$prod_field & lease_holder == input$app_holder) |> 
                    mutate(common_name = input$spp))
      b <- st_bbox(osr)
      
      cf <- exp_ref()
      cf_pt <- st_centroid(st_make_valid(exp_ref()))
      cfc <- exp_current()
      cfc_pt <- st_centroid(st_make_valid(exp_current()))
      
      # Create the labels for the leases from the data files
      labels <- sprintf(
        "<strong>Lease holder: %s</strong><br/>Lease no: %s<strong><br/>Lease pop: %s</strong><br/>Percent of OSR pop: %s</strong><br/>Exposure index: %s",
        cf_pt$lease_holder, cf_pt$lease, cf_pt$lease_pop, cf_pt$lease_pct*100, cf_pt$lease_index
      ) %>% lapply(htmltools::HTML)
      
      labels_current <- sprintf(
        "<strong>Lease holder: %s</strong><br/>Lease no: %s<strong><br/>Lease pop: %s</strong><br/>Percent of OSR pop: %s</strong><br/>Exposure index: %s",
        cfc_pt$lease_holder, cfc_pt$lease, cfc_pt$lease_pop, cfc_pt$lease_pct*100, cfc_pt$lease_index
      ) %>% lapply(htmltools::HTML)
      
      # Create the maps for the reference exposure
      leafletProxy("map") |> 
        clearMarkers() |> 
        clearShapes() |> 
        addRasterImage(r1$Species, colors = "viridis", opacity = 0.8) |> 
        addPolygons(
          data = pf, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 4, 
          color = "red", 
          dashArray = "3"
        )  |> 
        addPolygons(
          data = cf, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 2, 
          color = "yellow", 
          dashArray = "3", 
          label = ~lease
        ) |> 
        addMarkers(
          data = cf_pt, 
          label = ~labels
        )
      
      # Create the maps for the current exposure
      leafletProxy("map_current") |> 
        clearMarkers() |> 
        clearShapes() |> 
        addMapPane(name = "ground", zIndex=380) |> 
        addProviderTiles("Esri.WorldGrayCanvas", group="baseMap") |> 
        fitBounds(lng1 = -117.91614, lat1 = 53.54062, -110.00558, lat2 = 57.99188) |> 
        addRasterImage(rc$Species, colors = "viridis", opacity = 0.8) |> 
        addPolygons(
          data = pf, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 4, 
          color = "red", 
          dashArray = "3"
        )  |> 
        addPolygons(
          data = cfc, 
          fillColor = NA, 
          fillOpacity = 0,
          weight = 2, 
          color = "yellow", 
          dashArray = "3", 
          label = ~lease
        ) |> 
        addMarkers(
          data = cfc_pt, 
          label = ~labels_current
        )
    }
    
    
  })
  
  
  observeEvent(input$render_report, {
    
    if(isTRUE(input$co_prodField == 0)){
      showModal(modalDialog(
        title = "Please confirm selected AOI and lease",
        "Prior to generating the report, you must confirm selected AOI and leases.",
        easyClose = TRUE,
        footer = NULL)
      )
    }
    req(isTRUE(input$co_prodField > 0))
    
    showNotification("Processing data for your report...", type = "message")
    
    if(input$spp == "All species"){
      
      re <- rast("www/exposure_maps/cell_exposure_sum.tif")
      pf <- osr |> filter(Area_Name == input$prod_field)
      
      exp_allSpec(vulnerability_data_lease |> 
                    filter(osa == input$prod_field & lease_holder == input$app_holder))
      
      ca <- exp_allSpec()
      ca1 <- ca |> 
        group_by(lease) |> 
        summarize(tot_exp = round(sum(lease_exp), 2), geometry = st_union(geometry), lease_holder = unique(lease_holder)) |> 
        st_make_valid() |> 
        mutate(area_km = as.numeric(st_area(geometry))/1000^2) |>
        mutate(relative_exp = round(tot_exp/area_km, 2)) |> 
        st_transform(crs = 4326)
      
      ca_pt <- st_centroid(st_make_valid(ca1))
      
      # Create the labels for the leases from the data files
      labels_allSpec <- sprintf(
        "<strong>Lease holder: %s</strong><br/>Lease no: %s</strong><br/>Lease exposure: %s</strong><br/>Lease exposure per square km: %s",
        ca_pt$lease_holder, ca_pt$lease, ca_pt$tot_exp, ca_pt$relative_exp
      ) %>% lapply(htmltools::HTML)
      
      params <- list(
        production_field = osr |> filter(Area_Name == input$prod_field), 
        lease_holder = input$app_holder,
        lease_data = ca1, 
        exposure_rast = re,
        allSpec_sf = exp_allSpec(), 
        ca_pt = ca_pt, 
        labels_allSpec = labels_allSpec, 
        spp_list = final_abmi_spp_list
      )
      
      vulnerability_report <- "www/vulnerability_ms_report.Rmd"
      
    }else{
      # Get rasters and datasets for report (exp_ref and r1 are repeated from above)
      r1 <- rast(paste0("www/spp_pred_reference/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_osr_reference.tif"))
      rc <- rast(paste0("www/spp_pred_current/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_osr_current.tif"))
      r3 <- rast(paste0("www/exposure_maps/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_grid_exposure.tif"))
      dat <- reactive({
        vulnerability_table |> filter(SpeciesID == spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID)
      })
      sector_sensitivity(sector_eff |> filter(Common_Name == input$spp))
      linear_sensitivity(linear_eff |> filter(Common_Name == input$spp))
      vuln_dat(vulnerability_data |> filter(CommonName == input$spp))
      exp_cell(vulnerability_data_lease |> filter(CommonName == input$spp & osa == input$prod_field & lease_holder == input$app_holder))
      
      cf <- exp_ref()
      cf_pt <- st_centroid(st_make_valid(exp_ref()))
      cfc <- exp_current()
      cfc_pt <- st_centroid(st_make_valid(exp_current()))
      cc <- exp_cell()
      cc1 <- st_make_valid(cc) |> 
        mutate(area_km = as.numeric(st_area(geometry))/1000^2) |>
        mutate(relative_exp = lease_exp/(area_km/total_lease_exp)) |> 
        st_transform(crs = 4326)
      cc_pt <- st_centroid(cc1)
      
      # Create the labels for the leases from the data files
      labels <- sprintf(
        "<strong>Lease holder: %s</strong><br/>Lease no: %s<strong><br/>Lease pop: %s</strong><br/>OSR pct: %s</strong><br/>Exposure index: %s",
        cf_pt$lease_holder, cf_pt$lease, cf_pt$lease_pop, cf_pt$lease_pct, cf_pt$lease_index
      ) %>% lapply(htmltools::HTML)
      
      labels_current <- sprintf(
        "<strong>Lease holder: %s</strong><br/>Lease no: %s<strong><br/>Lease pop: %s</strong><br/>OSR pct: %s</strong><br/>Exposure index: %s",
        cfc_pt$lease_holder, cfc_pt$lease, cfc_pt$lease_pop, cfc_pt$lease_pct, cfc_pt$lease_index
      ) %>% lapply(htmltools::HTML)
      
      labels_cell <- sprintf(
        "<strong>Lease holder: %s</strong><br/>Lease no: %s</strong><br/>Lease exposure: %s</strong><br/>Lease exposure per square km: %s",
        cc_pt$lease_holder, cc_pt$lease, cc_pt$lease_exp, cc_pt$relative_exp
      ) %>% lapply(htmltools::HTML)
      
      params <- list(
        bird = input$spp,
        SpeciesID = spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID,
        osa = input$prod_field,
        lease_holder = input$app_holder,
        reference_rast = r1,
        current_rast = rc,
        exposure_rast = r3,
        exposure_bcr = exp_bcr(),
        current_sf = exp_current(),
        reference_sf = exp_ref(),
        cell_sf = exp_cell(),
        production_field = osr |> filter(Area_Name == input$prod_field), 
        sector_sens = sector_sensitivity(), 
        linear_sens = linear_sensitivity(),
        vuln_data = vuln_dat(), 
        cf_pt = cf_pt, 
        labels = labels, 
        cfc_pt = cfc_pt, 
        labels_current = labels_current, 
        cc_pt = cc_pt, 
        labels_cell = labels_cell
      )
      
      vulnerability_report <- "www/vulnerability_report.Rmd"
    }
    
    
    
    # An uncaught error here would end the session and leave the app greyed out
    rendered <- tryCatch({
      render_report_html(vulnerability_report, params, report_dir, "vulnerability.html")
      TRUE
    }, error = function(e) {
      message("Report rendering failed: ", conditionMessage(e))
      showModal(modalDialog(
        title = "The report could not be created",
        conditionMessage(e),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
      FALSE
    })
    req(rendered)
    
    report_ready(TRUE)
    report_version(report_version() + 1)
    
    
  })
  
  
  output$vulnerability_report <- renderUI({
    
    req(report_ready())
    
    tags$iframe(
      src = paste0(
        report_path, "/vulnerability.html?v=",
        report_version()
      ),
      width = "100%",
      height = "1000px",
      frameborder = 0
    )
  })
  
  observeEvent(input$risk_spp, {
    risk_report_ready(FALSE)
  })
  
  ## ---------------------------------------------------------------------------------------
  ## Create the quantitative risk assessment report
  ## ---------------------------------------------------------------------------------------
  
  observeEvent(input$spp_lease, {
    showNotification("Processing data for your report...", type = "message")
    
    risk_area(input$lease_name) 
    
    if(input$risk_spp == "All species"){
      
      if(risk_area() == "Full OSR"){
        risk_stats <- total_risk_osr
      }else if(risk_area() == "All leases"){
        risk_stats <- total_risk_lease
      }else{
        risk_stats <- total_risk_lease_area |> 
          filter(lease == risk_area()) |> 
          select(-lease)
      }
      
      risk_long <- risk_stats %>%
        pivot_longer(
          cols = -spp,                 # Pivot all columns EXCEPT 'id'
          names_to = "scenario",          # New column name for the old column headers
          values_to = "risk_value"   # New column name for the values
        )

      output$dens_plot <- renderPlot({
        ggplot(risk_long, aes(x = factor(scenario), y = risk_value, fill = scenario)) +
          geom_violin() + 
          theme_classic() + 
          scale_fill_manual(values = cbbPalette[2:4]) + 
          scale_x_discrete(labels = c("baseline_OS" = "Baseline, OS", "climate" = "Climate change", "climate_OS" = "Climate change, OS")) +
          labs(
            x = "Scenario",
            y = "Total risk (area under the risk curve)",
            title = "Violin plot of total risk among all species",
          ) +
          theme(legend.position = "none")
      })
      
      risk_ordered <- risk_long %>%
        group_by(spp) %>%
        mutate(total_value = sum(risk_value)) %>%
        ungroup()
      
      risk_ordered$category_var <- reorder(risk_ordered$spp, risk_ordered$total_value)
      
      risk_ordered <- risk_ordered |> 
        mutate(scenario = fct_rev(scenario), pct_rank = percent_rank(total_value)) |> 
        filter(pct_rank >= 0.8)
      
      output$decline_plot <- renderPlot({
        ggplot(risk_ordered, aes(x = category_var, y = risk_value, fill = scenario)) +
          geom_col(position = "stack") +
          scale_fill_manual(values = cbbPalette[c(4, 3, 2)]) + 
          coord_flip() +  # Makes the stacked bars horizontal
          labs(
            x = "Species", 
            y = "Total risk", 
            fill = "Scenario"
          ) +
          theme_minimal()
      })
      
    }else{
      spp_code(vulnerability_table$SpeciesID[which(vulnerability_table$CommonName == input$risk_spp)]) 
      risk_results <- risk_results_list[which(names(risk_results_list) == spp_code())][[1]] 
      osr_risk <- osr_risk_data[which(names(osr_risk_data) == spp_code())][[1]]
      
      if(risk_area() == "Full OSR"){
        risk_stats <- osr_risk
      }else if(risk_area() == "All leases"){
        risk_stats <- risk_results |> 
          group_by(scenario, iter) |> 
          summarise(pop_size = sum(pop_size))
      }else{
        risk_stats <- risk_results |> 
          filter(lease_name == risk_area())
      }
      
      output$dens_plot <- renderPlot({
        ggplot(data = risk_stats) + geom_density(aes(x = pop_size/1e6, fill = scenario), alpha = 0.4) + 
          theme_classic() + 
          scale_fill_manual(values = cbbPalette[1:4], name = "Scenario", labels = c("Baseline, non-OS", "Baseline, OS", "Climate change, non-OS", "Climate change, OS")) + 
          xlab("\nPopulation size (millions)") + ylab("Probability density\n") + theme(axis.title.x = element_text(size = 20), axis.title.y = element_text(size = 20), 
                                                                                       axis.text = element_text(size = 15), legend.text = element_text(size = 15), 
                                                                                       legend.title = element_text(size = 20), 
                                                                                       plot.title = element_text(size = 20)) + 
          ggtitle("Density distributions of future population size estimates under uncertainty.")
      })
      
      dectab <- do.call(cbind, lapply(2:length(scenario_names), function(i){
        sapply(1:length(decline_list), function(j){
          pctDecline_fxn_sim(spp = risk_stats, baseline_scenario = scenario_names[1], comp_scenario = scenario_names[i], prop_decline = decline_list[j], num.sim = 1000)
        })
      }))
      
      output$decline_plot <- renderPlot({
        d <- dectab
        colnames(d) <- scenario_names[2:4] 
        
        decline <- data.frame(pct_decline = decline_list*100, d)
        spp_decline <- decline %>% 
          gather(scenario, response, baseline_OS:climate_OS, factor_key = TRUE)
        
        ggplot(data = spp_decline, aes(x = pct_decline, y = response, group = scenario)) + 
          geom_line(aes(colour = scenario), linewidth = 1) + 
          scale_colour_manual(values = cbbPalette[2:4], name = "Comparison \nscenario", labels = c("Baseline, OS", "Climate change", "Climate change, OS")) + 
          theme_classic() + xlab("% Population loss relative to historic \nclimate with no Oil Sands development") + ylab("Probability\n") + 
          theme(axis.title.x = element_text(size = 20), axis.title.y = element_text(size = 20), 
                axis.text = element_text(size = 15), legend.text = element_text(size = 15), 
                legend.title = element_text(size = 20)) + ylim(c(0, 1))
      })
    }
    
    risk_report_ready(TRUE)
    
  })
  
  ## *******************************************************************************
  # Downloads for the vulnerability assessment tab ---------------------------------
  ## *******************************************************************************
  output$download_data_ui <- renderUI({
    req(report_ready())
    downloadButton("dwd_data", "Download data and report", style="margin-top: 20px;  width: 250px;")
  })
  
  output$dwd_data <- downloadHandler(
    filename = function() {
      paste0("vulnerability-", input$spp, "-", input$prod_field, "-", input$app_holder, "-", Sys.Date(), ".zip")
    },
    
    content = function(file) {
      
      showModal(modalDialog("Preparing download...", footer = NULL))
      on.exit(removeModal(), add = TRUE)
      
      #set temp folder
      tmpdir <- tempfile("vulnerability_")
      dir.create(tmpdir)
      
      
      # write in temp
      if(input$spp == "All species"){
        # readme <- readLines("www/vulnerability_ms_readme.txt")
        re <- rast("www/exposure_maps/cell_exposure_sum.tif")
        pf <- osr |> filter(Area_Name == input$prod_field)
        # writeLines(readme, file.path(tmpdir, "README.txt"))
        write.csv(final_abmi_spp_list, file = file.path(tmpdir, "final_abmi_spp_list.csv"), row.names = FALSE)
        
        writeRaster(re, filename = file.path(tmpdir, "allSpec_exposure_osr.tif"))
        
        exp_allSpec(vulnerability_data_lease |> 
                      filter(osa == input$prod_field & lease_holder == input$app_holder))
        
        ca <- exp_allSpec()
        ca1 <- ca |> 
          group_by(lease) |> 
          summarize(tot_exp = round(sum(lease_exp), 2), geometry = st_union(geometry), lease_holder = unique(lease_holder)) |> 
          st_make_valid() |> 
          mutate(area_km = as.numeric(st_area(geometry))/1000^2) |>
          mutate(relative_exp = round(tot_exp/area_km, 2)) |> 
          st_transform(crs = 4326)
        
        ca_pt <- st_centroid(st_make_valid(ca1))
        
        st_write(ca, dsn = file.path(tmpdir, "allSpecies_exposure_spp.shp"), driver = "ESRI Shapefile", delete_layer = TRUE, quiet = TRUE)
        st_write(ca1, dsn = file.path(tmpdir, "allSpecies_exposure_lease.shp"), driver = "ESRI Shapefile", delete_layer = TRUE, quiet = TRUE)
        
        
        # Create the labels for the leases from the data files
        labels_allSpec <- sprintf(
          "<strong>Lease holder: %s</strong><br/>Lease no: %s</strong><br/>Lease exposure: %s</strong><br/>Lease exposure per square km: %s",
          ca_pt$lease_holder, ca_pt$lease, ca_pt$tot_exp, ca_pt$relative_exp
        ) %>% lapply(htmltools::HTML)
        
        params <- list(
          production_field = osr |> filter(Area_Name == input$prod_field), 
          lease_holder = input$app_holder,
          lease_data = ca1, 
          exposure_rast = re,
          allSpec_sf = exp_allSpec(), 
          ca_pt = ca_pt, 
          labels_allSpec = labels_allSpec, 
          spp_list = final_abmi_spp_list
        )
        
        vulnerability_report <- "www/vulnerability_ms_report.Rmd"
        
      }else{
        
        readme <- readLines("www/vulnerability_readme.txt")
        exposure_bcr <- st_drop_geometry(exp_bcr())
        reference_exposure <- exp_ref()
        current_exposure <- exp_current()
        writeLines(readme, file.path(tmpdir, "README.txt"))
        write.csv(exposure_bcr, file = file.path(tmpdir, "exposure_bcr.csv"), row.names = FALSE)
        st_write(reference_exposure, dsn = file.path(tmpdir, "reference_exposure_lease.shp"), driver = "ESRI Shapefile", delete_layer = TRUE, quiet = TRUE)
        st_write(current_exposure, dsn = file.path(tmpdir, "current_exposure_lease.shp"), driver = "ESRI Shapefile", delete_layer = TRUE, quiet = TRUE)
        
        r1 <- rast(paste0("www/spp_pred_reference/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_osr_reference.tif"))
        rc <- rast(paste0("www/spp_pred_current/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_osr_current.tif"))
        r3 <- rast(paste0("www/exposure_maps/", spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID, "_grid_exposure.tif"))
        writeRaster(r1, filename = file.path(tmpdir, "reference_sdm_osr.tif"))
        writeRaster(rc, filename = file.path(tmpdir, "current_sdm_osr.tif"))
        writeRaster(r3, filename = file.path(tmpdir, "exposure_osr.tif"))
        
        
        
        write.csv(sector_sensitivity(), file = file.path(tmpdir, "sector_sensitivity.csv"), row.names = FALSE)
        write.csv(linear_sensitivity(), file = file.path(tmpdir, "linear_sensitivity.csv"), row.names = FALSE)
        write.csv(vuln_dat(), file = file.path(tmpdir, "cell_exposure_data.csv"), row.names = FALSE)
        
        cf <- exp_ref()
        cf_pt <- st_centroid(st_make_valid(exp_ref()))
        cfc <- exp_current()
        cfc_pt <- st_centroid(st_make_valid(exp_current()))
        cc <- exp_cell()
        cc1 <- st_make_valid(cc) |> 
          mutate(area_km = as.numeric(st_area(geometry))/1000^2) |>
          mutate(relative_exp = lease_exp/(area_km/total_lease_exp)) |> 
          st_transform(crs = 4326)
        cc_pt <- st_centroid(cc1)
        
        # Create the labels for the leases from the data files
        labels <- sprintf(
          "<strong>Lease holder: %s</strong><br/>Lease no: %s<strong><br/>Lease pop: %s</strong><br/>OSR pct: %s</strong><br/>OSR index: %s",
          cf_pt$lease_holder, cfc_pt$lease, cfc_pt$lease_pop, cfc_pt$lease_pct, cfc_pt$lease_index
        ) %>% lapply(htmltools::HTML)
        
        labels_current <- sprintf(
          "<strong>Lease holder: %s</strong><br/>Lease no: %s<strong><br/>Lease pop: %s</strong><br/>OSR pct: %s</strong><br/>OSR index: %s",
          cfc_pt$lease_holder, cf_pt$lease, cf_pt$lease_pop, cf_pt$lease_pct, cf$lease_index
        ) %>% lapply(htmltools::HTML)
        
        labels_cell <- sprintf(
          "<strong>Lease holder: %s</strong><br/>Lease no: %s</strong><br/>Lease exposure: %s</strong><br/>Lease exposure per square km: %s",
          cc_pt$lease_holder, cc_pt$lease, cc_pt$lease_exp, cc_pt$relative_exp
        ) %>% lapply(htmltools::HTML)
        
        params <- list(
          bird = input$spp,
          SpeciesID = spp_tbl[spp_tbl$CommonName == input$spp, ]$SpeciesID,
          osa = input$prod_field,
          lease_holder = input$app_holder,
          reference_rast = r1,
          current_rast = rc,
          exposure_rast = r3,
          exposure_bcr = exp_bcr(),
          current_sf = exp_current(),
          reference_sf = exp_ref(),
          cell_sf = exp_cell(),
          production_field = osr |> filter(Area_Name == input$prod_field), 
          sector_sens = sector_sensitivity(), 
          linear_sens = linear_sensitivity(),
          vuln_data = vuln_dat(), 
          cf_pt = cf_pt, 
          labels = labels, 
          cfc_pt = cfc_pt, 
          labels_current = labels_current, 
          cc_pt = cc_pt, 
          labels_cell = labels_cell
        )
        
        vulnerability_report <- "www/vulnerability_report.Rmd"
        
      }
      
      # Render the Rmd to a .html for downloading
      # (in its own folder, so that only the final .html ends up in the zip)
      report_html <- render_report_html(
        vulnerability_report, params, file.path(report_dir, "download"), "vulnerability_report.html"
      )
      file.copy(report_html, file.path(tmpdir, "vulnerability_report.html"))
      
      
      # Zip everything
      oldwd <- getwd()
      setwd(tmpdir)
      on.exit(setwd(oldwd), add = TRUE)
      
      # return the zip folder
      zip::zipr(zipfile = file, files = dir(tmpdir, full.names = FALSE))
    }
  )
  
  # *******************************************************************************
  # Downloads for the risk assessment tab -----------------------------------------
  ## ******************************************************************************
  output$download_risk_data_ui <- renderUI({
    req(risk_report_ready())
    downloadButton("dwd_risk_data", "Download the risk assessment data and plots", style="margin-top: 20px;  width: 250px;")
  })  
  
  
  output$dwd_risk_data <- downloadHandler(
    filename = function() {
      paste0("risk-assessment-", input$risk_spp, "-", input$lease_name, "-", Sys.Date(), ".zip")
    },
    
    content = function(file) {
      
      showModal(modalDialog("Preparing download...", footer = NULL))
      on.exit(removeModal(), add = TRUE)
      
      #set temp folder
      tmpdir <- tempfile("risk_")
      dir.create(tmpdir)
      
      risk_area(input$lease_name) 
      
      if(input$risk_spp == "All species"){
        
        if(risk_area() == "Full OSR"){
          risk_stats <- total_risk_osr
        }else if(risk_area() == "All leases"){
          risk_stats <- total_risk_lease
        }else{
          risk_stats <- total_risk_lease_area |> 
            filter(lease == risk_area()) |> 
            select(-lease)
        }
        
        write.csv(risk_stats, file = file.path(tmpdir, "risk_stats.csv"), row.names = FALSE)
        
        risk_long <- risk_stats %>%
          pivot_longer(
            cols = -spp,                 # Pivot all columns EXCEPT 'id'
            names_to = "scenario",          # New column name for the old column headers
            values_to = "risk_value"   # New column name for the values
          )
        
        dens_plot <- ggplot(risk_long, aes(x = factor(scenario), y = risk_value, fill = scenario)) +
          geom_violin() + 
          theme_classic() + 
          scale_fill_manual(values = cbbPalette[2:4]) + 
          scale_x_discrete(labels = c("baseline_OS" = "Baseline, OS", "climate" = "Climate change", "climate_OS" = "Climate change, OS")) +
          labs(
            x = "Scenario",
            y = "Total risk (area under the risk curve)",
            title = "Violin plot of total risk among all species",
          ) +
          theme(legend.position = "none")
        
        ggsave(file.path(tmpdir, "violin_plot.png"), dens_plot, , height = 6, width = 10)
        
        risk_ordered <- risk_long %>%
          group_by(spp) %>%
          mutate(total_value = sum(risk_value)) %>%
          ungroup()
        
        risk_ordered$category_var <- reorder(risk_ordered$spp, risk_ordered$total_value)
        
        risk_ordered <- risk_ordered |> 
          mutate(scenario = fct_rev(scenario), pct_rank = percent_rank(total_value)) |> 
          filter(pct_rank >= 0.8)
        
        
        decline_plot <- ggplot(risk_ordered, aes(x = category_var, y = risk_value, fill = scenario)) +
          geom_col(position = "stack") +
          scale_fill_manual(values = cbbPalette[c(4, 3, 2)]) + 
          coord_flip() +  # Makes the stacked bars horizontal
          labs(
            x = "Species", 
            y = "Total risk", 
            fill = "Scenario"
          ) +
          theme_minimal()
        
        ggsave(file.path(tmpdir, "total_risk_plot.png"), decline_plot, height = 10, width =12)
        
      }else{
        
        # write in temp
        readme <- readLines("www/risk_readme.txt")
        writeLines(readme, file.path(tmpdir, "README.txt"))
        spp_code(vulnerability_table$SpeciesID[which(vulnerability_table$CommonName == input$risk_spp)]) 
        risk_results <- risk_results_list[which(names(risk_results_list) == spp_code())][[1]] 
        osr_risk <- osr_risk_data[which(names(osr_risk_data) == spp_code())][[1]]
        risk_area(input$lease_name) 
        
        if(risk_area() == "Full OSR"){
          risk_stats <- osr_risk
        }else if(risk_area() == "All leases"){
          risk_stats <- risk_results |> 
            group_by(scenario, iter) |> 
            summarise(pop_size = sum(pop_size))
        }else{
          risk_stats <- risk_results |> 
            filter(lease_name == risk_area())
        }
        
        dens_plot <- ggplot(data = risk_stats) + geom_density(aes(x = pop_size/1e6, fill = scenario), alpha = 0.4) + 
          theme_classic() + 
          scale_fill_manual(values = cbbPalette[1:4], name = "Scenario", labels = c("Baseline, non-OS", "Baseline, OS", "Climate change, non-OS", "Climate change, OS")) + 
          xlab("\nPopulation size (millions)") + ylab("Probability density\n") + theme(axis.title.x = element_text(size = 20), axis.title.y = element_text(size = 20), 
                                                                                       axis.text = element_text(size = 15), legend.text = element_text(size = 15), 
                                                                                       legend.title = element_text(size = 20), 
                                                                                       plot.title = element_text(size = 20)) + 
          ggtitle("Density distributions of future population size estimates under uncertainty.")
        
        ggsave(filename = file.path(tmpdir, "density_plot.png"), dens_plot, height = 6, width = 10)
        
        dectab <- do.call(cbind, lapply(2:length(scenario_names), function(i){
          sapply(1:length(decline_list), function(j){
            pctDecline_fxn_sim(spp = risk_stats, baseline_scenario = scenario_names[1], comp_scenario = scenario_names[i], prop_decline = decline_list[j], num.sim = 1000)
          })
        }))
        
        colnames(dectab) <- scenario_names[2:4] 
        
        decline <- data.frame(pct_decline = decline_list*100, dectab)
        spp_decline <- decline %>% 
          gather(scenario, response, baseline_OS:climate_OS, factor_key = TRUE)
        
        dec_plot <- ggplot(data = spp_decline, aes(x = pct_decline, y = response, group = scenario)) + 
          geom_line(aes(colour = scenario), linewidth = 1) + 
          scale_colour_manual(values = cbbPalette[2:4], name = "Comparison \nscenario", labels = c("Baseline, OS", "Climate change", "Climate change, OS")) + 
          theme_classic() + xlab("% Population loss relative to historic \nclimate with no Oil Sands development") + ylab("Probability\n") + 
          theme(axis.title.x = element_text(size = 20), axis.title.y = element_text(size = 20), 
                axis.text = element_text(size = 15), legend.text = element_text(size = 15), 
                legend.title = element_text(size = 20)) + ylim(c(0, 1))
        
        ggsave(filename = file.path(tmpdir, "decline_plot.png"), dec_plot, height = 6, width = 10)
        
        write.csv(risk_stats, file.path(tmpdir, "population-scenario.csv"), row.names = FALSE)
        write.csv(decline, file.path(tmpdir, "decline-probabilities.csv"), row.names = FALSE)
        
      }
      
      
      # Zip everything
      oldwd <- getwd()
      setwd(tmpdir)
      on.exit(setwd(oldwd), add = TRUE)
      
      # return the zip folder
      zip::zipr(zipfile = file, files = dir(tmpdir, full.names = FALSE))
      
    }
    
  )
  
  
}