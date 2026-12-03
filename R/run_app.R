# Safe scalar fallback helper for Shiny numeric inputs (handles NULL/NA/NaN/Inf).
.tc_safe_num <- function(val, default, allow_zero = FALSE) {
  if (is.null(val) || length(val) != 1L || !is.numeric(val) ||
      is.na(val) || !is.finite(val)) {
    return(default)
  }
  if (allow_zero) {
    if (val < 0) return(default)
  } else {
    if (val <= 0) return(default)
  }
  val
}

# Bilingual (EN/TR) UI string lookup for run_app() using pure ASCII escapes.
.tc_app_labels <- function(lang = "en") {
  if (identical(lang, "tr")) {
    return(list(
      title = "tcmedium: \u0130yon Uzay\u0131 Form\u00fclasyon ve Stok Planlama",
      tab_basal = "Bazal Ortam ve Hidratlar",
      tab_lp = "Ters LP \u00c7\u00f6z\u00fcc\u00fc",
      tab_stock = "BBD ve Stok Plan\u0131",
      tab_methods = "Y\u00f6ntem Metni",
      basal_medium = "Bazal besin ortam\u0131",
      strength = "Ortam g\u00fcc\u00fc (x)",
      volume_l = "Hedef hacim (L)",
      sucrose = "S\u00fckroz (g/L)",
      hydrates_hdr = "Yayg\u0131n hidrat ikameleri (molar de\u011fi\u015fmez)",
      swap_ca = "CaCl2.2H2O -> CaCl2 (susuz)",
      swap_mg = "MgSO4.7H2O -> MgSO4 (susuz)",
      lp_mode = "LP modu",
      lp_balance = "Y\u00fck dengeleme",
      lp_objective = "Ama\u00e7 fonksiyonu",
      pgr_compound = "Bitki b\u00fcy\u00fcme d\u00fczenleyicisi (BBD)",
      pgr_value = "BBD deri\u015fimi",
      pgr_unit = "BBD birimi",
      pgr_add = "Se\u00e7ili BBD'yi mevcut re\u00e7ete ve stok plan\u0131na ekle",
      stock_macro = "Makro stok fakt\u00f6r\u00fc (x)",
      stock_iron = "Demir-\u015felat stok fakt\u00f6r\u00fc (x)",
      stock_micro = "Mikro stok fakt\u00f6r\u00fc (x)",
      stock_vitamin = "Vitamin stok fakt\u00f6r\u00fc (x)",
      stock_vol = "Stok \u015fi\u015fe hacmi (mL)",
      split_incompat = "Uyumsuz Ca ve SO4/PO4 stoklar\u0131n\u0131 ay\u0131r",
      dl_md = "Tezg\u00e2h F\u00f6y\u00fc \u0130ndir (Markdown)",
      dl_csv = "Tezg\u00e2h F\u00f6y\u00fc \u0130ndir (CSV)",
      methods_source = "Y\u00f6ntem metni kayna\u011f\u0131",
      methods_digits = "Ondal\u0131k basamak",
      src_recipe = "Bazal Re\u00e7ete (tc_recipe)",
      src_stock = "Stok Plan\u0131 (tc_stock_plan)",
      src_lp = "Ters LP \u00c7\u00f6z\u00fcm\u00fc (tc_lp_solution)",
      ion_table_hdr = "\u0130yon Profili (mM)",
      lp_salts_hdr = "\u00c7\u00f6z\u00fclen Tuz Re\u00e7etesi",
      lp_fit_hdr = "\u0130yon Uyumu",
      pgr_conv_hdr = "BBD Birim D\u00f6n\u00fc\u015f\u00fcm\u00fc (mg/L <-> uM)",
      bottles_hdr = "Stok \u015ei\u015feleri",
      post_hdr = "Otoklav Sonras\u0131 (0.22 um Filtre) \u0130laveleri",
      warnings_hdr = "Uyar\u0131lar (%70 \u00c7\u00f6z\u00fcn\u00fcrl\u00fck ve Sterilizasyon)",
      no_warnings = "Uyar\u0131 yok; t\u00fcm stoklar %70 \u00e7\u00f6z\u00fcn\u00fcrl\u00fck e\u015fi\u011fi i\u00e7indedir.",
      no_post = "Otoklav sonras\u0131 bile\u015fen yok."
    ))
  }

  list(
    title = "tcmedium: Ion-Space Formulation and Stock Planning",
    tab_basal = "Basal Medium & Hydrates",
    tab_lp = "Inverse LP Solver",
    tab_stock = "PGR & Stock Plan",
    tab_methods = "Methods Text",
    basal_medium = "Basal medium",
    strength = "Strength multiplier (x)",
    volume_l = "Target volume (L)",
    sucrose = "Sucrose (g/L)",
    hydrates_hdr = "Common hydrate substitutions (molar-invariant)",
    swap_ca = "CaCl2.2H2O -> CaCl2 (anhydrous)",
    swap_mg = "MgSO4.7H2O -> MgSO4 (anhydrous)",
    lp_mode = "LP mode",
    lp_balance = "Charge balance",
    lp_objective = "Objective",
    pgr_compound = "Plant growth regulator (PGR)",
    pgr_value = "PGR concentration",
    pgr_unit = "PGR unit",
    pgr_add = "Include selected PGR in active recipe and stock plan",
    stock_macro = "Macro stock factor (x)",
    stock_iron = "Iron-chelate stock factor (x)",
    stock_micro = "Micro stock factor (x)",
    stock_vitamin = "Vitamin stock factor (x)",
    stock_vol = "Stock bottle volume (mL)",
    split_incompat = "Split incompatible Ca and SO4/PO4 stocks",
    dl_md = "Download Bench Sheet (Markdown)",
    dl_csv = "Download Bench Sheet (CSV)",
    methods_source = "Methods text source",
    methods_digits = "Decimal places",
    src_recipe = "Basal Recipe (tc_recipe)",
    src_stock = "Stock Plan (tc_stock_plan)",
    src_lp = "Inverse LP Solution (tc_lp_solution)",
    ion_table_hdr = "Ion Profile (mM)",
    lp_salts_hdr = "Solved Salt Recipe",
    lp_fit_hdr = "Ion Fit",
    pgr_conv_hdr = "PGR Unit Conversion (mg/L <-> uM)",
    bottles_hdr = "Stock Bottles",
    post_hdr = "Post-Autoclave (0.22 um Filter) Additions",
    warnings_hdr = "Warnings (70% Solubility and Sterilization)",
    no_warnings = "No warnings; all stocks are within the 70% solubility threshold.",
    no_post = "No post-autoclave additions required."
  )
}

# Build the lightweight bilingual Shiny application object without launching it.
.tc_create_shiny_app <- function() {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg shiny} is required to run the interactive tcmedium app.",
      "i" = "Install it with {.code install.packages(\"shiny\")}."
    ))
  }

  pgr_tbl <- .tc_pgrs[
    !.tc_pgrs$category %in% c("vitamin", "organic"), ,
    drop = FALSE
  ]
  pgr_choices <- stats::setNames(
    pgr_tbl$compound_id,
    paste0(pgr_tbl$common_name, " [", pgr_tbl$compound_id, "]")
  )
  init_lbl <- .tc_app_labels("en")

  ui <- shiny::fluidPage(
    shiny::fluidRow(
      shiny::column(
        9,
        shiny::uiOutput("app_title_ui")
      ),
      shiny::column(
        3,
        shiny::div(
          style = "padding-top: 15px;",
          shiny::radioButtons(
            inputId = "app_lang",
            label = "Language / Dil",
            choices = c("English" = "en", "T\u00fcrk\u00e7e" = "tr"),
            selected = "en",
            inline = TRUE
          )
        )
      )
    ),
    shiny::tabsetPanel(
      id = "main_tabs",
      shiny::tabPanel(
        title = shiny::uiOutput("tab_basal_title", inline = TRUE),
        value = "basal",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            shiny::selectInput(
              "basal_base", init_lbl$basal_medium,
              choices = c("MS", "B5", "N6", "WPM", "DKW"),
              selected = "MS"
            ),
            shiny::numericInput(
              "basal_strength", init_lbl$strength,
              value = 1, min = 0.1, max = 5, step = 0.25
            ),
            shiny::numericInput(
              "basal_volume", init_lbl$volume_l,
              value = 1, min = 0.05, max = 100, step = 0.25
            ),
            shiny::numericInput(
              "basal_sucrose", init_lbl$sucrose,
              value = 30, min = 0, max = 200, step = 5
            ),
            shiny::uiOutput("hydrates_hdr_ui"),
            shiny::checkboxInput("swap_mn", "MnSO4.4H2O -> MnSO4.H2O", value = FALSE),
            shiny::checkboxInput("swap_ca", init_lbl$swap_ca, value = FALSE),
            shiny::checkboxInput("swap_mg", init_lbl$swap_mg, value = FALSE)
          ),
          shiny::mainPanel(
            shiny::verbatimTextOutput("basal_summary_txt"),
            shiny::plotOutput("basal_plot", height = "380px"),
            shiny::uiOutput("ion_table_hdr_ui"),
            shiny::tableOutput("basal_ion_table")
          )
        )
      ),
      shiny::tabPanel(
        title = shiny::uiOutput("tab_lp_title", inline = TRUE),
        value = "lp",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            shiny::selectInput(
              "lp_mode", init_lbl$lp_mode,
              choices = c("exact", "closest"), selected = "exact"
            ),
            shiny::selectInput(
              "lp_balance", init_lbl$lp_balance,
              choices = c("none", "Na_Cl"), selected = "none"
            ),
            shiny::selectInput(
              "lp_objective", init_lbl$lp_objective,
              choices = c("min_mass", "min_moles"), selected = "min_mass"
            ),
            shiny::fluidRow(
              shiny::column(
                6,
                shiny::numericInput("lp_NO3", "NO3- (mM)", value = 40, min = 0, step = 1),
                shiny::numericInput("lp_NH4", "NH4+ (mM)", value = 20, min = 0, step = 1),
                shiny::numericInput("lp_K", "K+ (mM)", value = 20, min = 0, step = 1),
                shiny::numericInput("lp_Ca", "Ca2+ (mM)", value = 3, min = 0, step = 0.5),
                shiny::numericInput("lp_Mg", "Mg2+ (mM)", value = 1.5, min = 0, step = 0.25)
              ),
              shiny::column(
                6,
                shiny::numericInput("lp_SO4", "SO4^2- (mM)", value = 1.5, min = 0, step = 0.25),
                shiny::numericInput("lp_H2PO4", "H2PO4- (mM)", value = 1.25, min = 0, step = 0.25),
                shiny::numericInput("lp_Cl", "Cl- (mM)", value = 4.75, min = 0, step = 0.25),
                shiny::numericInput("lp_Na", "Na+ (mM)", value = 0, min = 0, step = 0.25)
              )
            )
          ),
          shiny::mainPanel(
            shiny::verbatimTextOutput("lp_status_txt"),
            shiny::plotOutput("lp_plot", height = "380px"),
            shiny::uiOutput("lp_salts_hdr_ui"),
            shiny::tableOutput("lp_salts_table"),
            shiny::uiOutput("lp_fit_hdr_ui"),
            shiny::tableOutput("lp_fit_table")
          )
        )
      ),
      shiny::tabPanel(
        title = shiny::uiOutput("tab_stock_title", inline = TRUE),
        value = "stock",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            shiny::selectInput(
              "pgr_id",
              label = init_lbl$pgr_compound,
              choices = pgr_choices,
              selected = pgr_choices[[1L]]
            ),
            shiny::numericInput("pgr_val", init_lbl$pgr_value, value = 1, min = 0.001, step = 0.5),
            shiny::selectInput(
              "pgr_unit",
              label = init_lbl$pgr_unit,
              choices = c("mg/L", "uM", "mM"),
              selected = "mg/L"
            ),
            shiny::checkboxInput("pgr_include", init_lbl$pgr_add, value = TRUE),
            shiny::hr(),
            shiny::numericInput("sf_macro", init_lbl$stock_macro, value = 10, min = 1, step = 5),
            shiny::numericInput("sf_iron", init_lbl$stock_iron, value = 100, min = 1, step = 10),
            shiny::numericInput("sf_micro", init_lbl$stock_micro, value = 100, min = 1, step = 10),
            shiny::numericInput("sf_vitamin", init_lbl$stock_vitamin, value = 100, min = 1, step = 10),
            shiny::numericInput("stock_vol_ml", init_lbl$stock_vol, value = 1000, min = 50, step = 100),
            shiny::checkboxInput("split_incompat", init_lbl$split_incompat, value = TRUE),
            shiny::hr(),
            shiny::uiOutput("dl_buttons_ui")
          ),
          shiny::mainPanel(
            shiny::uiOutput("pgr_conv_hdr_ui"),
            shiny::tableOutput("pgr_conv_table"),
            shiny::uiOutput("warnings_hdr_ui"),
            shiny::verbatimTextOutput("stock_warnings_txt"),
            shiny::uiOutput("bottles_hdr_ui"),
            shiny::tableOutput("stock_bottles_table"),
            shiny::uiOutput("post_hdr_ui"),
            shiny::tableOutput("stock_post_table")
          )
        )
      ),
      shiny::tabPanel(
        title = shiny::uiOutput("tab_methods_title", inline = TRUE),
        value = "methods",
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            shiny::selectInput(
              "methods_src",
              label = init_lbl$methods_source,
              choices = stats::setNames(
                c("recipe", "stock", "lp"),
                c(init_lbl$src_recipe, init_lbl$src_stock, init_lbl$src_lp)
              ),
              selected = "recipe"
            ),
            shiny::numericInput(
              "methods_digits",
              label = init_lbl$methods_digits,
              value = 2, min = 0, max = 6, step = 1
            )
          ),
          shiny::mainPanel(
            shiny::verbatimTextOutput("methods_text_out")
          )
        )
      )
    )
  )

  server <- function(input, output, session) {
    cur_lang <- shiny::reactive({
      if (is.null(input$app_lang)) "en" else input$app_lang
    })
    lbl <- shiny::reactive({
      .tc_app_labels(cur_lang())
    })

    output$app_title_ui <- shiny::renderUI({
      shiny::titlePanel(lbl()$title)
    })
    output$tab_basal_title <- shiny::renderUI(lbl()$tab_basal)
    output$tab_lp_title <- shiny::renderUI(lbl()$tab_lp)
    output$tab_stock_title <- shiny::renderUI(lbl()$tab_stock)
    output$tab_methods_title <- shiny::renderUI(lbl()$tab_methods)
    output$hydrates_hdr_ui <- shiny::renderUI(shiny::tags$strong(lbl()$hydrates_hdr))
    output$dl_buttons_ui <- shiny::renderUI({
      l <- lbl()
      shiny::tagList(
        shiny::downloadButton("dl_bench_md", l$dl_md),
        shiny::downloadButton("dl_bench_csv", l$dl_csv)
      )
    })

    output$ion_table_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$ion_table_hdr))
    output$lp_salts_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$lp_salts_hdr))
    output$lp_fit_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$lp_fit_hdr))
    output$pgr_conv_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$pgr_conv_hdr))
    output$bottles_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$bottles_hdr))
    output$post_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$post_hdr))
    output$warnings_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$warnings_hdr))

    # Update all static widget labels in-place on language change without DOM rebuild.
    shiny::observeEvent(input$app_lang, {
      l <- lbl()
      shiny::updateSelectInput(session, "basal_base", label = l$basal_medium)
      shiny::updateNumericInput(session, "basal_strength", label = l$strength)
      shiny::updateNumericInput(session, "basal_volume", label = l$volume_l)
      shiny::updateNumericInput(session, "basal_sucrose", label = l$sucrose)
      shiny::updateCheckboxInput(session, "swap_ca", label = l$swap_ca)
      shiny::updateCheckboxInput(session, "swap_mg", label = l$swap_mg)
      shiny::updateSelectInput(session, "lp_mode", label = l$lp_mode)
      shiny::updateSelectInput(session, "lp_balance", label = l$lp_balance)
      shiny::updateSelectInput(session, "lp_objective", label = l$lp_objective)
      shiny::updateSelectInput(session, "pgr_id", label = l$pgr_compound)
      shiny::updateNumericInput(session, "pgr_val", label = l$pgr_value)
      shiny::updateSelectInput(session, "pgr_unit", label = l$pgr_unit)
      shiny::updateCheckboxInput(session, "pgr_include", label = l$pgr_add)
      shiny::updateNumericInput(session, "sf_macro", label = l$stock_macro)
      shiny::updateNumericInput(session, "sf_iron", label = l$stock_iron)
      shiny::updateNumericInput(session, "sf_micro", label = l$stock_micro)
      shiny::updateNumericInput(session, "sf_vitamin", label = l$stock_vitamin)
      shiny::updateNumericInput(session, "stock_vol_ml", label = l$stock_vol)
      shiny::updateCheckboxInput(session, "split_incompat", label = l$split_incompat)
      cur_src <- shiny::isolate(if (is.null(input$methods_src)) "recipe" else input$methods_src)
      shiny::updateSelectInput(
        session, "methods_src",
        label = l$methods_source,
        choices = stats::setNames(
          c("recipe", "stock", "lp"),
          c(l$src_recipe, l$src_stock, l$src_lp)
        ),
        selected = cur_src
      )
      shiny::updateNumericInput(session, "methods_digits", label = l$methods_digits)
    })

    active_recipe <- shiny::reactive({
      base_id <- if (is.null(input$basal_base)) "MS" else input$basal_base
      str_val <- .tc_safe_num(input$basal_strength, 1, allow_zero = FALSE)
      vol_val <- .tc_safe_num(input$basal_volume, 1, allow_zero = FALSE)
      suc_val <- .tc_safe_num(input$basal_sucrose, 30, allow_zero = TRUE)

      base_salts <- .tc_media$component_id[.tc_media$medium_id == base_id]
      swaps <- character()
      if (isTRUE(input$swap_mn) && "MnSO4_4H2O" %in% base_salts) {
        swaps <- c(swaps, MnSO4_4H2O = "MnSO4_H2O")
      }
      if (isTRUE(input$swap_ca) && "CaCl2_2H2O" %in% base_salts) {
        swaps <- c(swaps, CaCl2_2H2O = "CaCl2_anhydrous")
      }
      if (isTRUE(input$swap_mg) && "MgSO4_7H2O" %in% base_salts) {
        swaps <- c(swaps, MgSO4_7H2O = "MgSO4_anhydrous")
      }
      if (length(swaps) == 0L) swaps <- NULL

      pgr_df <- NULL
      pgr_val_clean <- .tc_safe_num(input$pgr_val, NA_real_, allow_zero = FALSE)
      if (isTRUE(input$pgr_include) && !is.null(input$pgr_id) &&
          is.finite(pgr_val_clean)) {
        pgr_df <- data.frame(
          compound_id = input$pgr_id,
          value = pgr_val_clean,
          unit = if (is.null(input$pgr_unit)) "mg/L" else input$pgr_unit,
          stringsAsFactors = FALSE
        )
      }

      suppressMessages(
        medium_recipe(
          base = base_id,
          volume_l = vol_val,
          strength = str_val,
          hydrates = swaps,
          pgrs = pgr_df,
          sucrose_g_l = suc_val
        )
      )
    })

    active_profile <- shiny::reactive({
      salt_to_ions(active_recipe(), include_micro_counterions = TRUE)
    })

    output$basal_summary_txt <- shiny::renderText({
      m <- active_profile()$summary_metrics
      no3 <- active_profile()$ions$concentration_mM[match("NO3", active_profile()$ions$ion)]
      nh4 <- active_profile()$ions$concentration_mM[match("NH4", active_profile()$ions$ion)]
      if (identical(cur_lang(), "tr")) {
        return(sprintf(
          "Toplam N: %.2f mM | %s | \u0130yonik g\u00fc\u00e7: %.2f mM | \u0130yonik ozmolarite: %.1f mOsm/L | Toplam ozmolarite: %.1f mOsm/L",
          m$total_N_mM,
          .tc_format_n_ratio_short(no3, nh4, 2L),
          m$ionic_strength_mM,
          m$ionic_osmolarity_mOsm_l,
          m$total_ideal_osmolarity_mOsm_l
        ))
      }
      sprintf(
        "Total N: %.2f mM | %s | Ionic strength: %.2f mM | Ionic osmolarity: %.1f mOsm/L | Total osmolarity: %.1f mOsm/L",
        m$total_N_mM,
        .tc_format_n_ratio_short(no3, nh4, 2L),
        m$ionic_strength_mM,
        m$ionic_osmolarity_mOsm_l,
        m$total_ideal_osmolarity_mOsm_l
      )
    })

    output$basal_plot <- shiny::renderPlot({
      p <- plot(active_profile(), include = "macro", engine = "auto")
      if (inherits(p, "ggplot")) {
        print(p)
      }
    })

    output$basal_ion_table <- shiny::renderTable({
      df <- active_profile()$ions
      df[, c("ion", "category", "concentration_mM", "macro_only_mM", "mg_per_l_element"), drop = FALSE]
    }, digits = 3)

    active_lp <- shiny::reactive({
      vals <- c(
        NO3 = .tc_safe_num(input$lp_NO3, 0, allow_zero = TRUE),
        NH4 = .tc_safe_num(input$lp_NH4, 0, allow_zero = TRUE),
        K = .tc_safe_num(input$lp_K, 0, allow_zero = TRUE),
        Ca = .tc_safe_num(input$lp_Ca, 0, allow_zero = TRUE),
        Mg = .tc_safe_num(input$lp_Mg, 0, allow_zero = TRUE),
        SO4 = .tc_safe_num(input$lp_SO4, 0, allow_zero = TRUE),
        H2PO4 = .tc_safe_num(input$lp_H2PO4, 0, allow_zero = TRUE),
        Cl = .tc_safe_num(input$lp_Cl, 0, allow_zero = TRUE),
        Na = .tc_safe_num(input$lp_Na, 0, allow_zero = TRUE)
      )
      if (!any(vals > 0)) {
        vals[["K"]] <- 1
        vals[["NO3"]] <- 1
      }
      suppressWarnings(
        solve_ion_recipe(
          target_ions = vals,
          mode = if (is.null(input$lp_mode)) "exact" else input$lp_mode,
          balance_charge = if (is.null(input$lp_balance)) "none" else input$lp_balance,
          objective = if (is.null(input$lp_objective)) "min_mass" else input$lp_objective
        )
      )
    })

    output$lp_status_txt <- shiny::renderText({
      sol <- active_lp()
      d <- sol$diagnostics
      max_res_txt <- if (is.na(d$max_abs_residual_mM)) "NA" else sprintf("%.2e", d$max_abs_residual_mM)
      if (identical(cur_lang(), "tr")) {
        return(sprintf(
          "Durum: %s | Mod: %s | Tuz say\u0131s\u0131: %d (%.2f mg/L) | Maks |art\u0131k|: %s mM",
          sol$status,
          sol$mode,
          nrow(sol$salts),
          d$total_salt_mg_l,
          max_res_txt
        ))
      }
      sprintf(
        "Status: %s | Mode: %s | Salts: %d (%.2f mg/L) | Max |residual|: %s mM | %s",
        sol$status,
        sol$mode,
        nrow(sol$salts),
        d$total_salt_mg_l,
        max_res_txt,
        d$message
      )
    })

    output$lp_plot <- shiny::renderPlot({
      p <- plot(active_lp(), engine = "auto")
      if (inherits(p, "ggplot")) {
        print(p)
      }
    })

    output$lp_salts_table <- shiny::renderTable({
      active_lp()$salts
    }, digits = 3)

    output$lp_fit_table <- shiny::renderTable({
      active_lp()$ion_fit[, c("ion", "target_balanced_mM", "achieved_mM", "residual_mM"), drop = FALSE]
    }, digits = 4)

    active_pgr_conv <- shiny::reactive({
      cid <- if (is.null(input$pgr_id)) pgr_choices[[1L]] else input$pgr_id
      val <- .tc_safe_num(input$pgr_val, 1, allow_zero = TRUE)
      unit <- if (is.null(input$pgr_unit)) "mg/L" else input$pgr_unit
      to_unit <- if (identical(unit, "mg/L")) "uM" else "mg/L"
      vol_ml <- .tc_safe_num(input$basal_volume, 1, allow_zero = FALSE) * 1000
      pgr_convert(
        compound = cid,
        value = val,
        from = unit,
        to = to_unit,
        stock_conc = 1,
        stock_unit = "mg/mL",
        target_volume_ml = vol_ml
      )
    })

    output$pgr_conv_table <- shiny::renderTable({
      conv <- active_pgr_conv()
      out <- conv$table[, c("mg_per_l", "uM", "mM", "pipet_ul"), drop = FALSE]
      out$mw_g_mol <- conv$mw_g_mol
      out$sterilization <- conv$sterilization
      out$solvent <- conv$default_solvent
      out
    }, digits = 3)

    active_plan <- shiny::reactive({
      sf <- c(
        macro = .tc_safe_num(input$sf_macro, 10, allow_zero = FALSE),
        iron = .tc_safe_num(input$sf_iron, 100, allow_zero = FALSE),
        micro = .tc_safe_num(input$sf_micro, 100, allow_zero = FALSE),
        vitamin = .tc_safe_num(input$sf_vitamin, 100, allow_zero = FALSE)
      )
      svol <- .tc_safe_num(input$stock_vol_ml, 1000, allow_zero = FALSE)
      suppressWarnings(
        stock_plan(
          recipe = active_recipe(),
          stock_factors = sf,
          stock_volume_ml = svol,
          split_incompatible = isTRUE(input$split_incompat)
        )
      )
    })

    output$stock_warnings_txt <- shiny::renderText({
      w <- active_plan()$warnings
      if (length(w) == 0L) {
        return(lbl()$no_warnings)
      }
      paste(paste0("- ", w), collapse = "\n")
    })

    output$stock_bottles_table <- shiny::renderTable({
      active_plan()$bottles[, c("bottle_id", "stock_factor_x", "aliquot_ml_for_recipe", "storage", "solubility_ok"), drop = FALSE]
    }, digits = 2)

    output$stock_post_table <- shiny::renderTable({
      pa <- active_plan()$post_autoclave
      if (nrow(pa) == 0L) {
        return(data.frame(Note = lbl()$no_post, stringsAsFactors = FALSE))
      }
      pa[, c("component_id", "sterilization", "mg_for_recipe", "aliquot_ul_for_recipe", "default_solvent"), drop = FALSE]
    }, digits = 2)

    output$dl_bench_md <- shiny::downloadHandler(
      filename = function() {
        paste0("tcmedium_bench_sheet_", active_plan()$recipe_base, ".md")
      },
      content = function(file) {
        txt <- export_bench_sheet(active_plan(), format = "markdown", include_notes = TRUE)
        writeLines(txt, con = file)
      }
    )

    output$dl_bench_csv <- shiny::downloadHandler(
      filename = function() {
        paste0("tcmedium_bench_sheet_", active_plan()$recipe_base, ".csv")
      },
      content = function(file) {
        txt <- export_bench_sheet(active_plan(), format = "csv", include_notes = TRUE)
        writeLines(txt, con = file)
      }
    )

    output$methods_text_out <- shiny::renderText({
      src <- if (is.null(input$methods_src)) "recipe" else input$methods_src
      lng <- cur_lang()
      dig_raw <- .tc_safe_num(input$methods_digits, 2, allow_zero = TRUE)
      dig <- as.integer(max(0, min(6, floor(dig_raw))))
      obj <- switch(
        src,
        "recipe" = active_recipe(),
        "stock" = active_plan(),
        "lp" = active_lp(),
        active_recipe()
      )
      generate_methods_text(obj, lang = lng, digits = dig)
    })
  }

  shiny::shinyApp(ui = ui, server = server)
}

#' Launch the interactive tcmedium Shiny application
#'
#' @description
#' Launches a lightweight, bilingual (English/Turkish) \pkg{shiny} application
#' covering basal media and molar-invariant hydrate substitutions, inverse LP
#' formulation, PGR unit conversion and precipitation-safe stock planning with
#' bench-sheet downloads, and copy-ready Materials and Methods text generation.
#'
#' @param launch.browser Logical. Passed to \code{\link[shiny]{runApp}} to
#'   control whether the system web browser is opened automatically (defaults
#'   to \code{interactive()}).
#' @param ... Additional arguments forwarded to \code{\link[shiny]{runApp}}.
#'
#' @return Runs the \pkg{shiny} application (returns the value from
#'   \code{\link[shiny]{runApp}}).
#'
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
#'
#' @export
run_app <- function(launch.browser = interactive(), ...) {
  check_flag(launch.browser, "launch.browser")
  app <- .tc_create_shiny_app()
  shiny::runApp(app, launch.browser = launch.browser, ...)
}
