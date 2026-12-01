library(shiny)
library(shinyglass)
library(tidyr)
library(dplyr)
library(ggplot2)
library(agricolae)

# Example Data####

example_data_csv <- "group,5,10,15,20,25,30
W0N1,2.873134328,10.51383399,20.15564202,33.79464286,42.57337884,49.40711462
W0N1,2.94,10.84942085,21.50537634,31.14814815,41.42007435,49.07563025
W0N1,3.041401274,12.02479339,19.20454545,32.54032258,42.29118774,49.21161826
W0N2,3.008474576,12.60416667,20.21390374,34.8989899,37.60674157,45.14563107
W0N2,2.838345865,12.27272727,20.7486631,31.90954774,36.03108808,44.50980392
W0N2,2.933070866,11.77777778,20.98445596,32.48677249,36.23958333,45.16108597
W1N1,2.822580645,11.19834711,21.70506912,31.31455399,38.08163265,43.80566802
W1N1,2.799145299,11.52466368,21.55251142,31.29707113,37.21568627,43.41991342
W1N1,2.64619883,11.33027523,19.54771784,31.60550459,38.77490637,44.14654378
W1N2,2.741935484,10.80536913,20.86734694,30.14492754,40.5,43.51620948
W1N2,2.725225225,11.18343195,22.62032086,31.09876543,40.02325581,44.49763033
W1N2,2.613675214,9.945652174,21.3,28.13471503,38.62780269,44.0776699
W2N1,2.462406015,11.32743363,18.52678571,30.36144578,38.38793103,42.28971963
W2N1,2.534482759,11.61764706,21.05932203,32.86363636,38.11646586,42.41706161
W2N1,2.599337748,10.05434783,20.04878049,30.52173913,39.50684932,42.54545455
W2N2,2.819148936,9.832624113,19.44311377,31.77900552,39.15053763,44.64285714
W2N2,2.62605042,9.391891892,20.64397906,29.57671958,39.57068063,44.13870968
W2N2,2.78,10.37984496,19.13705584,31.18651685,37.15561497,43.7320197"

# Helper: Single Logistic Fit####

fit_single_logistic <- function(x, y, start_params = list(a = 48, b = 34, c = 0.15)){
  tryCatch({
    model <- nls(y ~ (a/(1 + b * exp(-c * x))), start = start_params)
    params <- coef(model)

    y_pred <- predict(model)
    RSS <- sum((y - y_pred)^2)
    TSS <- sum((y - mean(y))^2)
    R2 <- 1 - (RSS / TSS)

    list(valid = TRUE, a = params["a"], b = params["b"], c = params["c"], R2 = R2)
  }, error = function(e){
    list(valid = FALSE)
  })
}


# Parameters####
calc_derived_params <- function(a, b, c){
  t1 = (log(b) - 1.317) / c
  t2 = (log(b) + 1.317) / c
  t3 = (log(b) + 4.59512) / c
  W1 = a / (1 + b * exp(-c * t1))
  W2 = a / (1 + b * exp(-c * t2)) - W1
  W3 = a / (1 + b * exp(-c * t3)) - W1 - W2

  list(
    W0 = a,
    Vm = a * c / 4,
    Tm = log(b) / c,
    t1 = t1, t2 = t2, t3 = t3,
    VA = a / t3,
    W1 = W1, W2 = W2, W3 = W3,
    v1 = W1 / t1,
    v2 = W2 / (t2 - t1),
    v3 = W3 / (t3 - t2)
  )
}


# UI####
ui <- fluidPage(
  theme = glass_theme(
    preset = "light",
    primary = "#2F7D67",
    blur = 30,
    saturation = 180,
    radius = "1.35rem"
  ),

  tags$head(
    tags$title("Grain Filling Logistic Tool"),
    tags$style(HTML("
      :root {
        --gf-green: #2F7D67;
        --gf-green-dark: #1F5F4D;
        --gf-ink: #18342C;
        --gf-muted: #60746D;
      }

      body {
        min-height: 100vh;
        color: var(--gf-ink);
        background:
          radial-gradient(circle at 8% 8%, rgba(124, 201, 166, .30), transparent 34%),
          radial-gradient(circle at 90% 14%, rgba(148, 196, 224, .30), transparent 30%),
          linear-gradient(135deg, #eef7f2 0%, #f5f8fb 48%, #edf4f2 100%);
        background-attachment: fixed;
      }

      .container-fluid {
        max-width: 1680px;
        padding: 24px 32px 36px;
      }

      .app-hero {
        position: relative;
        overflow: hidden;
        margin-bottom: 22px;
        padding: 24px 28px;
        border: 1px solid rgba(255, 255, 255, .70);
        border-radius: 1.5rem;
        background: linear-gradient(120deg, rgba(255,255,255,.70), rgba(240,250,246,.48));
        box-shadow: 0 18px 45px rgba(39, 83, 68, .10);
        backdrop-filter: blur(30px) saturate(180%);
        -webkit-backdrop-filter: blur(30px) saturate(180%);
      }

      .app-hero::after {
        content: '';
        position: absolute;
        width: 210px;
        height: 210px;
        right: -65px;
        top: -95px;
        border-radius: 50%;
        background: radial-gradient(circle, rgba(47,125,103,.24), transparent 68%);
        pointer-events: none;
      }

      .app-kicker {
        margin-bottom: 5px;
        color: var(--gf-green);
        font-size: 12px;
        font-weight: 750;
        letter-spacing: .14em;
        text-transform: uppercase;
      }

      .app-title {
        margin: 0;
        color: var(--gf-ink);
        font-size: clamp(26px, 3vw, 40px);
        font-weight: 750;
        letter-spacing: -.035em;
      }

      .app-subtitle {
        max-width: 760px;
        margin: 7px 0 0;
        color: var(--gf-muted);
        font-size: 15px;
      }

      .well {
        padding: 22px;
        border: 1px solid rgba(255, 255, 255, .72);
        border-radius: 1.35rem;
        background: rgba(255, 255, 255, .54);
        box-shadow: 0 14px 36px rgba(36, 77, 64, .09);
      }

      .control-heading {
        display: flex;
        align-items: center;
        gap: 9px;
        margin: 2px 0 14px;
        color: var(--gf-green-dark);
        font-size: 15px;
        font-weight: 750;
        letter-spacing: .01em;
      }

      .control-heading::before {
        content: '';
        display: inline-block;
        width: 8px;
        height: 8px;
        border-radius: 50%;
        background: var(--gf-green);
        box-shadow: 0 0 0 5px rgba(47,125,103,.11);
      }

      .well hr {
        margin: 20px 0;
        border-color: rgba(47, 125, 103, .13);
      }

      .help-block {
        color: var(--gf-muted);
        font-size: 12px;
        line-height: 1.55;
      }

      .form-control {
        border-color: rgba(47,125,103,.18);
        background-color: rgba(255,255,255,.64);
      }

      .btn {
        border-radius: .8rem;
        font-weight: 650;
        transition: transform .18s ease, box-shadow .18s ease;
      }

      .btn:hover {
        transform: translateY(-1px);
        box-shadow: 0 8px 20px rgba(47,125,103,.16);
      }

      .shiny-file-input-progress {
        border-radius: 999px;
      }

      .main-glass-panel {
        min-height: 690px;
        padding: 20px;
        border: 1px solid rgba(255,255,255,.72);
        border-radius: 1.5rem;
        background: rgba(255,255,255,.49);
        box-shadow: 0 18px 45px rgba(36,77,64,.09);
        backdrop-filter: blur(30px) saturate(180%);
        -webkit-backdrop-filter: blur(30px) saturate(180%);
      }

      .nav-tabs {
        gap: 6px;
        border-bottom: 1px solid rgba(47,125,103,.14);
      }

      .nav-tabs > li > a {
        border: 0 !important;
        border-radius: .85rem .85rem 0 0;
        color: var(--gf-muted);
        font-weight: 650;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: var(--gf-green-dark);
        background: rgba(255,255,255,.72);
        box-shadow: inset 0 -2px 0 var(--gf-green);
      }

      .tab-content {
        padding-top: 18px;
      }

      .shiny-plot-output {
        overflow: hidden;
        border-radius: 1rem;
        background: rgba(255,255,255,.58);
      }

      .table {
        margin-bottom: 0;
        overflow: hidden;
        border-radius: .9rem;
        background: rgba(255,255,255,.55);
      }

      .table > thead > tr > th {
        border-bottom: 1px solid rgba(47,125,103,.18);
        color: var(--gf-green-dark);
        background: rgba(47,125,103,.08);
        white-space: nowrap;
      }

      .table > tbody > tr > td {
        border-top-color: rgba(47,125,103,.09);
      }

      .table > tbody > tr:hover {
        background: rgba(47,125,103,.055);
      }

      .parameter-card {
        margin-top: 20px;
        padding: 20px;
        border: 1px solid rgba(255,255,255,.72);
        border-radius: 1.2rem;
        background: linear-gradient(125deg, rgba(255,255,255,.67), rgba(236,248,243,.50));
      }

      .parameter-card h4 {
        margin: 0 0 14px;
        color: var(--gf-green-dark);
        font-weight: 750;
      }

      @media (max-width: 767px) {
        .container-fluid { padding: 14px; }
        .app-hero { padding: 20px; }
        .main-glass-panel { margin-top: 16px; padding: 14px; }
        .nav-tabs > li { float: none; }
        .nav-tabs > li > a { border-radius: .75rem; }
      }
    "))
  ),

  div(
    class = "app-hero",
    div(class = "app-kicker", "Crop Growth Analytics"),
    h1(class = "app-title", "Grain Filling Logistic Tool"),
    p(class = "app-subtitle",
      "Logistic fitting, statistical comparison and visualization of grain-filling dynamics")
  ),

  sidebarLayout(
    sidebarPanel(
      h4(class = "control-heading", "Data Input"),
      fileInput("file", "Input grain filling data (CSV)", accept = c(".csv")),
      helpText("If no file is uploaded, example data is used."),
      downloadButton("down_example", "Download Example Data (CSV)"),

      tags$hr(),

      h4(class = "control-heading", "Statistical Settings"),
      radioButtons("error_type", "Statistical Error Display:",
                   choices = c("Mean ± SD" = "SD", "Mean ± SE" = "SE"),
                   selected = "SE", inline = TRUE),
      helpText("Stat Table includes ANOVA & LSD test (p<0.05)"),

      tags$hr(),
      h4(class = "control-heading", "Plot Settings"),
      radioButtons("plot_type", "Display Mode:",
                   choices = c("Combined" = "combined", "Facet" = "facet"),
                   selected = "facet"),

      checkboxGroupInput("show_curves", "Select Elements:",
                         choices = c("Raw Data Points" = "points",
                                     "Logistic Fit (Mean)" = "model",
                                     "Raw Data Smooth" = "smooth"),
                         selected = c("points", "model", "smooth")),

      sliderInput("label_size", "Equation Label Font Size:",
                  min = 1, max = 10, value = 6, step = 0.5),
      helpText("Note: If the font size looks appropriate in the UI (e.g. 6), you should reduce it (e.g. to 3) when exporting to a small PDF size."),

      tags$hr(),
      h4(class = "control-heading", "Export Settings"),
      sliderInput("plot_width", "Plot Width (inch):", min = 4, max = 20, value = 10, step = 0.5),
      sliderInput("plot_height", "Plot Height (inch):", min = 4, max = 20, value = 6, step = 0.5),
      downloadButton("down_plot", "Download Plot (PDF)"),

      tags$hr(),
      h4(class = "control-heading", "Table Downloads"),
      downloadButton("down_stat", "Download Stat Analysis"),
      br(), br(),
      downloadButton("down_indiv", "Download Individual Fits")
    ),

    mainPanel(
      div(
        class = "main-glass-panel",
        tabsetPanel(
          tabPanel("Plot", plotOutput("plot", height = "600px")),

          tabPanel("Statistical Result (Mean ± Error)",
                   div(style = "overflow-x: auto", tableOutput("table_stat"))),

          tabPanel("Individual Result (All Reps)",
                   div(style = "overflow-x: auto", tableOutput("table_indiv")))
        ),

        div(
          class = "parameter-card",
          h4("Parameter Definitions (参数说明)"),
          div(style = "overflow-x: auto", tableOutput("param_desc_table"))
        )
      )
    )
  )
)


# Server####
server <- function(input, output, session){

  
  data_raw_long <- reactive({

    
    if(is.null(input$file)){
      raw <- read.csv(text = example_data_csv, check.names = FALSE)
      
      # message("Using built-in example data")
    } else {
      raw <- read.csv(input$file$datapath, check.names = FALSE)
    }

    
    if(!"Rep" %in% colnames(raw)){
      raw <- raw %>%
        group_by(group) %>%
        mutate(Rep = row_number()) %>%
        ungroup()
    }

    raw %>%
      pivot_longer(cols = -c(group, Rep), names_to = "DAA", values_to = "GW") %>%
      mutate(DAA = as.numeric(as.character(DAA)), GW = as.numeric(GW)) %>%
      filter(!is.na(GW))
  })

  # fit
  fits_individual <- reactive({
    df <- data_raw_long()
    df_split <- split(df, list(df$group, df$Rep), drop = TRUE)

    results_list <- lapply(df_split, function(sub_df){
      grp <- unique(sub_df$group)
      rep_n <- unique(sub_df$Rep)
      fit <- fit_single_logistic(sub_df$DAA, sub_df$GW)

      if(fit$valid){
        derived <- calc_derived_params(fit$a, fit$b, fit$c)
        eq_str <- sprintf("y = %.4f / (1 + %.4f * exp(-%.4f * t))", fit$a, fit$b, fit$c)
        res <- data.frame(group = grp, Rep = rep_n, Equation = eq_str, R2 = fit$R2)
        cbind(res, as.data.frame(derived))
      } else {
        data.frame(group = grp, Rep = rep_n, Equation = "Fit Failed", R2 = NA)
      }
    })
    do.call(rbind, results_list)
  })

  # mean fit
  fits_mean <- reactive({
    df_mean <- data_raw_long() %>%
      group_by(group, DAA) %>%
      summarise(GW = mean(GW, na.rm=TRUE), .groups = "drop")

    df_split <- split(df_mean, df_mean$group)
    lapply(df_split, function(sub_df){
      grp <- unique(sub_df$group)
      fit <- fit_single_logistic(sub_df$DAA, sub_df$GW)

      if(fit$valid){
        eq_str <- sprintf("y = %.4f / (1 + %.4f * exp(-%.4f * t))", fit$a, fit$b, fit$c)
        data.frame(group = grp, Equation = eq_str, Mean_R2 = fit$R2,
                   a = fit$a, b = fit$b, c = fit$c)
      } else {
        data.frame(group = grp, Equation = "Fit Failed", Mean_R2 = NA, a=NA, b=NA, c=NA)
      }
    }) %>% do.call(rbind, .)
  })

  # stat
  table_stat_data <- reactive({
    req(fits_individual(), fits_mean())
    raw_fits <- fits_individual() %>% filter(!is.na(R2))

    vars_to_analyze <- c("W0", "Vm", "Tm", "t1", "t2", "t3", "VA", "W1", "W2", "W3", "v1", "v2", "v3")
    stat_res <- data.frame(group = unique(raw_fits$group))

    for(var in vars_to_analyze){
      sub_data <- raw_fits[, c("group", var)]
      colnames(sub_data)[2] <- "Value"

      agg <- sub_data %>% group_by(group) %>%
        summarise(Mean = mean(Value, na.rm=TRUE), SD = sd(Value, na.rm=TRUE), N = n(), SE = SD/sqrt(N), .groups='drop')

      letters_df <- data.frame(group = agg$group, groups = "")
      if(length(unique(sub_data$group)) > 1 && min(agg$N) > 1){
        try({
          model <- aov(Value ~ group, data = sub_data)
          lsd <- LSD.test(model, "group", p.adj = "none", console = FALSE)
          tmp <- lsd$groups; tmp$group <- rownames(tmp)
          letters_df <- tmp[, c("group", "groups")]
        }, silent = TRUE)
      }

      merged <- merge(agg, letters_df, by="group", all.x=TRUE)
      merged$groups[is.na(merged$groups)] <- ""
      err <- if(input$error_type == "SD") merged$SD else merged$SE

      # remove space
      col_content <- sprintf("%.2f±%.2f%s", merged$Mean, err, merged$groups)
      tmp_df <- data.frame(group = merged$group, val = col_content)
      colnames(tmp_df)[2] <- var
      stat_res <- merge(stat_res, tmp_df, by="group")
    }

    mf <- fits_mean() %>% select(group, Equation, Mean_R2)
    final <- merge(mf, stat_res, by="group")
    colnames(final)[colnames(final) == "Mean_R2"] <- "R2"

    return(final)
  })

  # build plot
  plot_object <- reactive({
    req(data_raw_long(), fits_mean())

    unique_days <- sort(unique(data_raw_long()$DAA))
    max_day <- max(unique_days)
    x_seq <- seq(0, max_day + 2, by = 0.5)

    mean_points <- data_raw_long() %>%
      group_by(group, DAA) %>%
      summarise(GW = mean(GW, na.rm=TRUE), .groups="drop")

    p <- ggplot() + theme_bw() +
      labs(x = "Days After Anthesis (d)", y = "Grain Weight (g)", color = "Group") +
      theme(text = element_text(size = 14)) +
      scale_x_continuous(breaks = unique_days)

    if("points" %in% input$show_curves){
      p <- p + geom_point(data = mean_points, aes(x = DAA, y = GW, color = as.factor(group)),
                          size = 5, alpha = 1)
    }

    if("model" %in% input$show_curves){
      mf <- fits_mean()
      curve_data <- do.call(rbind, lapply(1:nrow(mf), function(i){
        if(is.na(mf$a[i])) return(NULL)
        y <- mf$a[i] / (1 + mf$b[i] * exp(-mf$c[i] * x_seq))
        data.frame(group = mf$group[i], DAA = x_seq, GW = y)
      }))
      p <- p + geom_line(data = curve_data, aes(x = DAA, y = GW, color = as.factor(group)),
                         linewidth = 1.2)
    }

    if("smooth" %in% input$show_curves){
      p <- p + geom_smooth(data = mean_points, aes(x = DAA, y = GW, color = as.factor(group)),
                           method = "loess", se = FALSE, linewidth = 1, linetype = "dashed", alpha = 0.5)
    }

    label_df <- fits_mean() %>%
      select(group, Equation) %>%
      arrange(group) %>%
      mutate(rank = row_number())

    lbl_size <- input$label_size

    if(input$plot_type == "facet"){
      p <- p + facet_wrap(~group) + theme(legend.position = "none")
      p <- p + geom_text(data = label_df, aes(label = Equation),
                         x = -Inf, y = Inf, hjust = -0.05, vjust = 2,
                         size = lbl_size*0.6, inherit.aes = FALSE)
    } else {
      p <- p + theme(legend.position = "right")
      vjust_vec <- 2 + (label_df$rank - 1) * 2.5
      p <- p + geom_text(data = label_df,
                         aes(label = Equation, color = group),
                         x = -Inf, y = Inf,
                         hjust = -0.05,
                         vjust = vjust_vec,
                         size = lbl_size*0.6,
                         show.legend = FALSE)
    }

    return(p)
  })

  output$plot <- renderPlot({ plot_object() })

  output$down_plot <- downloadHandler(
    filename = function() { paste0("grainfilling_plot.pdf") },
    content = function(file) {
      ggsave(file, plot = plot_object(), device = "pdf",
             width = input$plot_width, height = input$plot_height, units = "in")
    }
  )

  output$table_stat <- renderTable({ req(table_stat_data()); table_stat_data() }, digits = 4)

  output$table_indiv <- renderTable({
    req(fits_individual())
    fits_individual() %>%
      select(group, Rep, Equation, R2, W0, Vm, Tm, t1, t2, t3, VA, W1, W2, W3, v1, v2, v3)
  }, digits = 4)

  output$param_desc_table <- renderTable({
    data.frame(
      Parameter = c("W0", "Vm", "Tm", "VA", "t1", "t2", "t3",
                    "W1", "W2", "W3",
                    "v1", "v2", "v3"),
      Description = c(
        "理论最大千粒干重 (Theoretical maximum grain weight)",
        "最大灌浆速率 (Maximum grain filling rate, g/d)",
        "最大灌浆速率出现日 (Day of maximum filling rate, d)",
        "平均灌浆速率 (Average filling rate, g/d)",
        "灌浆高峰开始日 (Start day of peak filling period, d)",
        "灌浆高峰结束日 (End day of peak filling period, d)",
        "灌浆结束日 (End day of effective filling, d)",
        "渐增期(t1之前)累积粒重 (Accumulation in gradual increasing period, g)",
        "速增期(t1-t2)累积粒重 (Accumulation in rapid increasing period, g)",
        "缓增期(t2之后)累积粒重 (Accumulation in slow increasing period, g)",
        "渐增期平均速率 (Average rate during gradual period, g/d)",
        "速增期平均速率 (Average rate during rapid period, g/d)",
        "缓增期平均速率 (Average rate during slow period, g/d)"
      )
    )
  })

  # example data download
  output$down_example <- downloadHandler(
    filename = function(){ "grainfilling_example_data.csv" },
    content = function(file){
      # dataframe
      df <- read.csv(text = example_data_csv, check.names = FALSE)
      write.csv(df, file, row.names = FALSE)
    }
  )

  # GBK coding
  output$down_stat <- downloadHandler(
    filename = function(){ "grainfilling_Stat_Analysis.csv" },
    content = function(file){
      write.csv(table_stat_data(), file, row.names = FALSE, fileEncoding = "GBK")
    }
  )

  output$down_indiv <- downloadHandler(
    filename = function(){ "grainfilling_Individual_Fits.csv" },
    content = function(file){
      write.csv(fits_individual(), file, row.names = FALSE, fileEncoding = "GBK")
    }
  )
}

shinyApp(ui, server)
