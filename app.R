library(shiny)
library(ggplot2)
library(dplyr)
library(purrr)
library(tibble)

# ── Distributions ─────────────────────────────────────────────────────────────

distributions <- list(
  "Uniforme (0, 1)"              = list(
    label   = "Uniforme(0, 1)",
    sampler = function(n) runif(n, 0, 1),
    pop_fun = function(x) dunif(x, 0, 1),
    mean    = 0.5,
    sd      = sqrt(1/12),
    shape   = "plana — sin sesgo"
  ),
  "Exponencial (tasa = 1)"      = list(
    label   = "Exponencial(tasa = 1)",
    sampler = function(n) rexp(n, rate = 1),
    pop_fun = function(x) dexp(x, rate = 1),
    mean    = 1,
    sd      = 1,
    shape   = "fuertemente sesgada a la derecha"
  ),
  "Bernoulli (p = 0.3)"         = list(
    label   = "Bernoulli(p = 0.3)",
    sampler = function(n) rbinom(n, size = 1, prob = 0.3),
    pop_fun = NULL,
    mean    = 0.3,
    sd      = sqrt(0.3 * 0.7),
    shape   = "discreta: solo toma valores 0 y 1"
  ),
  "Poisson (λ = 2)"             = list(
    label   = "Poisson(λ = 2)",
    sampler = function(n) rpois(n, lambda = 2),
    pop_fun = NULL,
    mean    = 2,
    sd      = sqrt(2),
    shape   = "discreta y sesgada a la derecha"
  ),
  "Beta (α = 2, β = 5)"        = list(
    label   = "Beta(α = 2, β = 5)",
    sampler = function(n) rbeta(n, shape1 = 2, shape2 = 5),
    pop_fun = function(x) dbeta(x, shape1 = 2, shape2 = 5),
    mean    = 2/7,
    sd      = sqrt(2*5 / (7^2 * 8)),
    shape   = "sesgada a la derecha, acotada entre 0 y 1"
  ),
  "Chi-Cuadrado (gl = 3)"       = list(
    label   = "Chi-Cuadrado(gl = 3)",
    sampler = function(n) rchisq(n, df = 3),
    pop_fun = function(x) dchisq(x, df = 3),
    mean    = 3,
    sd      = sqrt(6),
    shape   = "sesgada a la derecha"
  )
)

# ── UI ────────────────────────────────────────────────────────────────────────

ui <- fluidPage(
  tags$head(tags$style(HTML("
    *, *::before, *::after { box-sizing: border-box; }
    body {
      background: #0f172a; color: #e2e8f0; margin: 0;
      font-family: 'Segoe UI', system-ui, sans-serif;
    }

    /* Header */
    .app-header {
      background: linear-gradient(135deg, #1e3a5f 0%, #1e293b 100%);
      border-bottom: 1px solid #334155;
      padding: 20px 36px 16px;
    }
    .app-header h1 { margin: 0 0 4px; font-size: 24px; font-weight: 700; color: #f0f9ff; }
    .app-header p  { margin: 0; font-size: 14px; color: #94a3b8; max-width: 680px; }

    /* Page wrapper */
    .page { padding: 28px 36px; display: flex; flex-direction: column; gap: 24px; }

    /* Step cards */
    .card {
      background: #1e293b; border: 1px solid #334155;
      border-radius: 14px; overflow: hidden;
    }
    .card.locked { opacity: .45; pointer-events: none; }

    .card-header {
      display: flex; align-items: center; gap: 14px;
      padding: 16px 24px; border-bottom: 1px solid #334155;
      background: #162032;
    }
    .step-badge {
      width: 30px; height: 30px; border-radius: 50%;
      background: #0ea5e9; color: #fff; font-size: 14px; font-weight: 700;
      display: flex; align-items: center; justify-content: center; flex-shrink: 0;
    }
    .card.locked .step-badge { background: #334155; }
    .card-title { font-size: 16px; font-weight: 600; color: #f0f9ff; margin: 0; }
    .card-sub   { font-size: 12px; color: #64748b; margin: 2px 0 0; }

    .card-body { display: flex; min-height: 380px; }

    /* Left controls pane */
    .ctrl-pane {
      width: 280px; flex-shrink: 0;
      padding: 22px 20px;
      border-right: 1px solid #334155;
      display: flex; flex-direction: column; gap: 0;
    }
    .ctrl-pane .sep { border: none; border-top: 1px solid #334155; margin: 14px 0; }

    /* Right plot pane */
    .plot-pane {
      flex: 1; padding: 16px 20px;
      display: flex; flex-direction: column; justify-content: center;
    }

    /* Form controls */
    .control-label { font-size: 13px; color: #94a3b8; }
    .form-control, .selectize-input, .selectize-dropdown {
      background: #0f172a !important; color: #e2e8f0 !important;
      border: 1px solid #475569 !important; border-radius: 6px !important;
      font-size: 13px !important;
    }
    .irs--shiny .irs-bar            { background: #0ea5e9; border-color: #0ea5e9; }
    .irs--shiny .irs-handle > i:first-child { background: #7dd3fc; border-color: #7dd3fc; }
    .irs--shiny .irs-from, .irs--shiny .irs-to,
    .irs--shiny .irs-single         { background: #0ea5e9; font-size: 11px; }
    .irs--shiny .irs-min, .irs--shiny .irs-max { color: #475569; font-size: 11px; }
    .radio label, .checkbox label   { font-size: 13px; color: #94a3b8; }

    /* Buttons */
    .btn-go {
      width: 100%; padding: 10px; border: none; border-radius: 8px;
      font-weight: 600; font-size: 14px; color: #fff; cursor: pointer;
      transition: background .15s; margin-top: 6px;
    }
    .btn-go.green  { background: #059669; }
    .btn-go.green:hover  { background: #10b981; }
    .btn-go.blue   { background: #0ea5e9; }
    .btn-go.blue:hover   { background: #38bdf8; }
    .btn-go.red    { background: #dc2626; }
    .btn-go.red:hover    { background: #ef4444; }

    /* Inline stat pairs */
    .stat-row   { display: flex; gap: 10px; margin-top: 14px; }
    .stat-mini  {
      flex: 1; background: #0f172a; border: 1px solid #1e3a5f;
      border-radius: 8px; padding: 10px 12px; text-align: center;
    }
    .stat-mini.hi { border-color: #0ea5e9; }
    .stat-lbl  { font-size: 10px; color: #475569; text-transform: uppercase; letter-spacing: .06em; }
    .stat-val  { font-size: 18px; font-weight: 700; color: #38bdf8; margin-top: 2px; }
    .stat-mini.hi .stat-val { color: #7dd3fc; }

    /* Progress bar */
    .progress-wrap { margin-top: 10px; }
    .progress-bg   {
      height: 6px; background: #1e293b; border-radius: 99px; overflow: hidden;
    }
    .progress-fill {
      height: 100%; background: linear-gradient(90deg, #0ea5e9, #818cf8);
      border-radius: 99px; transition: width .1s linear;
    }
    .progress-label {
      font-size: 11px; color: #475569; text-align: right;
      margin-top: 4px; font-variant-numeric: tabular-nums;
    }

    /* Placeholder */
    .placeholder {
      display: flex; flex-direction: column;
      align-items: center; justify-content: center;
      height: 100%; gap: 12px; color: #1e3a5f;
    }
    .placeholder span { font-size: 13px; color: #334155; }

    /* Insight bar */
    .insight {
      background: #0d1f35; border: 1px solid #1d4ed8;
      border-left: 4px solid #3b82f6; border-radius: 8px;
      padding: 12px 16px; font-size: 13px; color: #bfdbfe; line-height: 1.65;
    }
    .insight strong { color: #93c5fd; }
  "))),

  div(class = "app-header",
    tags$h1("Teorema Central del Límite"),
  ),

  div(class = "page",

    # ── Step 1 ────────────────────────────────────────────────────────────────
    div(class = "card", id = "card1",
      div(class = "card-header",
        div(class = "step-badge", "1"),
        div(
          tags$p(class = "card-title", "Crear la población"),
          tags$p(class = "card-sub",
                 "Elige una distribución y genera una población finita de la que muestrear")
        )
      ),
      div(class = "card-body",
        div(class = "ctrl-pane",
          selectInput("dist_name", "Distribución",
                      choices = names(distributions),
                      selected = "Exponencial (tasa = 1)"),
          sliderInput("pop_size", "Tamaño de la población  N",
                      min = 1000, max = 100000, value = 10000, step = 1000),
          hr(class = "sep"),
          actionButton("gen_btn", "Generar población",
                       class = "btn-go green"),
          uiOutput("pop_stats")
        ),
        div(class = "plot-pane",
          uiOutput("pop_panel")
        )
      )
    ),

    # ── Step 2 ────────────────────────────────────────────────────────────────
    div(class = "card", id = "card2",
      div(class = "card-header",
        div(class = "step-badge", "2"),
        div(
          tags$p(class = "card-title", "Extraer muestras repetidas y calcular X̄"),
          tags$p(class = "card-sub",
                 "Cada repetición extrae n observaciones de tu población y registra su media")
        )
      ),
      div(class = "card-body",
        div(class = "ctrl-pane",
          sliderInput("sample_size", "Tamaño de muestra  n",
                      min = 2, max = 500, value = 30, step = 1),
          sliderInput("num_iter", "Número de repeticiones",
                      min = 50, max = 5000, value = 500, step = 50),
          hr(class = "sep"),
          radioButtons("speed", "Velocidad de animación",
                       choices  = c("Lenta (1/tick)" = "slow",
                                    "Normal (5/tick)" = "normal",
                                    "Rápida (25/tick)" = "fast"),
                       selected = "normal", inline = FALSE),
          checkboxInput("show_normal", "Superponer curva N(μ, σ²/n)", value = TRUE),
          hr(class = "sep"),
          uiOutput("sample_btn_ui"),
          uiOutput("progress_ui"),
          uiOutput("sample_stats")
        ),
        div(class = "plot-pane",
          uiOutput("sampling_panel")
        )
      )
    )

  ) # end .page
)

# ── Server ────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  # ── State ──────────────────────────────────────────────────────────────────
  population <- reactiveVal(NULL)   # generated population vector
  pop_meta   <- reactiveVal(NULL)   # dist object + N used

  all_xbars  <- reactiveVal(NULL)   # all pre-computed sample means
  display_n  <- reactiveVal(0L)     # how many to reveal right now
  animating  <- reactiveVal(FALSE)
  samp_meta  <- reactiveVal(NULL)   # n, iters, mu, se used for step 2

  # ── Lock / unlock step 2 ───────────────────────────────────────────────────
  observe({
    locked <- is.null(population())
    session$sendCustomMessage("setLocked", list(id = "card2", locked = locked))
  })

  tags$script(HTML("
    Shiny.addCustomMessageHandler('setLocked', function(msg) {
      var el = document.getElementById(msg.id);
      if (!el) return;
      if (msg.locked) el.classList.add('locked');
      else            el.classList.remove('locked');
    });
  "))

  # ── Step 1: generate population ────────────────────────────────────────────
  observeEvent(input$gen_btn, {
    dist <- distributions[[input$dist_name]]
    N    <- input$pop_size
    pop  <- dist$sampler(N)
    population(pop)
    pop_meta(list(dist = dist, N = N))
    # Reset step 2
    all_xbars(NULL); display_n(0L); animating(FALSE); samp_meta(NULL)
  })

  output$pop_panel <- renderUI({
    if (is.null(population()))
      return(div(class = "placeholder",
        tags$svg(xmlns="http://www.w3.org/2000/svg", width="56", height="56",
                 viewBox="0 0 24 24", fill="none", stroke="#1e3a5f",
                 `stroke-width`="1.5", `stroke-linecap`="round",
          tags$rect(x="3", y="3", width="18", height="18", rx="2")
        ),
        tags$span("Genera una población para ver su distribución")
      ))
    plotOutput("pop_plot", height = "330px")
  })

  output$pop_plot <- renderPlot({
    req(population(), pop_meta())
    pop  <- population()
    meta <- pop_meta()
    dist <- meta$dist
    df   <- tibble(x = pop)

    p <- ggplot(df, aes(x)) +
      geom_histogram(aes(y = after_stat(density)),
                     bins = 60, fill = "#10b981", alpha = 0.55, color = "#0f172a") +
      geom_vline(xintercept = mean(pop), color = "#fbbf24",
                 linewidth = 1, linetype = "dashed") +
      annotate("text", x = mean(pop), y = Inf,
               label = paste0("μ̂ = ", round(mean(pop), 3)),
               hjust = -0.15, vjust = 1.8, color = "#fbbf24", size = 4) +
      labs(x = "Valor", y = "Densidad",
           caption = paste0("N = ", formatC(meta$N, big.mark = ",", format = "d"),
                            "   |   forma: ", dist$shape,
                            "   |   σ̂ = ", round(sd(pop), 3))) +
      theme_clt() +
      theme(plot.caption = element_text(color = "#475569", size = 11, hjust = 0))

    if (!is.null(dist$pop_fun)) {
      p <- p + stat_function(fun = dist$pop_fun, color = "#34d399",
                             linewidth = 1.1, alpha = 0.85)
    }
    p
  }, bg = "transparent")

  output$pop_stats <- renderUI({
    req(population())
    pop <- population()
    div(class = "stat-row",
      div(class = "stat-mini",
        div(class = "stat-lbl", "Media"),
        div(class = "stat-val", round(mean(pop), 4))
      ),
      div(class = "stat-mini",
        div(class = "stat-lbl", "Desv. típica"),
        div(class = "stat-val", round(sd(pop), 4))
      )
    )
  })

  # ── Step 2: sampling ────────────────────────────────────────────────────────

  # Button toggles between Start and Reset
  output$sample_btn_ui <- renderUI({
    if (isTRUE(animating()))
      actionButton("stop_btn",  "Detener",  class = "btn-go red")
    else if (!is.null(all_xbars()) && display_n() >= length(all_xbars()))
      actionButton("reset_btn", "Reiniciar", class = "btn-go blue")
    else
      actionButton("start_btn", "Comenzar muestreo", class = "btn-go blue")
  })

  observeEvent(input$start_btn, {
    req(population())
    pop   <- population()
    n     <- input$sample_size
    iters <- input$num_iter
    mu    <- mean(pop)
    sigma <- sd(pop)
    se    <- sigma / sqrt(n)

    xbars <- map_dbl(seq_len(iters), ~ mean(sample(pop, n, replace = TRUE)))
    all_xbars(xbars)
    display_n(0L)
    samp_meta(list(n = n, iters = iters, mu = mu, se = se))
    animating(TRUE)
  })

  observeEvent(input$stop_btn,  { animating(FALSE) })
  observeEvent(input$reset_btn, {
    all_xbars(NULL); display_n(0L); animating(FALSE); samp_meta(NULL)
  })

  # Animation ticker — isolate() every read so only invalidateLater drives the loop,
  # not reactive changes to display_n / all_xbars which would cause instant re-runs.
  observe({
    req(animating())

    current <- isolate(display_n())
    total   <- isolate(length(all_xbars()))
    batch   <- switch(isolate(input$speed),
                 slow = 1L, normal = 5L, fast = 25L)

    if (current < total) {
      display_n(min(current + batch, total))
      invalidateLater(50)
    } else {
      animating(FALSE)
    }
  })

  # Progress bar
  output$progress_ui <- renderUI({
    req(samp_meta())
    k     <- display_n()
    total <- samp_meta()$iters
    pct   <- round(100 * k / total)
    label <- if (k < total) paste0(k, " / ", total, " muestras…")
             else           paste0(total, " / ", total, " — completado ✓")
    div(class = "progress-wrap",
      div(class = "progress-bg",
        div(class = "progress-fill", style = paste0("width:", pct, "%"))
      ),
      div(class = "progress-label", label)
    )
  })

  # Sampling plot — only depends on samp_meta (null vs not), never on display_n,
  # so the plotOutput element is created once and updated in place each tick.
  output$sampling_panel <- renderUI({
    if (is.null(samp_meta()))
      return(div(class = "placeholder",
        tags$svg(xmlns="http://www.w3.org/2000/svg", width="56", height="56",
                 viewBox="0 0 24 24", fill="none", stroke="#1e3a5f",
                 `stroke-width`="1.5", `stroke-linecap`="round",
          tags$polyline(points="22 12 18 12 15 21 9 3 6 12 2 12")
        ),
        tags$span("La distribución muestral irá creciendo aquí")
      ))
    plotOutput("sampling_plot", height = "330px")
  })

  output$sampling_plot <- renderPlot({
    req(samp_meta())
    k <- display_n()
    req(k >= 2)

    meta  <- samp_meta()
    mu    <- meta$mu
    se    <- meta$se
    shown <- all_xbars()[seq_len(k)]
    df    <- tibble(xbar = shown)

    # Fix x-axis so it doesn't jump during animation
    x_lo <- mu - 4.5 * se
    x_hi <- mu + 4.5 * se

    p <- ggplot(df, aes(xbar)) +
      geom_histogram(aes(y = after_stat(density)),
                     bins = 50, fill = "#818cf8", alpha = 0.65, color = "#0f172a",
                     boundary = mu) +
      geom_vline(xintercept = mu, color = "#fbbf24",
                 linewidth = 1, linetype = "dashed") +
      annotate("text", x = mu, y = Inf,
               label = paste0("μ = ", round(mu, 3)),
               hjust = -0.15, vjust = 1.8, color = "#fbbf24", size = 4) +
      coord_cartesian(xlim = c(x_lo, x_hi)) +
      labs(x = "Media muestral (x̄)", y = "Densidad",
           caption = paste0("n = ", meta$n,
                            "   |   error estándar teórico = σ/√n = ", round(se, 4))) +
      theme_clt() +
      theme(plot.caption = element_text(color = "#475569", size = 11, hjust = 0))

    if (input$show_normal && k >= 30) {
      p <- p + stat_function(fun  = dnorm, args = list(mean = mu, sd = se),
                             color = "#fbbf24", linewidth = 1.3,
                             linetype = "dashed", alpha = 0.9)
    }
    p
  }, bg = "transparent")

  # Live stats under step 2 controls
  output$sample_stats <- renderUI({
    req(samp_meta())
    k <- display_n()
    req(k >= 2)

    meta  <- samp_meta()
    shown <- all_xbars()[seq_len(k)]
    tagList(
      div(class = "stat-row",
        div(class = "stat-mini",
          div(class = "stat-lbl", "μ  (población)"),
          div(class = "stat-val", round(meta$mu, 4))
        ),
        div(class = "stat-mini hi",
          div(class = "stat-lbl", "media de las X̄"),
          div(class = "stat-val", round(mean(shown), 4))
        )
      ),
      div(class = "stat-row",
        div(class = "stat-mini",
          div(class = "stat-lbl", "SE = σ/√n"),
          div(class = "stat-val", round(meta$se, 4))
        ),
        div(class = "stat-mini hi",
          div(class = "stat-lbl", "desv. típica de las X̄"),
          div(class = "stat-val", round(sd(shown), 4))
        )
      )
    )
  })
}

# ── ggplot theme ──────────────────────────────────────────────────────────────

theme_clt <- function() {
  theme_minimal(base_size = 13) +
    theme(
      plot.background  = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "#111827",     color = NA),
      panel.grid.major = element_line(color = "#1f2937"),
      panel.grid.minor = element_blank(),
      axis.text        = element_text(color = "#6b7280"),
      axis.title       = element_text(color = "#9ca3af")
    )
}

shinyApp(ui, server)
