# DUOL Options Strategy Builder & Payoff Simulator
# Earnings Volatility Play | May 2026 | BSM + Real Chain

#Packages 

pkgs <- c("tidyverse","quantmod","TTR","scales","shiny")
new  <- pkgs[!pkgs %in% installed.packages()[,"Package"]]
if (length(new)) install.packages(new)
suppressPackageStartupMessages(lapply(pkgs, library, character.only = TRUE))


#Market parameters 

S0            <- 112.26        # spot at capture (May 01 2026)
atm_iv        <- 1.565         # 156.5% annualised IV from chain
contract_size <- 100           # shares per contract
days_exp      <- 7             # days to May 08 expiry
T_yr          <- days_exp/365
r_f           <- 0.0358        # 3-month T-bill

earnings_dates <- as.Date(c(
  "2022-02-28","2022-05-05","2022-08-09","2022-11-09",
  "2023-02-27","2023-05-10","2023-08-08","2023-11-08",
  "2024-02-22","2024-05-08","2024-08-07","2024-11-06",
  "2025-02-26","2025-05-07","2025-08-06","2025-11-05",
  "2026-02-25"
))


#Options chain (May 08 '26, data collected from Interactive Brokers approximately one week before the options expiration) 

chain <- tribble(
  ~strike,~call_bid,~call_ask,~call_last,~put_bid,~put_ask,~put_last,
    95, 17.50,20.80,18.71,  3.00, 4.10, 3.10,
    96, 16.80,20.20,18.02,  3.00, 4.00, 4.08,
    97, 16.60,19.10,19.30,  2.80, 5.00, 4.43,
    98, 15.80,18.90,16.73,  3.80, 4.80, 3.90,
    99, 14.60,18.20,16.08,  4.10, 5.00, 5.14,
   100, 15.50,17.30,16.00,  4.30, 5.40, 4.94,
   101, 14.70,16.50,15.02,  3.70, 6.00, 6.08,
   102, 14.00,15.90,13.90,  4.80, 6.40, 6.55,
   103, 12.40,15.90,13.95,  5.60, 6.80, 7.01,
   104, 12.80,14.60,13.42,  5.00, 7.10, 7.48,
   105, 12.40,14.20,12.89,  6.40, 7.00, 6.44,
   106, 11.20,13.90,12.36,  5.60, 8.20, 8.42,
   107, 11.30,12.90,11.83,  6.00, 8.70, 8.89,
   108, 10.70,12.50,10.70,  7.00, 9.20, 7.50,
   109,  9.10,12.00,10.87,  8.30, 9.70, 9.93,
   110,  9.70,11.70, 9.80,  8.60,10.00, 9.20,
   111,  7.90,10.90,12.00,  9.30,12.00, 9.00,
   112,  8.70,10.20,10.30,  8.20,11.40,10.00,
   113,  7.80, 9.50, 8.70, 10.30,11.50,12.20,
   114,  7.90, 9.20,10.22, 10.90,13.40,12.77,
   115,  7.50, 9.40, 8.28, 11.40,13.60,13.34,
   116,  7.10, 8.40, 7.47, 11.10,13.90,13.91,
   117,  5.70, 8.40, 7.42, 11.70,14.50,14.48,
   118,  5.80, 8.60, 6.99, 12.90,15.30,15.05,
   119,  5.70, 8.30, 6.56, 13.90,16.00,15.62,
   120,  5.70, 8.00, 6.60, 14.40,16.60,16.31,
   121,  5.20, 8.30, 5.94, 14.00,17.40,17.00,
   122,  4.80, 7.50, 5.63, 15.00,18.00,17.69,
   123,  4.90, 7.80, 5.32, 15.60,18.90,18.38,
   124,  4.30, 7.40, 5.01, 17.10,19.60,19.07,
   125,  4.20, 5.50, 4.90, 17.60,20.40,19.76,
   126,  3.90, 7.00, 4.43, 18.20,21.10,20.49,
   127,  3.50, 6.50, 4.16, 18.60,22.00,21.22,
   128,  3.30, 6.40, 3.89, 19.10,22.70,21.94,
   129,  3.10, 6.20, 3.62, 20.10,23.60,22.67
) %>%
  mutate(
    call_mid = (call_bid+call_ask)/2,
    put_mid  = (put_bid +put_ask )/2,
    moneyness = strike/S0,
    call_spread_pct = (call_ask-call_bid)/call_mid,
    put_spread_pct  = (put_ask -put_bid )/put_mid
  )

get_mid <- function(K, type) {
  row <- filter(chain, strike == K)
  if (nrow(row) == 0) stop(paste("Strike", K, "not in chain"))
  if (type == "call") row$call_mid else row$put_mid
}

atm_strike <- chain %>% slice_min(abs(strike-S0), n=1) %>% pull(strike)


#Strategy leg builders (in order to compare later on the shiny app the most efficient one)

leg_option <- function(type, strike, position=1, contracts=1) {
  tibble(instrument=type, strike=strike, position=position,
         contracts=contracts, shares=NA_real_, premium=get_mid(strike,type),
         label=paste0(ifelse(position>0,"Long ","Short "),
                      contracts," ",toupper(type)," K=",strike))
}

leg_stock <- function(position=1, shares=100) {
  tibble(instrument="stock", strike=NA_real_, position=position,
         contracts=NA_real_, shares=shares, premium=S0,
         label=paste0(ifelse(position>0,"Long ","Short "),shares," shares @ $",S0))
}

make_strategy <- function(name) {
  K <- atm_strike
  switch(name,
    "ATM Straddle"             = bind_rows(leg_option("call",K),   leg_option("put",K)),
    "OTM Strangle 120C/105P"   = bind_rows(leg_option("call",120), leg_option("put",105)),
    "Wide Strangle 125C/100P"  = bind_rows(leg_option("call",125), leg_option("put",100)),
    "ITM Long Guts 105C/120P"  = bind_rows(leg_option("call",105), leg_option("put",120)),
    "Bull Call Spread 112/120" = bind_rows(leg_option("call",112,+1), leg_option("call",120,-1)),
    "Bear Put Spread 112/105"  = bind_rows(leg_option("put",112,+1), leg_option("put",105,-1)),
    "Protective Put 105"       = bind_rows(leg_stock(), leg_option("put",105)),
    "Covered Call 120"         = bind_rows(leg_stock(), leg_option("call",120,-1)),
    "Collar 105P/120C"         = bind_rows(leg_stock(), leg_option("put",105), leg_option("call",120,-1)),
    stop("Unknown strategy")
  )
}

all_strategies <- c(
  "ATM Straddle","OTM Strangle 120C/105P","Wide Strangle 125C/100P",
  "ITM Long Guts 105C/120P","Bull Call Spread 112/120","Bear Put Spread 112/105",
  "Protective Put 105","Covered Call 120","Collar 105P/120C"
)


#Payoff, P&L and breakeven 

leg_pnl_at <- function(ST, leg) {
  if (leg$instrument == "stock")
    return(leg$position * leg$shares * (ST - S0))
  intrinsic <- if (leg$instrument=="call") pmax(ST-leg$strike,0) else pmax(leg$strike-ST,0)
  leg$position * leg$contracts * contract_size * (intrinsic - leg$premium)
}

strategy_pnl <- function(ST_vec, legs) {
  sapply(ST_vec, function(p) sum(sapply(1:nrow(legs), function(i) leg_pnl_at(p, legs[i,]))))
}

net_cost <- function(legs) {
  sum(sapply(1:nrow(legs), function(i) {
    l <- legs[i,]
    if (l$instrument=="stock") l$position*l$shares*S0
    else l$position*l$contracts*contract_size*l$premium
  }))
}

find_breakevens <- function(ST, pnl) {
  idx <- which(diff(sign(pnl)) != 0)
  round(map_dbl(idx, function(i) {
    if (pnl[i]==pnl[i+1]) return(ST[i])
    ST[i] - pnl[i]*(ST[i+1]-ST[i])/(pnl[i+1]-pnl[i])
  }), 2)
}

build_payoff_table <- function(name, lo=S0*.5, hi=S0*1.5, step=0.5) {
  legs <- make_strategy(name)
  ST   <- seq(lo, hi, by=step)
  tibble(ST=ST, pnl=strategy_pnl(ST, legs), strategy=name)
}


#Black-Scholes Model (Greeks only, adjusting the theory we learned from MR.Topaloglou into our option strategy)

bs_d1  <- function(S,K,T,r,s) (log(S/K)+(r+.5*s^2)*T)/(s*sqrt(T))
bs_d2  <- function(S,K,T,r,s) bs_d1(S,K,T,r,s) - s*sqrt(T)

bs_greeks <- function(S,K,T,r,s,type="call") {
  if (T<1e-6) return(list(delta=0,gamma=0,vega=0,theta=0))
  d1 <- bs_d1(S,K,T,r,s); d2 <- bs_d2(S,K,T,r,s)
  delta <- if(type=="call") pnorm(d1) else pnorm(d1)-1
  gamma <- dnorm(d1)/(S*s*sqrt(T))
  vega  <- S*dnorm(d1)*sqrt(T)/100
  base  <- -(S*dnorm(d1)*s)/(2*sqrt(T))
  theta <- if(type=="call") (base - r*K*exp(-r*T)*pnorm( d2))/365
           else             (base + r*K*exp(-r*T)*pnorm(-d2))/365
  list(delta=round(delta,4), gamma=round(gamma,6),
       vega=round(vega,4),   theta=round(theta,4))
}

implied_vol <- function(mkt,S,K,T,r,type="call") {
  if (T<1e-6||mkt<=0) return(NA_real_)
  tryCatch(uniroot(function(s){
    d1<-bs_d1(S,K,T,r,s); d2<-bs_d2(S,K,T,r,s)
    if(type=="call") S*pnorm(d1)-K*exp(-r*T)*pnorm(d2)-mkt
    else             K*exp(-r*T)*pnorm(-d2)-S*pnorm(-d1)-mkt
  }, c(1e-4,20), tol=1e-7)$root, error=function(e) NA_real_)
}

strategy_greeks <- function(legs) {
  opt <- legs %>% filter(instrument!="stock")
  if (nrow(opt)==0) return(NULL)
  iv <- implied_vol(get_mid(atm_strike,"call"), S0, atm_strike, T_yr, r_f, "call")
  sig <- if(!is.na(iv)) iv else atm_iv
  g_list <- lapply(1:nrow(opt), function(i) {
    l  <- opt[i,]
    g  <- bs_greeks(S0, l$strike, T_yr, r_f, sig, l$instrument)
    lapply(g, function(x) x*l$position)
  })
  Reduce(function(a,b) Map("+",a,b), g_list)
}


#Historical volatility & earnings effect

cat("Downloading DUOL history (3 years)...\n")
raw_xts <- tryCatch(
  getSymbols("DUOL", src="yahoo", from=Sys.Date()-3*365, auto.assign=FALSE),
  error=function(e) { cat("Download failed — using fallback values\n"); NULL }
)

prices_df <- if (!is.null(raw_xts)) {
  tibble(
    date  = as.Date(index(raw_xts)),
    close = as.numeric(Cl(raw_xts)),   # unadjusted close = entry reference price
    high  = as.numeric(Hi(raw_xts)),   # intraday high next day
    low   = as.numeric(Lo(raw_xts)),   # intraday low next day
    adj   = as.numeric(Ad(raw_xts))    # adjusted close for HV calculation only
  ) %>%
    arrange(date) %>%
    mutate(
      log_ret    = log(adj/lag(adj)),
      hv_30d     = as.numeric(TTR::runSD(log_ret,30)) * sqrt(252),
      hv_60d     = as.numeric(TTR::runSD(log_ret,60)) * sqrt(252),
      is_earning = FALSE
    ) %>% drop_na(log_ret)
} else NULL

# DUOL reports earnings AFTER market close.
# The price move from the announcement shows up in the NEXT trading day's return,
# not the announcement day itself. Re-flag is_earning accordingly.
if (!is.null(prices_df)) {
  earn_next <- vapply(as.numeric(earnings_dates), function(d) {
    later <- prices_df$date[prices_df$date > as.Date(d, origin="1970-01-01")]
    if (length(later) == 0) return(NA_real_)
    as.numeric(min(later))
  }, numeric(1))
  earn_next <- as.Date(earn_next[!is.na(earn_next)], origin="1970-01-01")
  prices_df <- prices_df %>% mutate(is_earning = date %in% earn_next)
}

# Summary stats
if (!is.null(prices_df)) {

  hv_1y <- sd(prices_df$log_ret[prices_df$date >= Sys.Date()-365], na.rm=TRUE) * sqrt(252)

  # True earnings move: close on announcement day → max(high, low) reached next trading day.
  # This is what a straddle holder actually experiences — entry at close, then the
  # gap-open + intraday range tells you the true volatility shock you were betting on.
  earn_events <- map_dfr(earnings_dates, function(ed) {
    ref_row  <- prices_df %>% filter(date == ed)
    next_row <- prices_df %>% filter(date > ed) %>% slice(1)
    if (nrow(ref_row) == 0 || nrow(next_row) == 0) return(NULL)
    ref <- ref_row$close[1]
    tibble(
      earnings_date = ed,
      next_date     = next_row$date,
      ref_price     = ref,
      up_pct        = (next_row$high - ref) / ref * 100,   # distance to intraday high
      dn_pct        = (ref - next_row$low)  / ref * 100,   # distance to intraday low
      max_pct       = max(up_pct, dn_pct),                 # the move you could have captured
      direction     = ifelse(next_row$close >= ref, "Up", "Down")
    )
  })

  avg_earn_abs <- mean(earn_events$max_pct, na.rm=TRUE) / 100  # keep as decimal for % display

  # Entry timing study: for each T = 0..20 trading days before earnings,
  # measure the avg max move from that entry close to post-earnings extreme.
  # Theoretically motivated but in-sample (17 events) — treat as exploratory.
  entry_study <- map_dfr(0:20, function(T) {
    map_dfr(earnings_dates, function(ed) {
      pre      <- prices_df %>% filter(date <= ed)
      next_row <- prices_df %>% filter(date > ed) %>% slice(1)
      if (nrow(pre) <= T || nrow(next_row) == 0) return(NULL)
      ref <- pre$close[nrow(pre) - T]   # close T trading days before earnings
      tibble(
        days_before   = T,
        earnings_date = ed,
        max_pct = max((next_row$high - ref)/ref, (ref - next_row$low)/ref) * 100
      )
    })
  })

  entry_summary <- entry_study %>%
    group_by(days_before) %>%
    summarise(avg_max = mean(max_pct, na.rm=TRUE),
              med_max = median(max_pct, na.rm=TRUE),
              n_events = n(), .groups="drop")

  opt_T    <- entry_summary$days_before[which.max(entry_summary$avg_max)]
  opt_move <- entry_summary$avg_max[which.max(entry_summary$avg_max)]

  cat(sprintf("Entry timing: optimal = T-%d days before earnings | Avg max move: %.1f%%\n",
              opt_T, opt_move))

} else {
  hv_1y        <- 0.64
  avg_earn_abs <- 0.12
  earn_events  <- tibble(
    earnings_date = earnings_dates[1:5],
    next_date     = earnings_dates[1:5] + 1,
    ref_price     = c(178, 200, 260, 340, 380),
    up_pct        = c(12, 18, 11, 13, 9),
    dn_pct        = c(4,  3,  2,  2,  4),
    max_pct       = c(12, 18, 11, 13, 9),
    direction     = c("Up","Up","Up","Up","Down")
  )
  entry_summary <- NULL
  opt_T         <- 0
  opt_move      <- avg_earn_abs * 100
}

iv_daily <- atm_iv/sqrt(252)
iv_7d_move <- atm_iv*sqrt(days_exp/365)*100

straddle_cost <- get_mid(atm_strike,"call") + get_mid(atm_strike,"put")
req_move_pct  <- straddle_cost/S0*100

cat(sprintf("\nATM Straddle K=%g: $%.2f | B/E $%.2f/$%.2f | Req ±%.1f%% | IV move ±%.1f%%\n",
    atm_strike, straddle_cost,
    atm_strike+straddle_cost, atm_strike-straddle_cost,
    req_move_pct, iv_7d_move))
cat(sprintf("1Y HV: %.1f%%  |  ATM IV: %.1f%%  |  IV/HV: %.2fx\n",
    hv_1y*100, atm_iv*100, atm_iv/hv_1y))
cat(sprintf("Avg |earnings move|: %.2f%%  vs  straddle B/E: %.1f%%\n\n",
    avg_earn_abs*100, req_move_pct))


#Shiny App ,as we now compare our potential strategies
#There is no "right" or "wrong" strategy for a trader.Each decision is based on the risk/reward he is ready to take
#For Eirini and Giannis ,we are chasing a high risk/reward long strategy with the minimum potential loss

ui <- fluidPage(

  title = "DUOL Options Strategy Builder",

  tags$head(tags$style(HTML("
    body { font-family: 'Segoe UI', sans-serif; background: #f8f9fa; }
    .navbar { background:#1a1a2e !important; }
    h2 { color:#1a1a2e; font-weight:700; margin-bottom:4px; }
    .well { background:#ffffff; border:1px solid #dee2e6; border-radius:8px; }
    .info-box { background:#fff; border:1px solid #dee2e6; border-radius:8px;
                padding:12px 16px; margin-bottom:10px; }
    .info-box h5 { color:#6c757d; font-size:11px; text-transform:uppercase;
                   letter-spacing:.05em; margin:0 0 2px; }
    .info-box .value { font-size:1.4rem; font-weight:700; color:#1a1a2e; }
    .info-box .sub   { font-size:11px; color:#6c757d; }
    .green { color:#28a745 !important; }
    .red   { color:#dc3545 !important; }
    .amber { color:#fd7e14 !important; }
  "))),

  # Header
  fluidRow(
    column(12,
      div(style="background:#1a1a2e;color:white;padding:14px 24px;margin-bottom:20px;
                 border-radius:0 0 8px 8px;",
          tags$span(style="font-size:1.3rem;font-weight:700;","DUOL "),
          tags$span(style="font-size:1.1rem;","Options Strategy Builder"),
          tags$span(style="float:right;font-size:.85rem;color:#adb5bd;",
                    sprintf("Spot $%.2f  |  May 08'26 expiry  |  ATM IV %.0f%%  |  IV/HV %.2fx",
                            S0, atm_iv*100, atm_iv/hv_1y))
      )
    )
  ),

  sidebarLayout(

    sidebarPanel(width=3,

      selectInput("strategy","Strategy:", choices=all_strategies, selected="ATM Straddle"),

      sliderInput("selected_price","DUOL price at expiration ($):",
                  min=round(S0*.55), max=round(S0*1.45), value=round(S0), step=1),

      numericInput("contracts","Number of contracts:", value=1, min=1, max=50, step=1),

      hr(),
      tags$small(style="color:#6c757d;",
        "Prices from real screenshots — May 01, 2026.",
        br(), "P&L shown per contract (×100 shares).",
        br(), "Not financial advice."
      )
    ),

    mainPanel(width=9,

      tabsetPanel(

        #TAB 1: Strategy
        tabPanel("⚡ Strategy",
          br(),

          # KPI strip
          fluidRow(
            column(3, uiOutput("kpi_cost")),
            column(3, uiOutput("kpi_be")),
            column(3, uiOutput("kpi_req")),
            column(3, uiOutput("kpi_greeks"))
          ),

          fluidRow(
            column(8, plotOutput("payoff_plot", height="380px")),
            column(4,
              br(),
              h5("P&L at selected price"),
              tableOutput("pnl_point"),
              h5("Strategy legs"),
              tableOutput("legs_table")
            )
          )
        ),

        #TAB 2: Volatility
        tabPanel("📈 Volatility",
          br(),
          fluidRow(
            column(8,
              h5("Rolling Historical Volatility (annualised)"),
              plotOutput("hv_plot", height="300px")
            ),
            column(4,
              br(),br(),
              uiOutput("vol_card")
            )
          ),
          fluidRow(
            column(12,
              h5("Earnings-Day Moves vs Straddle Break-Even"),
              plotOutput("earn_plot", height="260px")
            )
          ),
          fluidRow(
            column(12,
              h5("Avg Max Move by Days Before Earnings (exploratory only)"),
              tags$small(style="color:#6c757d;",
                "Shows the average max(high, low) move from entry close to post-earnings extreme,",
                " for each possible entry point T days before the announcement.",
                " In-sample on 17 events (exploratory only)."
              ),
              br(),
              plotOutput("entry_plot", height="280px")
            )
          )
        ),

        #TAB 3: Options Chain
        tabPanel("🗂️ Options Chain",
          br(),
          fluidRow(
            column(7,
              h5("Full chain — May 08 '26 (mid prices, from screenshots)"),
              tableOutput("chain_table")
            ),
            column(5,
              h5("IV Smile (call IV vs strike)"),
              plotOutput("iv_plot", height="320px")
            )
          )
        ),

        #TAB 4: Compare all strategies
        tabPanel("📊 Compare All",
          br(),
          plotOutput("compare_plot", height="400px"),
          br(),
          tableOutput("summary_table")
        )
      )
    )
  )
)


server <- function(input, output, session) {

  legs     <- reactive({ make_strategy(input$strategy) })
  ST_range <- reactive({ seq(S0*.55, S0*1.45, by=0.5) })
  pnl_vec  <- reactive({ strategy_pnl(ST_range(), legs()) })
  cost     <- reactive({ net_cost(legs()) })
  bes      <- reactive({ find_breakevens(ST_range(), pnl_vec()) })
  n        <- reactive({ input$contracts })

  #KPI boxes 
  output$kpi_cost <- renderUI({
    c_val  <- cost()
    suffix <- if (c_val >= 0) sprintf("paid  ($%.0f/contract)", c_val*100) else
              sprintf("received  ($%.0f/contract)", abs(c_val)*100)
    div(class="info-box",
      tags$h5("Total Premium"),
      div(class="value", sprintf("$%.2f", abs(c_val))),
      div(class="sub",   suffix)
    )
  })

  output$kpi_be <- renderUI({
    b <- bes()
    be_text <- if (length(b)==0) "No B/E in range"
               else if (length(b)==1) sprintf("$%.2f", b[1])
               else sprintf("$%.2f  /  $%.2f", min(b), max(b))
    div(class="info-box",
      tags$h5("Break-Even(s)"),
      div(class="value", be_text),
      div(class="sub",
        if (length(b)>=2)
          sprintf("±%.1f%% from spot", mean(abs(b-S0))/S0*100)
        else "—")
    )
  })

  output$kpi_req <- renderUI({
    req_pct <- if (length(bes())>=2) mean(abs(bes()-S0))/S0*100 else NA
    ok <- !is.na(req_pct) && avg_earn_abs*100 >= req_pct
    div(class="info-box",
      tags$h5("Required Move"),
      div(class=paste("value", if(!is.na(req_pct)&&ok)"green"else"red"),
          if(is.na(req_pct)) "—" else sprintf("±%.1f%%", req_pct)),
      div(class="sub",
          sprintf("Hist avg earnings: ±%.1f%%", avg_earn_abs*100))
    )
  })

  output$kpi_greeks <- renderUI({
    g <- strategy_greeks(legs())
    if (is.null(g)) {
      div(class="info-box", tags$h5("Net Greeks"),
          div(class="sub","Stock-only strategy"))
    } else {
      div(class="info-box",
        tags$h5("Net Greeks (1 contract)"),
        div(class="sub",
            sprintf("Δ %+.3f  |  Γ %.5f", g$delta, g$gamma), br(),
            sprintf("Vega $%+.2f/1%%IV  |  Θ $%+.2f/day",
                    g$vega*100, g$theta*100))
      )
    }
  })

  #Payoff diagram
  output$payoff_plot <- renderPlot({
    ST  <- ST_range()
    pnl <- pnl_vec() * n()
    b   <- bes()
    df  <- tibble(ST=ST, pnl=pnl)

    p <- ggplot(df, aes(ST, pnl)) +
      geom_hline(yintercept=0, colour="grey50", linetype="dashed") +
      geom_vline(xintercept=S0, colour="#6c757d", linetype="dotted", linewidth=.8) +
      geom_ribbon(aes(ymin=pmin(pnl,0), ymax=0),   fill="#dc354520", colour=NA) +
      geom_ribbon(aes(ymin=0, ymax=pmax(pnl,0)),   fill="#28a74520", colour=NA) +
      geom_line(colour="#1a1a2e", linewidth=1.3) +
      geom_vline(xintercept=input$selected_price,
                 colour="#fd7e14", linetype="solid", linewidth=1) +
      scale_y_continuous(labels=dollar_format()) +
      scale_x_continuous(labels=dollar_format()) +
      labs(title=paste(input$strategy, "— Payoff at Expiry"),
           subtitle=sprintf("Orange = selected price $%g  |  Spot $%.2f  |  ×%d contracts",
                            input$selected_price, S0, n()),
           x="DUOL price at expiration", y="Net P&L") +
      theme_minimal(base_size=12) +
      theme(plot.title=element_text(face="bold"), panel.grid.minor=element_blank())

    for (b_val in b)
      p <- p + geom_vline(xintercept=b_val, colour="#28a745", linetype="dashed")

    p
  })

  #P&L at selected point
  output$pnl_point <- renderTable({
    pnl_val <- strategy_pnl(input$selected_price, legs()) * n()
    c_val   <- abs(net_cost(legs())) * n()
    tibble(
      `DUOL at expiry` = dollar(input$selected_price),
      `P&L`            = dollar(pnl_val),
      `Return on cost` = percent(pnl_val/c_val, accuracy=.1)
    )
  }, align="ccc")

  #Legs table
  output$legs_table <- renderTable({
    legs() %>%
      select(leg=label, premium) %>%
      mutate(premium=sprintf("$%.2f", premium))
  }, align="lr")

  #Historical vol chart
  output$hv_plot <- renderPlot({
    req(!is.null(prices_df))
    prices_df %>%
      select(date, `30-day HV`=hv_30d, `60-day HV`=hv_60d) %>%
      pivot_longer(-date) %>%
      drop_na() %>%
      ggplot(aes(date, value, colour=name)) +
      geom_line(linewidth=.9) +
      geom_hline(yintercept=atm_iv, colour="#dc3545", linetype="dashed", linewidth=.9) +
      annotate("text", x=min(prices_df$date)+180, y=atm_iv*1.03,
               label=sprintf("ATM IV %.0f%%", atm_iv*100),
               colour="#dc3545", size=3.5) +
      geom_point(data=prices_df%>%filter(is_earning)%>%drop_na(hv_30d),
                 aes(date, hv_30d), colour="#fd7e14", size=2.5, inherit.aes=FALSE) +
      scale_y_continuous(labels=scales::percent_format()) +
      scale_colour_manual(values=c("30-day HV"="#1a1a2e","60-day HV"="#6c757d")) +
      labs(x=NULL, y="Annualised vol", colour=NULL,
           caption="Orange dots = earnings dates") +
      theme_minimal(base_size=11) +
      theme(legend.position="top", panel.grid.minor=element_blank())
  })

  #Volatility summary card
  output$vol_card <- renderUI({
    tagList(
      div(class="info-box",
        tags$h5("1Y Realised HV"),  div(class="value", sprintf("%.1f%%", hv_1y*100)),
        div(class="sub","30-day rolling, annualised")),
      div(class="info-box",
        tags$h5("ATM Implied Vol"),
        div(class="value red", sprintf("%.1f%%", atm_iv*100)),
        div(class="sub",sprintf("IV/HV = %.2fx — options expensive", atm_iv/hv_1y))),
      div(class="info-box",
        tags$h5("IV-Implied 7-Day Move"),
        div(class="value amber", sprintf("±%.1f%%", iv_7d_move)),
        div(class="sub",sprintf("Straddle B/E: ±%.1f%%", req_move_pct)))
    )
  })

  #Earnings bar chart
  output$earn_plot <- renderPlot({
    req(nrow(earn_events) > 0)
    df <- earn_events %>%
      arrange(earnings_date) %>%
      mutate(lbl = factor(format(earnings_date, "%b'%y"),
                          levels = format(earnings_date, "%b'%y")))

    ggplot(df, aes(lbl)) +
      # Full range bar (low to high, both measured from earnings close)
      geom_col(aes(y=up_pct + dn_pct), fill="#dee2e6", width=.65) +
      # Max move bar (whichever direction was larger)
      geom_col(aes(y=max_pct, fill=direction), width=.65, alpha=.85) +
      geom_hline(yintercept=req_move_pct, colour="#dc3545",
                 linetype="dashed", linewidth=1) +
      annotate("text", x=1.3, y=req_move_pct+1.2,
               label=sprintf("Straddle B/E ±%.1f%%", req_move_pct),
               colour="#dc3545", hjust=0, size=3.5) +
      scale_fill_manual(values=c("Up"="#28a745","Down"="#dc3545")) +
      scale_y_continuous(labels=function(x) paste0(x, "%")) +
      labs(x="Earnings quarter",
           y="Move from pre-earnings close (%)",
           fill="Next-day close direction",
           caption=paste0(
             "Dark bar = max(high, low) distance from earnings-day close  |  ",
             "Grey = full intraday range  |  Dashed = straddle B/E ±", round(req_move_pct,1), "%"
           )) +
      theme_minimal(base_size=11) +
      theme(legend.position="top", panel.grid.minor=element_blank(),
            axis.text.x=element_text(angle=45,hjust=1))
  })

  #Entry timing study
  output$entry_plot <- renderPlot({
    req(!is.null(entry_summary))

    # Highlight: optimal T and T=0 (current approach) for comparison
    highlights <- entry_summary %>%
      filter(days_before %in% c(0, opt_T)) %>%
      mutate(label = ifelse(days_before == 0,
                            sprintf("T-0\n(earnings close)\n%.1f%%", avg_max),
                            sprintf("T-%d\n(optimal)\n%.1f%%", days_before, avg_max)))

    ggplot(entry_summary, aes(days_before, avg_max)) +
      # Shaded zone above B/E
      geom_ribbon(aes(ymin=req_move_pct, ymax=pmax(avg_max, req_move_pct)),
                  fill="#28a74515", colour=NA) +
      geom_line(colour="#1a1a2e", linewidth=1.1) +
      geom_point(colour="#1a1a2e", size=2) +
      # Highlight T=0 and optimal T
      geom_point(data=highlights, aes(days_before, avg_max),
                 colour="#fd7e14", size=5) +
      geom_text(data=highlights, aes(days_before, avg_max, label=label),
                vjust=-1.1, size=3, colour="#fd7e14", fontface="bold", lineheight=.9) +
      # Break-even line
      geom_hline(yintercept=req_move_pct, colour="#dc3545",
                 linetype="dashed", linewidth=.9) +
      annotate("text", x=19.5, y=req_move_pct+.8,
               label=sprintf("Straddle B/E ±%.1f%%", req_move_pct),
               colour="#dc3545", hjust=1, size=3.3) +
      scale_x_continuous(breaks=seq(0,20,2),
                         labels=function(x) ifelse(x==0,"0\n(earnings day)", paste0("-",x))) +
      scale_y_continuous(labels=function(x) paste0(x,"%")) +
      labs(x="Entry point (trading days before earnings announcement)",
           y="Avg max move to post-earnings extreme (%)",
           caption=sprintf(
             "Based on %d DUOL earnings events  |  In-sample optimisation — not predictive  |  Does not account for option premium at each entry point",
             nrow(earn_events))) +
      theme_minimal(base_size=11) +
      theme(panel.grid.minor=element_blank())
  })

  #Options chain table
  output$chain_table <- renderTable({
    chain %>%
      select(Strike=strike,
             `C Bid`=call_bid, `C Ask`=call_ask, `C Mid`=call_mid,
             `P Bid`=put_bid,  `P Ask`=put_ask,  `P Mid`=put_mid) %>%
      mutate(across(where(is.numeric), ~round(.x,2)))
  }, align="ccccccc", striped=TRUE, hover=TRUE)

  #IV smile 
  output$iv_plot <- renderPlot({
    smile <- chain %>%
      rowwise() %>%
      mutate(call_iv=implied_vol(call_mid, S0, strike, T_yr, r_f, "call"),
             put_iv =implied_vol(put_mid,  S0, strike, T_yr, r_f, "put")) %>%
      ungroup() %>%
      drop_na(call_iv, put_iv) %>%
      select(strike, Call=call_iv, Put=put_iv) %>%
      pivot_longer(-strike, names_to="type", values_to="iv")

    ggplot(smile, aes(strike, iv*100, colour=type)) +
      geom_line(linewidth=1) +
      geom_point(size=2) +
      geom_vline(xintercept=S0, linetype="dotted", colour="#6c757d") +
      annotate("text", x=S0+.5, y=max(smile$iv)*100*.95,
               label=sprintf("Spot\n$%.2f",S0), size=3, colour="#6c757d", hjust=0) +
      scale_y_continuous(labels=function(x)paste0(x,"%")) +
      scale_colour_manual(values=c("Call"="#1a1a2e","Put"="#dc3545")) +
      labs(x="Strike", y="Implied Volatility", colour=NULL) +
      theme_minimal(base_size=11) +
      theme(legend.position="top", panel.grid.minor=element_blank())
  })

  #Compare all strategies 
  output$compare_plot <- renderPlot({
    df <- map_dfr(all_strategies, build_payoff_table)
    ggplot(df, aes(ST, pnl, colour=strategy)) +
      geom_line(linewidth=.9) +
      geom_hline(yintercept=0, linetype="dashed", colour="grey50") +
      geom_vline(xintercept=S0, linetype="dotted", colour="grey50") +
      scale_y_continuous(labels=dollar_format()) +
      scale_x_continuous(labels=dollar_format()) +
      labs(title="All Strategies — Payoff at Expiry",
           subtitle=sprintf("Spot = $%.2f  |  1 contract each", S0),
           x="DUOL price at expiration", y="Net P&L", colour=NULL) +
      theme_minimal(base_size=11) +
      theme(legend.position="right", panel.grid.minor=element_blank())
  })

  output$summary_table <- renderTable({
    map_dfr(all_strategies, function(nm) {
      legs <- make_strategy(nm)
      tbl  <- build_payoff_table(nm)
      bes  <- find_breakevens(tbl$ST, tbl$pnl)
      tibble(
        Strategy   = nm,
        `Net Cost` = sprintf("$%.2f", abs(net_cost(legs))),
        `Max Loss`  = sprintf("$%.2f", abs(min(tbl$pnl))),
        `Max Gain`  = sprintf("$%.2f", max(tbl$pnl)),
        `Break-Evens` = if(length(bes)==0) "—" else paste(sprintf("$%.2f",bes), collapse=" / ")
      )
    })
  }, align="lcccc", striped=TRUE, hover=TRUE)
}


#Shiny app launch
shinyApp(ui=ui, server=server)
