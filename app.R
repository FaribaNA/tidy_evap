# Evaporation Explorer | Fariba Naghizadeh Avilagh
# Presentation of Environmental Data | CZU
library(shiny)
library(bslib)
library(leaflet)
library(plotly)
library(ggplot2)
library(data.table)
library(maps)
library(sf)

# ---- 1. Load prepared data --------------------------------------------
obj <- readRDS('evap_data.rds')
sites <- as.data.table(obj$sites)
evap <- as.data.table(obj$data)
flags <- as.data.table(readRDS('extreme_data.rds'))
first_day <- min(evap$date)
last_day <- max(evap$date)
navy <- '#222222'
teal <- '#0072B2' # FLUXNET: high-contrast blue
gold <- '#D55E00' # GLEAM: vermilion
muted <- '#666666'
# Local vector boundaries: no web tiles or API keys required.
world <- sf::st_as_sf(maps::map('world', fill=TRUE, plot=FALSE))
if('ID' %in% names(world)) world <- world[!grepl('Antarctica', world$ID), ]
chart_palettes <- list('Blue / orange'=c('#0072B2','#D55E00'),
  'Teal / purple'=c('#008C95','#7B3294'), 'Blue / gold'=c('#2456A6','#C88A00'),
  'Forest / rose'=c('#147D64','#B83B65'), 'Black / blue'=c('#292D32','#3679BA'))
map_palettes <- list('Viridis'=c('#440154','#3B528B','#21918C','#5DC863','#FDE725'),
  'Cividis'=c('#00204C','#414D6B','#7C7B78','#B8A96F','#FFEA46'),
  'Plasma'=c('#0D0887','#7E03A8','#CC4778','#F89540','#F0F921'),
  'Blue to red'=c('#2166AC','#67A9CF','#F7F7F7','#EF8A62','#B2182B'),
  'Purple to green'=c('#762A83','#AF8DC3','#F7F7F7','#7FBF7B','#1B7837'),
  'Ocean'=c('#F0F9E8','#BAE4BC','#7BCCC4','#2B8CBE','#084081'),
  'Fire'=c('#FFF7BC','#FEC44F','#FE9929','#D95F0E','#993404'))
# Legend colors are applied to classes, not to the underlying values.
# User-defined ranges clip color only; all original values remain in tables.
custom_map_classes <- function(x, metric, palette, range=NULL, reverse=FALSE, custom=NULL) {
  if(is.null(range)) {
    out <- map_classes(x,metric)
  } else {
    edges <- seq(range[1],range[2],length.out=6)
    cl <- cut(pmin(pmax(x,range[1]),range[2]),edges,include.lowest=TRUE,labels=FALSE)
    f <- function(z) format(signif(z,4),trim=TRUE,scientific=FALSE)
    labels <- c(paste0('≤ ',f(edges[2])),
      paste0('> ',f(edges[2:4]),' to ',f(edges[3:5])),paste0('> ',f(edges[5])))
    out <- list(fill=rep('#AAB4BD',length(x)),colors=c(rep('#000000',5),'#AAB4BD'),
      labels=c(labels,'No data'))
    out$fill[is.finite(x)] <- as.character(cl[is.finite(x)])
  }
  old <- head(out$colors,-1); n <- length(old)
  chosen <- if(palette=='Automatic' && is.null(range)) old else {
    source <- if(palette=='Automatic') {
      if(metric %in% c('bias')) map_palettes[['Blue to red']] else
        if(metric %in% c('rmse','mae')) map_palettes[['Fire']] else map_palettes[['Viridis']]
    } else if(palette=='Custom') custom else map_palettes[[palette]]
    grDevices::colorRampPalette(source)(n)
  }
  if(reverse) chosen <- rev(chosen)
  ix <- if(is.null(range)) match(out$fill,old) else suppressWarnings(as.integer(out$fill))
  out$fill <- ifelse(is.na(ix),'#AAB4BD',chosen[ix])
  out$colors <- c(chosen,'#AAB4BD'); out
}


# Units and common aggregation rules for every comparison.
unit_for <- function(scale) switch(scale, day='mm/day', month='mm/month', year='mm/year')
label_for <- function(scale) switch(scale, day='Daily evaporation',
  month='Monthly evaporation total', year='Annual evaporation total')
period_start <- function(date, scale) {
  as.Date(format(date, if (scale == 'month') '%Y-%m-01' else '%Y-01-01'))
}
period_days <- function(date, scale) {
  if (scale == 'day') return(rep(1L, length(date)))
  next_date <- if (scale == 'month') {
    as.Date(format(date + 32, '%Y-%m-01'))
  } else as.Date(paste0(as.integer(format(date, '%Y')) + 1L, '-01-01'))
  # Adding 32 days to the first of a month always reaches the next month.
  as.integer(next_date - date)
}
aggregate_pairs <- function(d, scale, by_site=FALSE) {
  d <- copy(d)
  if (!nrow(d)) {
    d[, `:=`(paired_days=integer(), expected_days=integer(), coverage_pct=numeric())]
    return(d)
  }
  if (scale == 'day') {
    d[, paired_days := as.integer(is.finite(obs) & is.finite(sim))]
    d[, expected_days := 1L]
  } else {
    d[, period := period_start(date, scale)]
    groups <- c(if (by_site) 'site_id', 'period')
    d <- d[, {
      ok <- is.finite(obs) & is.finite(sim)
      .(obs=if(any(ok)) sum(obs[ok]) else NA_real_,
        sim=if(any(ok)) sum(sim[ok]) else NA_real_, paired_days=sum(ok))
    }, by=groups]
    setnames(d, 'period', 'date')
    d[, expected_days := period_days(date, scale)]
  }
  d[, coverage_pct := 100 * paired_days / expected_days]
  d
}

# Discrete, high-contrast map classes with explicit numeric legends.
map_classes <- function(x, metric) {
  valid <- x[is.finite(x)]
  if (metric == 'corr') {
    breaks <- c(-Inf, 0, .30, .50, .70, .85, Inf)
    colors <- c('#9E0142','#D73027','#FC8D59','#E6AB02','#1B9E77','#005A9C')
    labels <- c('−1.00 to <0','0 to <0.30','0.30 to <0.50',
                '0.50 to <0.70','0.70 to <0.85','0.85 to 1.00')
    cl <- cut(x, breaks, labels=FALSE, right=FALSE)
  } else if (metric == 'nse') {
    breaks <- c(-Inf, 0, .30, .50, .70, .85, Inf)
    colors <- c('#9E0142','#D73027','#FC8D59','#E6AB02','#1B9E77','#005A9C')
    labels <- c('< 0','0 to <0.30','0.30 to <0.50',
                '0.50 to <0.70','0.70 to <0.85','0.85 to 1.00')
    cl <- cut(x, breaks, labels=FALSE, right=FALSE)
  } else if (metric %in% c('rmse','mae','amount')) {
    # Quantile classes separate stations even when errors cluster tightly.
    q <- if(length(valid)) unique(as.numeric(quantile(valid, c(.2,.4,.6,.8), names=FALSE))) else numeric()
    if(length(valid)) q <- q[q > min(valid) & q <= max(valid)]
    breaks <- c(-Inf, q, Inf)
    all_colors <- if (metric == 'amount')
      c('#F4DE71','#7CC88A','#199E9A','#2865A8','#542788') else
      c('#2166AC','#00A6A6','#E3B505','#E66101','#A50026')
    n <- length(breaks)-1L
    colors <- if(n==1L) all_colors[3L] else all_colors[round(seq(1,5,length.out=n))]
    f <- function(z) format(signif(z,4), trim=TRUE, scientific=FALSE)
    labels <- if(!length(q)) 'All valid values' else c(
      paste0('< ',f(q[1])),
      if(length(q)>1L) paste0(f(head(q,-1L)), ' to < ',f(tail(q,-1L))),
      paste0('≥ ',f(tail(q,1L))))
    cl <- cut(x, breaks, labels=FALSE, right=FALSE)
  } else {
    # Signed differences: blue = negative, orange/red = positive.
    a <- abs(valid[valid != 0])
    q <- if(length(a)) as.numeric(quantile(a,c(1/3,2/3),names=FALSE)) else c(1,2)
    if(q[1] == q[2]) q <- c(q[1]/2,q[2]*1.5)
    f <- function(z) format(signif(z,4), trim=TRUE, scientific=FALSE)
    colors <- c('#084594','#3288BD','#80CDC1','#E3E5E8','#F6BD60','#E66101','#A50026')
    labels <- c(paste0('≤ −',f(q[2])),
      paste0('> −',f(q[2]),' to −',f(q[1])),paste0('> −',f(q[1]),' to < 0'),
      '0',paste0('> 0 to < ',f(q[1])),paste0(f(q[1]),' to < ',f(q[2])),paste0('≥ ',f(q[2])))
    cl <- rep(NA_integer_,length(x))
    cl[which(x <= -q[2])] <- 1L
    cl[which(x > -q[2] & x <= -q[1])] <- 2L
    cl[which(x > -q[1] & x < 0)] <- 3L
    cl[which(x == 0)] <- 4L
    cl[which(x > 0 & x < q[1])] <- 5L
    cl[which(x >= q[1] & x < q[2])] <- 6L
    cl[which(x >= q[2])] <- 7L
  }
  fill <- rep('#AAB4BD',length(x)); ok <- is.finite(x) & !is.na(cl)
  fill[ok] <- colors[cl[ok]]
  list(fill=fill, colors=c(colors,'#AAB4BD'), labels=c(labels,'No data'))
}

# Consistent readable charts; the legend never overlaps a chart title.
clean_chart <- function(p, ylab, xaxis=list(title='Date'), title=NULL) {
  xaxis <- modifyList(list(showgrid=TRUE,gridcolor='#E8EDF2',
    zeroline=FALSE,tickfont=list(size=12),automargin=TRUE),xaxis)
  p |> plotly::layout(title=if(is.null(title)) NULL else list(text=title,x=0.02,y=.99,font=list(size=17)),
    font=list(family='Arial',size=13,color=navy), paper_bgcolor='white',plot_bgcolor='white',
    xaxis=xaxis,yaxis=list(title=ylab,gridcolor='#E2E8EE',zeroline=TRUE,
      zerolinecolor='#9CAAB4',automargin=TRUE,tickfont=list(size=12)),
    legend=list(orientation='h',x=0,y=1.03,xanchor='left',yanchor='bottom',font=list(size=13)),
    margin=list(t=if(is.null(title)) 62 else 100,b=65,l=75,r=22),
    hovermode='x unified',hoverlabel=list(bgcolor='white',font=list(size=13))) |>
    config(displaylogo=FALSE,responsive=TRUE)
}


# ---- 2. User interface ------------------------------------------------
ui <- page_sidebar(
  title = 'Evaporation explorer',
  theme = bs_theme(version = 5, bg = 'white', fg = '#222222',
                   primary = '#444444', base_font = 'Arial'),
  fillable = FALSE,
  sidebar = sidebar(
    width = 300,
    h5('Data selection'),
    selectizeInput('site', 'FLUXNET station', choices = sites$site_id,
                   selected = sites$site_id[1]),
    dateRangeInput('dates', 'Date range', start = first_day, end = last_day,
                   min = first_day, max = last_day, format = 'yyyy-mm-dd'),
    radioButtons('scale', 'Temporal resolution',
                 choices = c('Daily' = 'day', 'Monthly' = 'month',
                             'Yearly' = 'year'), selected = 'month'),
    selectInput('coverage', 'Minimum monthly / annual coverage',
      choices=c('All available paired days'='0','At least 80%'='80',
        'At least 90%'='90','Complete periods only'='100'), selected='0'),
    hr(),
    tags$details(tags$summary('Map appearance'),
      selectInput('map_style','Basemap',c('Scientific | countries'='scientific',
        'Scientific | graticule'='grid','Scientific | dark'='dark',
        'OpenStreetMap (online)'='street'),selected='grid'),
      sliderInput('map_radius','Station marker radius (px)',3,16,8,step=1),
      radioButtons('map_extent','Initial map extent',c('World'='world','All stations'='stations'),inline=TRUE),
      selectInput('map_palette','Metric palette',c('Automatic',names(map_palettes),'Custom')),
      conditionalPanel("input.map_palette == 'Custom'",textInput('map_custom','Comma-separated hex colors','#2166AC,#F7F7F7,#B2182B')),
      checkboxInput('map_reverse','Reverse palette',FALSE)),
    tags$details(tags$summary('Chart appearance'),
      selectInput('chart_palette','Dataset palette',c(names(chart_palettes),'Custom')),
      conditionalPanel("input.chart_palette == 'Custom'",
        textInput('flux_color','FLUXNET hex color','#0072B2'),
        textInput('gleam_color','GLEAM hex color','#D55E00'),
        textInput('diff_color','Difference hex color','#7851A9'),
        textInput('skill_color','Model metric hex color','#168A85'))),
    hr(),
    downloadButton('csv', 'Download selected data'),
    hr(),
    p('FLUXNET: tower-based evaporation estimates. GLEAM: gridded evaporation estimates.', class = 'note'),
    p('Daily: mm/day; monthly: mm/month; annual: mm/year. Incomplete periods are partial totals.', class = 'note'),
    tags$small(tags$a('Source code: tidy_evap', href =
      'https://github.com/FaribaNA/tidy_evap', target = '_blank'))
  ),
  # Minimal styling; color is reserved for the scientific figures.
  tags$head(tags$style(HTML('
    .navbar, .bslib-sidebar-layout > .sidebar { background: white !important; color: #222 !important; }
    .navbar { border-bottom: 1px solid #ddd; }
    .navbar-brand { color: #222 !important; font-weight: normal; }
    .card { border: 1px solid #ddd; border-radius: 2px; box-shadow: none !important; background: white; }
    .card-header { background: white; border-bottom: 1px solid #ddd; font-weight: 600; }
    .project-heading { padding: 4px 0 12px; }
    .project-heading h2 { font-size: 1.65rem; font-weight: 600; margin-bottom: 5px; }
    .project-heading p { margin: 3px 0; }
    .metric-summary { padding: 8px 0; border-top: 1px solid #ddd; border-bottom: 1px solid #ddd; margin-bottom: 12px; }
    .metric-summary .shiny-text-output { font-size: 1.1rem; margin-top: 3px; }
    .note, .gallery-note { color: #555; font-size: .9rem; margin: 6px 0; }
    details { margin: 8px 0; padding: 4px 0; }
    summary { font-weight: normal; cursor: pointer; }
    .btn, .btn-default, .btn-primary { background: white !important; color: #222 !important; border: 1px solid #aaa !important; box-shadow: none; border-radius: 3px; }
    .btn:hover { background: #f3f3f3 !important; }
    .nav-tabs .nav-link { color: #444; font-weight: normal; }
    .nav-tabs .nav-link.active { color: #222; font-weight: 600; background: white; }
    .plain-table { overflow-x: auto; overflow-y: auto; max-height: 420px; width: 100%; }
    .plain-table table { width: 100%; margin-bottom: 0; font-size: .88rem; white-space: nowrap; }
    .plain-table th, .plain-table td { background: white !important; color: #222; border-bottom: 1px solid #e6e6e6; padding: 6px 9px; }
    .plain-table thead th { position: sticky; top: 0; z-index: 1; border-bottom: 1px solid #999; }
    .leaflet-control.legend { line-height: 21px; font-size: 13px; background: white; padding: 8px; border: 1px solid #ccc; max-width: 260px; overflow-wrap: anywhere; }
    .leaflet-control.legend i { border: 1px solid #444; }
    .leaflet-container { background: #DDEBF0; }
  '))),
  div(class = 'project-heading', h2('Global evaporation explorer'),
      p('Comparison of FLUXNET and GLEAM evaporation at monitoring stations'),
      p(tags$small('Fariba Naghizadeh Avilagh, Czech University of Life Sciences Prague'))),
  navset_card_tab(
    nav_panel('Evaporation explorer',
  div(class = 'metric-summary', layout_columns(
    div(tags$small('RMSE'), textOutput('rmse')),
    div(tags$small('Correlation (r)'), textOutput('corr')),
    div(tags$small('Bias'), textOutput('bias')),
    div(tags$small('Valid comparison periods'), textOutput('count')),
    col_widths = c(3, 3, 3, 3)
  )),
  layout_columns(
    card(full_screen = TRUE, card_header('Station map'),
         leafletOutput('map', height = '490px'),
         div(class = 'note', textOutput('location'))),
    card(full_screen = TRUE, card_header('Evaporation time series'),
         tags$details(tags$summary('Time-series value range'),
           checkboxInput('series_manual','Set y-axis limits',FALSE),
           conditionalPanel('input.series_manual',layout_columns(
             numericInput('series_min','Minimum',0),numericInput('series_max','Maximum',1),col_widths=c(6,6)))),
         plotlyOutput('series', height = '490px'),
         div(class = 'note', 'Hover to inspect values. Drag to zoom; double-click to reset.')),
    col_widths = c(4, 8)
  ),
  layout_columns(
    card(full_screen = TRUE, card_header('Agreement at selected resolution'),
         plotlyOutput('scatter', height = '350px'),
         div(class = 'note', 'Dashed line = perfect agreement.')),
    card(full_screen = TRUE, card_header('Selected data'),
         div(class = 'plain-table', tableOutput('table')),
         numericInput('data_page', 'Table page (20 rows per page)', 1, min = 1, step = 1, width = '180px'),
         div(class = 'note', textOutput('table_page_note')),
         div(class = 'note', 'Coverage is the percentage of all calendar days with paired data. Excluded totals are blank.')),
    col_widths = c(5, 7)
  ),
  div(class = 'note', 'Bias = GLEAM minus FLUXNET. All comparison statistics follow the selected resolution and coverage filter. Partial totals are not extrapolated.')
    ),
    nav_panel('Spatial metrics',
      layout_columns(
        selectInput('metric','Map metric',choices=list(
          'Model evaluation'=c('RMSE'='rmse','MAE'='mae',
            'Pearson correlation'='corr','Bias (GLEAM - FLUXNET)'='bias',
            'Nash-Sutcliffe efficiency'='nse'),
          'Evaporation amounts'=c('Mean daily evaporation'='mean_daily',
            'Mean monthly evaporation total'='mean_monthly',
            'Mean annual evaporation total'='mean_annual',
            'Total evaporation over selected dates'='total_evap'),
          'Extreme evaporation'=c('Extreme-flagged days'='extreme_days',
            'ExEvE days'='event_days','Observed ExEvE onsets'='event_onsets',
            'ExEvE frequency (%)'='event_frequency')),selected='rmse'),
        conditionalPanel("['mean_daily','mean_monthly','mean_annual','total_evap','extreme_days','event_days','event_onsets','event_frequency'].includes(input.metric)",
          radioButtons('metric_dataset','Dataset / comparison',
            c('FLUXNET'='obs','GLEAM'='sim','GLEAM - FLUXNET'='diff'),
            selected='diff',inline=TRUE)),col_widths=c(5,7)),
      tags$details(tags$summary('Map value range'),
        checkboxInput('map_manual','Use a fixed numeric color range',FALSE),
        conditionalPanel('input.map_manual',layout_columns(
          numericInput('map_min','Minimum',0), numericInput('map_max','Maximum',1),col_widths=c(6,6))),
        div(class='note','Values outside the limits use the end colors; actual values remain in tooltips and CSV. Fixed limits apply to this map only.')),
      div(class='note',textOutput('metric_explanation')),
      card(card_header('Global station metrics'), leafletOutput('perf_map', height = '490px'), full_screen = TRUE),
      card(card_header('Station comparison'),
        div(class = 'note', textOutput('metric_table_note')),
        div(class = 'plain-table', tableOutput('perf_table')),
        downloadButton('metric_csv', 'Download station metrics (CSV)'), full_screen = TRUE)
    ),
    nav_panel('Extreme evaporation',
      div(class='note','Original evap_event classifications; comparisons use only matched valid days. Click a station to update the daily event plot.'),
      layout_columns(card(card_header('Spatial difference in ExEvE days'),leafletOutput('ext_map',height='400px'),full_screen=TRUE),
                     card(card_header('Extreme-day agreement at selected station'),plotlyOutput('ext_agreement',height='400px'),full_screen=TRUE),col_widths=c(7,5)),
      card(card_header('Daily extreme evaporation | one year'),
           uiOutput('ext_year_ui'),
           div(class='note','Select one year. These daily panels use the full selected calendar year, independently of the sidebar date range and temporal resolution. The map and agreement chart still use the sidebar date range.'),
           layout_columns(
             card(card_header('GLEAM'),plotlyOutput('ext_gleam',height='440px')),
             card(card_header('FLUXNET'),plotlyOutput('ext_fluxnet',height='440px')),
             col_widths=c(6,6)),
           div(class='note','Dark line = daily evaporation; circles = original ExEvE membership; squares = original extreme flag. Both panels share the same evaporation scale. Short bars below the curves mark event duration. Missing values appear as gaps.'),
           full_screen=TRUE)
    ),
    nav_panel('Annual & seasonal analysis',
      radioButtons('annual_scope','Annual analysis scope',c('Selected station'='station','All stations'='network'),inline=TRUE),
      div(class='note','Annual counts use the original extreme flag on common valid days, within the sidebar dates. All stations sums the counts across stations (station-days); zero counts are retained when data exist. Different station coverage and partial years can affect comparisons; the regular evaporation coverage filter does not apply here.'),
      card(card_header('Annual number of extreme-flagged days'),
           plotlyOutput('annual_days',height='420px'),full_screen=TRUE),
      layout_columns(card(card_header('Seasonal cycle | mean monthly total'),plotlyOutput('season',height='350px'),
                          div(class='note','Average of calendar-month totals across years; uses the coverage filter when active.'),full_screen=TRUE),
                     card(card_header('Annual coverage'),div(class = 'plain-table', tableOutput('annual_support')),full_screen=TRUE),col_widths=c(6,6))
    ),
    nav_panel('Plot gallery',
      radioButtons('gallery_mode','Analysis workspace',c('Explore evaporation & extremes'='explore',
        'Model comparison'='compare','Regional time series'='regional'),inline=TRUE),
      conditionalPanel("input.gallery_mode != 'regional'",
        layout_columns(
          card(card_header('Plot controls'),
            uiOutput('gallery_metric_ui'),
            conditionalPanel("input.gallery_mode == 'explore'",
              selectInput('gallery_dataset','Dataset / comparison',choices=c(
                'FLUXNET and GLEAM'='both','FLUXNET only'='obs','GLEAM only'='sim',
                'GLEAM - FLUXNET'='diff'),selected='both')),
            selectInput('gallery_type','Plot type',choices=c(
              'Raincloud (ggrain style)'='rain','Boxplot'='box',
              'Density plot'='density','Violin plot'='violin',
              'Histogram'='hist','Cumulative distribution (ECDF)'='ecdf'),selected='rain'),
            checkboxInput('gallery_interactive','Interactive zoom and hover',FALSE),
            conditionalPanel("input.gallery_type == 'hist'",
              sliderInput('gallery_bins','Histogram bins',min=10,max=60,value=25,step=5)),
            tags$details(tags$summary('Plot value range'),
              checkboxInput('gallery_manual','Set displayed value limits',FALSE),
              conditionalPanel('input.gallery_manual',numericInput('gallery_min','Minimum',0),
                numericInput('gallery_max','Maximum',1))),
            downloadButton('gallery_png','Download plot (PNG)'),
            div(class='note',textOutput('gallery_explanation')),
            div(class='note',textOutput('gallery_n'))),
          card(card_header('Metric distributions'),
            conditionalPanel('!input.gallery_interactive',plotOutput('gallery_plot',height='550px')),
            conditionalPanel('input.gallery_interactive',plotlyOutput('gallery_plotly',height='550px')),
            full_screen=TRUE),col_widths=c(3,9))),
      conditionalPanel("input.gallery_mode == 'regional'",
        layout_columns(
          card(card_header('Regional time-series controls'),
            selectInput('regional_metric','Metric',choices=list(
              'Evaporation'=c('Annual evaporation total'='annual','Monthly evaporation total'='monthly',
                'Annual mean daily evaporation'='daily_mean'),
              'Extremes | annual'=c('Extreme-flagged days'='extreme_days','ExEvE days'='event_days',
                'Observed ExEvE onsets'='event_onsets','ExEvE frequency (%)'='event_frequency'),
              'Model skill | annual, from daily pairs'=c('RMSE'='rmse','MAE'='mae',
                'Pearson correlation'='corr','Bias'='bias','Nash-Sutcliffe efficiency'='nse')),
              selected='event_onsets'),
            conditionalPanel("!['rmse','mae','corr','bias','nse'].includes(input.regional_metric)",
              selectInput('regional_dataset','Dataset',c('Both datasets'='both','FLUXNET'='obs',
                'GLEAM'='sim','GLEAM - FLUXNET'='diff'))),
            selectInput('regional_type','Time-series style',c('Median + spatial percentile bands'='ribbon',
              'Boxplots by period'='box','Violin plots by period'='violin',
              'Density ridgelines'='ridge','Raincloud by period'='rain')),
            selectizeInput('regional_sites','Stations (empty = all)',choices=sites$site_id,multiple=TRUE,
              options=list(placeholder='All stations')),
            checkboxInput('regional_fixed','Same stations in every selected period',FALSE),
            checkboxInput('regional_interactive','Interactive zoom and hover',FALSE),
            tags$details(tags$summary('Plot value range'),
              checkboxInput('regional_manual','Set displayed value limits',FALSE),
              conditionalPanel('input.regional_manual',numericInput('regional_min','Minimum',0),
                numericInput('regional_max','Maximum',1))),
            downloadButton('regional_png','Download figure (PNG)'),
            downloadButton('regional_csv','Download station-period data'),
            div(class='note',textOutput('regional_note'))),
          card(card_header('Network distributions through time'),
            conditionalPanel('!input.regional_interactive',plotOutput('regional_plot',height='680px')),
            conditionalPanel('input.regional_interactive',plotlyOutput('regional_plotly',height='680px')),
            div(class='gallery-note','Each observation is one station-period value. Bands show spatial spread, not confidence intervals. The sidebar dates and coverage filter apply.'),
            full_screen=TRUE),col_widths=c(3,9)),
        card(card_header('Station support by period'),div(class = 'plain-table', tableOutput('regional_support')),full_screen=TRUE))
    )
  )
)

# ---- 3. Server: connect map, filters, graphs and metrics ----------------
server <- function(input, output, session) {
  chart_colors <- reactive({
    key <- req(input$chart_palette)
    z <- if(key=='Custom') c(input$flux_color,input$gleam_color,input$diff_color,input$skill_color) else c(chart_palettes[[key]],'#7851A9','#168A85')
    validate(need(length(z)==4 && all(grepl('^#[0-9A-Fa-f]{6}$',z)), 'Enter valid six-digit hex colors.'))
    setNames(z,c('FLUXNET','GLEAM','GLEAM - FLUXNET','GLEAM vs FLUXNET'))
  })
  obs_color <- reactive(unname(chart_colors()[1]))
  sim_color <- reactive(unname(chart_colors()[2]))
  map_base <- function(d) {
    style <- req(input$map_style)
    m <- leaflet(d,options=leafletOptions(minZoom=0,worldCopyJump=FALSE,zoomSnap=.25))
    fit <- function(m) {
      if(req(input$map_extent)=='stations') {
        return(m |> fitBounds(min(sites$lon,na.rm=TRUE),min(sites$lat,na.rm=TRUE),
          max(sites$lon,na.rm=TRUE),max(sites$lat,na.rm=TRUE)))
      }
      m |> fitBounds(-179,-65,179,80)
    }
    if(style=='street') return(fit(m |> addTiles()))
    dark <- style=='dark'
    m <- m |> addRectangles(lng1=-180,lat1=-85,lng2=180,lat2=85,
      fillColor=if(dark) '#182B38' else '#DDEBF0',fillOpacity=1,stroke=FALSE,
      options=pathOptions(interactive=FALSE)) |>
      addPolygons(data=world,fillColor=if(dark) '#536875' else '#F7F6EE',
        fillOpacity=1,color=if(dark) '#8DA1AC' else '#9DAEA9',weight=.65,
        opacity=.9,options=pathOptions(interactive=FALSE),smoothFactor=1)
    if(style=='grid') {
      for(lon in seq(-150,150,30)) m <- m |> addPolylines(lng=c(lon,lon),lat=c(-80,80),
        weight=.65,color='#7C9BA8',opacity=.65,dashArray='3,5',options=pathOptions(interactive=FALSE))
      for(lat in seq(-60,60,30)) m <- m |> addPolylines(lng=seq(-180,180,by=5),lat=rep(lat,73),
        weight=.65,color='#7C9BA8',opacity=.65,dashArray='3,5',options=pathOptions(interactive=FALSE))
    }
    fit(m) |> addScaleBar(position='bottomleft') |>
      addControl('Country boundaries: R maps · Web Mercator',position='bottomleft')
  }
  metric_colors <- function(x, key, manual=FALSE) {
    lim <- NULL
    if(manual && isTRUE(input$map_manual)) {
      lim <- c(input$map_min,input$map_max)
      validate(need(length(lim)==2 && all(is.finite(lim)) && lim[1]<lim[2], 'Map minimum must be smaller than maximum.'))
    }
    palette <- req(input$map_palette); custom <- NULL
    if(palette=='Custom') {
      custom <- trimws(strsplit(req(input$map_custom),',',fixed=TRUE)[[1]])
      validate(need(length(custom)>=2 && all(grepl('^#[0-9A-Fa-f]{6}$',custom)), 'Provide at least two comma-separated hex colors.'))
    }
    custom_map_classes(x,key,palette,lim,isTRUE(input$map_reverse),custom)
  }
  value_range <- function(prefix) {
    if(!isTRUE(input[[paste0(prefix,'_manual')]])) return(NULL)
    z <- c(input[[paste0(prefix,'_min')]],input[[paste0(prefix,'_max')]])
    validate(need(length(z)==2 && all(is.finite(z)) && z[1]<z[2], 'Minimum must be smaller than maximum.'))
    z
  }
  output$gallery_metric_ui <- renderUI({
    mode <- req(input$gallery_mode)
    choices <- if(mode=='compare') c('RMSE'='rmse','MAE'='mae','Pearson correlation'='corr',
      'Bias (GLEAM - FLUXNET)'='bias','Nash-Sutcliffe efficiency'='nse') else list(
        'Selected station | over time'=c('Evaporation at sidebar resolution'='station_evap',
          'Annual extreme-flagged days'='station_extreme_days','Annual ExEvE days'='station_event_days',
          'Annual observed ExEvE onsets'='station_event_onsets','Annual ExEvE frequency'='station_event_frequency'),
        'Across stations | evaporation'=c('Mean daily evaporation'='mean_daily',
          'Mean monthly evaporation total'='mean_monthly','Mean annual evaporation total'='mean_annual',
          'Total evaporation'='total_evap'),
        'Across stations | extremes'=c('Extreme-flagged days'='extreme_days','ExEvE days'='event_days',
          'Observed ExEvE onsets'='event_onsets','ExEvE frequency'='event_frequency'))
    keys <- unlist(choices,use.names=FALSE); old <- isolate(input$gallery_metric)
    selectInput('gallery_metric','Metric',choices=choices,selected=if(length(old)==1 && old %in% keys) old else keys[1])
  })
  # Draw all station locations once; preserve map zoom when selection changes.
  output$map <- renderLeaflet({
    d <- copy(sites)
    selected <- isolate(input$site)
    d[, chosen := site_id %in% selected]
    d[, fill := ifelse(chosen,sim_color(),obs_color())]
    d[, r := req(input$map_radius) + ifelse(chosen,3,0)]
    map_base(d) |> addCircleMarkers(lng=~lon,lat=~lat,layerId=~site_id,
      label=~site_id,radius=~r,color='#172C38',weight=1.5,fillColor=~fill,fillOpacity=.95)
  })
  observeEvent(input$map_marker_click, {
    id <- sub('^selected-', '', input$map_marker_click$id)
    if (length(id) == 1L && id %in% sites$site_id) {
      updateSelectizeInput(session, 'site', selected = id)
    }
  })
  station <- reactive({
    req(input$site)
    sites[site_id == input$site]
  })
  observeEvent(input$site, {
    d <- copy(sites); d[,chosen:=site_id==input$site]
    d[,fill:=ifelse(chosen,sim_color(),obs_color())]
    d[,r:=req(input$map_radius)+ifelse(chosen,3,0)]
    leafletProxy('map',session=session) |> clearMarkers() |>
      addCircleMarkers(data=d,lng=~lon,lat=~lat,layerId=~site_id,label=~site_id,
        radius=~r,color='#172C38',weight=1.5,fillColor=~fill,fillOpacity=.95)
  },ignoreInit=TRUE)
  output$location <- renderText({
    s <- station()
    sprintf('%s | Latitude %.3f, Longitude %.3f', s$site_id, s$lat, s$lon)
  })

  # Only valid pairs are used for comparison; preserve missing days in plots.
  pairs <- reactive({
    req(input$site, input$dates)
    validate(need(length(input$dates) == 2 && all(!is.na(input$dates)) &&
                    input$dates[1] <= input$dates[2], 'Select a valid date range.'))
    evap[site_id == input$site & date >= input$dates[1] &
           date <= input$dates[2] & is.finite(obs) & is.finite(sim)]
  })
  coverage_limit <- reactive({
    if (input$scale == 'day') return(0)
    as.numeric(req(input$coverage))
  })
  shown <- reactive({
    d <- pairs()
    req(input$scale)
    cal <- data.table(date = seq(as.Date(input$dates[1]),
                                as.Date(input$dates[2]), by = 'day'))
    d <- merge(cal, d[, .(date, obs, sim)], by = 'date', all.x = TRUE)
    d <- aggregate_pairs(d, input$scale)
    d[coverage_pct < coverage_limit(), c('obs','sim') := .(NA_real_,NA_real_)]
    d[order(date)]
  })
  valid_shown <- reactive(shown()[is.finite(obs) & is.finite(sim)])
  output$count <- renderText(format(nrow(valid_shown()), big.mark = ','))
  output$rmse <- renderText({
    d <- valid_shown(); if (!nrow(d)) return('—')
    sprintf('%.2f %s', sqrt(mean((d$sim - d$obs)^2)), unit_for(input$scale))
  })
  output$bias <- renderText({
    d <- valid_shown(); if (!nrow(d)) return('—')
    sprintf('%+.2f %s', mean(d$sim - d$obs), unit_for(input$scale))
  })
  output$corr <- renderText({
    d <- valid_shown()
    if (nrow(d) < 2 || sd(d$sim) == 0 || sd(d$obs) == 0) return('—')
    sprintf('%.2f', cor(d$sim, d$obs))
  })

  output$series <- renderPlotly({
    d <- copy(shown()); scale <- input$scale; units <- unit_for(scale)
    validate(need(nrow(valid_shown()) > 0, 'No paired observations meet the coverage filter.'))
    mode <- if (scale == 'day' && nrow(d) > 1) 'lines' else 'lines+markers'
    date_fmt <- switch(scale,day='%d %b %Y',month='%b %Y',year='%Y')
    d[, hover_info := paste0(format(date,date_fmt), '<br>Paired days: ',paired_days,
       '/',expected_days,' (',round(coverage_pct,1),'%)')]
    hover <- paste0('%{y:.2f} ',units,'<br>%{text}<extra>%{fullData.name}</extra>')
    p <- plot_ly(d, x = ~date) |>
      add_trace(y = ~obs, type = 'scatter', mode = mode, name = 'FLUXNET',
                line = list(color = obs_color(), width = 2.8),
                marker = list(size = 7,color=obs_color(),symbol='circle'),
                connectgaps = FALSE, text = ~hover_info, hovertemplate = hover) |>
      add_trace(y = ~sim, type = 'scatter', mode = mode, name = 'GLEAM',
                line = list(color = sim_color(), width = 2.8, dash='dash'),
                marker = list(size = 7,color=sim_color(),symbol='diamond'),
                connectgaps = FALSE, text = ~hover_info, hovertemplate = hover)
    p <- clean_chart(p, paste0('Evaporation (',units,')'),
      xaxis=list(title='',type='date',tickformat=if(scale=='year') '%Y' else if(scale=='day' && nrow(d)<=120) '%d %b' else '%b %Y',
                 nticks=7,hoverformat=date_fmt,rangeslider=list(visible=FALSE)),
      title=paste(input$site,'·',label_for(scale)))
    lim <- value_range('series')
    if(!is.null(lim)) p <- p |> plotly::layout(yaxis=list(range=lim))
    p
  })

  output$scatter <- renderPlotly({
    d <- valid_shown(); units <- unit_for(input$scale)
    validate(need(nrow(d) > 0, 'No paired observations meet the coverage filter.'))
    p <- ggplot(d, aes(obs, sim)) +
      geom_abline(slope = 1, intercept = 0, linetype = 'dashed', colour = muted) +
      geom_point(colour = obs_color(), alpha = 0.3, size = 1.4) +
      coord_equal() +
      labs(x = paste0('FLUXNET (',units,')'), y = paste0('GLEAM (',units,')')) +
      theme_minimal(base_size = 13)
    ggplotly(p) |> config(displaylogo = FALSE)
  })
  export_data <- reactive({
    d <- copy(shown())
    d[, site_id := input$site]
    d[, bias := sim - obs]
    suffix <- switch(input$scale, day='mm_day',month='mm_month',year='mm_year')
    setcolorder(d, c('site_id','date','obs','sim','bias','paired_days','expected_days','coverage_pct'))
    setnames(d, c('obs','sim','bias'), paste0(c('FLUXNET_','GLEAM_','bias_'),suffix))
    d
  })
  # Plain Shiny table, with a small page control for long daily records.
  observeEvent(export_data(), {
    pages <- max(1L, ceiling(nrow(export_data()) / 20))
    updateNumericInput(session, 'data_page', value = 1, max = pages)
  })
  selected_page <- reactive({
    pages <- max(1L, ceiling(nrow(export_data()) / 20))
    p <- input$data_page
    if (is.null(p) || !is.finite(p)) p <- 1
    as.integer(max(1, min(pages, floor(p))))
  })
  output$table <- renderTable({
    d <- export_data()
    first <- (selected_page() - 1L) * 20L + 1L
    if (nrow(d)) d <- d[seq.int(first, min(first + 19L, nrow(d)))]
    as.data.frame(d)
  }, rownames = FALSE, digits = 2, spacing = 's', na = '')
  output$table_page_note <- renderText({
    n <- nrow(export_data())
    paste('Page', selected_page(), 'of', max(1L, ceiling(n / 20)),
          '-', n, 'rows in total. The CSV contains all rows.')
  })

  output$csv <- downloadHandler(
    filename = function() paste0(input$site, '_', input$scale, '_evaporation.csv'),
    content = function(file) fwrite(export_data(), file)
  )
  # Network-wide evaluation uses the selected date range, not selected station.
  network <- reactive({
    req(input$dates)
    evap[date >= input$dates[1] & date <= input$dates[2] &
         is.finite(obs) & is.finite(sim)]
  })
  safe_cor <- function(x, y) {
    if (length(x) < 2 || sd(x) == 0 || sd(y) == 0) return(NA_real_)
    cor(x, y)
  }
  skill_keys <- c('rmse','mae','corr','bias','nse')
  performance <- reactive({
    d <- aggregate_pairs(network(), req(input$scale), by_site=TRUE)
    d <- d[coverage_pct >= coverage_limit() & is.finite(obs) & is.finite(sim)]
    if(!nrow(d)) {
      return(sites[, .(site_id,lat,lon,rmse=NA_real_,mae=NA_real_,
                       corr=NA_real_,bias=NA_real_,nse=NA_real_,n=0L,paired=0L)])
    }
    m <- d[, .(rmse=sqrt(mean((sim-obs)^2)), mae=mean(abs(sim-obs)),
               corr=safe_cor(obs,sim),bias=mean(sim-obs),
               nse=if(.N>1L && sum((obs-mean(obs))^2)>0)
                 1-sum((sim-obs)^2)/sum((obs-mean(obs))^2) else NA_real_,
               n=.N,paired=sum(paired_days)),by=site_id]
    merge(sites,m,by='site_id',all.x=TRUE)
  })
  get_metric_spec <- function(key) {
    u <- unit_for(req(input$scale))
    switch(key,
      rmse=list(name='RMSE',unit=u,detail='Root mean square error. Lower is better.'),
      mae=list(name='MAE',unit=u,detail='Mean absolute error. Lower is better.'),
      corr=list(name='Pearson correlation',unit='r',detail='Temporal linear agreement; closer to 1 is better.'),
      bias=list(name='Bias',unit=u,detail='Mean GLEAM minus FLUXNET. Zero indicates no average bias.'),
      nse=list(name='Nash-Sutcliffe efficiency',unit='',detail='1 is perfect; 0 equals the observed-mean benchmark; negative is worse.'),
      mean_daily=list(name='Mean daily evaporation',unit='mm/day',detail='Mean of daily values on common valid dates.'),
      mean_monthly=list(name='Mean monthly evaporation total',unit='mm/month',detail='Mean of calendar-month sums meeting the sidebar monthly/annual coverage threshold.'),
      mean_annual=list(name='Mean annual evaporation total',unit='mm/year',detail='Mean of calendar-year sums meeting the sidebar monthly/annual coverage threshold.'),
      total_evap=list(name='Total evaporation',unit='mm',detail='Sum over common valid days within the selected dates; incomplete records yield partial totals.'),
      extreme_days=list(name='Extreme-flagged days',unit='days',detail='Count of original extreme == TRUE flags on common classified days, not distinct episodes.'),
      event_days=list(name='ExEvE days',unit='days',detail='Count of days belonging to an original ExEvE (evap_event == TRUE) on common classified days.'),
      event_onsets=list(name='Observed ExEvE onsets',unit='events',detail='Count of observed FALSE-to-TRUE transitions in original event membership. Both datasets must have classified, valid observations on consecutive dates. Starts after missing days are not inferred.'),
      event_frequency=list(name='ExEvE frequency',unit='%',detail='Percentage of common classified days belonging to an ExEvE. Helps compare sites with different record lengths. Differences are percentage points.'))
  }
  metric_spec <- reactive(get_metric_spec(req(input$metric)))
  # The day before the date filter is retained to identify real event onsets.
  onset_data <- reactive({
    d <- merge(evap[is.finite(obs)&is.finite(sim)],flags,by=c('site_id','date'))
    d <- d[!is.na(obs_event)&!is.na(sim_event)]
    setorder(d,site_id,date)
    d[, `:=`(previous_date=shift(date),previous_obs=shift(obs_event),
             previous_sim=shift(sim_event)),by=site_id]
    d <- d[!is.na(previous_date) & as.integer(date-previous_date)==1L]
    d[, `:=`(obs_start=obs_event & !previous_obs,sim_start=sim_event & !previous_sim)]
    d
  })
  compute_spatial_metric <- function(key, dataset='obs') {
    if(key %in% skill_keys) {
      d <- copy(performance())
      d[,metric_value:=get(key)]
      return(d)
    }
    if(key %in% c('mean_daily','mean_monthly','mean_annual','total_evap')) {
      sc <- switch(key,mean_monthly='month',mean_annual='year','day')
      d <- aggregate_pairs(network(),sc,by_site=TRUE)
      threshold <- if(sc=='day') 0 else as.numeric(req(input$coverage))
      d <- d[coverage_pct>=threshold & is.finite(obs)&is.finite(sim)]
      m <- if(!nrow(d)) data.table(site_id=character(),obs_value=numeric(),
        sim_value=numeric(),n=integer(),paired=integer()) else d[, .(obs_value=if(key=='total_evap') sum(obs) else mean(obs),
                 sim_value=if(key=='total_evap') sum(sim) else mean(sim),
                 n=.N,paired=sum(paired_days)),by=site_id]
    } else {
      if(key=='event_onsets') {
        d <- onset_data()[date>=input$dates[1]&date<=input$dates[2]]
        d <- d[, .(site_id,obs_flag=obs_start,sim_flag=sim_start)]
      } else {
        d <- merge(network(),flags,by=c('site_id','date'))
        cols <- if(key=='extreme_days') c('obs_extreme','sim_extreme') else c('obs_event','sim_event')
        d <- d[, .(site_id,obs_flag=get(cols[1]),sim_flag=get(cols[2]))]
        d <- d[!is.na(obs_flag)&!is.na(sim_flag)]
      }
      m <- if(!nrow(d)) data.table(site_id=character(),obs_value=numeric(),
        sim_value=numeric(),n=integer(),paired=integer()) else d[, .(obs_value=if(key=='event_frequency') 100*mean(obs_flag) else sum(obs_flag),
                 sim_value=if(key=='event_frequency') 100*mean(sim_flag) else sum(sim_flag),
                 n=.N,paired=.N),by=site_id]
    }
    d <- merge(sites,m,by='site_id',all.x=TRUE)
    d[,diff_value:=sim_value-obs_value]
    d[,metric_value:=get(paste0(dataset,'_value'))]
    d
  }
  spatial_metric <- reactive({
    key <- req(input$metric)
    compute_spatial_metric(key, if(key %in% skill_keys) 'obs' else req(input$metric_dataset))
  })
  metric_label <- reactive({
    spec <- metric_spec(); key <- req(input$metric)
    dataset <- if(key %in% skill_keys) '' else
      switch(req(input$metric_dataset),obs='FLUXNET',sim='GLEAM',diff='GLEAM - FLUXNET')
    unit <- if(key=='event_frequency' && identical(dataset,'GLEAM - FLUXNET')) 'pp' else spec$unit
    paste0(spec$name,if(nzchar(dataset)) paste0(' | ',dataset) else '',
           if(nzchar(unit)) paste0(' (',unit,')') else '')
  })
  output$metric_explanation <- renderText({
    key <- req(input$metric); spec <- metric_spec()
    suffix <- if(key %in% skill_keys) ' Uses the sidebar temporal resolution and coverage.' else
      ' Uses the sidebar date range; metric-specific resolution is independent of the sidebar resolution.'
    paste0(spec$detail,suffix,' All maps use paired data. Automatic classes depend on the metric; custom limits clip colors only. Exact values and sample support are shown in the table.')
  })
  output$perf_map <- renderLeaflet({
    d <- copy(spatial_metric()); key <- req(input$metric)
    metric_name <- metric_label()
    d[,tooltip:=ifelse(is.finite(metric_value),paste0(site_id,' | ',metric_name,': ',
      round(metric_value,3),' | Support: ',n),paste0(site_id,' | No valid metric'))]
    palette_key <- if(key %in% skill_keys) key else if(input$metric_dataset=='diff') 'bias' else 'amount'
    classes <- metric_colors(d$metric_value,palette_key,manual=TRUE)
    d[,fill:=classes$fill]
    map_base(d) |>
      addCircleMarkers(lng=~lon,lat=~lat,layerId=~site_id,label=~tooltip,
                       radius=req(input$map_radius),color='#243746',weight=1.5,
                       fillColor=~fill,fillOpacity=1) |>
      addLegend(position='bottomright',colors=classes$colors,labels=classes$labels,
                title=metric_name,opacity=1)
  })
  observeEvent(input$perf_map_marker_click, {
    id <- input$perf_map_marker_click$id
    if(length(id)==1 && id %in% sites$site_id)
      updateSelectizeInput(session,'site',selected=id)
  })
  metric_table <- reactive({
    d <- spatial_metric(); key <- req(input$metric)
    if(key %in% skill_keys) {
      u <- unit_for(input$scale)
      d <- d[,.(site_id,metric_value,rmse,mae,corr,bias,nse,n,paired)]
      setnames(d,c('Station',paste0('Mapped: ',metric_label()),paste0('RMSE (',u,')'),
        paste0('MAE (',u,')'),'Correlation',paste0('Bias (',u,')'),'NSE','Periods','Paired days'))
    } else {
      unit <- metric_spec()$unit
      diff_unit <- if(key=='event_frequency') 'pp' else unit
      d <- d[,.(site_id,metric_value,obs_value,sim_value,diff_value,n,paired)]
      setnames(d,c('Station',paste0('Mapped: ',metric_label()),
        paste0('FLUXNET (',unit,')'),paste0('GLEAM (',unit,')'),
        paste0('Difference (',diff_unit,')'),
        if(key=='event_onsets') 'Eligible transitions' else 'Periods / days',
        if(key=='event_onsets') 'Paired transition days' else 'Paired days'))
    }
    d
  })
  output$metric_table_note <- renderText({
    paste('Stations ordered by', metric_label(), '(highest to lowest).')
  })
  output$perf_table <- renderTable({
    d <- metric_table()
    # The mapped value duplicates an existing column. Keep one copy.
    d <- d[order(-d[[2]], na.last = TRUE)]
    as.data.frame(d[, -2L, with = FALSE])
  }, rownames = FALSE, digits = 3, spacing = 's', na = '')
  output$metric_csv <- downloadHandler(
    filename=function() paste0('station_metrics_',input$metric,'_',input$scale,'.csv'),
    content=function(file) fwrite(metric_table(),file))

  # Compare original extreme flags only on common valid observation days.
  extreme_pairs <- reactive({
    d <- merge(network(), flags, by=c('site_id','date'))
    d[!is.na(obs_event) & !is.na(sim_event)]
  })
  selected_extreme <- reactive({
    req(input$site)
    extreme_pairs()[site_id == input$site]
  })
  # One calendar year at a time; the daily panels do not use sidebar dates.
  station_extreme_years <- reactive({
    req(input$site)
    d <- flags[site_id == input$site &
      (!is.na(obs_extreme) | !is.na(sim_extreme) |
       !is.na(obs_event) | !is.na(sim_event))]
    sort(unique(as.integer(format(d$date,'%Y'))))
  })
  output$ext_year_ui <- renderUI({
    yrs <- station_extreme_years()
    if (!length(yrs)) return(tags$p('No classified years for this station.'))
    old <- isolate(input$ext_year)
    chosen <- if(length(old)==1L && old %in% as.character(yrs)) old else tail(yrs,1)
    selectInput('ext_year','Select a year',choices=yrs,selected=chosen,width='220px')
  })
  year_extreme <- reactive({
    yrs <- station_extreme_years()
    validate(need(length(yrs)>0,'No classified years for this station.'))
    yr <- as.integer(req(input$ext_year))
    req(yr %in% yrs)
    start <- as.Date(paste0(yr,'-01-01'))
    end <- as.Date(paste0(yr,'-12-31'))
    id <- req(input$site)
    d <- merge(evap[site_id==id & date>=start & date<=end,
                    .(date,obs,sim)],
               flags[site_id==id & date>=start & date<=end,
                     .(date,obs_extreme,sim_extreme,obs_event,sim_event)],
               by='date',all=TRUE)
    d <- merge(data.table(date=seq(start,end,by='day')),d,by='date',all.x=TRUE)
    d[order(date)]
  })
  daily_extreme_plot <- function(d, prefix, dataset, accent) {
    values <- d[[if(prefix=='obs') 'obs' else 'sim']]
    v <- data.table(date=d$date, value=values,
      event=d[[paste0(prefix,'_event')]],
      extreme=d[[paste0(prefix,'_extreme')]])
    validate(need(any(is.finite(v$value)),paste('No daily data for',dataset,'in this year.')))
    # Separate marker layers preserve the repository's original flag definitions.
    ev <- v[event %in% TRUE & is.finite(value)]
    ex <- v[extreme %in% TRUE & is.finite(value)]
    y <- c(d$obs,d$sim); y <- y[is.finite(y)]
    limits <- range(c(0,y)); pad <- max(diff(limits)*.06,.1)
    # A thin band below the curves marks consecutive classified event days.
    band_y <- limits[1]-pad*.55
    ev[, `:=`(end=date+1,band=band_y)]
    p <- plot_ly() |>
      add_lines(data=v,x=~date,y=~value,name='Daily evaporation',
        line=list(color='#263746',width=1.6),connectgaps=FALSE,
        hovertemplate='%{x|%d %b %Y}<br>%{y:.2f} mm/day<extra>Daily evaporation</extra>')
    if(nrow(ev)) {
      p <- p |>
        add_segments(data=ev,x=~date,xend=~end,y=~band,yend=~band,
          line=list(color=accent,width=5),name='Event duration',showlegend=FALSE,
          hoverinfo='skip',inherit=FALSE) |>
        add_markers(data=ev,x=~date,y=~value,name='ExEvE day',
          marker=list(color=accent,size=7,opacity=.8),inherit=FALSE,
          hovertemplate='%{x|%d %b %Y}<br>%{y:.2f} mm/day<extra>ExEvE day</extra>')
    }
    if(nrow(ex)) p <- p |>
      add_markers(data=ex,x=~date,y=~value,name='Extreme flag',
        marker=list(color=accent,size=12,symbol='square-open',line=list(width=2)),
        inherit=FALSE,hovertemplate='%{x|%d %b %Y}<br>%{y:.2f} mm/day<extra>Extreme flag</extra>')
    clean_chart(p,'Evaporation (mm/day)',
      xaxis=list(title='',type='date',range=as.character(range(d$date)),
        tickformat='%b',dtick='M2',hoverformat='%d %b %Y',rangeslider=list(visible=FALSE)),
      title=paste(input$site,'·',input$ext_year)) |>
      plotly::layout(yaxis=list(range=c(limits[1]-pad,limits[2]+pad)),hovermode='closest')
  }
  output$ext_gleam <- renderPlotly({
    daily_extreme_plot(year_extreme(),'sim','GLEAM',sim_color())
  })
  output$ext_fluxnet <- renderPlotly({
    daily_extreme_plot(year_extreme(),'obs','FLUXNET',obs_color())
  })
  output$ext_agreement <- renderPlotly({
    d <- selected_extreme()
    validate(need(nrow(d)>0,'No matched extreme-event classifications.'))
    v <- data.table(category=c('Both','FLUXNET only','GLEAM only','Neither'),
      days=c(sum(d$obs_event & d$sim_event),sum(d$obs_event & !d$sim_event),
             sum(!d$obs_event & d$sim_event),sum(!d$obs_event & !d$sim_event)))
    plot_ly(v,x=~category,y=~days,type='bar',
            marker=list(color=c('#008C95','#456987','#D78A27','#B8C2C8'))) |>
      plotly::layout(xaxis=list(title=''),yaxis=list(title='Paired days')) |>
      config(displaylogo=FALSE)
  })
  output$ext_map <- renderLeaflet({
    d <- extreme_pairs()[, .(obs_days=sum(obs_event),sim_days=sum(sim_event),
                             paired=.N),by=site_id]
    d <- merge(sites,d,by='site_id',all.x=TRUE)
    d[, difference := sim_days - obs_days]
    d[, tooltip := paste0(site_id,': ',difference,' days; paired days: ',paired)]
    classes <- metric_colors(d$difference,'bias')
    d[, fill := classes$fill]
    map_base(d) |>
      addCircleMarkers(lng=~lon,lat=~lat,layerId=~site_id,label=~tooltip,
                       color='#243746',weight=1.5,radius=req(input$map_radius),fillOpacity=1,
                       fillColor=~fill) |>
      addLegend(colors=classes$colors,labels=classes$labels,opacity=1,
                title='GLEAM − FLUXNET (days)',position='bottomright')
  })

  observeEvent(input$ext_map_marker_click, {
    id <- input$ext_map_marker_click$id
    if(length(id)==1 && id %in% sites$site_id)
      updateSelectizeInput(session,'site',selected=id)
  })
  annual <- reactive({
    d <- merge(network(),flags,by=c('site_id','date'))
    d <- d[!is.na(obs_extreme) & !is.na(sim_extreme)]
    if (input$annual_scope == 'station') d <- d[site_id==input$site]
    d[, year := as.integer(format(date,'%Y'))]
    d[, .(obs_days=sum(obs_extreme),sim_days=sum(sim_extreme),
          paired=.N),by=.(site_id,year)]
  })
  annual_plot <- function(d,ylab) {
    validate(need(nrow(d)>0,'No matched extreme-event classifications.'))
    p <- plot_ly(d,x=~year) |>
      add_trace(y=~obs,type='scatter',mode='lines+markers',name='FLUXNET',
                line=list(color=obs_color(),width=2.8),marker=list(color=obs_color(),size=7,symbol='circle')) |>
      add_trace(y=~sim,type='scatter',mode='lines+markers',name='GLEAM',
                line=list(color=sim_color(),width=2.8,dash='dash'),marker=list(color=sim_color(),size=7,symbol='diamond'))
    clean_chart(p,ylab,xaxis=list(title='Year',dtick=2))
  }

  output$annual_days <- renderPlotly({
    d <- annual()[, .(obs=sum(obs_days),sim=sum(sim_days)),by=year][order(year)]
    annual_plot(d,if(input$annual_scope=='station') 'Number of extreme-flagged days'
      else 'Number of extreme-flagged station-days')
  })
  output$annual_support <- renderTable({
    d <- annual()[, .(stations=.N,mean_paired_days=mean(paired)),by=year][order(year)]
    setnames(d, c('Year', 'Stations', 'Mean paired days'))
    as.data.frame(d)
  }, rownames = FALSE, digits = 1, spacing = 's', na = '')
  output$season <- renderPlotly({
    d <- aggregate_pairs(pairs(),'month')
    d <- d[coverage_pct >= coverage_limit() & is.finite(obs) & is.finite(sim)]
    validate(need(nrow(d)>0,'No monthly totals meet the coverage filter.'))
    d[, month := as.integer(format(date,'%m'))]
    d <- d[, .(obs=mean(obs),sim=mean(sim)),by=month][order(month)]
    d <- merge(data.table(month=1:12),d,by='month',all.x=TRUE)
    p <- plot_ly(d,x=~month) |>
      add_trace(y=~obs,type='scatter',mode='lines+markers',name='FLUXNET',
                line=list(color=obs_color(),width=2.8),marker=list(color=obs_color(),size=7,symbol='circle')) |>
      add_trace(y=~sim,type='scatter',mode='lines+markers',name='GLEAM',
                line=list(color=sim_color(),width=2.8,dash='dash'),marker=list(color=sim_color(),size=7,symbol='diamond'))
    clean_chart(p,'Mean monthly evaporation total (mm/month)',
      xaxis=list(title='',tickmode='array',tickvals=1:12,ticktext=month.abb))
  })


  # Gallery metric selection is independent of the map selection.
  gallery_spec <- reactive({
    key <- req(input$gallery_metric)
    if(key=='station_evap') return(list(name=label_for(input$scale),unit=unit_for(input$scale),
      scope='Selected station | matched periods', detail='Distribution of daily rates or monthly/annual sums at the selected station.'))
    if(startsWith(key,'station_')) {
      base <- sub('^station_','',key)
      spec <- get_metric_spec(base)
      spec$name <- paste('Annual',tolower(spec$name))
      spec$scope <- 'Selected station | calendar years'
      return(spec)
    }
    spec <- get_metric_spec(key)
    spec$scope <- 'Network | one value per station'
    spec
  })
  gallery_data <- reactive({
    key <- req(input$gallery_metric)
    req(input$gallery_mode!='regional', (input$gallery_mode=='compare') == (key %in% skill_keys))
    if(key %in% skill_keys) {
      d <- compute_spatial_metric(key)
      z <- d[, .(sample_id=site_id,dataset='GLEAM vs FLUXNET',value=metric_value)]
    } else {
      mode <- req(input$gallery_dataset)
      if(key=='station_evap') {
        d <- valid_shown()[, .(sample_id=as.character(date),obs,sim)]
      } else if(startsWith(key,'station_')) {
        base <- sub('^station_','',key)
        if(base=='event_onsets') {
          q <- onset_data()[site_id==input$site & date>=input$dates[1] & date<=input$dates[2],
            .(date,obs_flag=obs_start,sim_flag=sim_start)]
        } else {
          q <- merge(pairs(),flags,by=c('site_id','date'))
          cols <- if(base=='extreme_days') c('obs_extreme','sim_extreme') else c('obs_event','sim_event')
          q <- q[, .(date,obs_flag=get(cols[1]),sim_flag=get(cols[2]))]
          q <- q[!is.na(obs_flag)&!is.na(sim_flag)]
        }
        q[, sample_id:=format(date,'%Y')]
        d <- if(nrow(q)) q[, .(obs=if(base=='event_frequency') 100*mean(obs_flag) else sum(obs_flag),
          sim=if(base=='event_frequency') 100*mean(sim_flag) else sum(sim_flag)),by=sample_id] else
          data.table(sample_id=character(),obs=numeric(),sim=numeric())
      } else {
        d <- compute_spatial_metric(key)[, .(sample_id=site_id,obs=obs_value,sim=sim_value)]
      }
      d <- d[is.finite(obs)&is.finite(sim)]
      if(mode=='diff') {
        z <- d[, .(sample_id,dataset='GLEAM - FLUXNET',value=sim-obs)]
      } else {
        cols <- if(mode=='both') c('obs','sim') else mode
        z <- melt(d,id.vars='sample_id',measure.vars=cols,variable.name='dataset',value.name='value')
        z[,dataset:=ifelse(as.character(dataset)=='obs','FLUXNET','GLEAM')]
      }
    }
    z <- z[is.finite(value)]
    validate(need(nrow(z)>0,'No valid metric values meet the selected filters.'))
    order_levels <- c('FLUXNET','GLEAM','GLEAM - FLUXNET','GLEAM vs FLUXNET')
    z[,dataset:=factor(dataset,levels=order_levels[order_levels %in% dataset])]
    z[order(dataset,sample_id)]
  })
  output$gallery_n <- renderText({
    d <- gallery_data(); spec <- gallery_spec()
    paste(spec$scope,'|',paste(d[, .N,by=dataset][,paste0(dataset,': ',format(N,big.mark=','))],collapse=' | '),
      '|',spec$detail)
  })
  output$gallery_explanation <- renderText({
    switch(req(input$gallery_type),
      rain='Half density + boxplot + individual values. For readability, points are thinned evenly across ordered observations when there are more than 1,500 values per group; density and boxplots use all values.',
      box='Boxes span the middle 50% of values; the center line is the median. Whiskers extend to observations within 1.5 times the IQR.',
      density='Smoothed probability distributions. All groups use the same bandwidth; each density integrates to approximately one.',
      violin='Distribution shape with an embedded median and interquartile range. All groups use the same smoothing bandwidth.',
      hist='Frequency of metric values using common bin edges across groups.',
      ecdf='Fraction of observations at or below each metric value.')
  })
  gallery_figure <- reactive({
    d <- gallery_data(); kind <- req(input$gallery_type)
    spec <- gallery_spec(); units <- spec$unit
    if(grepl('event_frequency$',input$gallery_metric) && identical(input$gallery_dataset,'diff')) units <- 'percentage points'
    palette <- chart_colors()
    labels <- c(rain='Raincloud plot',box='Boxplot',density='Density plot',
                violin='Violin plot',hist='Histogram',ecdf='Cumulative distribution')
    value_label <- paste0(spec$name,if(nzchar(units)) paste0(' (',units,')') else '')
    # KDE and violin estimates need enough nonconstant values per group.
    if(kind %in% c('rain','density','violin')) {
      support <- d[, .(n=.N,distinct=uniqueN(value)),by=dataset]
      validate(need(nrow(support)>=1 && all(support$n>=3 & support$distinct>=2),
        'This plot needs at least three observations and two distinct values per group. Choose another metric, a longer date range, or a boxplot.'))
      bw <- stats::bw.nrd0(d$value)
    }
    if(kind=='box') {
      p <- ggplot(d,aes(dataset,value,fill=dataset,colour=dataset)) +
        geom_boxplot(width=.45,alpha=.25,linewidth=.9,outlier.alpha=.55,
                     outlier.size=1.8) +
        labs(x=NULL,y=value_label)
    } else if(kind=='density') {
      p <- ggplot(d,aes(value,colour=dataset,fill=dataset)) +
        geom_density(bw=bw,alpha=.18,linewidth=1.1) +
        labs(x=value_label,y='Probability density')
    } else if(kind=='violin') {
      p <- ggplot(d,aes(dataset,value,fill=dataset,colour=dataset)) +
        geom_violin(bw=bw,trim=TRUE,scale='width',alpha=.25,linewidth=.9) +
        geom_boxplot(width=.13,fill='white',linewidth=.65,outlier.shape=NA) +
        labs(x=NULL,y=value_label)
    } else if(kind=='hist') {
      # Explicit common bin edges, including a safe constant-value case.
      limits <- range(d$value)
      if(diff(limits)==0) {
        pad <- max(abs(limits[1])*.05,.01)
        limits <- limits+c(-pad,pad)
      }
      edges <- seq(limits[1],limits[2],length.out=req(input$gallery_bins)+1L)
      p <- ggplot(d,aes(value,fill=dataset,colour=dataset)) +
        geom_histogram(breaks=edges,position='identity',alpha=.30,linewidth=.35) +
        labs(x=value_label,y='Number of observations')
    } else if(kind=='ecdf') {
      p <- ggplot(d,aes(value,colour=dataset)) +
        stat_ecdf(geom='step',linewidth=1.1) +
        scale_y_continuous(labels=function(x) paste0(round(100*x),'%')) +
        labs(x=value_label,y='Cumulative proportion')
    } else {
      # ggrain-style raincloud: half violin, box, and jittered points.
      # Use a common bandwidth and density-to-width conversion.
      den <- d[, {
        z <- stats::density(value,bw=bw,from=min(value),to=max(value),n=256)
        .(value=z$x,density=z$y)
      },by=dataset]
      den[, center := as.integer(dataset)]
      max_density <- max(den$density)
      cloud <- den[, {
        xedge <- center[1]-.12-.31*density/max_density
        .(x=c(xedge,rep(center[1]-.12,.N)),
          value=c(value,rev(value)))
      },by=dataset]
      dots <- d[, .SD[unique(round(seq(1,.N,length.out=min(.N,1500L))))],by=dataset]
      dots[, x := as.integer(dataset)+.22]
      boxes <- copy(d)
      boxes[, x := as.integer(dataset)]
      p <- ggplot() +
        geom_polygon(data=cloud,aes(x,value,fill=dataset,colour=dataset,group=dataset),
                     alpha=.28,linewidth=.6) +
        geom_boxplot(data=boxes,aes(x,value,colour=dataset,group=dataset),
                     width=.15,fill='white',linewidth=.8,outlier.shape=NA) +
        geom_point(data=dots,aes(x,value,colour=dataset),alpha=.32,size=1.5,
                   position=position_jitter(width=.105,height=0,seed=42)) +
        scale_x_continuous(breaks=seq_len(nlevels(d$dataset)),labels=levels(d$dataset),limits=c(.48,nlevels(d$dataset)+.52)) +
        labs(x=NULL,y=value_label)
    }
    p <- p + scale_colour_manual(values=palette,drop=FALSE) +
      scale_fill_manual(values=palette,drop=FALSE) +
      labs(title=paste(spec$name,'·',labels[[kind]]),
           subtitle=paste(if(startsWith(input$gallery_metric,'station_')) input$site else 'All stations',
                          '|',spec$scope,'|',format(uniqueN(d$sample_id),big.mark=','),'observations per group'),
           colour=NULL,fill=NULL) +
      theme_minimal(base_size=15,base_family='sans') +
      theme(plot.title=element_text(face='bold',colour=navy,size=18),
            plot.subtitle=element_text(colour=muted,size=12,margin=margin(b=10)),
            axis.title=element_text(colour=navy),axis.text=element_text(colour=navy),
            panel.grid.minor=element_blank(),panel.grid.major.x=element_blank(),
            panel.grid.major.y=element_line(colour='#E2E8EE'),
            legend.position=if(kind %in% c('box','violin','rain')) 'none' else 'top',
            plot.background=element_rect(fill='white',colour=NA),
            plot.margin=margin(15,20,15,15))
    lim <- value_range('gallery')
    if(!is.null(lim)) p <- p + (if(kind %in% c('density','hist','ecdf')) coord_cartesian(xlim=lim) else coord_cartesian(ylim=lim))
    p
  })
  output$gallery_plot <- renderPlot({gallery_figure()},res=110)
  output$gallery_plotly <- renderPlotly({
    p <- gallery_figure()
    # Raincloud/violin horizontal positions are graphical offsets, not data.
    tip <- if(input$gallery_type=='rain') 'y' else c('x','y','colour','fill')
    ggplotly(p,tooltip=tip) |>
      plotly::layout(hovermode='closest',margin=list(t=95,b=65,l=75,r=20)) |>
      config(displaylogo=FALSE,responsive=TRUE)
  })
  output$gallery_png <- downloadHandler(
    filename=function() paste0('gallery_',input$gallery_metric,'_',input$scale,'_',input$gallery_type,'.png'),
    content=function(file) ggsave(file,plot=gallery_figure(),device='png',
                                  width=9,height=6,units='in',dpi=300,bg='white')
  )


  # Network distributions over time: each sample is one station-period value.
  regional_spec <- reactive({
    key <- req(input$regional_metric)
    if(key=='annual') return(list(name='Annual evaporation total',unit='mm/year',scale='year'))
    if(key=='monthly') return(list(name='Monthly evaporation total',unit='mm/month',scale='month'))
    if(key=='daily_mean') return(list(name='Annual mean daily evaporation',unit='mm/day',scale='year'))
    spec <- get_metric_spec(key)
    spec$scale <- 'year'
    if(key %in% c('rmse','mae','bias')) spec$unit <- 'mm/day'
    if(key %in% skill_keys) spec$name <- paste('Annual',spec$name,'(daily pairs)')
    else spec$name <- paste('Annual',tolower(spec$name))
    spec
  })
  regional_wide <- reactive({
    key <- req(input$regional_metric); sc <- regional_spec()$scale
    req(input$dates)
    validate(need(length(input$dates)==2 && all(!is.na(input$dates)) && input$dates[1]<=input$dates[2], 'Select a valid date range.'))
    ids <- input$regional_sites
    base <- copy(network())
    if(length(ids)) base <- base[site_id %in% ids]
    validate(need(nrow(base)>0,'No paired data for the selected dates and stations.'))
    if(key %in% c('extreme_days','event_days','event_onsets','event_frequency')) {
      if(key=='event_onsets') {
        d <- onset_data()[date>=input$dates[1] & date<=input$dates[2],
          .(site_id,date,obs_flag=obs_start,sim_flag=sim_start)]
        if(length(ids)) d <- d[site_id %in% ids]
      } else {
        d <- merge(base,flags,by=c('site_id','date'))
        cols <- if(key=='extreme_days') c('obs_extreme','sim_extreme') else c('obs_event','sim_event')
        d <- d[,.(site_id,date,obs_flag=get(cols[1]),sim_flag=get(cols[2]))]
        d <- d[!is.na(obs_flag)&!is.na(sim_flag)]
      }
      validate(need(nrow(d)>0,'No common classified days or eligible event transitions.'))
      d[,period:=period_start(date,sc)]
      z <- d[,.(obs=if(key=='event_frequency') 100*mean(obs_flag) else sum(obs_flag),
        sim=if(key=='event_frequency') 100*mean(sim_flag) else sum(sim_flag), paired_days=.N),by=.(site_id,period)]
    } else if(key %in% skill_keys) {
      base[,period:=period_start(date,sc)]
      z <- base[,.(value=switch(key,rmse=sqrt(mean((sim-obs)^2)),mae=mean(abs(sim-obs)),
        corr=safe_cor(obs,sim),bias=mean(sim-obs),nse=if(.N>1L && sum((obs-mean(obs))^2)>0)
        1-sum((sim-obs)^2)/sum((obs-mean(obs))^2) else NA_real_),paired_days=.N),by=.(site_id,period)]
    } else {
      base[,period:=period_start(date,sc)]
      z <- base[,.(obs=if(key=='daily_mean') mean(obs) else sum(obs),
        sim=if(key=='daily_mean') mean(sim) else sum(sim),paired_days=.N),by=.(site_id,period)]
    }
    z[,expected_days:=period_days(period,sc)]
    z[,coverage_pct:=100*paired_days/expected_days]
    z <- z[coverage_pct>=as.numeric(req(input$coverage))]
    if(key %in% skill_keys) z <- z[is.finite(value)] else z <- z[is.finite(obs)&is.finite(sim)]
    if(isTRUE(input$regional_fixed)) {
      all_periods <- seq(period_start(as.Date(input$dates[1]),sc),
        period_start(as.Date(input$dates[2]),sc),by=if(sc=='year') 'year' else 'month')
      eligible <- z[,.(n=uniqueN(period)),by=site_id][n==length(all_periods),site_id]
      z <- z[site_id %in% eligible]
    }
    validate(need(nrow(z)>0,'No station-period values meet the filters. Try more dates, lower coverage, or disable fixed station cohort.'))
    setorder(z,period,site_id)
    z
  })
  regional_long <- reactive({
    key <- req(input$regional_metric); z <- copy(regional_wide())
    if(key %in% skill_keys) z[,dataset:='GLEAM vs FLUXNET'] else {
      mode <- req(input$regional_dataset)
      if(mode=='diff') z[,`:=`(dataset='GLEAM - FLUXNET',value=sim-obs)] else {
        z <- melt(z,id.vars=c('site_id','period','paired_days','expected_days','coverage_pct'),
          measure.vars=if(mode=='both') c('obs','sim') else mode,
          variable.name='dataset',value.name='value')
        z[,dataset:=ifelse(as.character(dataset)=='obs','FLUXNET','GLEAM')]
      }
    }
    levels_all <- c('FLUXNET','GLEAM','GLEAM - FLUXNET','GLEAM vs FLUXNET')
    z[,dataset:=factor(dataset,levels=levels_all[levels_all %in% dataset])]
    z[,time:=as.numeric(period)]
    z
  })
  output$regional_note <- renderText({
    d <- regional_long(); spec <- regional_spec()
    paste0(uniqueN(d$site_id),' stations | ',uniqueN(d$period),' periods. ',
      if(isTRUE(input$regional_fixed)) 'Fixed station cohort. ' else 'Station availability can vary between periods. ',
      'Counts are based on common classified days; onsets require consecutive classified days. ',
      'Partial sums/counts are not extrapolated. Coverage is based on all calendar days. ',
      if(input$regional_type %in% c('ridge','rain','violin')) 'Density shapes require at least 3 values and 2 distinct values per group; sparse groups are shown as points/boxes. ' else '',
      if(spec$scale=='month') 'For monthly distributions, a shorter date range improves readability.' else '')
  })
  regional_support <- reactive({
    d <- regional_long()
    d[,.(stations=uniqueN(site_id),median_coverage=median(coverage_pct),
      min_coverage=min(coverage_pct)),by=.(period,dataset)][order(period,dataset)]
  })
  output$regional_support <- renderTable({
    d <- copy(regional_support())
    setnames(d, c('Period', 'Dataset', 'Stations', 'Median coverage (%)', 'Minimum coverage (%)'))
    as.data.frame(d)
  }, rownames = FALSE, digits = 1, spacing = 's', na = '')
  regional_figure <- reactive({
    d <- regional_long(); spec <- regional_spec(); kind <- req(input$regional_type)
    palette <- chart_colors(); step <- if(spec$scale=='year') 365.25 else 30.44
    units <- if(input$regional_metric=='event_frequency' && identical(input$regional_dataset,'diff')) 'percentage points' else spec$unit
    value_label <- paste0(spec$name,if(nzchar(units)) paste0(' (',units,')') else '')
    lim <- value_range('regional')
    # Use actual date coordinates so unavailable periods are not compressed.
    full_periods <- seq(min(d$period),max(d$period),by=if(spec$scale=='year') 'year' else 'month')
    ticks <- full_periods[seq(1,length(full_periods),by=max(1,ceiling(length(full_periods)/12)))]
    tick_labels <- format(ticks,if(spec$scale=='year') '%Y' else '%b %Y')
    x_scale <- scale_x_continuous(breaks=as.numeric(ticks),labels=tick_labels,
      expand=expansion(add=step*.6))
    grp <- d[,.(n=.N,distinct=uniqueN(value)),by=.(dataset,time)]
    good <- grp[n>=3 & distinct>=2,.(dataset,time)]
    supported <- d[good,on=.(dataset,time),nomatch=0]
    sparse <- d[!good,on=.(dataset,time)]
    bandwidth <- if(nrow(supported)>0) stats::bw.nrd0(d$value) else NA_real_
    if(is.finite(bandwidth) && bandwidth<=0) bandwidth <- max(diff(range(d$value))/20,0.001)
    if(kind=='ribbon') {
      q <- d[,as.list(setNames(as.numeric(quantile(value,c(.1,.25,.5,.75,.9),names=FALSE)),
        c('p10','p25','median','p75','p90'))),by=.(dataset,time)]
      # Insert gaps where no eligible stations exist for a period.
      q[,dataset:=as.character(dataset)]
      q <- merge(CJ(dataset=levels(d$dataset),time=as.numeric(full_periods)),q,
        by=c('dataset','time'),all.x=TRUE)
      q[,dataset:=factor(dataset,levels=levels(d$dataset))]
      setorder(q,dataset,time)
      q[,run:=cumsum(is.na(median)),by=dataset]
      q <- q[is.finite(median)]
      p <- ggplot(q,aes(time,median,colour=dataset,fill=dataset,group=interaction(dataset,run)))+
        geom_ribbon(aes(ymin=p10,ymax=p90),alpha=.12,colour=NA)+
        geom_ribbon(aes(ymin=p25,ymax=p75),alpha=.27,colour=NA)+
        geom_line(linewidth=1.05)+geom_point(size=2.2)+x_scale+
        labs(x=NULL,y=value_label,caption='Line: spatial median | dark band: P25–P75 | light band: P10–P90')
      if(!is.null(lim)) p <- p+coord_cartesian(ylim=lim)
    } else if(kind=='box' || kind=='violin') {
      p <- ggplot(d,aes(time,value,group=interaction(dataset,time),colour=dataset,fill=dataset))
      if(kind=='violin' && nrow(supported)) p <- p+geom_violin(data=supported,bw=bandwidth,
        width=step*.85,orientation='x',scale='width',trim=TRUE,alpha=.25,linewidth=.55)
      p <- p+geom_boxplot(width=step*(if(kind=='box') .58 else .18),orientation='x',alpha=.35,
        outlier.size=1.1,linewidth=.6)+x_scale+facet_grid(dataset~.)+labs(x=NULL,y=value_label)
      if(!is.null(lim)) p <- p+coord_cartesian(ylim=lim)
    } else {
      # Custom half-density polygons; common bandwidth and common peak scale.
      den <- if(nrow(supported)) supported[,{
        k <- stats::density(value,bw=bandwidth,from=min(value),to=max(value),n=128)
        .(value=k$x,density=k$y)
      },by=.(dataset,time)] else data.table(dataset=factor(),time=numeric(),value=numeric(),density=numeric())
      peak <- if(nrow(den)) max(den$density) else 1
      if(kind=='ridge') {
        p <- ggplot()
        if(nrow(den)) {
          poly <- den[,.(x=c(value,rev(value)),y=c(time[1]+step*.82*density/peak,rep(time[1],.N))),by=.(dataset,time)]
          p <- p+geom_polygon(data=poly,aes(x,y,group=interaction(dataset,time),fill=dataset,colour=dataset),alpha=.43,linewidth=.45)
        }
        if(nrow(sparse)) p <- p+geom_point(data=sparse,aes(value,time,colour=dataset),size=1.2,alpha=.65)
        # Ensure every dataset has a panel, even without estimable densities.
        p <- p+geom_blank(data=d,aes(value,time))+
          scale_y_continuous(breaks=as.numeric(ticks),labels=tick_labels,expand=expansion(add=step))+
          facet_wrap(~dataset,nrow=1)+labs(x=value_label,y=NULL,caption='Density is estimated separately for each period; height uses a common scale.')
        if(!is.null(lim)) p <- p+coord_cartesian(xlim=lim)
      } else {
        p <- ggplot()
        if(nrow(den)) {
          poly <- den[,.(x=c(time[1]-step*.10-step*.30*density/peak,rep(time[1]-step*.10,.N)),
            value=c(value,rev(value))),by=.(dataset,time)]
          p <- p+geom_polygon(data=poly,aes(x,value,group=interaction(dataset,time),fill=dataset,colour=dataset),alpha=.32,linewidth=.45)
        }
        dots <- copy(d); dots[,x:=time+step*.18]
        p <- p+geom_boxplot(data=d,aes(time,value,group=interaction(dataset,time),colour=dataset),
          width=step*.13,orientation='x',fill='white',outlier.shape=NA,linewidth=.55)+
          geom_point(data=dots,aes(x,value,colour=dataset),size=1.1,alpha=.4,
            position=position_jitter(width=step*.08,height=0,seed=42))+
          x_scale+facet_grid(dataset~.)+labs(x=NULL,y=value_label)
        if(!is.null(lim)) p <- p+coord_cartesian(ylim=lim)
      }
    }
    p+scale_colour_manual(values=palette)+scale_fill_manual(values=palette)+
      labs(title=spec$name,subtitle=paste(uniqueN(d$site_id),'stations across',uniqueN(d$period),'periods |',
        if(isTRUE(input$regional_fixed)) 'fixed cohort' else 'available station network'),colour=NULL,fill=NULL)+
      theme_minimal(base_size=14)+theme(plot.title=element_text(face='bold',size=19,colour=navy),
        plot.subtitle=element_text(colour=muted),legend.position=if(kind=='ribbon') 'top' else 'none',
        panel.grid.minor=element_blank(),strip.text=element_text(face='bold',colour=navy),
        axis.text.x=element_text(angle=if(kind!='ridge' && spec$scale=='month') 35 else 0,hjust=if(kind!='ridge' && spec$scale=='month') 1 else .5),
        plot.caption=element_text(hjust=0,colour=muted),plot.margin=margin(15,18,15,12))
  })
  output$regional_plot <- renderPlot(regional_figure(),res=110)
  output$regional_plotly <- renderPlotly({
    ggplotly(regional_figure(),tooltip=if(input$regional_type=='ridge') c('x','colour','fill') else c('y','colour','fill')) |> plotly::layout(hovermode='closest') |> config(displaylogo=FALSE,responsive=TRUE)
  })
  output$regional_png <- downloadHandler(
    filename=function() paste0('regional_',input$regional_metric,'_',input$regional_type,'.png'),
    content=function(file) ggsave(file,regional_figure(),device='png',width=12,height=8,dpi=300,bg='white'))
  output$regional_csv <- downloadHandler(
    filename=function() paste0('regional_',input$regional_metric,'.csv'),
    content=function(file) fwrite(regional_long()[,.(site_id,period,dataset,value,paired_days,expected_days,coverage_pct)],file))

}

# ---- 4. Launch ---------------------------------------------------------
shinyApp(ui, server)
