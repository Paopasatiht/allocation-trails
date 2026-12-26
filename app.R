library(httr)
library(tidyverse)
library(rvest)
library(jsonlite)
library(plotly)
library(BatchGetSymbols)
library(shinydashboard)
library(shiny)
library(shinycustomloader)
library(shinydashboardPlus)
library(waiter)
library(shinyWidgets)
library(dashboardthemes)
library(quantmod)
library(PerformanceAnalytics)
library(reshape2)
library(viridis)
library(shinyjqui)
library(DT)
library(lubridate)
library(robustbase)
library(shinyBS) 
library(cluster)
library(huge)
library(qgraph)
library(magic)
library(shinyFeedback)
library(shinypop)
library(tmap)


box <- shinydashboard::box
req.cons.file <- function(f,req.colname){
  con.num <- (sum(sapply(f, class) %in% c('interger', 'numeric')) == 0)
  con.colname <- (sum(req.colname %in% colnames(f)) != length(req.colname))
  con.na <- (sum(is.na(f)) != 0)
  return(c(con.num,con.colname,con.na))
}

pop.tag <- function(title,id.pop){
  return(tags$span(title, bsButton(id.pop, label = "", icon = icon("info"), style = "info", size = "extra-small")))
}

pop.call <- function(id.pop, text){
  return(
    bsPopover(
      id = id.pop,
      title = "More information",
      content = text,
      placement = "right",
      trigger = "focus",
      options = list(container = "body")))
}

multipywtoreturn <- function(w,return_mat){
  rebdate <- w$Date
  returnmat <- lapply(1:(length(rebdate)), function(i) {if(i < length(rebdate)){return_mat %>% dplyr::filter((as.Date(Date) >= as.Date(rebdate[i])) & (as.Date(Date) < as.Date(rebdate[i+1])))}else{return_mat %>% dplyr::filter(as.Date(Date) >= as.Date(rebdate[i]))}})
  returnmat <- lapply(returnmat,function(m) {m[is.na(m)] <- 0; m})
  wm <- lapply(seq_along(rebdate), function(i) apply(returnmat[[i]][,-1],1, function(x) x*w[i,-1]) %>% bind_rows()) 
  names(wm) <- rebdate
  return(wm)
}

round_tab <- function(x){
  x[, sapply(x, class) %in% c('numeric','integer')] <- as.data.frame(apply(x[, sapply(x, class) %in% c('numeric','integer')],2,round,6), check.names = FALSE)
  return(x)
}
everyother <- function(x){
  lx <- length(seq_along(x))
  if(lx <= 16){
    y <- x
  }else{
    y <- x[seq(1,lx,floor(lx/6))]
  }
  return(y)
}

check <- function(ticker){
  ticker <- toupper(ticker)
  profile <- paste0('https://finance.yahoo.com/quote/',ticker,'/profile?p=',ticker) %>% read_html()
  comn <- profile %>% html_nodes(xpath = '//*[@id="Col1-0-Profile-Proxy"]/section/div[1]/div/h3') %>% html_text()
  return(ifelse(identical(comn, character(0)),0,1))
}

key_detail <- function(ticker){
  url_req <- paste0("https://query1.finance.yahoo.com/v7/finance/options/",toupper(ticker))
  fin.res <- tryCatch(
    { res <- fromJSON(url_req)
    as.list(res$optionChain$result$quote)},
    error = function(cond){
      NULL  
    }
  )
  return(fin.res)
}

hist_esg <- function(ticker){
  url_req <- paste0("https://query2.finance.yahoo.com/v1/finance/esgChart?symbol=",toupper(ticker))
  res <- fromJSON(url_req)
  peerGroup <- res$esgChart$result$peerGroup
  
  symbolSeries <- res$esgChart$result$symbolSeries %>% as.list() %>% bind_cols() %>% `colnames<-`(c("Time","ESG","G","E","S"))
  symbolSeries$Time <- as.Date(as.POSIXct(symbolSeries$Time, origin="1970-01-01"))
  peerSeries <- res$esgChart$result$peerSeries %>% as.list() %>% bind_cols() %>% `colnames<-`(c("Time","ESG","G","E","S"))
  peerSeries$Time <- as.Date(as.POSIXct(peerSeries$Time, origin="1970-01-01"))
  return(list(symbolSeries, peerSeries))
}

current_esg <- function(ticker){
  url_req <- paste0("https://query2.finance.yahoo.com/v1/finance/esgChart?symbol=",toupper(ticker))
  esgScores <- tryCatch(
    { res <- fromJSON(url_req)
    esgScores <- c(
      tail(res$esgChart$result$symbolSeries$environmentScore[[1]],1),
      tail(res$esgChart$result$symbolSeries$socialScore[[1]],1),
      tail(res$esgChart$result$symbolSeries$governanceScore[[1]],1),
      tail(res$esgChart$result$symbolSeries$esgScore[[1]],1)
    )},
    error = function(cond){
      NULL  
    }
  )
  return(esgScores)
}

plot_hist_esg <- function(ticker){
  data_plot <- hist_esg(ticker)[[1]]
  m_data <- melt(data_plot, id.vars = 'Time')
  ggplot(data = m_data, aes(x = as.Date(Time), y = value, group = variable, color = variable)) +
    geom_line(size = 1.2)
}

get_stock_profile <- function(ticker){
  re <- rep('-',14)
  ticker <- toupper(ticker)
  comp_data <- key_detail(ticker)
  esg_data <- get_esg_summary(ticker) 
  prof <-  get_sector(ticker) 
  comn <- comp_data$longName
  if(identical(comn, character(0))||(comn == "")||(is.na(comn))){re <- rep('-',14); re[1] <- 'Unavailable'; re[5] <- 'black'}else{
    if(is.null(prof)){
      sector <- NA
      subsector <- NA
    }else{
      sector <- prof[2]
      subsector <- prof[3]
    }
    market <- paste0(comp_data$exchange, " currency in ",comp_data$currency)
    esg <- rep("-",7)
    com_name <- paste0(comn," (", comp_data$symbol,")")
    esg[2] <- "black"
    if(!is.null(esg_data)){
      esg[3] <- as.numeric(esg_data$ESG)
      esg[4] <- as.numeric(esg_data$E)
      esg[5] <- as.numeric(esg_data$S)
      esg[6] <- as.numeric(esg_data$G)
      esg[1] <- esg_data$Lev
      esg[7] <- paste0(esg_data$Perc,"th percentile")
      if(esg[1] == "High"){
        esg[2] <- "red"
      }
      if(esg[1] == "Medium"){
        esg[2] <- "yellow"
      }
      if(esg[1] == "Low"){
        esg[2] <- "green"
      }
      if(esg[1] == "Negligible"){
        esg[2] <- "blue"
      }
    }else{
      esg <- rep("-",7)
    }
    re <- c(com_name,sector,subsector,esg,comp_data$marketCap,comp_data$trailingPE,comp_data$trailingAnnualDividendRate, market)
  }
  
  return(re)
}

get_esg_profile <- function(ticker){
  esg.score <- current_esg(ticker)
  if(is.null(esg.score)){
    esg.score <- rep(NA,4)
  }
  key <- key_detail(ticker) 
  data <- get_sector(ticker)
  Sys.sleep(1)
  return(
    as.data.frame(list("Name" = data[1],
               "Ticker" = ticker,
               "Sector" = data[2],
               "Subsector" = data[3],
               "ESG" = esg.score[4],
               "Enironment"= esg.score[1],
               "Social"= esg.score[2],
               "Governance"= esg.score[3]))
  )
}

get_data <-function(ticker){
  ticker <- toupper(ticker)
  tick_name <- getSymbols(ticker,src='yahoo')
  df <- data.frame(Date=index(get(tick_name)),coredata(get(tick_name)))
  colnames(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
  return(df)
}

get_sector <- function(ticker){
  #url <- paste0("https://query1.finance.yahoo.com/v1/finance/search?q=",toupper(ticker))
  #data <- fromJSON(url)
  #return(c(data$quotes$sector[1], data$quotes$industry[1]))
  url <- paste0("https://finance.yahoo.com/quote/",toupper(ticker),"/profile?p=",toupper(ticker))
  page <- read_html(url)
  return(
    c(name = page %>% html_nodes(xpath = '//*[@id="Col1-0-Profile-Proxy"]/section/div[1]/div/h3') %>% html_text(),
      sector = page %>% html_nodes(xpath = '//*[@id="Col1-0-Profile-Proxy"]/section/div[1]/div/div/p[2]/span[2]') %>% html_text(),
      subsector = page %>% html_nodes(xpath = '//*[@id="Col1-0-Profile-Proxy"]/section/div[1]/div/div/p[2]/span[4]') %>% html_text()
    )
  )
}


get_esg_summary <- function(ticker) {
  # Construct the URL
  url <- paste0("https://finance.yahoo.com/quote/", toupper(ticker), "/sustainability?p=", toupper(ticker))
  
  # Handle potential errors in reading the HTML
  page <- tryCatch(read_html(url), error = function(e) return(NULL))
  if(is.null(page)) stop("Error reading the HTML page")
  
  # Helper function to extract score
  extract_score <- function(xpath) {
    score <- page %>% 
      html_nodes(xpath=xpath) %>% 
      html_text() %>% 
      as.numeric()
    
    if(length(score) == 0 || is.na(score)) return(NA) 
    return(score)
  }
  
  # Extracting the different scores and level
  esg.score <- extract_score('//*[@id="Col1-0-Sustainability-Proxy"]/section/div[1]/div/div[1]/div/div[2]/div[1]')
  e.score <- extract_score('//*[@id="Col1-0-Sustainability-Proxy"]/section/div[1]/div/div[2]/div/div[2]/div[1]')
  s.score <- extract_score('//*[@id="Col1-0-Sustainability-Proxy"]/section/div[1]/div/div[3]/div/div[2]/div[1]')
  g.score <- extract_score('//*[@id="Col1-0-Sustainability-Proxy"]/section/div[1]/div/div[4]/div/div[2]/div[1]')
  
  perc <- page %>% 
    html_nodes(xpath='//*[@id="Col1-0-Sustainability-Proxy"]/section/div[1]/div/div[1]/div/div[2]/div[2]/span/span') %>% 
    html_text()
  perc <- as.numeric(gsub("\\D", "", perc))
  
  lev <- page %>% 
    html_nodes(xpath='//*[@id="Col1-0-Sustainability-Proxy"]/section/div[1]/div/div[1]/div/div[3]/div/span') %>% 
    html_text() 
  
  # Constructing the data frame
  as.data.frame(list('ESG' = esg.score, 'E' = e.score, 'S' = s.score, 'G' = g.score, 'Perc' = perc, 'Lev' = lev))
}

candlestick_plot <- function(df,ticker){
  ticker <- toupper(ticker)
  bbands <- BBands(df[,c("High","Low","Close")])
  df <- subset(cbind(df, data.frame(bbands[,1:3])), Date >= df[1,1])
  for (i in 1:length(df[,1])) {
    if (df$Close[i] >= df$Open[i]) {
      df$direction[i] = 'Increasing'
    } else {
      df$direction[i] = 'Decreasing'
    }
  }
  fig <- df %>% plot_ly(x = ~Date, type="candlestick",
                        open = ~Open, close = ~Close,
                        high = ~High, low = ~Low, name = ticker)
  fig <- fig %>% add_lines(x = ~Date, y = ~up , name = "B Bands",
                           line = list(color = '#ccc', width = 0.5),
                           legendgroup = "Bollinger Bands",
                           hoverinfo = "none", inherit = F) 
  fig <- fig %>% add_lines(x = ~Date, y = ~dn, name = "B Bands",
                           line = list(color = '#ccc', width = 0.5),
                           legendgroup = "Bollinger Bands", inherit = F,
                           showlegend = FALSE, hoverinfo = "none") 
  fig <- fig %>% add_lines(x = ~Date, y = ~mavg, name = "Mv Avg",
                           line = list(color = '#E377C2', width = 0.5),
                           hoverinfo = "none", inherit = F) 
  fig <- fig %>% layout(yaxis = list(title = "Price", automargin = TRUE), xaxis = list(rangeslider = list(visible = F)))
  fig2 <- df 
  fig2 <- fig2 %>% plot_ly(x=~Date, y=~Volume, type='bar', name = "Volume") 
  fig2 <- fig2 %>% layout(yaxis = list(title = "Volume"))
  rs <- list(visible = TRUE, x = 0.5, y = -0.055,
             xanchor = 'center', yref = 'paper',
             font = list(size = 9),
             buttons = list(
               list(count=1,
                    label='RESET',
                    step='all'),
               list(count=1,
                    label='1 YR',
                    step='year',
                    stepmode='backward'),
               list(count=3,
                    label='3 MO',
                    step='month',
                    stepmode='backward'),
               list(count=1,
                    label='1 MO',
                    step='month',
                    stepmode='backward')
             ))

  fig <- subplot(fig, fig2, heights = c(0.7,0.2), nrows=2,
                 shareX = TRUE, titleY = TRUE)
  fig <- fig %>% layout(title = paste0(ticker," :",df[1,1]," - ",Sys.Date()),
                        xaxis = list(rangeselector = rs),
                        legend = list(orientation = 'h', x = 0.5, y = 1,
                                      xanchor = 'center', yref = 'paper',
                                      font = list(size = 10),
                                      bgcolor = 'transparent'))
  
  fig
}

plotstart <- function(found){
  num_factor <- found[, sapply(found, class) %in% c('numeric','integer'), drop=FALSE] %>% apply(2,mean)
  num_factor_div <- found %>% dplyr::filter(Status == 'Invest') %>% .[, sapply(found, class) %in% c('numeric','integer'), drop=FALSE] %>% apply(2,mean)
  perc <- ((num_factor_div - num_factor)/num_factor)*100
  tab <- do.call("rbind", list(num_factor,num_factor_div,perc)) 
  N <-  c(nrow(found),sum(found$Status == 'Invest'), 100*sum(found$Status == 'Invest')/nrow(found))
  tab <-  cbind(tab,N)
  rownames(tab) <- c("Before Divest","After Divest","Relative Change")
  colnames(tab) <- c(names(num_factor), 'Number of Assets') 
  return(data.frame(tab,check.names=FALSE))
}

auto_selection <- function(found, fact, crit, upper){
  self <- found %>% select(Ticker, fact)
  q <- quantile(unlist(found %>% select(fact)),crit, na.rm = TRUE)
  if(upper == 1){
    selq <- (self %>% filter_at(2,all_vars(. > q)))$Ticker
  }else{
    selq <- (self %>% filter_at(2,all_vars(. < q)))$Ticker
  }
  Statusup <- ifelse(found$Ticker %in% selq, 'Invest','Divest')
  foundup <- found
  foundup$Status <- Statusup
  return(foundup)
}

performance_plot <- function(df,ticker){
  ticker <- toupper(ticker)
  df <- xts(df[,-1], order.by=df$Date) 
  df$Ret <- OpCl(df)
  perf <- c(mean(df$Ret), sd(df$Ret), mean(df$Ret)/sd(df$Ret) ,maxDrawdown(df$Ret),
            SortinoRatio(df$Ret), VaR(df$Ret, p=.95, method="historical"))
  
  for(i in rev(c('1 week','1 month','3 months','1 year'))){
    df_r <- df %>% last(i)
    perf <- rbind(perf,c(mean(df_r$Ret), sd(df_r$Ret), mean(df_r$Ret)/sd(df_r$Ret) ,maxDrawdown(df_r$Ret),
                         SortinoRatio(df_r$Ret), VaR(df_r$Ret, p=.95, method="historical")))
  }
  
  levelf <- c("all",rev(c('1 week','1 month','3 months','1 year')))
  colnames(perf) <- c("Return","Volatility","Sharpe","MDD","Sortino","VaR")
  rownames(perf) <- levelf
  perf <- data.frame(perf) 
  
  
  fig <- melt(perf %>% rownames_to_column('Time')) %>% `colnames<-`(c("Time","Measure","Value"))
  fig$Time <- factor(fig$Time, levels = rev(levelf))
  fig <- fig %>% plot_ly(x = ~Time, y = ~Value, color = ~Measure, colors= viridis_pal(option="D")(3))
  
  return(list(round(perf[rev(levelf),],4) %>% rownames_to_column('Time'),fig))
}


return_summary <- function(x){
  xnew <- x %>% dplyr::select(ticker,ret.adjusted.prices) %>% drop_na() %>%
    group_by(ticker) %>% summarise(Return = mean(ret.adjusted.prices), Volatility = sd(ret.adjusted.prices),
                                   Sharpe = mean(ret.adjusted.prices)/sd(ret.adjusted.prices),
                                   MDD = maxDrawdown(ret.adjusted.prices),
                                   Sortino = SortinoRatio(ret.adjusted.prices)[,1],
                                   Return.cumulative = Return.cumulative(ret.adjusted.prices),
                                   VaR = VaR(ret.adjusted.prices, p=.95, method="historical")[,1],
                                   Days = length(ret.adjusted.prices)
    )
  xnew[,2:ncol(xnew)] <- round(xnew[,2:ncol(xnew)],6)
  names(xnew)[1] <- "Ticker"
  return(xnew)
}

return_summary_update <- function(x){
  xnew <- x %>% melt(id.vars = 'Date') %>% `colnames<-`(c('Date','ticker','ret.adjusted.prices')) %>% group_by(ticker) %>% summarise(Return = mean(ret.adjusted.prices), Volatility = sd(ret.adjusted.prices),
                                                                                                                                     Sharpe = mean(ret.adjusted.prices)/sd(ret.adjusted.prices),
                                                                                                                                     MDD = maxDrawdown(ret.adjusted.prices),
                                                                                                                                     Sortino = SortinoRatio(ret.adjusted.prices)[,1],
                                                                                                                                     Return.cumulative = Return.cumulative(ret.adjusted.prices),
                                                                                                                                     VaR = VaR(ret.adjusted.prices, p=.95, method="historical")[,1],
                                                                                                                                     Days = length(ret.adjusted.prices)
  )
  xnew[,2:ncol(xnew)] <- round(xnew[,2:ncol(xnew)],6)
  names(xnew)[1] <- "Ticker"
  return(xnew)
}

boxplot_assets <- function(asset_return, rankby){
  melt_asset <- melt(asset_return, id.var = "Date") %>% `colnames<-`(c("Date",'Ticker', 'Return'))
  returnsummary  <- return_summary_update(asset_return)
  ticker_arr <- as.vector((returnsummary %>% dplyr::arrange(get(rankby)))$Ticker)
  melt_asset$Ticker <- factor(melt_asset$Ticker, levels = ticker_arr)
  
  p <- ggplot(melt_asset, aes(x= Ticker, y=Return, fill=Ticker)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "Company's Tickers",
         y = "Return") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) 
  fig <- ggplotly(p) 
  
  return(fig)
}

box_constrain <- function(Weight, Short_Limit){
  Crit <- sum(Weight[Weight < 0])
  if(Crit < -Short_Limit){
    Weight[Weight < 0] <-  -(Weight[Weight < 0]/Crit)*Short_Limit
    Weight[Weight >= 0] <-  (1+Short_Limit)*(Weight[Weight >= 0]/sum(Weight[Weight >= 0]))
    Weight_Box <- Weight
  }else{
    Weight_Box <- Weight
  }
  return(Weight_Box)
}

allocation <- function(x,type,tau,reb,lim = 0, filew){
  one <- as.matrix(rep(1,ncol(x)-1))
  first <- head(x[-(1:tau),],1)$Date
  last <- tail(x[-(1:tau),],1)$Date
  rebdate <- x[seq(reb,nrow(x),reb),]$Date
  returnmat <- lapply(seq_along(rebdate), function(i) {rowre <- which(x$Date == as.Date(rebdate[i])); x[(rowre-tau):(rowre-1),-1]}) %>%
    lapply(function(m) {m[is.na(m)] <- 0; m}) %>% lapply(function(m) {ifelse(length(m[m == 0]) == 0, m <- m,m[m == 0] <- rnorm(length(m[m == 0]),0.0001,0.0001)); m}) 
  
  covmat <- lapply(returnmat, function(y) cov(y))
  invcov <- lapply(covmat, function(y) {s <- as.matrix(solve(as.matrix(y),tol = 1E-1000)); s[lower.tri(s)] <- t(s)[lower.tri(s)]; s} ) 
  
  crit <- sapply(seq_along(covmat), function(i) sum(covmat[[i]]%*%invcov[[i]]))
  if(sum((crit >= (ncol(x)-1) - 1E-10)&&(crit <= (ncol(x)-1) + 1E-10)) != 1){
    covmat <- lapply(returnmat, function(y) {covr <- as.matrix(covOGK(y,sigmamu = s_mad)$cov); dimnames(covr) <- list(colnames(x)[-1],colnames(x)[-1]); covr})
    invcov <- lapply(covmat, function(y) {s <- as.matrix(solve(as.matrix(y),tol = 1E-1000)); s[lower.tri(s)] <- t(s)[lower.tri(s)]; s} )}
  
  
  if(is.null(filew)){
    switch(as.character(type),
           "0" = {w <- matrix(rep(1/ncol(x[,-1]),(ncol(x[,-1])*length(rebdate))),length(rebdate),ncol(x[,-1])) %>% `colnames<-`(colnames(x[,-1])) %>% as.data.frame(check.names = FALSE); covmat <- NULL},
           "1" = {w <- lapply(returnmat, function(y) {m <- apply(y,2,mean); m <- m+ifelse(min(m) >= 0,0,-min(m)+0.001); m/sum(m)}) %>% bind_rows() %>% as.data.frame(check.names = FALSE); covmat <- NULL},
           "2" = {w <- lapply(invcov, function(y) {numer <- t(one)%*%y;  numer/sum(numer)}) %>% lapply(as.data.frame, check.names = FALSE) %>% bind_rows()},
           "3" = {w <- sapply(seq_along(invcov), function(i) {mu <- matrix(apply(returnmat[[i]] ,2,mean)); numer <- t(mu)%*%invcov[[i]];
           numer/sum(numer)}) %>% t() %>% as.data.frame(check.names = FALSE) %>% `colnames<-`(colnames(x)[-1])},
           "4" = {w <- lapply(covmat, function(y) {ec <- eigen(y); as.matrix(apply(ec$vectors,2,function(n) n/sum(n)))%*%matrix(ec$values/sum(ec$values))}) %>%
             lapply(function(m) as.data.frame(t(m), check.names = FALSE)) %>% bind_rows() %>% `colnames<-`(colnames(x)[-1]) }
    )
    
    if(lim != 0){w <- apply(w,1,box_constrain, Short_Limit = lim) %>% t() %>% data.frame()}
    
    w <- cbind(rebdate,w) %>% as.data.frame(check.names = FALSE) %>% `colnames<-`(c('Date',colnames(w)))
  }else{
    w <- filew
    w[,2:ncol(w)] <- round(w[,2:ncol(w)],6)
  }
  
  return(list(w,returnmat,covmat,rebdate))
}

sep_pos_neg <- function(w){
  wp <- w
  wp[wp <= 0] <- 0
  wn <- w
  wn[wn > 0] <- 0
  return(list(wp,wn))
}


asset_weight_plot <- function(w,selcom){
  sel <- w[,c('Date',selcom)]
  colnames(sel) <- c('Date', 'Weight')
  sel$Date <- as.character(sel$Date)
  p <- ggplot(sel, aes(x= Date,y= Weight, group= 1)) + 
    geom_area(fill="#440154FF", alpha=0.5) +
    geom_line(color="#440154FF", size= 0.7) +
    geom_point(size=3, color="#440154FF") +
    labs(title = paste0("Investment Weight of ",selcom),
         x = "Date",
         y = "Weight") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) +
    scale_x_discrete(breaks = everyother) 
  fig <- ggplotly(p) 
  return(fig)
}

all_performance_measure <- function(xcol){
  Return = mean(xcol)
  Volatility = sd(xcol)
  Sharpe = mean(xcol)/sd(xcol)
  MDD = maxDrawdown(xcol)
  Sortino = SortinoRatio(xcol)[,1]
  Return.cumulative = Return.cumulative(xcol)
  VaR = VaR(xcol, p=.95, method="historical")[,1]
  Days = length(xcol)
  ftab <- data.frame(Return,Volatility,Sharpe,MDD,Sortino,Return.cumulative,VaR,Days) %>% `rownames<-`(NULL)
  return(ftab)
}

all_performance_table <- function(return_mat,wmat){
  rebdate <- wmat$Date
  block <- multipywtoreturn(wmat,return_mat)
  return_col_block <- block %>% lapply(rowSums) 
  ftab <- lapply(return_col_block,all_performance_measure) %>% bind_rows()
  Date <- c(as.character(rebdate),'Overall') 
  all_per <- as.vector(block %>% bind_rows() %>% rowSums()) %>% all_performance_measure()
  ftab <- rbind(ftab,all_per)
  pertab <- cbind(Date,ftab)
  return(pertab)
}

plot_performance_table <- function(pertab){
  pertab <- pertab[-nrow(pertab),]
  pertab$Date <- as.Date(pertab$Date)
  meltm <- melt(pertab %>% dplyr::select(-Days), id.vars = "Date") %>% `colnames<-`(c('Date','Risk','Value'))
  
  p <- ggplot(meltm, aes(x= Date,y= Value, group = Risk, fill=Risk)) + 
    geom_area(alpha=0.5) +
    geom_line(size= 0.5) +
    geom_point(size=1) +
    scale_fill_viridis(discrete = TRUE) +
    facet_wrap(~Risk, scales = "free_y", ncol = 2) +
    labs(title = "Risk Profiles",
         x = "Date",
         y = "Weight") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 12),
          legend.position="none",
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines"))
  fig <- ggplotly(p, width = 1000, height=1000)
  
  
  return(fig)
}


plot_radar <- function(pertab){
  last_row <- pertab[nrow(pertab),-c(1,ncol(pertab))]
  tabnew <- pertab[-nrow(pertab),-ncol(pertab)]
  tabnewmelt <- melt(tabnew, id.vars = 'Date')
  
  p <- ggplot(tabnewmelt, aes(x= factor(0), y=value, fill=variable )) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          axis.title.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.x=element_blank(),
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) +
    facet_wrap(. ~ variable, scales="free_y", ncol = 3) 
  fig <- ggplotly(p)
  
  return(fig)
}


ex_var_efficient <- function(invc,mu){
  invc <- as.matrix(invc)
  mu <- as.matrix(mu)
  one <- as.matrix(rep(1,ncol(invc)))
  a <- t(one)%*%invc%*%one
  b <- t(one)%*%invc%*%mu
  c <- t(mu)%*%invc%*%mu
  
  exgmv <- b/a
  vargmv <- 1/a
  extan <- c/b
  vartan <- c/b^2
  covgmvtan <- 1/a
 
  asig <- vartan - vargmv 
  csig  <- vargmv + 0.001
  
  alpcalp <- sqrt(csig*asig)/asig
  alp <- seq(-alpcalp,alpcalp,(2*alpcalp)/100)
  exeff <- as.vector(1-alp)*as.vector(exgmv) + as.vector(alp)*as.vector(extan)
  sdeff <- sqrt(as.vector((alp^2))*as.vector(vartan) + (as.vector(1-alp)^2)*as.vector(vargmv)  + 2*as.vector(alp)*as.vector(1-alp)*as.vector(covgmvtan))
  meltplot <- data.frame(exeff,sdeff) 
  return(meltplot)
}

efficient_fontier <- function(x,y){
  
  rebdate <- unique(c(x$Date[1],y$Date))
  returnmat <- lapply(seq_along(rebdate)[-length(rebdate)], function(i) {rowtoday <- which(x$Date == as.Date(rebdate[i]));
  rowfuture <- which(x$Date == as.Date(rebdate[i+1])) - 1; x[(rowtoday):(rowfuture),-1]}) %>% lapply(function(m) {m[is.na(m)] <- 0; m}) %>% lapply(function(m) {ifelse(length(m[m == 0]) == 0, m <- m,m[m == 0] <- rnorm(length(m[m == 0]),0.0001,0.0001)); m}) 
  
  wmat <- lapply(1:nrow(y), function(i) as.matrix(returnmat[[i]])%*%t(as.matrix(y[i,-1]))) %>% lapply(function(m) {mm <- data.frame(mean(m),sd(m)) %>% `colnames<-`(c('Mu','SD')); mm}) %>% bind_rows()
  wmat$Date <- y$Date
  
  covmat <- lapply(returnmat, function(y) {cov(y)})
  invcov <- lapply(covmat, function(y) {solve(y,tol = 1E-100)}) 
  
  crit <- sapply(seq_along(covmat), function(i) sum(covmat[[i]]%*%invcov[[i]]))
  if(sum((crit >= (ncol(x)-1) - 1E-10)&&(crit <= (ncol(x)-1) + 1E-10)) != 1){
    covmat <- lapply(returnmat, function(y) {covr <- as.matrix(covOGK(y,sigmamu = s_mad)$cov); dimnames(covr) <- list(colnames(x)[-1],colnames(x)[-1]); covr})
    invcov <- lapply(covmat, function(y) {s <- as.matrix(solve(as.matrix(y),tol = 1E-100)); s[lower.tri(s)] <- t(s)[lower.tri(s)]; s} )}
  ef <- lapply(seq_along(invcov), function(i) {res <- ex_var_efficient(invcov[[i]],apply(returnmat[[i]] ,2,mean)); res$Date <- rebdate[i]; res}) %>% bind_rows()
  
  return(list(ef,wmat))
}


plot_efficient_fontier <- function(ef,w,wmat,seldate){
  
  wmat$Date <- as.character(wmat$Date)
  wmatsub <- subset(wmat, Date %in% seldate) %>% `colnames<-`(c('exeff','sdeff','Date'))
  efsub <- subset(ef, Date %in% seldate) %>% `colnames<-`(c('exeff','sdeff','Date'))
  
  p <- ggplot(efsub,aes(x = sdeff,y = exeff, colour = Date)) +
    geom_point() +
    scale_colour_viridis_d()+
    #scale_fill_viridis(discrete = FALSE) +
    geom_point(data = wmatsub, shape = 8, size =4) +
    #aes(shape = Date)
    #geom_point(aes(x =sqrt(vartan),y= extan), colour="black", size =4) +
    labs(x = "Standard Deviation",
         y = "Expected Return",
         colour = 'Portfolio'
         #shape = 'Portfolio'
    ) +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(vjust = 0.5, hjust=1))
  fig <- ggplotly(p)
  return(fig)
}


plot_fundamental <- function(w,found){
  common <- intersect(colnames(w),found$Ticker)
  w <- w[,c('Date',common)]
  #char_factor <- found[, sapply(found, class) == 'character', drop=FALSE] 
  num_factor <- found[, sapply(found, class) %in% c('numeric','integer'), drop=FALSE]
  
  #coverage_char <- apply(char_factor, 2, function(x) (1- sum(is.na(x))/length(x))*100)
  coverage_num <- apply(num_factor, 2, function(x) (1- sum(is.na(x))/length(x))*100)
  
  posw <- w[,-1]
  posw[posw < 0] <- 0 
  negw <- w[,-1]
  negw[negw >= 0] <- 0
  
  poswa <- NULL
  for(j in 1:ncol(num_factor)){
    poswa <- rbind(poswa,sapply(1:nrow(posw), function(i) {x <- num_factor[,j]; y <- posw[i,];
    x <- x[!is.na(x)]; y <- y[!is.na(x)]; sum(x*y)/sum(y)}))
  }
  poswa <- round(poswa,2) %>% `colnames<-`(as.character(w$Date)) %>% `rownames<-`(names(coverage_num))
  
  negwa <- NULL
  for(j in 1:ncol(num_factor)){
    negwa <- rbind(negwa,sapply(1:nrow(negw), function(i) {x <- num_factor[,j]; y <- negw[i,];
    x <- x[!is.na(x)]; y <- y[!is.na(x)]; sum(x*y)/sum(y)}))
  }
  negwa <- round(negwa,2) %>% `colnames<-`(as.character(w$Date)) %>% `rownames<-`(names(coverage_num))
  
  meltpos <- melt(poswa) %>% `colnames<-`(c('Factor','Date','Score'))
  meltpos$Position <- 'Long'
  meltneg <- melt(negwa) %>% `colnames<-`(c('Factor','Date','Score'))
  meltneg$Position <- 'Short'
  meltplogt <- rbind(meltpos,meltneg)
  
  
  p <- ggplot(meltplogt, aes(x = Date)) + 
    geom_bar(data = subset(meltplogt, Position == "Long"), 
             aes(y = Score), stat = "identity", position = "dodge", color="black", fill="#440154FF", alpha = 0.5) +
    geom_bar(data = subset(meltplogt, Position == "Short"), 
             aes(y = -Score), stat = "identity", position = "dodge", color="black", fill="#FDE725FF", alpha = 0.5) + 
    geom_hline(yintercept = 0,colour = "grey90") +
    #facet_grid(Factor~.,  scales = "free", space = "free", shrink = TRUE) +
    labs(x = "Date",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
          legend.position="none",
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) +
    scale_x_discrete(breaks = everyother) +
    facet_wrap(. ~ Factor, scales="free_y", ncol = 2)
  
  fig <- ggplotly(p)
  
  ppos <- ggplot(meltpos, aes(x= factor(0), y=Score, fill=Factor)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    #geom_jitter(position=position_jitter(width=0.3, height=0.2), aes(colour=Factor), alpha=0.6) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = " ",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          axis.title.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.x=element_blank(),
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines"))   +
    scale_x_discrete(breaks = everyother) +
    facet_wrap(. ~ Factor, scales="free_y", ncol = 2) 
  
  figpos <- ggplotly(ppos) 
  
  meltneg$Score <- as.numeric(gsub(NaN, 0, meltneg$Score))
  
  pneg <- ggplot(meltneg, aes(x= factor(0), y=Score, fill=Factor)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    #geom_jitter(position=position_jitter(width=0.3, height=0.2), aes(colour=Factor), alpha=0.6) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = " ",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          axis.title.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.x=element_blank(),
          strip.text= element_text(size = 12, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) +
    facet_wrap(. ~ Factor, scales="free_y", ncol = 2)
  figneg <- ggplotly(pneg) 
  
  
  tabpos <- t(poswa) %>% data.frame() %>% rownames_to_column('Date')
  tabpos$Position <- 'Long'
  tabneg <- t(negwa) %>% data.frame() %>% rownames_to_column('Date')
  tabneg$Position <- 'Short'
  
  tabfig <- rbind(tabpos,tabneg)
  
  return(list(fig,figpos,figneg,tabfig))
}

plot_portfolio_weight <- function(w,found,selcat,seltime){
  
  plotw <- w %>% dplyr::filter(Date == seltime) %>%.[-1] %>% t() %>% data.frame() %>%
    rownames_to_column('Ticker') %>% `colnames<-`(c('Ticker', 'Weight')) %>% merge(found,by='Ticker')
  
  selfound <- data.frame(Weight=plotw$Weight,Ticker=plotw$Ticker,Select=plotw[[selcat]])
  
  bool <- ifelse(class(selfound$Select) %in% c('integer','numeric'),FALSE,TRUE)
  
  p <- ggplot(data=selfound, aes(x=Ticker, y=Weight,  fill = Select)) +
    geom_bar(stat="identity", alpha = 0.7, color="black") +
    scale_fill_viridis(discrete = bool, name = selcat) +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          #legend.position= 'none',
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  
  fig <- ggplotly(p) 
  
  return(fig)
  
}


div_schedule <- function(typesc,para,w,enddate = NULL){
  Date <- as.Date(w$Date)
  switch(as.character(typesc),
         "0" = {sch <- rep(0,length(Date))},
         "1" = {indt <- which(Date == enddate); t <- (1:length(Date)); sch  <- para[1]*(t - indt); sch[indt:length(sch)] <- 0},
         "2" = {indt <- which(Date == enddate); t <- (1:length(Date)); sch  <- (t)^(-para[2]); sch[indt:length(sch)] <- 0}) 
  
  return(data.frame(Date,sch) %>% `colnames<-`(c('Date','Bound')))
}

div_preview <- function(typesc, para, enddate = NULL, w, found){
  Schedule <- div_schedule(typesc,para,w,enddate)
  Bound <- unlist(Schedule$Bound,use.names =  FALSE)
  divasset <- (found %>% dplyr::filter(Status == "Divest"))$Ticker
  divw <- w[,divasset, drop = F]
  divestsum <- lapply(sep_pos_neg(divw),rowSums) %>% bind_cols() %>% as.data.frame(check.names = FALSE) %>% cbind(w$Date) %>% `colnames<-`(c('Long','Short','Date')) %>% melt(id.vars = 'Date') %>% `colnames<-`(c('Date','Position','Weight'))
  divestsum$Bound <- c(Schedule$Bound,-(Schedule$Bound))
  
  p <- ggplot(divestsum, aes(x = Date)) + 
    geom_bar(data = subset(divestsum, Position == "Long"),
             aes(y = Weight, fill = Position), stat = "identity", position = position_dodge(width = 0.4), color="black", width= 1.3) +
    geom_bar(data = subset(divestsum, Position == "Short"),
             aes(y = Weight, fill = Position), stat = "identity", position = position_dodge(width = 0.4), color="black", width= 1.3) +
    #scale_fill_manual(values = scales::viridis_pal()(10)[c(3,9)]) +
    geom_hline(yintercept = 0,colour = "grey90") +
    geom_line(data = subset(divestsum, Position == "Long"),
              aes(y = Bound, group = 1), color="black", size = 1) +
    geom_line(data = subset(divestsum, Position == "Short"),
              aes(y = Bound, group = 1), color="black", size =  1) +
    labs(x = "Date",
         y = "Sum of Divestable Weights") +
    theme_bw() +
    #scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
          legend.position="top")
  
  return(ggplotly(p))
}


plot_indiv <- function(w,found){
  invasset <- (found %>% dplyr::filter(Status == "Invest"))$Ticker
  divsset <- (found %>% dplyr::filter(Status == "Divest"))$Ticker
  invw <- w[,invasset]
  divw <- w[,divsset]
  
  investsum <- lapply(sep_pos_neg(invw),rowSums) %>% bind_cols() %>% as.data.frame(check.names = FALSE) %>% cbind(w$Date) %>% `colnames<-`(c('Long','Short')) %>% melt() %>% `colnames<-`(c('Date','Position','Weight'))
  divestsum <- lapply(sep_pos_neg(divw),rowSums) %>% bind_cols() %>% as.data.frame(check.names = FALSE) %>% cbind(w$Date) %>% `colnames<-`(c('Long','Short')) %>% melt() %>% `colnames<-`(c('Date','Position','Weight'))
  investsum$Status <- "Invest"
  divestsum$Status <- "Divest"
  sumall <- rbind(investsum,divestsum)
  
  p <- ggplot(sumall, aes(x = Date)) + 
    geom_bar(data = subset(sumall, Position == "Long"), 
             aes(y = Weight), stat = "identity", position = "dodge", color="black", fill="#31688EFF", alpha = 0.5) +
    geom_bar(data = subset(sumall, Position == "Short"), 
             aes(y = Weight), stat = "identity", position = "dodge", color="black", fill="#FDE725FF", alpha = 0.5) + 
    geom_hline(yintercept = 0,colour = "grey90") +
    facet_wrap(~Status, ncol = 1) +
    labs( x = "Date",
          y = "Weight") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
          legend.position="none",
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) +
    scale_x_discrete(breaks = everyother)
  
  fig <- ggplotly(p)
  
  return(fig)
  
}


div_weight <- function(w,Schedule,found){
  
  Invest_List <- found %>% dplyr::filter(Status == 'Invest') %>% .$Ticker
  
  Divest_List <- found %>% dplyr::filter(Status == 'Divest') %>% .$Ticker
  
  Bound <- unlist(Schedule$Bound,use.names =  FALSE)
  
  final_frame <- c()
  
  for(k in 1:nrow(w)){
    
    Invest <- w[,Invest_List, drop = F][k,]
    Divest <- w[,Divest_List, drop = F][k, ,drop = F]
    
    Long_Divest <- Divest[which(Divest >= 0)] 
    Short_Divest <- Divest[which(Divest < 0)]
    if(length(Short_Divest)==0){Short_Divest <- NULL}
    
    #Sum
    Long_Divest_Sum <- if (length(Long_Divest)==0) {0} else sum(Long_Divest)
    #Prevent Long only Port
    Short_Divest_Sum <- if (length(Short_Divest)==0) {0} else -sum(Short_Divest)
    
    if((Long_Divest_Sum > Bound[k]) || (Short_Divest_Sum > Bound[k])){
      if(Long_Divest_Sum > Bound[k]){
        Long_Divest_Scale <- (Long_Divest/Long_Divest_Sum)*Bound[k]
      }else{
        Long_Divest_Scale <- Long_Divest
      }
      if(Short_Divest_Sum  > Bound[k]){
        Short_Divest_Scale <- (Short_Divest/Short_Divest_Sum)*Bound[k]
      }else{
        Short_Divest_Scale <- Short_Divest
      }
      
      Excess_Long <- if (length(Long_Divest)==0) {0} else sum(Long_Divest) - sum(Long_Divest_Scale)
      Excess_Short <- if (length(Short_Divest)==0) {0} else -sum(Short_Divest) + sum(Short_Divest_Scale)
      New_Invest <- Invest + (Invest/sum(Invest))*(Excess_Long - Excess_Short)
      
      if(length(Short_Divest_Scale) == 0){Short_Divest_Scale <- 0}
      List_of_Weight <- list(New_Invest,
                             Long_Divest_Scale, Short_Divest_Scale)
      
      Combine_Weight <- Filter(Negate(is.null), List_of_Weight) %>% 
        bind_cols()
      
      Weight_Divest <- Combine_Weight[,colnames(w)[-1]]
    }else{
      Weight_Divest <- w[k,-1, drop = F]
    }
    
    final_frame <- rbind(final_frame, Weight_Divest)
  }
  Date <- w$Date
  
  return(as.data.frame(cbind(Date,final_frame), check.names = FALSE))
}

plot_div_Sch_comp <- function(div_dynamic,found){
  
  divasset <- (found %>% dplyr::filter(Status == "Divest"))$Ticker
  divw <- div_dynamic[,c("Date", divasset,"PORTNAME")] %>% group_split(PORTNAME)
  divw <- divw %>% lapply(sep_and_sum) %>% bind_rows()
  
  invasset <- (found %>% dplyr::filter(Status == "Invest"))$Ticker
  invw <- div_dynamic[,c("Date", invasset,"PORTNAME")] %>% group_split(PORTNAME)
  invw <- invw %>% lapply(sep_and_sum) %>% bind_rows()
  
  
  divw$PORTNAME <- factor(divw$PORTNAME, levels = unique(div_dynamic$PORTNAME))
  invw$PORTNAME <- factor(invw$PORTNAME, levels = unique(div_dynamic$PORTNAME))
  
  
  p <- ggplot(divw, aes(x = Date)) + 
    geom_bar(data = divw %>% select(-Short), 
             aes(y = Long, fill =PORTNAME), position = "dodge", stat = "identity", color="black") +
    geom_bar(data = divw %>% select(-Long), 
             aes(y = Short, fill =PORTNAME), position = "dodge", stat = "identity", color="black") + 
    #scale_fill_manual(values = scales::viridis_pal()(10)[c(3,9)]) +
    geom_hline(yintercept = 0,colour = "grey90") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "Date",
         y = "Sum of Weights") +
    theme_bw() +
    scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  
  fig1 <- ggplotly(p)
  
  
  p <- ggplot(invw, aes(x = Date)) + 
    geom_bar(data = invw %>% select(-Short), 
             aes(y = Long, fill =PORTNAME), position = "dodge", stat = "identity", color="black") +
    geom_bar(data = invw %>% select(-Long), 
             aes(y = Short, fill =PORTNAME), position = "dodge", stat = "identity", color="black") + 
    #scale_fill_manual(values = scales::viridis_pal()(10)[c(3,9)]) +
    geom_hline(yintercept = 0,colour = "grey90") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "Date",
         y = "Sum of Weights") +
    theme_bw() +
    scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  
  fig2 <- ggplotly(p)
  
  
  return(list(fig1,fig2))
  
}

asset_weight_plot_div <- function(w,w_div,selcom){
  selben <- w[,c('Date',selcom)]
  selben$Status <- 'Before-Divest'
  seldiv <- w_div[,c('Date',selcom)]
  seldiv$Status <- 'Divest'
  sel <- rbind(selben,seldiv)
  colnames(sel) <- c('Date', 'Weight', 'Status')
  
  p <- ggplot(sel, aes(x= Date, y = Weight, colour = Status, group= Status, fill = Status)) + 
    geom_area(position = "identity", alpha=0.5, color = 'black') +
    geom_line(position = "identity", size= 0.5, color = 'black') +
    geom_point(position = "identity",size=2, color = 'black') +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "Date",
         y = "Weight") +
    theme_bw() +
    #scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  fig <- ggplotly(p)
  
  
  return(fig)
}


plot_portfolio_weight_div <- function(w,w_div,found,selcat,seltime){
  
  plotw <- w %>% dplyr::filter(Date == seltime) %>%.[-1] %>% t() %>% data.frame() %>%
    rownames_to_column('Ticker') %>% `colnames<-`(c('Ticker', 'Weight')) %>% merge(found,by='Ticker')
  plotw$Stage <- 'ก่อนลดหุ้น'
  
  plotwdiv <- w_div %>% dplyr::filter(Date == seltime) %>%.[-1] %>% t() %>% data.frame() %>%
    rownames_to_column('Ticker') %>% `colnames<-`(c('Ticker', 'Weight')) %>% merge(found,by='Ticker')
  plotwdiv$Stage <- 'หลังลดหุ้น'
  
  plotw <- rbind(plotw,plotwdiv)
  
  selfound <- data.frame(Weight=plotw$Weight,Ticker=plotw$Ticker,Select=plotw[[selcat]],Status=plotw$Stage)
  
  bool <- ifelse(class(selfound$Select) %in% c('integer','numeric'),FALSE,TRUE)
  
  p <- ggplot(data=selfound, aes(x=Ticker, y=Weight,  fill = Select, group = Status)) +
    geom_bar(stat="identity", position = "dodge", alpha = 0.7, color="black") +
    scale_fill_viridis(discrete = bool, name = selcat) +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  
  fig <- ggplotly(p) 
  
  return(fig)
  
}


plot_radar_div <- function(pertab,pertabdiv){
  
  tabnew <- pertab[-nrow(pertab),-ncol(pertab)]
  tabnewmelt <- melt(tabnew, id.vars = 'Date')
  tabnewmelt$Status <- "Before-Divest"
  
  tabnewdiv <- pertabdiv[-nrow(pertabdiv),-ncol(pertabdiv)]
  tabnewmeltdiv <- melt(tabnewdiv, id.vars = 'Date')
  tabnewmeltdiv$Status <- "Divest"
  
  tabnewmeltall <- rbind(tabnewmelt,tabnewmeltdiv)
  
  p <- ggplot(tabnewmeltall, aes(x= Status, y=value, fill=variable, group = Status)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines"))  +
    facet_wrap(. ~ variable, scales="free_y", ncol = 3) 
  
  fig <- ggplotly(p)
  
  return(fig)
}

plot_performance_table_div <- function(pertab,pertabdiv){
  pertab <- pertab[-nrow(pertab),]
  pertab$Status <- 'Before-Divest'
  
  pertabdiv <- pertabdiv [-nrow(pertabdiv),]
  pertabdiv $Status <- 'Divest'
  
  pertaball <- rbind(pertab, pertabdiv)
  
  meltm <- melt(pertaball %>% dplyr::select(-Days), id.vars = c("Date","Status")) %>% `colnames<-`(c('Date','Status','Risk','Score'))
  
  p <- ggplot(meltm, aes(x= Date,y= Score, group = Status, fill=Status)) + 
    geom_area(alpha=0.5, position = "identity") +
    geom_line(size= 0.5, position = "identity") +
    geom_point(size=1, position = "identity") +
    scale_fill_viridis(discrete = TRUE, name = "Portfolio") +
    facet_wrap(~Risk, scales = "free_y", ncol = 2) +
    labs(x = "Date",
         y = "Weight") +
    theme_bw() +
    scale_x_discrete(breaks = everyother,) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 10),
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines"),
          legend.key.size = unit(4, 'cm'),
          legend.text = element_text(size=15),
          legend.title = element_text(size=17))
  fig <- ggplotly(p, width = 1000, height=1000)
  
  
  return(fig)
}

plot_fundamental_div <- function(w,w_div,found){
  common <- intersect(colnames(w),found$Ticker)
  w <- w[,c('Date',common ), drop = F]
  w_div <- w_div[,c('Date',common), drop = F]
  w_all <- rbind(w,w_div)
  #char_factor <- found[, sapply(found, class) == 'character', drop=FALSE] 
  num_factor <- found[, sapply(found, class) %in% c('numeric','integer'), drop=FALSE]
  
  #coverage_char <- apply(char_factor, 2, function(x) (1- sum(is.na(x))/length(x))*100)
  coverage_num <- apply(num_factor, 2, function(x) (1- sum(is.na(x))/length(x))*100)
  
  posw <- w_all[,-1]
  posw[posw < 0] <- 0 
  negw <- w_all[,-1]
  negw[negw >= 0] <- 0
  
  poswa <- NULL
  for(j in 1:ncol(num_factor)){
    poswa <- rbind(poswa,sapply(1:nrow(posw), function(i) {x <- num_factor[,j]; y <- posw[i,];
    x <- x[!is.na(x)]; y <- y[!is.na(x)]; sum(x*y)/sum(y)}))
  }
  poswa <- round(poswa,2) %>% `colnames<-`(as.character(rep(w$Date,2))) %>% `rownames<-`(names(coverage_num))
  
  meltpos <- rbind(cbind(melt(poswa[,1:nrow(w)]), 'Before-Divest') %>% `colnames<-`(c('Factor','Date','Score', 'Status')), cbind(melt(poswa[,(nrow(w)+1):(nrow(w_all))]),'Divest') %>% `colnames<-`(c('Factor','Date','Score', 'Status'))) 
  meltpos$Position <- 'Long'
  
  negwa <- NULL
  for(j in 1:ncol(num_factor)){
    negwa <- rbind(negwa,sapply(1:nrow(negw), function(i) {x <- num_factor[,j]; y <- negw[i,];
    x <- x[!is.na(x)]; y <- y[!is.na(x)]; sum(x*y)/sum(y)}))
  }
  negwa <- round(negwa,2) %>% `colnames<-`(as.character(rep(w$Date,2))) %>% `rownames<-`(names(coverage_num))
  
  meltneg <- rbind(cbind(melt(negwa[,1:nrow(w)]), 'Before-Divest') %>% `colnames<-`(c('Factor','Date','Score', 'Status')), cbind(melt(negwa[,(nrow(w)+1):(nrow(w_all))]),'Divest') %>% `colnames<-`(c('Factor','Date','Score', 'Status'))) 
  meltneg$Score <- gsub(NaN, 0, meltneg$Score)
  meltneg$Score <- as.numeric(meltneg$Score)
  meltneg$Position <- 'Short'
  
  meltplogt <- rbind(meltpos,meltneg)
  
  meltplogt$Status <- factor(meltplogt$Status, levels = c('Before-Divest','Divest'))
  
  p <- ggplot(meltplogt, aes(x = as.character(Date))) + 
    geom_bar(data = subset(meltplogt, Position == "Long"), 
             aes(y = Score, fill = Status), stat = "identity", position = position_dodge(), color="black") +
    geom_bar(data = subset(meltplogt, Position == "Short"), 
             aes(y = (-1)*Score, fill = Status), stat = "identity", position = position_dodge(), color="black") + 
    geom_hline(yintercept = 0,colour = "grey90") +
    facet_wrap(~Factor, scales = "free_y", ncol = 2, strip.position = 'right') +
    labs(x = "Date",
         y = "Score") +
    theme_bw() +
    scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines"))
  
  fig <- ggplotly(p)
  
  ppos <- ggplot(meltpos, aes(x= Status, y=Score, fill=Factor, group = Status)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    #geom_jitter(position=position_jitter(width=0.3, height=0.2), aes(colour=Factor), alpha=0.6) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    
    scale_fill_viridis(discrete = TRUE) +
    labs(x = " ",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          strip.text= element_text(size = 12, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) + 
    facet_wrap(. ~ Factor, scales="free_y", ncol = 2)
  
  figpos <- ggplotly(ppos) 
  
  pneg <- ggplot(meltneg, aes(x= Status, y=Score, fill=Factor, group = Status)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    #geom_jitter(position=position_jitter(width=0.3, height=0.2), aes(colour=Factor), alpha=0.6) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    
    scale_fill_viridis(discrete = TRUE) +
    labs(x = " ",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          strip.text= element_text(size = 12, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) + 
    facet_wrap(. ~ Factor, scales="free_y", ncol = 2)
  
  figneg <- ggplotly(pneg) 
  
  
  tabpos <- t(poswa[,(nrow(w)+1):(nrow(w_all))]) %>% data.frame() %>% rownames_to_column('Date')
  tabpos$Position <- 'Long'
  tabneg <- t(negwa[,(nrow(w)+1):(nrow(w_all))]) %>% data.frame() %>% rownames_to_column('Date')
  tabneg$Position <- 'Short'
  
  tabfig <- rbind(tabpos,tabneg)
  
  
  return(list(fig,figpos,figneg,tabfig))
}

diff_summary <- function(pertab,pertabdiv,tabfig,tabfigdiv,ly){
  diff_per <- 100*(pertabdiv[-nrow(pertabdiv),-c(1,ncol(pertabdiv))] - pertab[-nrow(pertab),-c(1,ncol(pertab))])/pertab[-nrow(pertab),-c(1,ncol(pertab))]
  diff_per$Date <- as.Date(pertab$Date[-nrow(pertab)])
  diff_fund <- 100*(tabfigdiv[,-c(1,ncol(tabfigdiv))] - tabfig[,-c(1,ncol(tabfig))])/tabfig[,-c(1,ncol(tabfig))]
  diff_fund$Date <- as.Date(tabfig$Date)
  
  tablechange <- merge(diff_per, diff_fund, by = 'Date')
  tablechange[,2:ncol(tablechange)] <- round(tablechange[,2:ncol(tablechange)],6)
  
  
  melttab <- melt(tablechange, id.vars = 'Date') %>% `colnames<-`(c('Date','Factor','Value'))
  
  if(is.na(ly)){ylim.set <- NULL}else{ylim.set <- c(-ly,ly)}
  
  boxchange <- ggplot(melttab, aes(x= Factor, y=Value, fill=Factor)) +
    geom_boxplot(alpha=0.7) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    scale_fill_viridis(discrete = TRUE) +
    coord_cartesian(clip = "off", ylim = ylim.set) +
    labs(x = " ",
         y = "Percentage of Relative Change") +
    geom_hline(yintercept = 0,colour = "black", linetype = "twodash", alpha = 0.5) +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 12)) 
  
  fig <- ggplotly(boxchange)
  return(list(tablechange,fig))
}

DTtable <- function(tab){
  return(DT::renderDataTable({tab}, 
                             selection = 'none', 
                             server= FALSE,
                             rownames = FALSE,
                             extensions = 'Buttons',
                             options = list(
                               paging = TRUE,
                               searching = TRUE,
                               fixedColumns = TRUE,
                               #autoWidth = TRUE,
                               ordering = TRUE,
                               dom = 'Bfrtip',
                               buttons = c('csv', 'excel'),
                               scrollX = TRUE, 
                               pageLength = 5
                             )))
}

multicomp <- function(div_dynamic,selcom){
  sel <- div_dynamic %>% select(Date, selcom, PORTNAME)
  colnames(sel) <- c('Date','Weight','Port')
  sel$Port <- factor(sel$Port, levels =  unique(sel$Port)) 
  p <- ggplot(sel, aes(x= Date, y = Weight, colour = Port, group= Port, fill = Port)) + 
    geom_bar(stat="identity", position = "dodge", alpha = 0.7, color="black") +
    #scale_fill_viridis(discrete = bool, name = selcat) +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "Date",
         y = "Weight") +
    theme_bw() +
    scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  fig <- ggplotly(p)
  return(fig)
}


sep_and_sum <- function(data){
  
  data_w <- data %>% select(-c('Date','PORTNAME'))
  
  pos <- data_w
  pos[pos < 0] <- 0
  pos_w <- rowSums(pos)
  
  neg <- data_w
  neg[neg >= 0] <- 0
  neg_w <- rowSums(neg)
  x <- data.frame(data$Date, pos_w, neg_w, data$PORTNAME)
  colnames(x) <- c('Date','Long','Short', 'PORTNAME')
  return(x)
}


plot_div_Sch_comp <- function(div_dynamic,found){
  
  divasset <- (found %>% dplyr::filter(Status == "Divest"))$Ticker
  divw <- div_dynamic[,c("Date", divasset,"PORTNAME")] %>% group_split(PORTNAME)
  divw <- divw %>% lapply(sep_and_sum) %>% bind_rows()
  
  invasset <- (found %>% dplyr::filter(Status == "Invest"))$Ticker
  invw <- div_dynamic[,c("Date", invasset,"PORTNAME")] %>% group_split(PORTNAME)
  invw <- invw %>% lapply(sep_and_sum) %>% bind_rows()
  
  
  divw$PORTNAME <- factor(divw$PORTNAME, levels = unique(div_dynamic$PORTNAME))
  invw$PORTNAME <- factor(invw$PORTNAME, levels = unique(div_dynamic$PORTNAME))
  
  
  p <- ggplot(divw, aes(x = Date)) + 
    geom_bar(data = divw %>% select(-Short), 
             aes(y = Long, fill =PORTNAME), position = "dodge", stat = "identity", color="black") +
    geom_bar(data = divw %>% select(-Long), 
             aes(y = Short, fill =PORTNAME), position = "dodge", stat = "identity", color="black") + 
    geom_hline(yintercept = 0,colour = "grey90") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "Date",
         y = "Sum of Weights") +
    theme_bw() +
    scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  
  fig1 <- ggplotly(p)
  
  
  p <- ggplot(invw, aes(x = Date)) + 
    geom_bar(data = invw %>% select(-Short), 
             aes(y = Long, fill =PORTNAME), position = "dodge", stat = "identity", color="black") +
    geom_bar(data = invw %>% select(-Long), 
             aes(y = Short, fill =PORTNAME), position = "dodge", stat = "identity", color="black") + 
    geom_hline(yintercept = 0,colour = "grey90") +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "Date",
         y = "Sum of Weights") +
    theme_bw() +
    scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  
  fig2 <- ggplotly(p)
  
  
  return(list(fig1,fig2))
  
}


compareplot <- function(hist_return,div_dynamic, found){
  
  list_port <- div_dynamic %>%  group_split(PORTNAME)
  nameport <- unique(div_dynamic$PORTNAME)
  
  pertab <- bind_rows(lapply(seq_along(list_port), function(i) all_performance_table(hist_return,list_port[[i]][,-ncol(list_port[[i]])])))
  pertab$Port <- factor(rep(nameport,unlist(lapply(list_port, function(x) nrow(x) + 1))), levels = nameport)
  
  
  pertabm <- melt(pertab) %>% filter(Date != 'Overall')
  
  p1 <- ggplot(pertabm, aes(x= Port, y=value, fill=variable, group = Port)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    facet_wrap(. ~ variable, scales="free_y", ncol = 2) +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = "",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 12),
          legend.position="none",
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) 
  
  fig1 <- ggplotly(p1,width = 500, height = 700) 
  
  pertabm2 <- pertabm  %>% `colnames<-`(c('Date','Status','Risk','Value'))
  
  p2 <- ggplot(pertabm2, aes(x= Date,y= Value)) + 
    geom_line(size= 0.5, position = "identity",aes(group = Status)) +
    guides(group = 'none') +
    geom_point(size=2, position = "identity", aes(shape=Status, fill=Status)) +
    scale_fill_viridis(discrete = TRUE, name = "Portfolio") +
    facet_wrap(~Risk, scales = "free_y", ncol = 2) +
    labs(x = "Date",
         y = "Weight") +
    theme_bw() +
    scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 12),
          strip.text= element_text(size = 12, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines"),
          legend.text = element_text(size=14),
          legend.key.size = unit(7, 'cm'),
          legend.title = element_text(size=12))+
    scale_x_discrete(breaks = everyother) 
  fig2 <- ggplotly(p2, width = 1000, height=900) 
  

  num_factor <- found[, sapply(found, class) %in% c('numeric','integer'), drop=FALSE]
  
  coverage_num <- apply(num_factor, 2, function(x) (1- sum(is.na(x))/length(x))*100)
  
  
  posw <- div_dynamic[,c(-1,-ncol(div_dynamic))]
  posw[posw < 0] <- 0 
  negw <- div_dynamic[,c(-1,-ncol(div_dynamic))]
  negw[negw >= 0] <- 0
  
  
  
  poswa <- NULL
  for(j in 1:ncol(num_factor)){
    poswa <- rbind(poswa,sapply(1:nrow(posw), function(i) {x <- num_factor[,j]; y <- posw[i,];
    x <- x[!is.na(x)]; y <- y[!is.na(x)]; sum(x*y)/sum(y)}))
  }
  poswa <- round(poswa,2) %>% `colnames<-`(div_dynamic$Date) %>% `rownames<-`(names(coverage_num))
  parti <- split(1:ncol(poswa), ceiling(1:ncol(poswa)/nrow(list_port[[1]])))
  meltpos <- bind_rows(lapply(seq_along(parti), function(i) {x <- melt(poswa[,parti[[i]]]); x$port <- nameport[i]; x})) %>% `colnames<-`(c('Factor','Date','Score', 'Port'))
  meltpos$Position <- 'Long'
  
  
  negwa <- NULL
  for(j in 1:ncol(num_factor)){
    negwa <- rbind(negwa,sapply(1:nrow(negw), function(i) {x <- num_factor[,j]; y <- negw[i,];
    x <- x[!is.na(x)]; y <- y[!is.na(x)]; sum(x*y)/sum(y)}))
  }
  negwa <- round(negwa,2) %>% `colnames<-`(div_dynamic$Date) %>% `rownames<-`(names(coverage_num))
  
  meltneg <- bind_rows(lapply(seq_along(parti), function(i) {x <- melt(negwa[,parti[[i]]]); x$port <- nameport[i]; x})) %>% `colnames<-`(c('Factor','Date','Score', 'Port'))
  meltneg$Position <- 'Short'
  
  meltplogt <- rbind(meltpos,meltneg)
  
  meltplogt$Port <- factor(meltplogt$Port, levels = nameport)
  
  p <- ggplot(meltplogt, aes(x = Date,y = Score, fill = Port)) + 
    geom_bar(data = subset(meltplogt, Position == "Long"), 
             aes(y = Score, fill = Port), stat = "identity", position = position_dodge(width = 0.4), color="black", width= 1.2, color="black") +
    geom_bar(data = subset(meltplogt, Position == "Short"), 
             aes(y = (-1)*Score, fill = Port), stat = "identity", position = position_dodge(width = 0.4), color="black", width= 1.2, color="black") + 
    geom_hline(yintercept = 0,colour = "grey90") +
    facet_wrap(~Factor, scales = "free_y", ncol = 1, strip.position = 'right') +
    labs(x = "Date",
         y = "Score") +
    theme_bw() +
    scale_fill_viridis(discrete = TRUE, name = "Portfolio") +
    scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 12),
          strip.text= element_text(size = 12, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines"),
          legend.key.size = unit(1.2, 'cm'),
          legend.text = element_text(size=10),
          legend.title = element_text(size=14))+
    scale_x_discrete(breaks = everyother) 
  
  fig <- ggplotly(p,width = 1000, height=1000) 
  
  meltpos$Port <- factor(meltpos$Port, levels = nameport)
  
  ppos <- ggplot(meltpos, aes(x= Port, y=Score, fill=Factor, group = Port)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    facet_wrap(. ~ Factor, scales="free_y", ncol = 1, strip.position = 'right') +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = " ",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 12),
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) 
  
  figpos <- ggplotly(ppos, width = 500, height = 700) 

  meltneg$Score[is.nan(meltneg$Score)] <- 0
  meltneg$Port <- factor(meltneg$Port, levels = nameport)
  
  pneg <- ggplot(meltneg, aes(x= Port, y=Score, fill=Factor, group = Port)) +
    geom_boxplot(alpha=0.7) +
    geom_violin(width=1.4, alpha=0.3) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    facet_wrap(. ~ Factor, scales="free_y", ncol = 1, strip.position = 'right') +
    scale_fill_viridis(discrete = TRUE) +
    labs(x = " ",
         y = "Score") +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none", axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 12),
          strip.text= element_text(size = 10, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) 
  
  figneg <- ggplotly(pneg, width = 500, height = 700) 
  
  
  tabf <- rbind(meltneg,meltpos)
 
  tabfn <- spread(tabf,Factor,Score) %>% dplyr::arrange(Port,Position,Date) 
  
  return(list(pertab,tabfn,fig1,fig2,fig,figpos,figneg))
}


plot_div_Sch <- function(w,found, Schedule, div_w){
  
  divasset <- (found %>% dplyr::filter(Status == "Divest"))$Ticker
  divw <- w[,divasset, drop = F]
  divestsum <- lapply(sep_pos_neg(divw),rowSums) %>% bind_cols() %>% as.data.frame(check.names = FALSE) %>% cbind(w$Date) %>% `colnames<-`(c('Long','Short', 'Date')) %>% melt(id.vars = 'Date') %>% `colnames<-`(c('Date','Position','Weight'))
  divestsum$Status <- 'Before-Divest'
  
  
  divestsum$Bound <- c(Schedule$Bound,-(Schedule$Bound))
  
  
  invasset <- (found %>% dplyr::filter(Status == "Invest"))$Ticker
  invw <- w[,invasset]
  investsum <- lapply(sep_pos_neg(invw),rowSums) %>% bind_cols() %>% as.data.frame(check.names = FALSE) %>% cbind(w$Date) %>% `colnames<-`(c('Long','Short','Date')) %>% melt(id.vars = "Date") %>% `colnames<-`(c('Date','Position','Weight'))
  investsum$Status <- 'Before-Divest'
  
  
  divwaf <- div_w[,divasset, drop = F]
  divestwafsum <- lapply(sep_pos_neg(divwaf),rowSums) %>% bind_cols() %>% as.data.frame(check.names = FALSE) %>% cbind(w$Date) %>% `colnames<-`(c('Long','Short','Date')) %>% melt(id.vars = "Date") %>% `colnames<-`(c('Date','Position','Weight'))
  divestwafsum$Status <- 'Divest'
  
  
  invwaf <- div_w[,invasset, drop = F]
  investafsum <- lapply(sep_pos_neg(invwaf),rowSums) %>% bind_cols() %>% as.data.frame(check.names = FALSE) %>% cbind(w$Date) %>% `colnames<-`(c('Long','Short','Date')) %>% melt(id.vars = "Date") %>% `colnames<-`(c('Date','Position','Weight'))
  investafsum$Status <- 'Divest'
  
  
  melt_frame_div <- bind_rows(divestsum,divestwafsum)
  melt_frame_inv <- bind_rows(investsum,investafsum)
  
  melt_frame_div$Status <- factor(melt_frame_div$Status, levels = c('Before-Divest','Divest'))
  melt_frame_inv$Status <- factor(melt_frame_inv$Status, levels = c('Before-Divest','Divest'))
  
  
  p <- ggplot(melt_frame_div, aes(x = as.character(Date))) + 
    geom_bar(data = subset(melt_frame_div, Position == "Long"),
             aes(y = Weight, fill =Status), stat = "identity", position = position_dodge(), color="black") +
    geom_bar(data = subset(melt_frame_div, Position == "Short"),
             aes(y = Weight, fill =Status), stat = "identity", position = position_dodge(), color="black") +
    geom_hline(yintercept = 0,colour = "grey90") +
    geom_line(data = subset(divestsum, Position == "Long"),
              aes(y = Bound, group = 1), color="black", size = 0.7) +
    geom_line(data = subset(divestsum, Position == "Short"),
              aes(y = Bound, group = 1), color="black", size = 0.7) +
    labs(x = "Date",
         y = "Sum of Weights") +
    theme_bw() +
    
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
  
  fig1 <- ggplotly(p)
  
  p <- ggplot(melt_frame_inv %>% arrange(desc(Weight)), aes(x = Date)) + 
    geom_bar(data = subset(melt_frame_inv, Position == "Long"),
             aes(y = Weight, fill =Status), stat = "identity", position = position_dodge(), color="black") +
    geom_bar(data = subset(melt_frame_inv, Position == "Short"),
             aes(y = Weight, fill =Status), stat = "identity", position = position_dodge(), color="black") +
    #scale_fill_manual(values = scales::viridis_pal()(10)[c(3,9)]) +
    geom_hline(yintercept = 0,colour = "grey90") +
    labs(x = "Date",
         y = "Sum of Weights") +
    theme_bw() +
    #scale_x_discrete(breaks = everyother) +
    theme(text = element_text(family = 'Fira Sans'),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) 
  
  
  fig2 <- ggplotly(p)
  
  
  return(list(fig1,fig2))
  
}


diff_summary_mul <- function(pertab,tabfn,ben.port,ly){
  name.port <- unique(pertab$Port)
  pertab$Port <- factor(pertab$Port, levels = name.port)
  list.perf <- pertab %>% dplyr::filter(Date != 'Overall')%>% group_split(Port)
  list.att <- tabfn %>% group_split(Port)
  list.att <- lapply(list.att, function(x) {y <- x %>% group_split(Position); 
  y[[1]][,sapply(y[[1]], class) %in% c('numeric','integer')] + y[[2]][,sapply(y[[2]], class) %in% c('numeric','integer')]} )
  ben.index <- which(ben.port %in% name.port)
  ben.index <- c(ben.index,length(list.perf)+1)
  rem.port <- setdiff(name.port,ben.port)
  
  dif.perf <- list()
  dif.att <- list()
  d <- 1
  for(i in 1:(length(ben.index)-1)){
    for(j in (ben.index[i]+1):(ben.index[i+1]-1)){
      #perf
      ben.perf.dum <- list.perf[[ben.index[i]]][,sapply(list.perf[[ben.index[i]]], class) %in% c('numeric','integer')] 
      perf.dum <-list.perf[[j]][,sapply(list.perf[[j]], class) %in% c('numeric','integer')]
      re.perf <- 100*(perf.dum - ben.perf.dum)/ben.perf.dum
      re.perf[re.perf== 'NaN'] <- 0
      re.perf$Port <- rem.port[d]
      dif.perf <- append(dif.perf,list(re.perf))
      ben.att.dum <- list.att[[ben.index[i]]][,sapply(list.att[[ben.index[i]]], class) %in% c('numeric','integer')] 
      att.dum <-list.att[[j]][,sapply(list.att[[j]], class) %in% c('numeric','integer')]
      re.att <- 100*(att.dum - ben.att.dum)/ben.att.dum
      re.att[re.att== 'NaN'] <- 0
      dif.att <- append(dif.att,list(re.att))
      d <- d + 1
    }
  }
  
  dif.perf.tab <-  bind_rows(dif.perf) %>% dplyr::select(-Days)
  dif.att.tab <- bind_rows(dif.att)
  final.tab <- cbind(dif.perf.tab,dif.att.tab)
  final.tab$Port <- factor(final.tab$Port, levels = name.port)
  melttab <- melt(final.tab, id.vars = 'Port') %>% `colnames<-`(c('Port','Factor','Value'))
  
  if(is.na(ly)){ylim.set <- NULL}else{ylim.set <- c(-ly,ly)}
  
  boxchange <- ggplot(melttab, aes(x= Factor, y=Value, fill=Factor)) +
    geom_boxplot(alpha=0.7) +
    stat_summary(fun.y=mean, geom="point", shape= "*", size=0.8, color="white", fill="white") +
    scale_fill_viridis(discrete = TRUE) +
    coord_cartesian(clip = "off", ylim = ylim.set) +
    facet_wrap(. ~ Port, strip.position = 'right', ncol = 1) +
    labs(x = " ",
         y = "Percentage of Relative Change") +
    geom_hline(yintercept = 0,colour = "black", linetype = "twodash", alpha = 0.5) +
    theme_bw() +
    theme(text = element_text(family = 'Fira Sans'),
          legend.position="none",
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 15),
          strip.text= element_text(size = 15, face = "bold" ),
          strip.placement = "outside",
          strip.background = element_blank(),
          panel.spacing.y = unit(1, "lines")) 
  
  fig <- ggplotly(boxchange, width = 1000, height=1000)
  Date <- rep(unique(tabfn$Date), length(name.port)-1)
  return(list(cbind(Date,final.tab),fig))
}

pmr <- function(portreturn,tau){
  x <- sapply(seq_along(portreturn), function(i) if (i < tau) NA else mean(portreturn[i:(i-tau+1)]))
  return(tail(x, length(portreturn) - tau + 1))
}

pmrcum <- function(portreturn,tau){
  x <- sapply(seq_along(portreturn), function(i) if (i < tau) NA else sum(portreturn[i:(i-tau+1)]))
  return(tail(x, length(portreturn) - tau + 1))
}


prisk <- function(portreturn,tau){
  x <- sapply(seq_along(portreturn), function(i) if (i < tau) NA else sd(portreturn[i:(i-tau+1)]))
  return(tail(x, length(portreturn) - tau + 1))
}


sharpe <- function(portreturn,tau){
  x <- sapply(seq_along(portreturn), function(i) if (i < tau) NA else (mean(portreturn[i:(i-tau+1)])-0)/sd(portreturn[i:(i-tau+1)]))
  return(tail(x, length(portreturn) - tau + 1))
}


pVaR <- function(portreturn,tau,conf){
  x <- sapply(seq_along(portreturn),function(i) if (i < tau) NA else quantile(portreturn[i:(i-tau+1)], conf))
  return(tail(x, length(portreturn) - tau + 1))
}


MDD <- function(portreturn,tau){
  x <- sapply(seq_along(portreturn), function(i) if (i < tau) NA else (min(portreturn[i:(i-tau+1)])-max(portreturn[i:(i-tau+1)]))/(max(portreturn[i:(i-tau+1)])))
  return(tail(x, length(portreturn) - tau + 1))
}


SR <- function(portreturn,tau){
  x <- sapply(seq_along(portreturn), function(i) if (i < tau) NA else (mean(portreturn[i:(i-tau+1)]) - 0)/sqrt(((1/(tau-1))*sum((portreturn[i:(i-tau+1)]-mean(portreturn[i:(i-tau+1)]))^2*((portreturn[i:(i-tau+1)]- 0) < 0)))))
  x <- tail(x, length(portreturn) - tau + 1)
  x[abs(x) > 5] <- NA
  return(x)
}

agg.perf <- function(Port_Return,tau,date){
  Date <- tail(date,length(date) - tau+1)
  Arg_Return <- pmr(Port_Return,tau)
  Arg_Cumsum <- pmrcum(Port_Return, tau)
  Arg_Sd <- prisk(Port_Return, tau)
  Arg_Sharpe <- sharpe(Port_Return, tau)
  Arg_VaR <- pVaR(Port_Return, tau, 0.05) %>% as.vector()
  Arg_MDD <- MDD(Port_Return,tau)
  Arg_SR <- SR(Port_Return,tau)
  dat <- base::as.data.frame(list(return = Arg_Return, cumsum = Arg_Cumsum, sd = Arg_Sd, sharpe = Arg_Sharpe, var = Arg_VaR, mdd = Arg_MDD, sortino = Arg_SR))
  colnames(dat) <- c('Return','Cumulative Return','Volatility','Sharpe','VaR','Max Drawdown','Sortino')
  dat[!is.finite(as.matrix(dat))] <- NA_real_
  return(cbind(Date,dat))
}


map_index <- function(index_choice_input){
  index_country <-  (all.tick %>% dplyr::filter(Index == index_choice_input))$Country %>% unique()
  World$color <-  as.integer(World$name==index_country)
  World$color[World$color == 0] <- NA
  World$con <- World$name
  World$con[World$con != index_country] <- NA
  p <- tm_shape(World) +
    tm_borders(lwd = 1) +
    tm_text("con", size = 1) +
    tm_polygons("color", alpha = 0.7, legend.show = FALSE, border.col = , style="cont", n=2, group = "Countries", colorNA = 'gray') +
    tm_layout(bg.color = "skyblue", inner.margins = c(0, .02, .02, .02))
  
  tack <- unlist((all.tick %>% filter(Index == index_choice_input))$Ticker, use.names =  F)
  return(list(p,tack))
}

NA_heatmap <- function(df){
  dfn <- df[,-1]
  dfn  <- dfn  %>%
    mutate_all(~ifelse(is.na(.), 0, 1))
  return(plot_ly(x = colnames(df[,-1]), y = df[,1], z = as.matrix(dfn), type = "heatmap",
                 colors = c("0" = "#440154FF", "1" = "#20A486FF")))
}


NA_handle <- function(df, method){
  df <- column_to_rownames(df, "Date")
  if(method == 0){
    df_clean <- na.omit(df)
  }else if(method == 1) {
    df[is.na(df)] <- 0
    df_clean <- df
  }else{
    df_clean <- df
    for (col_name in names(df_clean)) {
      df_clean[[col_name]] <- na.approx(df[[col_name]], rule = 2)
    }
  }
  return(rownames_to_column(df_clean,'Date')) 
}

as.data.frame <- function(x, ...) {
  base::as.data.frame(x, check.names = FALSE, ...)
}

data(World)
shiny::addResourcePath("Materials", "Materials")
all.tick <- read_csv("Materials/update_suggest.csv")
tidy.tick <- all.tick %>% select(Country, Index) %>% distinct(Country, Index, .keep_all = TRUE) %>% mutate(paste0(Index, " (",Country,")")) %>% `colnames<-`(c("Country", "Index", "CwithI"))
index_choice <- as.list(tidy.tick$Index) %>% `names<-` (c(tidy.tick$CwithI))

main_port <- c()
div_stock <- NULL
inv_stock <- NULL
rebalancedate <- NULL
ticker_rec <- "NVDA"
Carbon <- c(29884383.57/21, 16488511.67/15, 6951694.12/24, 3572568.61/45, 2566298.00/13, 2539331.17/24, 1384162.29/41, 618047.76/48, 390973.88/24, 337598.75/39, 147601.10/38)
Sector <- c('Utilities','Energy','Basic Materials','Industrials','Communication Services','Consumer Defensive','Consumer Cyclical','Technology','Real Estate','Healthcare','Financial Services')
carbon_table <- as.data.frame(Carbon,Sector, check.names = FALSE)

file1_Status <- NULL
file2_Historical <- NULL
file3_Weight <- NULL
file4_Schedule <- NULL

file5_Weight_Div <- NULL

file6_Div_Dynamic <- NULL
file7_Attribute <- NULL
file8_Return <- NULL

validcol <- c("red", "yellow", "aqua", "blue", "light-blue", "green", "navy", "teal", "olive", "lime", "orange", "fuchsia", "purple", "maroon", "black")

options(shiny.sanitize.errors = FALSE)

source("guide/guide.R", local = TRUE, encoding = "UTF-8")
source("guide/oil.R", local = TRUE, encoding = "UTF-8")
source("guide/analysis.R", local = TRUE, encoding = "UTF-8")
ui <- dashboardPage(
  dashboardHeader(title = shinyDashboardLogo(
    theme = "blue_gradient",
    boldText = "DivFolio",
    mainText = "App",
    badgeText = "v. Beta"
  )),
  dashboardSidebar(
    sidebarMenu(
      menuItem("หน้าแรก", tabName = "welcome", icon = icon("door-open")),
      menuItem("คู่มือภาษาไทย", tabName = "userguide", icon = icon("folder-plus")),
      menuItem("วิเคราะห์พอร์ต", tabName = "div", icon = icon("tree")),
      menuItem("ทีมผู้พัฒนา", tabName = "about_us", icon = icon("user-plus"))
    )
  ),
  dashboardBody(
    shinyDashboardThemes(
      theme = "blue_gradient"
    ),
    tags$script(async = NA, src = "https://mathjax.rstudio.com/latest/MathJax.js?config=TeX-AMS-MML_HTMLorMML"),
    tags$div(HTML("<script type='text/x-mathjax-config' >
            MathJax.Hub.Config({
            tex2jax: {inlineMath: [['$','$']]}
            });
            </script >
            ")),
    tags$link(rel = "stylesheet", href = "portfolio-ui/analysis.css"),
    tags$script(src = "portfolio-ui/analysis.js"),
    useShinyFeedback(),
    use_noty(),
    tags$style(type="text/css",
               ".shiny-output-error { visibility: hidden; }",
               ".shiny-output-error:before { visibility: hidden;}",
               ".shiny-output-error:after {visibility: hidden;}"
    ),
    
    tabItems(
      tabItem(tabName = "welcome",
              h2("DivFolio · การจัดพอร์ตเพื่อการเงินสีเขียว"),
              p("ถ้ากองทุนต้องลดการลงทุนในธุรกิจที่ใช้เชื้อเพลิงฟอสซิล จะลดทันทีหรือทยอยลด แล้วเงินที่ย้ายไปอยู่ในหุ้นอื่นจะเปลี่ยนความเสี่ยงและผลตอบแทนอย่างไร"),
              tags$button(id="oilHome",type="button",class="btn btn-primary",disabled=NA,"เริ่มไกด์ · ขายหุ้นน้ำมันเทียบกับไม่ขาย →"),
              tags$ul(
                tags$li("กำหนดกลุ่มหุ้นที่ต้องการลดการลงทุน และกลุ่มที่จะรับเงินไปลงทุนต่อ"),
                tags$li("เปรียบเทียบพอร์ตเดิมกับพอร์ตที่ปรับแล้วบนข้อมูลย้อนหลังช่วงเดียวกัน"),
                tags$li("ดูทั้งผลตอบแทน ความเสี่ยง และคุณลักษณะของพอร์ต เช่น คะแนนความเสี่ยง ESG หรือความเข้มข้นของการปล่อยคาร์บอน")
              ),
              h3("เหตุผลที่ต้องดูหลายตาราง"),
              p("ตัวอย่างในบทความใช้หุ้นอังกฤษ 11 ตัว เมื่อย้ายเงินจากกลุ่มพลังงานและสาธารณูปโภคไปยังกลุ่มสุขภาพ ความเสี่ยงด้านสิ่งแวดล้อมลดลง แต่ด้านสังคมและธรรมาภิบาลแย่ลงจนคะแนนรวมแย่ลงด้วย นี่เป็นผลเฉพาะกรณีที่ผู้เขียนศึกษา"),
              p("เปิดเมนูคู่มือภาษาไทยเพื่อดูว่าตารางแต่ละชุดเกี่ยวข้องกันอย่างไร บนจอเล็กให้กด ☰ มุมซ้ายบน"),
              h3("ที่มาของ DivFolio"),
              p("ฉบับภาษาไทยนี้ดัดแปลงเพื่อการศึกษาจาก ",
                a("QuantFILab/Divfolio", href="https://github.com/QuantFILab/Divfolio", target="_blank"),
                " โดยเพิ่มไกด์ ตัวอย่างหุ้น 12 ตัว และแบบจำลองค่าซื้อขาย"),
              p("งานวิจัยต้นฉบับโดย Pasin Marupanthorn, Gareth W. Peters, Eric D. Ofosu-Hene, Christina S. Nikitopoulos และ Kylie-Anne Richards (2024) · Annals of Actuarial Science, 18(2), 379–422"),
              a("อ่านบทความ DivFolio ฉบับตีพิมพ์", href = "https://www.cambridge.org/core/journals/annals-of-actuarial-science/article/divfolio-a-shiny-application-for-portfolio-divestment-in-green-finance-wealth-management/80986512D29D1D2D3CDD7ADEB2FE0428", target = "_blank")

      ),
      tabItem(tabName = "userguide",
              h2("คู่มือวิเคราะห์พอร์ต"),
              p("ขั้น 1–5 คือกระบวนการหลัก ข้อ 6–8 เป็นเครื่องมือเสริมในเมนูวิเคราะห์พอร์ต กด ☰ เพื่อเปิดเมนูบนจอเล็ก"),
              h3("อ่านตารางจากซ้ายไปขวา"),
              tags$ol(
                tags$li("รายชื่อและสถานะ (F1) บอกว่าใครอยู่กลุ่มไหน Invest คือกลุ่มรับเงินเพิ่ม Divest คือกลุ่มที่จะจำกัดน้ำหนัก การติดป้ายยังไม่ทำให้เกิดการขาย"),
                tags$li("ผลตอบแทน (F2) แต่ละแถวคือวัน แต่ละคอลัมน์คือหุ้น ค่า 0.01 หมายถึงบวก 1% ในวันนั้น"),
                tags$li("น้ำหนักพอร์ตเดิม (F3) แต่ละแถวคือรอบปรับพอร์ต ค่า 0.10 หมายถึง 10% ของมูลค่าพอร์ต ค่าติดลบหมายถึงสถานะขายชอร์ต"),
                tags$li("ตารางลดการลงทุน (F4) ค่า Bound คือเพดานของกลุ่มที่จะลดในรอบนั้น เช่น ถือรวม 40% เมื่อเพดานอยู่ที่ 30% ต้องลด 10 จุดเปอร์เซ็นต์ หากถือเพียง 20% ก็ไม่ต้องลด"),
                tags$li("ตารางเปรียบเทียบ (F5) รวมสัดส่วนหลายแผนไว้ด้วยกัน ดูชื่อแผนที่ PORTNAME แล้วเทียบผลบนวันเดียวกัน")
              ),
              p("ตารางความเสี่ยงแยกตามรอบปรับพอร์ต แถว Overall คำนวณจากผลตอบแทนรายวันตลอดช่วง Return คือค่าเฉลี่ยรายวัน ส่วน Return.cumulative คือผลตอบแทนทบต้น Volatility คือความผันผวน และ MDD คือการลดลงมากที่สุดจากยอดก่อนหน้า"),
              h3("วิธีใช้เครื่องมือ"),
              tags$ol(lapply(thai_steps, tags$li)),
              p("ESG คือสิ่งแวดล้อม สังคม และการกำกับดูแล คะแนนความเสี่ยง ESG ที่ต่ำหมายถึงความเสี่ยงที่ยังไม่ได้จัดการน้อยลง ส่วน NA หมายถึงไม่มีข้อมูล"),
              h3("เอกสารต้นฉบับภาษาอังกฤษ"),

              tabBox(width = 12,
                     tabPanel(title = "Introduction",
                              tags$div(
                                tags$ul(
                                  HTML("As awareness of the global warming problem, many countries, institutions, and agents are willing to move toward a more sustainable economy. Similarly to the financial and investment sector, sustainability trends are becoming more necessary. In the asset management industry, a debate has arisen over how to most effectively incentivize corporations and encourage private sector initiatives that will actively induce decision making to reduce environmental impact and drive change in positive mitigation strategies for reducing carbon emissions, the primary cause of climate change. These movements and activities are sometimes referred to as divestment strategies from fossil fuels. Investors and asset managers are urged to liquidate their holdings in companies classified as non-compliant or with poor performance on the environmental component of environmental social governance or ESG ratings, which reflect compliance with current best practices addressing carbon emissions. Not only does divestment deprive fossil fuel businesses of funding to promote change, but it is also a prudent business move for ESG reporting with long-term viability in the spotlight. If the cost of capital increases or refinancing becomes prohibitively expensive or simply unavailable, the valuations of carbon-intensive enterprises will be impacted, and they may become unviable. <br><br> 
                                       <b>Divfolio</b> is a software developed in R shiny environment that offers portfolio analytic related to divestment. The tool offers a comparison of the risk profiles, ESG scores, and customized attributes of portfolios before and after divestment based on the simulation using historical data as well as advanced options such as assessing stability of portfolio via clustering and correlation structure. The tool is useful for investigating the impact of divestment on portfolio performance in multidimensional views. The idea of the divestment methodology is given in our paper, <b>Mechanisms to Incentivise Fossil Fuel Divestment and Implications on Portfolio Risk and Returns</b>,  available on SSRN. The tool also benefits the general purpose of portfolio performance comparison, especially in ESG investing and sustainable investing. Users can customize the attributes of comparable portfolios by uploading prepared CSV files instead of generating portfolios on the tool."),
                                  a("See our paper here", href = "https://papers.ssrn.com/sol3/papers.cfm?abstract_id=4131449", target="_blank"),
                                  img(src = 'Materials/paperssrn.png',height="70%", width="70%")
                                )
                              )
                     ),
                     tabPanel(title = "Workflow",
                              box(
                                title = h4("Workflow"),   
                                HTML("DivFolio App tool comprises two core components as will be detailed in the panels below. The first component involves a set of sequential STEPs that users undertake consisting of STEP 1 through to STEP 5, which must be performed sequentially. The second component involves a collection of three independent optional STEPs that can be performed individually. For the optional steps, so long as the user has the relevant data prepared in CSV format already, for instance as output from STEPS 1 to 5 in Component 1, then they can upload this directly into any of the STEPS in Component 2 instead of generating them again from the tool. The uploaded files are required to be in a specific format, described in the section <b>Types of Uploading Files, at the end of this page</b>. Uploading the files is recommended as it will speed up the process significantly and avoid blocking due to too frequent calling data via API.<br>"),
                                img(src = 'Materials/daig.jpg',height="75%", width="75%", align = 'center'),
                                tags$br(""),
                                tags$li(HTML("<b>Step 1: Asset Performance Investigation</b> <br>
                                                This STEP is used for developing a list of potential portfolio assets. The user can view ESG data, accounting ratios, candlestick charts, and a summary of asset risk profiles in multiple periods. The tool allows users to investigate the performance of assets and add them to portfolio in STEP 2 that will display them. If a user already possesses a list of possible assets, Users can skip this step and go to STEP 2.")),
                                tags$li(HTML("<b>Step 2: Selecting Divestable and Investable Assets</b> <br>
                                                This STEP is used for assigning the investment status to the selected assets, either 'invest' or 'divest'. Users can download the companies and ESG information from the tickers in STEP 1. The tool allows two modes of divestment asset selection: manually where the users selects assets to divest based on their expert opinion or automatically where a quantile ranking based method is used to select divestment assets by the quantile of their current ESG score. The comparison of the percentage of change in ESG scores or/and other attributes is given.")),
                                tags$li(HTML("<b>Step 3: Batching Historical Data</b> <br>
                                                 This step is used for generating the time series of the daily price of assets. The tool will import the tickers in STEP 2 to receive the daily price data via API to calculate returns. The table of the return of each asset is given in this part as well as the distribution of the risk profiles in the comparable boxplots.")),
                                tags$li(HTML("<b> Step 4: Constructing Investment Portfolio</b> <br>
                                                This step is used for generating the portfolio weights from the returns obtained in STEP 3 as well as to illustrate the portfolio performance. There are five options of portfolio weight available. The tool will calculate the weighted ESG scores or attributes and risk profiles of the portfolio over time.  Those results are displayed by the tables, the plot of time series, and distribution boxplots.")),
                                tags$li(HTML("<b> Step 5: Divestment</b> <br>
                                                This STEP is used for generating the divestment schedule - sequence of limit of the investment weights for divestable assets at a given time. The tool will import the return and the portfolio weight  from STEP 3 and STEP 4 to generate investment weight of divested portfolio that the assets in divesting list from the portfolio according to the divestment schedule. The divestment strategy is to allocate capital from the divestable assets to the investable assets proportionally to their original weights. The full details of the divestment strategy can be found in the paper; :
Marupanthorn, Pasin and Sklibosios Nikitopoulos, Christina and Ofosu-Hene, Eric and Peters, Gareth and Richards, Kylie-Anne and Richards, Kylie-Anne, Mechanisms to Incentivise Fossil Fuel Divestment and Implications on Portfolio Risk and Returns (June 8, 2022). Available at SSRN: https://ssrn.com/abstract=4131449 or http://dx.doi.org/10.2139/ssrn.4131449. The comparison of performances to the non-divest portfolio will be given in the STEP 5.")),
                                tags$li(HTML("<b> Option I: Multiple Portfolios Comparison </b> <br>
                                                 This optional STEP is used for analysis and comparing the performance of many portfolios. The results in this STEP are similar to STEP 5 but in comparison to more than two portfolios. Generally, it can be used for comparing any portfolio, not limited to divestment.")),
                                tags$li(HTML("<b> Option II: Stability Analysis via Clustering </b> <br>
                                                 This optional STEP is used for investigating the stability of portfolio performance. We employ the clustering algorithm, namely Clustering Large Applications or CLARA, an approximate extension of k-medoids methods to achieve stability investigation. Portfolios that have similar relative behavior will belong to the same cluster over time. The features used in clustering were: return, cumulative return, volatility, sharpe ratio, value at risk, max drawdown, and sortino.")),
                                tags$li(HTML("<b> Option III: Graph Structure Correlation Analysis </b> <br>
                                                 This optional STEP is used for investigating the correlation structure of the assets in portfolios using graph LASSO. This function is suitable for studying the dynamic correlation structure of portfolios and comparison of their diversification as portfolio dynamically evolves, for instance as divestment is progressively performed on different sets of assets.")
                                ),
                                id = "mybox",
                                collapsible = TRUE,
                                collapsed = TRUE,
                                closable = TRUE,
                                width = 13
                              ),
                              
                              box(
                                title = h4("Types of Uploading Files"),
                                tags$li(HTML("<i class='fa-solid fa-file fa-xl' style = 'color:#0072B2;'></i> <b>F0</b>; List of tickers and, optional, their investment statuses. The file requires; <br>
                                               i) a compulsory column of the name 'Ticker', consisting of ticker of all potential assets, and <br>
                                               ii) an optional column of the name 'Status', containing the investment status either 'Invest' or 'Divest'.")),
                                img(src = 'Materials/file0.png'),
                                #tags$br(""),
                                hr(),
                                tags$li(HTML("<i class='fa-solid fa-file fa-xl' style = 'color:#0072B2;'></i> <b>F1</b>; List of tickers, their investment statuses, and some numerical attributes. The file requires; <br>
                                              i) a compulsory column of the name 'Ticker', consisting of ticker of all potential assets, and <br>
                                              ii) a compulsory column of the name 'Status', containing the investment status either 'Invest' or 'Divest', and <br>
                                              iii) at least one columns of any name that contain numerical attributes of the asset.")),
                                img(src = 'Materials/file1.png'),
                                #tags$br(""),
                                hr(),
                                tags$li(HTML("<i class='fa-solid fa-file fa-xl' style = 'color:#0072B2;'></i> <b>F2</b>; The table of assets return. The file requires; <br>
                                              i) a compulsory column of the name 'Date', consisting of dates in the form 'year-month-date', and <br>
                                              ii) other columns that are named by the tickers, containing the return of each asset over time.")), 
                                img(src = 'Materials/file2.png'),
                                hr(),
                                tags$li(HTML("<i class='fa-solid fa-file fa-xl' style = 'color:#0072B2;'></i> <b>F3</b>; The table of portfolio weight. The file requires; <br>
                                              i) a compulsory column of the name 'Date', containing dates of portfolio rebalancing in the form 'year-month-date', and <br>
                                              ii) other columns that are named by the tickers, containing the investment weights of each asset over time.")),
                                img(src = 'Materials/file3.png'),
                                hr(),
                                tags$li(HTML("<i class='fa-solid fa-file fa-xl' style = 'color:#0072B2;'></i> <b>F4</b>; The table of divestment schedule. The file requires; <br>
                                              i) a compulsory column of the name 'Date', containing dates of portfolio rebalancing in the form 'year-month-date', and <br>
                                              ii) a compulsory column of the name 'Bound', containing the sequence of limit of the investment weight of the divestable assets.")),
                                img(src = 'Materials/file4.png'),
                                hr(),
                                tags$li(HTML("<i class='fa-solid fa-file fa-xl' style = 'color:#0072B2;'></i> <b>F5</b>; The table of portfolio weight with multiple portfolios. The file requires; <br>
                                              i) a compulsory column of the name 'Date', containing dates of portfolio rebalancing in the form 'year-month-date', and <br>
                                              ii) a compulsory column of the name 'PORTNAME', containing any name of portfolio as the label for separating data by portfolio type, and
                                              iii) other columns that are named by the tickers, containing the investment weights of each asset over time.")),
                                img(src = 'Materials/file5.png'),
                                hr(),
                                tags$li(HTML("<i class='fa-solid fa-file fa-xl' style = 'color:#0072B2;'></i> <b>F6</b>; List of tickers and their investment statuses. The file requires; <br>
                                               i) a compulsory column of the name 'Ticker', consisting of ticker of all potential assets, and <br>
                                               ii) compulsory column of the name 'Status', containing the investment status either 'Invest' or 'Divest'.")),
                                img(src = 'Materials/file6.png'),
                                hr(),
                                id = "mybox",
                                collapsible = TRUE,
                                collapsed = TRUE,
                                closable = TRUE,
                                width = 13
                              )
                     ),
                     
                     tabPanel(title = "Packages and Dependency",
                              img(src = 'Materials/dependency.png',align = 'center'),
                              "The application was built under R version 4.1.2",
                              includeHTML('Materials/example.html')
                     )
              )
      ),
      
      tabItem(tabName = "div",
              oil_ui(),
              tabBox(width = 12,
                     tabPanel(title = "1 หุ้น",
                      portfolio_step(1, "เพิ่มหุ้นเข้าพอร์ต",
                        div(class="step-tools", tags$button(type="button",id="fillTickers",
                              `data-symbols`=paste(oil_symbols,collapse=", "),"กรอกตัวอย่าง 12 ตัว")),
                        textInput("ticker_sel", "ชื่อย่อหุ้น · คั่นด้วยจุลภาคหรือเว้นวรรค", "", width="100%", placeholder="เช่น XOM, CVX, SHEL"),
                        actionButton("add", "เพิ่มหุ้น", class="run-step"),
                        div(class="step-result", h4("หุ้นในพอร์ต"),verbatimTextOutput("verb"))
                      ),
                      tags$details(class="portfolio-more", tags$summary("ดูข้อมูลรายบริษัทและคะแนน ESG ออนไลน์"),
                              fixedRow(
                                column(1,
                                       dropdown(textInput("ticker", tags$span("ชื่อย่อหุ้น", bsButton("comtick", label = "", icon = icon("info"), style = "info", size = "extra-small")), "NVDA"),
                                                bsPopover(
                                                  id = "comtick",
                                                  title = "รายละเอียดเพิ่มเติม",
                                                  content = paste0(
                                                    "The ticker is required in ",
                                                    a("Yahoo Finance format", href = "https://finance.yahoo.com/", target="_blank")
                                                  ),
                                                  placement = "right",
                                                  trigger = "focus",
                                                  options = list(container = "body")),
                                                
                                                style = "unite", icon = icon("gear"),
                                                status = "primary", width = "300px",
                                                animate = animateOptions(
                                                  enter = animations$fading_entrances$fadeInLeftBig,
                                                  exit = animations$fading_exits$fadeOutRightBig
                                                ),
                                                actionBttn(
                                                  inputId = "submit",
                                                  label = "ดูข้อมูล",
                                                  style = "pill", 
                                                  color = "success",
                                                  size = "sm"
                                                ))

                                ),
                                column(11,

                                       box(
                                         title = h4("คำแนะนำต้นฉบับ (อังกฤษ)"),
                                         "This phase is optional for users who wish to investigate performance of assets and add them to portfolio. 
                          The portfolio will be shown in STEP 2. If you already have list of potential assets, please go to STEP 2.",
                                         tags$br(""),
                                         "How to use this page?",
                                         tags$br(""),
                                         tags$li(HTML("Click <b>Gear icon</b> <i class='fa-solid fa-gear' style = 'color:#0072B2;'></i>, input a ticker, and click submit to get company's data")),
                                         tags$li(HTML("Click <b>Cart icon</b> <i class='fa-solid fa-cart-plus' style = 'color:#0072B2;'></i>, input a ticker, and click add to add asset to portfolio")),
                                         hr(),
                                         "The remarks for this STEP is listed below",
                                         tags$br(""),
                                         tags$li("The ticker is required in Yahoo Finance format. For example, the ticker of companies in the LSE does have .L after, in Tokyo have .T after, and in NYSE does not have the abbreviation after."),
                                         tags$li("The sustainability score ratings measure unmanaged risk on a 0-100 scale, with lower scores indicating less unmanaged ESG Risk."),
                                         tags$li("All charts are interactive, gernerated by 'plotly' package. Users can zoom, export and hide some plots."),
                                         tags$li("The table at the bottom of the page displays the average performances over the past week, month, three months, year, and entire time period."),
                                         tags$br(""),
                                         "* User Guide box is collapsible",
                                         id = "mybox",
                                         collapsible = TRUE,
                                         collapsed = TRUE,
                                         closable = TRUE,
                                         width = 13
                                       ),
                                       h3(textOutput('comp_name')),
                                       h6(textOutput('comp_market')),
                                       h6(textOutput('comp_sec')),
                                       h6(textOutput('comp_sum')),
                                       hr(),
                                       h5("คะแนนความยั่งยืน"),
                                       hr())),
                              
                              fixedRow(  
                                column(1),
                                column(11,
                                       fluidRow(
                                         withLoader(valueBoxOutput("lev_esg", width = 3), loader = 'loader4'),
                                         withLoader(valueBoxOutput("total_esg", width = 3), loader = 'loader4'),
                                         withLoader(valueBoxOutput("e_score", width = 2), loader = 'loader4'),
                                         withLoader(valueBoxOutput("s_score", width = 2), loader = 'loader4'),
                                         withLoader(valueBoxOutput("g_score", width = 2), loader = 'loader4'))
                                ),
                                column(12,   
                                       fixedRow(  
                                         column(1),
                                         column(11,
                                                hr(),
                                                h5("ข้อมูลย้อนหลัง"),
                                                hr(),
                                                plotlyOutput("candel")
                                         ))),
                                column(12,   
                                       fixedRow(  
                                         column(1),
                                         column(11,
                                                plotlyOutput("perf_fig")
                                         ))),
                                column(12,
                                       fixedRow( 
                                         column(1),
                                         column(11,
                                                #div(dataTableOutput("perf_table"), style = "font-size:80%")
                                                dataTableOutput("perf_table")
                                         )))
                              ))),
                     
                     tabPanel(title = "2 จัดกลุ่ม",
                      portfolio_step(2, "เลือกหุ้นที่จะถือและหุ้นที่จะลด",
                        actionButton("oilGroup","จัดกลุ่มตัวอย่าง · ลดเฉพาะน้ำมัน"),
                        div(class="portfolio-groups",
                        div(orderInput('inter', 'หุ้นรอเลือก', items = NULL, item_class = 'info',placeholder = 'เพิ่มหุ้นจากขั้น 1', connect = c('source','divt'), width = "100%")),
                        
                        div(orderInput('source', 'หุ้นที่จะถือไว้', items = NULL, item_class = 'info',placeholder = 'ลากหุ้นมาวางที่นี่', connect = c('divt','inter'), width = "100%")),
                        
                        div(orderInput('divt', 'หุ้นที่จะลด', items = NULL, item_class = 'danger',placeholder = 'ลากหุ้นมาวางที่นี่', connect = c('source','inter'), width = "100%")),
                        ),
                        checkboxInput("localAssets","ใช้ข้อมูลหมวดธุรกิจในเครื่องสำหรับชุดตัวอย่าง แทนการดึง ESG ออนไลน์",TRUE),
                        actionButton("subesg", "สรุปการจัดกลุ่ม", class="run-step"),
                        div(class="step-result", h4("ตารางคุณลักษณะหุ้น"), DT::dataTableOutput("ui_esg_table", width="100%"))
                      ),
                      tags$details(class="portfolio-more", tags$summary("อัปโหลด F0 / F1 · เลือกหุ้นจากดัชนี · ตั้งเกณฑ์เพิ่มเติม"),
                              fixedRow(
                                column(1,
                                       dropdown(fileInput("fileticker", "F0 · ชื่อย่อหุ้น (CSV)", 
                                                          accept = c(".csv")),
                                                style = "unite", icon = icon("gear"),
                                                status = "primary", width = "300px",
                                                animate = animateOptions(
                                                  enter = animations$fading_entrances$fadeInLeftBig,
                                                  exit = animations$fading_exits$fadeOutRightBig
                                                )),
                                       dropdown(fileInput("file1", "F1 · สถานะการลงทุน (CSV)", 
                                                          accept = c(".csv")),
                                                style = "unite", icon = icon("check"),
                                                status = "primary", width = "300px",
                                                animate = animateOptions(
                                                  enter = animations$fading_entrances$fadeInLeftBig,
                                                  exit = animations$fading_exits$fadeOutRightBig
                                                ))),
                                column(11,

                                       box(
                                         title = h4("คำแนะนำต้นฉบับ (อังกฤษ)"),
                                         "This STEP is to determine which assets should be divested or invested. 
                           Users can also download the ESG data of assets in portfolio.",
                                         tags$br(""),
                                         "How to use this page?",
                                         tags$br(""),
                                         HTML("<b> 1. Already have data in CSV format </b>"),
                                         tags$li(HTML("Click <b>Gear icon</b> <i class='fa-solid fa-gear' style = 'color:#0072B2;'></i>, and upload <b>CSV File of Ticker</b> with one column of the name 'Ticker', containing company's tickers. Another column of the name 'Status' with either 'Invest' or 'Divest' is an optional. This option helps users not to add one by one ticker in STEP 1. If you have <b>CSV File of Investment Status</b>, you do not need to upload this file.")),
                                         img(src = 'Materials/file0.png'),
                                         tags$li(HTML("Click <b>Check icon</b> <i class='fa-solid fa-check' style = 'color:#0072B2;'></i>, upload <b>CSV File of Investment Status</b> with <br> i) a column of the name 'Ticker', containing company's tickers, and
                                        <br> ii) a column of the name 'Status', containing statuses; 'Divest' or 'Invest', and <br>
                                        iii) at least one numeric columns of any name <br>")),
                                         img(src = 'Materials/file1.png'),
                                         
                                         tags$br(""),
                                         HTML("<b>or 2. Download ESG data from a network </b>"),
                                         tags$li(HTML("Add potential assets in STEP 1 if you don,t upload <b>CSV File of Ticker</b>. The selected assets will appear in the part <b>Potential Assets</b>.")),
                                         tags$li(HTML("Drag and drop assets from the part <b>Potential Assets</b> in the part <b>Investable Assets</b> or <b>Divestable Assets</b>. The assets in the part <b>Potential Assets</b> will not be included in the portfolio.")),
                                         tags$li(HTML("Click <b>summary</b> button to get the data")),
                                         tags$br(""),
                                         hr(),
                                         "The remarks for this STEP is listed below",
                                         tags$br(""),
                                         tags$li(HTML("Assets in the part <b>Potential Assets</b> will not be included in the portfolio.")),
                                         tags$li(HTML("Assets in parts <b>Potential Assets</b>, <b>Investable Assets</b>, and <b>Divestable Assets</b> are exchangeable by draging and dropping.")),
                                         tags$li(HTML("Assign divestment status to asset by dropping in either <b>Investable Assets</b> or <b>Divestable Assets</b>.")),
                                         tags$li(HTML("Click <b>update summary</b> botton when you finish updating divestment status of the assets.")),
                                         tags$li(HTML("Select the option <b>Manage Divestment</b> if you want to assign divestment status by ranking the assets according to selected factor. The criteria is upper or lower quantile.")),
                                         tags$li(HTML("<b>Table of Attributes</b> shows the uploaded <b>CSV File of Investment Status</b> or the table of ESG scores where the data is downloaded from the network.")),
                                         tags$li(HTML("<b>Comparison of Attributes Before-After Divestment in Percentage</b> displays the score of attributes before and after divestment as a percentage of change under the assumption that all assets are equally valuable. The formula is given by <br> 
                                   $$R = \\frac{A_{after} - A_{before}}{A_{before}} \\times 100\\%,$$ <br> 
                                        where $A_{before}$ and $A_{after}$ is the attribute of the asset before and after divestment, respectively.")),
                                         tags$br(""),
                                         "* User Guide box is collapsible",
                                         id = "mybox",
                                         collapsible = TRUE,
                                         collapsed = TRUE,
                                         closable = TRUE,
                                         width = 13
                                       ),
                                       box(
                                         title = h4("เลือกหุ้นจากดัชนีทั่วโลก"),
                                         #                        HTML('<!-- TradingView Widget BEGIN -->
                                         # <div class="tradingview-widget-container">
                                         #   <div class="tradingview-widget-container__widget"></div>
                                         #   <div class="tradingview-widget-copyright"><a href="https://www.tradingview.com" rel="noopener" target="_blank"><span class="blue-text">Quotes</span></a> by TradingView</div>
                                         #   <script type="text/javascript" src="https://s3.tradingview.com/external-embedding/embed-widget-tickers.js" async>
                                         #   {
                                         #   "symbols": [
                                         #     {
                                         #       "proName": "FOREXCOM:SPXUSD",
                                         #       "title": "S&P 500"
                                         #     },
                                         #     {
                                         #       "description": "NASDAQ",
                                         #       "proName": "SKILLING:NASDAQ"
                                         #     },
                                         #     {
                                         #       "description": "FTSE",
                                         #       "proName": "SPREADEX:FTSE"
                                         #     },
                                         #     {
                                         #       "description": "Shanghai",
                                         #       "proName": "SSE:950082"
                                         #     },
                                         #     {
                                         #       "description": "EGX 30",
                                         #       "proName": "EGX:EGX30"
                                         #     }
                                         #   ],
                                         #   "colorTheme": "light",
                                         #   "isTransparent": false,
                                         #   "showSymbolLogo": true,
                                         #   "locale": "en"
                                         # }
                                         #   </script>
                                         # </div>
                                         # <!-- TradingView Widget END -->'),
                                         pickerInput(
                                           inputId = "selindex",
                                           label = "เลือกดัชนี", 
                                           choices = index_choice
                                         ),
                                         plotOutput("map"),
                                         actionBttn(
                                           inputId = "subindex",
                                           label = "โหลดรายชื่อหุ้น",
                                           style = "pill", 
                                           color = "success",
                                           size = "xs"
                                         ),
                                         id = "mybox2",
                                         collapsible = TRUE,
                                         collapsed = TRUE,
                                         closable = TRUE,
                                         width = 13
                                       ),
                                       

                                       actionBttn(
                                         inputId = "subup",
                                         label = "อัปเดตสรุป",
                                         style = "pill", 
                                         color = "success",
                                         size = "xs"
                                       ),                       
                                       hr(),
                                       awesomeCheckbox(
                                         inputId = "autosel",
                                         label = "กำหนดเกณฑ์ลดหุ้น", 
                                         value = FALSE,
                                         status = "info"
                                       ),
                                       conditionalPanel(condition ="input.autosel == 1",
                                                        column(4,
                                                               pickerInput(
                                                                 inputId = "selq",
                                                                 label = "เลือกเกณฑ์ลงทุน", 
                                                                 choices = NULL
                                                               )),
                                                        column(4,
                                                               textInput("perc", "เปอร์เซ็นไทล์ (0 ถึง 1)", 0.5)),
                                                        column(4,
                                                               pickerInput(
                                                                 inputId = "seldec",
                                                                 label = "สูงหรือต่ำกว่าเกณฑ์", 
                                                                 choices = list('More than' = 1, 'Less than' = 0)
                                                               )),
                                                        actionBttn(
                                                          inputId = "subman",
                                                          label = "สรุปตามเกณฑ์",
                                                          style = "pill", 
                                                          color = "success",
                                                          size = "xs"
                                                        )
                                       ),


                                       actionBttn(
                                         inputId = "subremove",
                                         label = "ลบแถวที่ข้อมูลไม่ครบ",
                                         style = "pill", 
                                         color = "success",
                                         size = "xs"
                                       ),
                                       hr(),

                                       h4("เปรียบเทียบคุณลักษณะก่อนและหลังลดหุ้น (%)"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("ui_esg_table_com", width = "auto", height = "auto"))
                                ))
                              
                     )),
                     
                     tabPanel(title = "3 ข้อมูล",
                      portfolio_step(3, "เลือกช่วงผลตอบแทนย้อนหลัง",
                        div(class="step-fields",
                         selectInput("oilYear","เลือกช่วงเวลา",choices=c("ทั้งช่วง"="all",setNames(oil_years,oil_years),"กำหนดเอง"="custom"),selectize=FALSE),
                         dateInput("stdate","ตั้งแต่วันที่",value=as.Date(oil_prices$Date[2]),format="yyyy-mm-dd"),
                         dateInput("enddate","ถึงวันที่",value=as.Date(tail(oil_prices$Date,1)),format="yyyy-mm-dd")
                        ),
                        actionButton("subtime", "ดึงผลตอบแทนย้อนหลัง", class="run-step"),
                        div(class="step-result", h4("ผลตอบแทนรายวัน · 0.01 หมายถึง 1%"), DT::dataTableOutput("tab_return", width="100%"))
                      ),
                      tags$details(class="portfolio-more", tags$summary("อัปโหลด F2 · ผลรายตัวและการจัดการข้อมูลที่ขาด"),
                              fixedRow(
                                column(1,

                                       dropdown(fileInput("file2", "F2 · ผลตอบแทนย้อนหลัง (CSV)", 
                                                          accept = c(".csv")),
                                                style = "unite", icon = icon("check"),
                                                status = "primary", width = "300px",
                                                animate = animateOptions(
                                                  enter = animations$fading_entrances$fadeInLeftBig,
                                                  exit = animations$fading_exits$fadeOutRightBig
                                                ))),
                                column(11,

                                       
                                       box(
                                         title = h4("คำแนะนำต้นฉบับ (อังกฤษ)"),
                                         "This STEP is to download the return of assets in a portfolio. Note that the process in STEP 2 needs to be completed before running this STEP.",
                                         tags$br(""),
                                         "How to use this page?",
                                         tags$br(""),
                                         HTML("<b> 1. Already have data in CSV format </b>"),
                                         tags$li(HTML("Click <b>Check icon</b> <i class='fa-solid fa-check' style = 'color:#0072B2;'></i>, and upload <b>CSV File of Historical</b> Data with one column of the name 'Date', containing date in form of 'year-month-day'. Other columns are named by the tickers and the values in cells are the asset returns.")),
                                         img(src = 'Materials/file2.png'),
                                         tags$br(""),
                                         HTML("<b>or 2. Download return data from a network </b>"),
                                         tags$li(HTML("Click <b>Calendar icon</b> <i class='fa-solid fa-calendar-days' style = 'color:#0072B2;'></i>, set time period to obtain the returns, and click <b>get historical data</b> button.")),
                                         hr(),
                                         "The remarks for this STEP is listed below",
                                         tags$br(""),
                                         tags$li(HTML("<b>Table of Historical Relative Return</b> shows the return uploaded from <b>CSV File of Historical Data</b> or the relative returns where the data is downloaded from the network. the ralative return is calculated by the adjust closing price by
                                    $$Re = \\frac{P_{t+1} - P_{t}}{P_{t}}$$ where $P_{t+1}$ and $P_{t}$ are the adjusted closing prices at time $t+1$ and $t$, respectively.")),
                                         tags$li(HTML("<b>Table of Assets Performance</b> displays the average of asset performances over the selected period.")),
                                         tags$li(HTML("<b>Missing Data Handling</b> displays the average of missing returns over the selected period")),
                                         tags$li(HTML("<b>Distribution of Asset Returns</b> displays the distribution of the returns of the assets over the selected period. Users can select the picker option 
                                    <b>Arranging Plot by</b> to sort the assets according to the interesting performance.")),
                                         tags$br(""),
                                         "* User Guide box is collapsible",
                                         id = "mybox",
                                         collapsible = TRUE,
                                         collapsed = TRUE,
                                         closable = TRUE,
                                         width = 13
                                       ),
                                       

                                       h4("ผลการดำเนินงานรายตัว"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("reportreturn", width = "auto", height = "auto")),
                                       h4("จัดการข้อมูลที่ขาด"),
                                       hr(),
                                       h6("NA element is represented by 0 and Non-NA element is represented by 1"),
                                       h6("Please process to eliminate missing data before go to next step"),
                                       pickerInput(
                                         inputId = "selmethod",
                                         label = "เลือกวิธีจัดการข้อมูลที่ขาด", 
                                         choices = list('Delete NA rows' = 0, 'Replace NA by 0' = 1, 'Linear Interpolation' = 2)
                                       ),
                                       actionBttn(
                                         inputId = "subnahandle",
                                         label = "จัดการค่าว่าง",
                                         style = "pill", 
                                         color = "success",
                                         size = "xs"
                                       ),
                                       withLoader(plotlyOutput("naheatmap", width = "auto", height = "auto")),
                                       h4("การกระจายผลตอบแทน"),
                                       hr(),
                                       pickerInput(
                                         inputId = "rankby",
                                         label = "เรียงกราฟตาม", 
                                         choices = NULL
                                       ),
                                       withLoader(plotlyOutput("boxasset"))
                                )
                              )
                     )),
                     tabPanel(title = "4 จัดพอร์ต",
                      portfolio_step(4, "กำหนดน้ำหนักลงทุน",
                        div(class="step-fields",
                        pickerInput(
                        inputId = "type",
                        label = "เลือกวิธีจัดพอร์ต",
                        choices = list("แบ่งเท่ากัน" = "0", "ถ่วงตามผลตอบแทนเฉลี่ย" = "1",
                        "ความแปรปรวนต่ำสุด" = "2", "อัตราส่วนชาร์ปสูงสุด" = "3",
                        "พอร์ตองค์ประกอบหลัก" = "4")),
                         textInput("reb","ระยะห่างของรอบคำนวณ (วัน)",20)
                        ),
                        conditionalPanel("input.type != '0'",
                         textInput("tau","จำนวนวันย้อนหลังที่ใช้คำนวณ",20),
                         tags$b("จำกัดการขายชอร์ต"), switchInput(inputId="limselect"),
                         conditionalPanel("input.limselect == 1",textInput("shortlim","เพดานการขายชอร์ต",0.3))
                        ),
                        actionButton("subweight", "คำนวณน้ำหนักพอร์ต", class="run-step"),
                        progressBar(
                        id = "pb",
                        value = 0,
                        total = 100,
                        title = "ยังไม่ได้เริ่มคำนวณ",
                        display_pct = TRUE,
                        status = "custom"
                        ),
                        tags$style(".progress-bar-custom {background-color: #25c484;}"),
                        div(class="step-result", h4("น้ำหนักพอร์ตเดิมในแต่ละรอบ"), DT::dataTableOutput("weight", width="100%"))
                      ),
                      tags$details(class="portfolio-more", tags$summary("อัปโหลด F3 · กราฟน้ำหนักและความเสี่ยง"),
                              fixedRow(
                                column(1,

                                       dropdown(fileInput("file3", "F3 · น้ำหนักพอร์ต (CSV)", 
                                                          accept = c(".csv")),
                                                style = "unite", icon = icon("check"),
                                                status = "primary", width = "300px",
                                                animate = animateOptions(
                                                  enter = animations$fading_entrances$fadeInLeftBig,
                                                  exit = animations$fading_exits$fadeOutRightBig
                                                ))
                                ),
                                column(11,

                                       
                                       box(
                                         title = h4("คำแนะนำต้นฉบับ (อังกฤษ)"),
                                         "This STEP is to construct an investment portfolio from the selected assets. The analysis of the performances of the portfolio will be given in the STEP. Note that the process in STEP 2 and STEP 3 need to be completed before running this STEP.",
                                         tags$br(""),
                                         "How to use this page?",
                                         tags$br(""),
                                         HTML("<b> 1. Already have data in CSV format </b>"),
                                         tags$li(HTML("Click <b>Check icon</b> <i class='fa-solid fa-check' style = 'color:#0072B2;'></i>, and upload <b>CSV File of Portfolio's Weight</b> with one column of the name 'Date', containing rebalancing dates in form of 'year-month-day'. Other columns are named by the tickers and the values in cells are the asset weights which sum to one over row.")),
                                         img(src = 'Materials/file3.png'),
                                         tags$br(""),
                                         HTML("<b>or 2. Calculate portfolio weight using the tool</b>"),
                                         tags$li(HTML("Click <b>Chart icon</b> <i class='fa-solid fa-chart-bar' style = 'color:#0072B2;'></i>, select type of portfolio in <b>Select Portfolio Type</b>. There are five options for users; <br> 
                                      <p style='color:blue'>1. Passive Equal Weight</p> means giving each asset the same weight by $1/N$, where $N$ is the number of assets. This portfolio is long-only and the portfolio weight will not change over time. <br> 
                                      <p style='color:blue'>2. Active Equal Weight</p> means giving each asset proportional to its return. High-return assets gain more investment weight. This portfolio is long-only. <br> 
                                      <p style='color:blue'>3. Global Minimum Variance</p> means assigning investment weights to achieve the most stable return by the minimising variance of the portfolio's returns. This portfolio allows both long and short positions. <br> 
                                      <p style='color:blue'>4. Maximum Sharpe Ratio</p> means assigning investment weights to achieve the highest return per risk or Sharpe ratio. This portfolio allows both long and short positions. <br> 
                                      <p style='color:blue'>5. Principle Portfolio</p> means assigning investment weights based on the principal components analysis. This portfolio is risk-seeking as the investment weight will be gained when the asset is more risky. It allows both long and short positions.<br>
                                      Note here that the calculating process may be expensive for a large portfolio for the last three portfolios <br> <br>
                                      The details in deep of all portfolios can be found in our paper, <b>Mechanisms to Incentivise Fossil Fuel Divestment and Implications on Portfolio Risk and Returns</b> available on SSRN. <br> <br>")),
                                         tags$li(HTML("<b>Limit Short-Selling Weight</b> is the option to control leverage risk by setting the upper bound of the short-selling ratio. This option is available for portfolios that allow short selling. Switch on and set the limit to using this option.")),
                                         tags$li(HTML("<b>Rebalancing Frequency [in a day]</b> is the number of days before rebalancing portfolio. The number is no more than a number of days in the studying period.")),
                                         tags$li(HTML("<b>Number of Days for Calculating Weights</b> is days in the past used for calculating a covariance matrix. It is required for the last three portfolios as they are covariance-based. It is usually set to be equal to the rebalancing frequency.")),
                                         tags$li(HTML("Click <b>submit</b> button after filling all parameters to generate portofolio.")),
                                         hr(),
                                         "The remarks for this STEP is listed below",
                                         tags$br(""),
                                         tags$li(HTML("<b>Table of Rebalancing Portfolio Weight</b> shows the portfolio weights uploaded from <b>CSV File of Portfolio's Weight</b> or portfolio weights each rebalancing where the portfolio weights are generated from the tool.")),
                                         tags$li(HTML("<b>Time Series of Asset Weight</b> displays the plot of the individual asset over time. Users can observe the dynamic behavior of each asset across time.")),
                                         tags$li(HTML("<b>Assets Allocation</b> displays the charts of portfolio weights at given time, <b>Select Date</b>. Users can observe the attribute of each asset by using the picker <b>Select Factor</b>.")),
                                         tags$li(HTML("<b>Attribute Allocation in Portfolio</b> displays the plot of the attribute weighted by portfolio weights, $\\sum_{i = 1}^N w_iA_i$, where $N$ is the portfolio's asset count, $w_i$ is the asset's investment weight, and $A_i$ is the asset's attribute. It can be seen as the expected attribute. We calculate them for the short and long positions separately. Users can observe the behavior of the portfolio's expected attributable over time in this chart.")),
                                         tags$li(HTML("<b>Distribution of Attributes for Long Position</b> and <b>Distribution of Attributes for Short Position</b> show the boxplots of distribution of attributes separated by holding positions. The white dot represents the average value of the distribution." )),
                                         tags$li(HTML("<b>Table of Time Series of Attributes</b> displays the expected attribute of the portfolio over time separated by holding positions")),
                                         tags$li(HTML("<b>Distribution of Portfolio Risk Profiles</b> displays the boxplots of distribution of portfolio's performances over the studying period. The white dot represents the average value of the distribution")),
                                         tags$li(HTML("<b>Efficiency Frontier</b> displays the plot of portfolio standard deviation versus return. The picker has multiple options that allow user to observe many curves in a plot.")),
                                         tags$li(HTML("<b>Table of Risk Profiles</b> displays the table of risk profiles calculated backward before each rebalancing versus time.")),
                                         tags$li(HTML("<b>Time Series of Risk Profiles</b> displays the plot of risk profiles calculated backward before each rebalancing versus time.")),
                                         tags$br(""),
                                         "* User Guide box is collapsible",
                                         id = "mybox",
                                         collapsible = TRUE,
                                         collapsed = TRUE,
                                         closable = TRUE,
                                         width = 13
                                       ),

                                       fixedRow(
                                         column(6,
                                                h4("น้ำหนักหุ้นตามเวลา"),
                                                hr(),
                                                pickerInput(
                                                  inputId = "selcom",
                                                  label = "เลือกบริษัท", 
                                                  choices = colnames(file3_Weight)[-1]
                                                ),
                                                withLoader(plotlyOutput("plotw3", width = "auto", height = "auto"))),
                                         column(6,
                                                h4("สัดส่วนสินทรัพย์"),
                                                hr(),
                                                fixedRow(
                                                  column(6,
                                                         pickerInput(
                                                           inputId = "selcat",
                                                           label = "เลือกปัจจัย", 
                                                           choices = colnames(file1_Status)
                                                         )),
                                                  column(6,
                                                         pickerInput(
                                                           inputId = "seldate",
                                                           label = "เลือกวันที่", 
                                                           choices = unlist(file3_Weight$Date, use.names = F)
                                                         ))),
                                                withLoader(plotlyOutput("plotw3port", width = "auto", height = "auto"))
                                         )),
                                       h4("สัดส่วนคุณลักษณะในพอร์ต"),
                                       withLoader(plotlyOutput("plotw3F", width = "auto", height = "auto")),
                                       fixedRow(
                                         column(6,
                                                h4("คุณลักษณะของหุ้นที่ซื้อถือ"),
                                                hr(),
                                                withLoader(plotlyOutput("plotw3Flong"))
                                         ),
                                         column(6,
                                                h4("คุณลักษณะของหุ้นที่ขายชอร์ต"),
                                                hr(),
                                                withLoader(plotlyOutput("plotw3Fshort")))
                                       ),
                                       h4("คุณลักษณะตามเวลา"),
                                       hr(),
                                       withLoader(DTOutput("plotw3Ftab", width = "auto", height = "auto")),
                                       fixedRow(
                                         column(6,
                                                h4("การกระจายความเสี่ยงพอร์ต"),
                                                hr(),
                                                withLoader(plotlyOutput("radar"))
                                         ),
                                         column(6,
                                                h4("เส้นขอบพอร์ตที่มีประสิทธิภาพ"),
                                                hr(),
                                                actionBttn(
                                                  inputId = "subeff",
                                                  label = "คำนวณ",
                                                  style = "pill", 
                                                  color = "success",
                                                  size = "xs"
                                                ),
                                                pickerInput(
                                                  inputId = "seldateeff",
                                                  label = "เลือกวันที่", 
                                                  choices = file3_Weight[,1],
                                                  multiple = TRUE,
                                                  options = list(
                                                    `selected-text-format` = "count > 3")
                                                ),
                                                withLoader(plotlyOutput("eff", width = "auto", height = "auto")))
                                       ),
                                       h4("ตารางความเสี่ยง"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("plotw3risk", width = "auto", height = "auto")),
                                       h4("ความเสี่ยงตามเวลา"),
                                       hr(),
                                       withLoader(plotlyOutput("plotw3riskplot", width = "auto", height = "auto"))
                                )
                              ))),
                     
                     tabPanel(title = "5 ลดหุ้น",
                      portfolio_step(5, "ทดลองลดการถือหุ้น",
                        selectInput("rate", "เลือกรูปแบบการลดหุ้น",
                          choices=setNames(names(oil_methods),oil_methods),selectize=FALSE),
                        conditionalPanel("input.rate == '0'",
                          p("ลดน้ำหนักหุ้นที่เลือกให้เหลือศูนย์ตั้งแต่รอบแรก แล้วกระจายเงินไปยังหุ้นที่ถือไว้")),
                        conditionalPanel("input.rate != '0'",
                          selectInput("lastdate","เลือกวันสิ้นสุดการลดหุ้น",choices=NULL,selectize=FALSE),
                          p("โปรแกรมลดน้ำหนักเมื่อเกินเพดานของรอบนั้น และกำหนดให้เหลือศูนย์ในวันสิ้นสุดที่เลือก")),
                        conditionalPanel("input.rate == '1'",
                          textInput("m", "ความชันของเพดานต่อรอบ (m)", "-0.1"),
                          p("เช่น −0.1 หมายถึงเพดานลดลงรอบละ 10 จุดเปอร์เซ็นต์ ช่วงแรกน้ำหนักอาจยังเท่าเดิมถ้าไม่เกินเพดาน")),
                        conditionalPanel("input.rate == '2'",
                          textInput("a", "เลขชี้กำลัง (a)", "0.5"),
                          p("ใช้ค่ามากกว่า 0 ยิ่งค่าสูง เพดานยิ่งลดเร็ว ลองเริ่มที่ 0.5 แล้วดูว่าน้ำหนักเริ่มเปลี่ยนรอบไหน")),
                        conditionalPanel("input.rate != '0'", actionButton("subdivpreview","ดูตัวอย่าง"),plotlyOutput("plot4divpreview")),
                        actionButton("subdiv", "คำนวณน้ำหนักหลังลดหุ้น", class="run-step"),
                        div(class="step-result",progressBar(
                        id = "pb2",
                        value = 0,
                        total = 100,
                        title = "ยังไม่ได้เริ่มคำนวณ",
                        display_pct = TRUE,
                        status = "custom"
                        )),
                        div(class="step-result", h4("น้ำหนักหลังลดหุ้น"), DT::dataTableOutput("plot4divtabsum", width="100%"))
                      ),
                      tags$details(class="portfolio-more", tags$summary("อัปโหลด F4 · ตารางเพดานและการวิเคราะห์หลังลดหุ้น"),
                              fixedRow(
                                column(1,

                                       dropdown(fileInput("file4", "F4 · แผนลดหุ้น (CSV)", 
                                                          accept = c(".csv")),
                                                style = "unite", icon = icon("check"),
                                                status = "primary", width = "300px",
                                                animate = animateOptions(
                                                  enter = animations$fading_entrances$fadeInLeftBig,
                                                  exit = animations$fading_exits$fadeOutRightBig
                                                ))
                                ),
                                column(11,

                                       
                                       box(
                                         title = h4("คำแนะนำต้นฉบับ (อังกฤษ)"),
                                         HTML("This STEP is to divest the assets in divesting list from the portfolio according to the divestment schedule - limit of the investment weights for divestable assets at a given time. The comparison of performances to the non-divest portfolio will be given in the STEP The divestment strategy is to allocate capital from the divestable assets to the investable assets proportionally to their original weights. The full details of the divestment strategy can be found in the paper, <b>Mechanisms to Incentivise Fossil Fuel Divestment and Implications on Portfolio Risk and Returns</b> available on SSRN. Note that the process in STEP 2, STEP 3, and STEP 4 need to be completed before running this STEP."),
                                         tags$br(""),
                                         "How to use this page?",
                                         tags$br(""),
                                         HTML("<b> 1. Already have data in CSV format </b>"),
                                         tags$li(HTML("Click <b>Check icon</b> <i class='fa-solid fa-check' style = 'color:#0072B2;'></i>, and upload <b> CSV File of Divestment Schedule</b> with two columns; the first column named 'Date', containing rebalancing dates in the form of 'year-month-day'. Another column of the name 'Bound', is a limit on the total investment weight of the divestable assets")),
                                         img(src = 'Materials/file4.png'),
                                         tags$br(""),
                                         HTML("<b>or 2. Calculate the divestment schedule using the tool</b>"),
                                         tags$li(HTML("Click <b>Minus icon</b> <i class='fa-solid fa-minus' style = 'color:#0072B2;'></i>, select type of portfolio in <b>Select Portfolio Type</b>. There are three options in <b>Select Rate of Divestment</b> for users; <br> 
                                      <p style='color:blue'>1. Instant</p> is to withdraw all divestable assets at the beginning. The governing equation is given by 
                                      $$D(t) = 0,$$ for all $t$, where $D(t)$ is the divestment schedule at time $t$.<br> 
                                      <p style='color:blue'>2. Linear</p> is to gradually withdraw divestable assets by the equally capital, $m$, each time step. The governing equation is given by 
                                      $$D(t) = m \\times (t -t_{end}),$$ where $t_{end}$ is the index of last date of divestment. <br> 
                                      <p style='color:blue'>3. Hyperbolic</p> is to fast withdraw divestable assets in the early time step based on a hyperbolic decreasing function with exponent $a$. The governing equation is given by $$D(t) = 1/t^a$$, where $a$ is the non-negative exponent. <br>")),
                                         tags$br(""),
                                         tags$li(HTML("<b>Select End Date of Divestment</b> is the option to set the last date of divestment. After this date, the sum of weights of all divestable assets is set to be zero.")),
                                         tags$li(HTML("Click <b>submit</b> button after filling all parameters to obtain the performance of the divested portfolio.")),
                                         hr(),
                                         "The remarks for this STEP is listed below",
                                         tags$br(""),
                                         tags$li(HTML("<b>Table of Divestment Schedule</b> shows the divestment schedule uploaded from <b>CSV File of Divestment Schedule</b> or the divestment schedule generated by the tool.")),
                                         tags$li(HTML("<b>Portfolio Weight After Divestment</b> shows the weights of the divested portfolio over time according to the divestment schedule.")),
                                         tags$li(HTML("<b>Sum of Weights of Divestable Assets</b> shows the chart of the sum of the weights of divestable assets over time. The weights will decrease over time, and the capital will be allocated to the investable assets.")),
                                         tags$li(HTML("<b>Sum of Allocated Weights and Investable Assets Weights</b> shows the chart of the sum of the weights allocated from the divestable and investable asset weights. ")),
                                         tags$li(HTML("<b>Time Series of Asset Weight</b> displays the plot of the individual asset over the time. Users can observe the dynamic behavior of each asset across the time.")),
                                         tags$li(HTML("<b>Assets Allocation</b> displays the charts of portfolio weights at given time, <b>Select Date</b>. Users can observe the attribute of each asset by using the picker <b>Select Factor</b>.")),
                                         tags$li(HTML("<b>Attribute Allocation in Portfolio</b> displays the plot of the attribute weighted by portfolio weights, $\\sum_{i = 1}^N w_iA_i$, where $N$ is the portfolio's asset count, $w_i$ is the asset's investment weight, and $A_i$ is the asset's attribute. It can be seen as the expected attribute. We calculate them for the short and long positions separately. Users can observe the behavior of the portfolio's expected attributable over time in this chart.")),
                                         tags$li(HTML("<b>Distribution of Attributes for Long Position</b> and <b>Distribution of Attributes for Short Position</b> show the boxplots of distribution of attributes separated by holding positions. The white dot represents the average value of the distribution." )),
                                         tags$li(HTML("<b>Table of Time Series of Attributes</b> displays the expected attribute of the portfolio over time separated by holding positions.")),
                                         tags$li(HTML("<b>Distribution of Portfolio Risk Profiles</b> displays the boxplots of distribution of portfolio's performances over the studying period. The white dot represents the average value of the distribution.")),
                                         tags$li(HTML("<b>Efficiency Frontier</b> displays the plot of portfolio standard deviation versus return. The picker has multiple options that allow user to observe many curves in one plot.")),
                                         tags$li(HTML("<b>Table of Risk Profiles</b> displays the table of risk profiles calculated backward before each rebalancing versus time.")),
                                         tags$li(HTML("<b>Time Series of Risk Profiles</b> displays the plot of risk profiles calculated backward before each rebalancing versus time.")),
                                         tags$li(HTML("<b>Distribution of Percentage of Relative Change between Non-divested and divested Portfolios</b> displays the boxplots of the distribution of the percentage of non-divested and divested Portfolios spread out. It is calculated by,
                                      $$PR = \\frac{AP_{divest} - AP_{non-divest}}{AP_{non-divest}} \\times 100\\%$$, where $AP_{non-divest}$ and $AP_{divest}$ are the attribute or risk profile of the portfolio before, and 
                                      after divestment, respectively")),
                                         tags$br(""),
                                         "* User Guide box is collapsible",
                                         id = "mybox",
                                         collapsible = TRUE,
                                         collapsed = TRUE,
                                         closable = TRUE,
                                         width = 13
                                       ),
                                       
                                 h4("ตารางแผนลดหุ้น"),

                                       fixedRow(
                                         column(6,
                                                h4("น้ำหนักรวมของหุ้นที่จะลด"),
                                                hr(),
                                                withLoader(plotlyOutput("plotw3InDiv1", width = "auto", height = "auto")
                                                )),
                                         column(6,
                                                h4("น้ำหนักรวมหลังจัดสรรใหม่"),
                                                hr(),
                                                withLoader(plotlyOutput("plotw3InDiv2", width = "auto", height = "auto"))
                                         )),
                                       fixedRow(
                                         column(6,
                                                h4("น้ำหนักหุ้นตามเวลา"),
                                                hr(),
                                                pickerInput(
                                                  inputId = "selcomdiv",
                                                  label = "เลือกบริษัท", 
                                                  choices = colnames(file5_Weight_Div)[-1]
                                                ),
                                                withLoader(plotlyOutput("plotw3div", width = "auto", height = "auto"))),
                                         column(6,
                                                h4("สัดส่วนสินทรัพย์"),
                                                hr(),
                                                fixedRow(
                                                  column(6,
                                                         pickerInput(
                                                           inputId = "selcatdiv",
                                                           label = "เลือกปัจจัย", 
                                                           choices = colnames(file1_Status)
                                                         )),
                                                  column(6,
                                                         pickerInput(
                                                           inputId = "seldatediv",
                                                           label = "เลือกวันที่", 
                                                           choices = unlist(file5_Weight_Div$Date, use.names = F)
                                                         ))),
                                                withLoader(plotlyOutput("plotw3portdiv", width = "auto", height = "auto"))),
                                         h4("สัดส่วนคุณลักษณะพอร์ต"),
                                         hr(),
                                         withLoader(plotlyOutput("plotw3Fdiv", width = "auto", height = "auto"))
                                       ),
                                       fixedRow(
                                         column(6,
                                                h4("คุณลักษณะของหุ้นที่ซื้อถือ"),
                                                hr(),
                                                withLoader(plotlyOutput("plotw3Flongdiv"))
                                         ),
                                         column(6,
                                                h4("คุณลักษณะของหุ้นที่ขายชอร์ต"),
                                                hr(),
                                                withLoader(plotlyOutput("plotw3Fshortdiv")))
                                       ),
                                       withLoader(DTOutput("plotw3Ftabdiv", width = "auto", height = "auto")),
                                       fixedRow(
                                         column(6,
                                                h4("การกระจายความเสี่ยงพอร์ต"),
                                                hr(),
                                                withLoader(plotlyOutput("radardiv"))
                                         ),
                                         column(6)
                                       ),
                                       h4("ตารางความเสี่ยง"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("plotw3riskdiv", width = "auto", height = "auto")),
                                       h4("ความเสี่ยงตามเวลา"),
                                       hr(),
                                       withLoader(plotlyOutput("plotw3riskplotdiv", width = "auto", height = "auto")),
                                       h4("ตารางความเสี่ยงตามเวลา"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("plotdiftable", width = "auto", height = "auto")),
                                       h4("Distribution of Percentage of Relative Change between Non-divested and Divested Portfolios"),
                                       hr(),
                                       textInput('ly.st5','ขอบเขตแกนตั้ง',NA),
                                       actionBttn(
                                         inputId = "sub.ly.st5",
                                         label = "คำนวณ",
                                         style = "pill", 
                                         color = "success",
                                         size = "xs"
                                       ),
                                       withLoader(plotlyOutput("plotdifboxplot", width = "auto", height = "auto"))
                                       
                                ))
                     )),
                     
                     tabPanel(title  = "เทียบพอร์ต",
                      portfolio_step(6, "เปรียบเทียบพอร์ต",
                        selectInput("compareSource","แหล่งข้อมูล", choices=c("ใช้ผลจากขั้น 1–5"="current","ใช้ไฟล์ CSV ในส่วนเพิ่มเติม"="files"),selectize=FALSE,width="100%"),
                        conditionalPanel("input.compareSource == 'current'",
                         div(class="step-fields",
                           selectInput("oilBroker","ดูกราฟและผลสุทธิของ",choices=c("Dime!"="dime","Webull Thailand"="webull","ไม่หักค่าธรรมเนียม"="none"),selectize=FALSE),
                           numericInput("oilFee","ค่าเงินคงที่ (บาท/USD)",35,min=1,max=100,step=0.01)
                         ),
                         checkboxInput("oilFree","Dime! ใช้สิทธิ์ฟรีค่าคอมรายการแรกของเดือน",TRUE),
                         includeHTML("guide/fees.html")
                        ),
                        actionButton("subcomp","คำนวณทั้งสองพอร์ต",class="run-step"),
                        div(id="oilOutput",class="step-result",role="status")
                      ),
                      tags$details(class="portfolio-more", tags$summary("ตารางต้นทาง · อัปโหลด F5 / F1 / F2 และกราฟขั้นสูง"),
                              fixedRow(
                                column(1, 
                                       dropdown(fileInput("file6", "F5 · น้ำหนักหลายพอร์ต (CSV)", 
                                                          accept = c(".csv")),
                                                fileInput("file7", "F1 · คุณลักษณะหุ้น (CSV)", 
                                                          accept = c(".csv")),
                                                fileInput("file8", "F2 · ผลตอบแทนย้อนหลัง (CSV)", 
                                                          accept = c(".csv")),
                                                style = "unite", icon = icon("check"),
                                                status = "primary", width = "300px",
                                                animate = animateOptions(
                                                  enter = animations$fading_entrances$fadeInLeftBig,
                                                  exit = animations$fading_exits$fadeOutRightBig
                                                )

                                       )),
                                column(11,

                                       
                                       box(
                                         title = h4("คำแนะนำต้นฉบับ (อังกฤษ)"),
                                         "This optional STEP is used for analysis and comparing the performance of many portfolios. It works independently of other STEP can run the process without processing STEP 1 to STEP 5. This STEP accepts only CSV files, so users need to prepare the files before processing the optional STEP.",
                                         tags$br(""),
                                         "How to use this page?",
                                         tags$br(""),
                                         tags$li(HTML("Click <b>Check icon</b> <i class='fa-solid fa-check' style = 'color:#0072B2;'></i>, and upload <b>CSV File of Weights Dynamic</b>. The file must consist of; <br>
                                    i) one column of the name 'Date'containing date in form of 'year-month-day', and <br>
                                    ii) other columns are named by the tickers and the values in cells are the asset weights at given time, and <br>
                                    iii) one column of the name 'PORTNAME', containing the name or the label of each portfolio.")),
                                         img(src = 'Materials/file5.png'),
                                         tags$br(""),
                                         tags$li(HTML("Upload <b>CSV File of Attributes</b> that consists of; <br>
                                    i) one column of the name 'Ticker', containing the ticker of assets, and <br>
                                    ii) one column of the name 'Status', containing the status of the asset either 'Invest' or 'Divest', and <br>
                                    iii) at least one numeric column of any name.")),
                                         img(src = 'Materials/file1.png'),
                                         tags$br(""),
                                         tags$li(HTML("Upload <b>CSV File of Returns</b> that consists of; <br>
                                    i) one column of the name 'Date'containing date in form of 'year-month-day', and <br>
                                    ii) other columns are named by the tickers and the values in cells are the asset returns at given time.")),
                                         img(src = 'Materials/file2.png'),
                                         tags$br(""),
                                         hr(),
                                         "The remarks for this STEP is listed below",
                                         tags$br(""),
                                         tags$li(HTML("<b>Table of Investment Weights</b> shows the portfolio weights uploaded from <b>CSV File of Weights Dynamic</b>.")),
                                         tags$li(HTML("<b>Table of Attributes</b> shows the attributes of assets uploaded from <b>CSV File of Attributes</b>.")),
                                         tags$li(HTML("<b>Table of Returns</b> shows the returns of asset uploaded from <b>CSV File of Returns</b>.")),
                                         tags$li(HTML("<b>Time Series of Asset Weight</b> displays the plot of the individual asset over time. Users can observe the dynamic behavior of each asset across time.")),
                                         tags$li(HTML("<b>Sum of Weights of Divestable Assets</b> shows the chart of the sum of the weights of divestable assets over time. The weights will decrease over time, and the capital will be allocated to the investable assets.")),
                                         tags$li(HTML("<b>Sum of Allocated Weights and Investable Assets Weights</b> shows the chart of the sum of the weights allocated from the divestable and investable asset weights. ")),
                                         tags$li(HTML("<b>Table of Time Sereis of Attributes</b> displays the attribute weighted by portfolio weights over time, $\\sum_{i = 1}^N w_iA_i$, where $N$ is the portfolio's asset count, $w_i$ is the asset's investment weight, and $A_i$ is the asset's attribute. It can be seen as the expected attribute. We calculate them for the short and long positions separately.")),
                                         tags$li(HTML("<b>Attribute Allocation in Portfolio</b> displays the plot of the attribute weighted by portfolio weights over time. Users can observe the behavior of the portfolio's expected attributable over time in this chart.")),
                                         tags$li(HTML("<b>Distribution of Attributes for Long Position</b> and <b>Distribution of Attributes for Short Position</b> show the boxplots of distribution of attributes separated by holding positions. The white dot represents the average value of the distribution." )),
                                         tags$li(HTML("<b>Table of Time Series of Risk Profiles</b> displays the risk profiles of the portfolio over time separated by holding positions.")),
                                         tags$li(HTML("<b>Distribution of Portfolio Risk Profiles</b> displays the boxplots of distribution of portfolio's performances over the studying period. The white dot represents the average value of the distribution.")),
                                         tags$li(HTML("<b>Time Series of Risk Profiles</b> displays the plot of risk profiles calculated backward before each rebalancing versus time.")),
                                         tags$li(HTML("<b>Percentage of Relative Change compared to Benchmarks</b> is the measure of the difference between the benchmark portfolios from others. The formula is given by
                       $$PR = \\frac{AP_{other} -AP_{benchmark}}{AP_{benchmark}} \\times 100\\%$$, where $AP_{benchmark}$ and $AP_{other}$ are the attribute or risk profile of the benchmark, and comparing portfolio, respectively <br>
                       <b>Select Benchmarks</b> is the option to set the benchmark portfolios. Users can select more than one benchmark. According to the order of the list in the picker, Portfolios after the benchmarks are compared to the nearest benchmark before them.")),
                                         tags$li(HTML("<b>Table of Percentage of Relative Change compared to Benchmarks</b> displays the percentages of the relative change of attributes and risk profiles of benchmarks and other portfolios.")),
                                         tags$li(HTML("<b>Distribution of Percentage of Relative Change compared to Benchmarks</b> displays the distribution of percentages of relative change of attributes and risk profiles of benchmarks and other portfolios. The white dot represents the average value of the distribution.")),
                                         tags$br(""),
                                         "* User Guide box is collapsible",
                                         id = "mybox",
                                         collapsible = TRUE,
                                         collapsed = TRUE,
                                         closable = TRUE,
                                         width = 13
                                       ),
                                       
                                       h4("ตารางน้ำหนักลงทุน"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("div_dynamic", width = "auto", height = "auto")),
                                       h4("ตารางคุณลักษณะหุ้น"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("found", width = "auto", height = "auto")),
                                       h4("ตารางผลตอบแทน"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("hist_return", width = "auto", height = "auto")),
                                       
                                       h4("น้ำหนักสินทรัพย์ตามเวลา"),
                                       hr(),
                                       pickerInput(
                                         inputId = "selcomcom",
                                         label = "เลือกบริษัท", 
                                         choices = NULL
                                       ),
                                       withLoader(plotlyOutput("plotcom1", width = "auto", height = "auto")),
                                       fixedRow(
                                         column(6,
                                                h4("น้ำหนักรวมของหุ้นที่จะลด"),
                                                hr(),
                                                withLoader(plotlyOutput("plotcom2", width = "auto", height = "auto")
                                                )),
                                         column(6,
                                                h4("น้ำหนักรวมของหุ้นที่ถือไว้"),
                                                hr(),
                                                withLoader(plotlyOutput("plotcom3", width = "auto", height = "auto"))
                                         )),
                                       h4("คุณลักษณะตามเวลา"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("tab2", width = "auto", height = "auto")),
                                       h4("สัดส่วนคุณลักษณะพอร์ต"),
                                       hr(),
                                       withLoader(plotlyOutput("plotcom6", width = "auto", height = "auto")),
                                       fixedRow(
                                         column(6,
                                                h4("คุณลักษณะของหุ้นที่ซื้อถือ"),
                                                hr(),
                                                withLoader(plotlyOutput("plotcom7", width = "auto", height = "auto")
                                                )),
                                         column(6,
                                                h4("คุณลักษณะของหุ้นที่ขายชอร์ต"),
                                                hr(),
                                                withLoader(plotlyOutput("plotcom8", width = "auto", height = "auto"))
                                         )),
                                       h4("ตารางความเสี่ยงตามเวลา"),
                                       hr(),
                                       withLoader(DT::dataTableOutput("tab1", width = "auto", height = "auto")),
                                       h4("การกระจายความเสี่ยง"),
                                       hr(),
                                       withLoader(plotlyOutput("plotcom4", width = "auto", height = "auto")),
                                       h4("ความเสี่ยงตามเวลา"),
                                       hr(),
                                       withLoader(plotlyOutput("plotcom5", width = "auto", height = "auto")),
                                       h4("การเปลี่ยนแปลงเทียบพอร์ตอ้างอิง (%)"),
                                       hr(),       
                                       pickerInput(
                                         inputId = "selben.op1",
                                         label = tags$span("เลือกพอร์ตอ้างอิง", bsButton("bent", label = "", icon = icon("info"), style = "info", size = "extra-small")), 
                                         choices = NULL,
                                         multiple = TRUE,
                                         options = list(
                                           `selected-text-format` = "count > 3")
                                       ),
                                       bsPopover(
                                         id = "bent",
                                         title = "รายละเอียดเพิ่มเติม",
                                         content = "Users can select more than one benchmark. The non-benchmark portfolios will be compared to the nearest benchmark before them. The names of portfolios will be arranged according to the input CSV file.",
                                         placement = "right",
                                         trigger = "focus",
                                         options = list(container = "body")),
                                       
                                       actionBttn(
                                         inputId = "submul",
                                         label = "คำนวณ",
                                         style = "pill", 
                                         color = "success",
                                         size = "xs"
                                       ),
                                       
                                       h4("Table of Percentage of Relative Change compared to Benchmarks"),
                                       hr(),
                                       DT::dataTableOutput("tabben.op1", width = "auto", height = "auto"),
                                       h4("Distribution of Percentage of Relative Change compared to Benchmarks"),
                                       hr(),
                                       textInput("ly.opt1", "ขอบเขตแกนตั้ง", NA),
                                       plotlyOutput("plotben.op1", width = "auto", height = "auto")
                                )
                                
                              )
                     )),
                     tabPanel(title  = "เสถียรภาพ", stability_ui()),
                     tabPanel(title  = "เครือข่าย", network_ui())
              )),

      tabItem(tabName = "about_us",
              fixedRow(
                userBox(
                  width = 6,
                  title = userDescription(
                    title = HTML("<p style='color:white'>Christina Nikitopoulos Sklibosios</p>"),
                    subtitle = HTML("<p style='color:white'>Associate Professor Finance Discipline Group, <br> University of Technology Sydney </p>"),
                    backgroundImage = "https://cdn.statically.io/img/wallpaperaccess.com/full/1119564.jpg",
                    image = "Materials/cns.jpg",
                    type = 2
                  ),
                  status = "teal",
                  boxToolSize = "xl",
                  collapsible = FALSE,
                  footer = HTML("<i class='fa-solid fa-envelope fa-xl' style = 'color:#0072B2;'></i> Christina.Nikitopoulos@uts.edu.au<br><br>
                                <a href='https://www.linkedin.com/in/kylie-anne-richards/?originalSubdomain=au'><i class='fa-brands fa-linkedin fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://www.researchgate.net/profile/Kylie_Anne_Richards2'><i class='fa-brands fa-researchgate fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://papers.ssrn.com/sol3/cf_dev/AbsByAuth.cfm?per_id=2060205'><i class='fa-solid fa-paperclip fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://scholar.google.com.au/citations?user=nQ6iMnEAAAAJ&hl=en'><i class='fa-brands fa-google fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://profiles.uts.edu.au/Christina.Nikitopoulos'><i class='fa-solid fa-user fa-xl' style = 'color:#0072B2;'></i></a>")
                  #
                ),
                userBox(
                  width = 6,
                  title = userDescription(
                    title = HTML("<p style='color:white'>Eric Ofusu Hene</p>"),
                    subtitle = HTML("<p style='color:white'>Senior Lecturer in Accounting and Finance, <br> De Montfort University</p>"),
                    backgroundImage = "https://cdn.statically.io/img/wallpaperaccess.com/full/1119564.jpg",
                    image = "Materials/eoh.jpg",
                    type = 2
                  ),
                  status = "teal",
                  boxToolSize = "xl",
                  collapsible = FALSE,
                  footer = HTML("<i class='fa-solid fa-envelope fa-xl' style = 'color:#0072B2;'></i> eric.ofusu-hene@dmu.ac.uk<br><br>
                                <a href='https://www.linkedin.com/in/eric-dei-ofosu-hene-phd-526b3a96/?originalSubdomain=uk'><i class='fa-brands fa-linkedin fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://www.researchgate.net/profile/Eric-Ofosu-Hene'><i class='fa-brands fa-researchgate fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://papers.ssrn.com/sol3/cf_dev/AbsByAuth.cfm?per_id=2756712'><i class='fa-solid fa-paperclip fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://scholar.google.com/citations?user=YBJxo5gAAAAJ&hl=en'><i class='fa-brands fa-google fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://www.dmu.ac.uk/about-dmu/academic-staff/business-and-law/eric-dei-ofosu-hene/eric-dei-ofosu-hene.aspx'><i class='fa-solid fa-user fa-xl' style = 'color:#0072B2;'></i></a>")
                  
                ),
                
                userBox(
                  width = 6,
                  title = userDescription(
                    title = HTML("<p style='color:white'>Gareth W. Peters</p>"),
                    subtitle = HTML("<p style='color:white'>Janet & Ian Duncan Endowed Chair of Actuarial Science, <br>
                                  Chair Professor of Statistics for Risk and Insurance, <br>
                                  University of California, Santa Barbara</p>"),
                    backgroundImage = "https://cdn.statically.io/img/wallpaperaccess.com/full/1119564.jpg",
                    image = "Materials/gwp.png",
                    type = 2
                  ),
                  status = "teal",
                  boxToolSize = "xl",
                  collapsible = FALSE,
                  footer = HTML("<i class='fa-solid fa-envelope fa-xl' style = 'color:#0072B2;'></i> garethpeters@ucsb.edu<br><br>
                                <a href='https://www.linkedin.com/in/prof-dr-gareth-w-peters-3928b4139/'><i class='fa-brands fa-linkedin fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://www.researchgate.net/profile/Gareth-Peters'><i class='fa-brands fa-researchgate fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://papers.ssrn.com/sol3/cf_dev/AbsByAuth.cfm?per_id=2019678'><i class='fa-solid fa-paperclip fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://scholar.google.co.jp/citations?user=lsb_nJoAAAAJ&hl=en'><i class='fa-brands fa-google fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://www.qrslab.com/'><i class='fa-solid fa-user fa-xl' style = 'color:#0072B2;'></i></a>")
                ),
                userBox(
                  width = 6,
                  title = userDescription(
                    title = HTML("<p style='color:white'>Kylie-Anne Richards</p>"),
                    subtitle = HTML("<p style='color:white'>Investment Practices, Fortlake <br>
                                                  Lecturer Finance Discipline Group, <br> University of Technology Sydney</p>"),
                    backgroundImage = "https://cdn.statically.io/img/wallpaperaccess.com/full/1119564.jpg",
                    image = "Materials/kar.png",
                    type = 2
                  ),
                  status = "teal",
                  boxToolSize = "xl",
                  collapsible = FALSE,
                  footer = HTML("<i class='fa-solid fa-envelope fa-xl' style = 'color:#0072B2;'></i> Kylie-Anne.Richards@uts.edu.au<br><br>
                                <a href='https://www.linkedin.com/in/kylie-anne-richards-9660765/?originalSubdomain=au'><i class='fa-brands fa-linkedin fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://www.researchgate.net/profile/Kylie_Anne_Richards2'><i class='fa-brands fa-researchgate fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://papers.ssrn.com/sol3/cf_dev/AbsByAuth.cfm?per_id=2060205'><i class='fa-solid fa-paperclip fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://profiles.uts.edu.au/Kylie-Anne.Richards'><i class='fa-solid fa-user fa-xl' style = 'color:#0072B2;'></i></a>")
                ),
                userBox(
                  width = 6,
                  title = userDescription(
                    title = HTML("<p style='color:white'>Pasin Marupanthorn</p>"),
                    subtitle = HTML("<p style='color:white'>Graduate Student in Actuarial Mathematics, <br> Heriot-Watt University and <br> The Maxwell Institute for Mathematical Sciences</p>"),
                    backgroundImage = "https://cdn.statically.io/img/wallpaperaccess.com/full/1119564.jpg",
                    image = "Materials/pm.jpg",
                    type = 2
                  ),
                  status = "teal",
                  boxToolSize = "xl",
                  collapsible = FALSE,
                  footer = HTML("<i class='fa-solid fa-envelope fa-xl' style = 'color:#0072B2;'></i> pm122@hw.ac.uk<br><br>
                                <a href='https://www.linkedin.com/in/pasin-marupanthorn/?originalSubdomain=uk'><i class='fa-brands fa-linkedin fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://www.researchgate.net/profile/Pasin-Maruphanton-2'><i class='fa-brands fa-researchgate fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://papers.ssrn.com/sol3/cf_dev/AbsByAuth.cfm?per_id=5286317'><i class='fa-solid fa-paperclip fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://scholar.google.com/citations?user=NcoXQYYAAAAJ&hl=en'><i class='fa-brands fa-google fa-xl' style = 'color:#0072B2;'></i></a>
                                              <a href= 'https://oporkabbb.wixsite.com/math'><i class='fa-solid fa-user fa-xl' style = 'color:#0072B2;'></i></a>")
                )
              )
      )
    )
  )
)

server <- function(input, output, session) {
  # Every tab uses the same portfolio for this browser session.
  main_port <- inv_asset <- div_asset <- f1 <- NULL
  file1_Status <- file2_Historical <- file3_Weight <- file4_Schedule <- NULL
  file5_Weight_Div <- file6_Div_Dynamic <- file7_Attribute <- file8_Return <- NULL
  local_status <- local_prices <- FALSE
  comparison <- reactiveVal(NULL)
  observeEvent(input$portfolioReset, comparison(NULL), priority=50)
  step_done <- function(step, text, example=TRUE, result=NULL) {
    session$sendCustomMessage("portfolioDone", list(step=step,text=text,example=example,result=result))
  }
  warn <- function(msg) {
    session$sendCustomMessage("portfolioWarning",msg)
    showNotification(msg,type="warning",duration=7)
  }
  observeEvent(input$oilYear, {
    if(input$oilYear=="custom") return()
    dates <- oil_returns(input$oilYear)$Date
    updateDateInput(session,"stdate",value=dates[1])
    updateDateInput(session,"enddate",value=tail(dates,1))
  },ignoreInit=TRUE)
  observeEvent(input$oilGroup, {
    if(!all(oil_symbols %in% main_port)) return(warn("เพิ่มหุ้นตัวอย่างให้ครบ 12 ตัวในขั้น 1 ก่อน"))
    updateOrderInput(session,"inter",items=setdiff(main_port,oil_symbols),item_class="info")
    updateOrderInput(session,"source",items=oil_symbols[-(1:3)],item_class="info")
    updateOrderInput(session,"divt",items=oil_symbols[1:3],item_class="danger")
    updateCheckboxInput(session,"localAssets",value=TRUE)
    session$sendCustomMessage("grouped",TRUE)
  })
  
  ########Panel A###############
  data_yahoo  <- eventReactive(input$submit, {get_data(input$ticker)})
  data_stock <- eventReactive(input$submit, {get_stock_profile(input$ticker)})
  candel_stock <- eventReactive(input$submit, {candlestick_plot(data_yahoo(),input$ticker)})
  perf_stock <- eventReactive(input$submit, {performance_plot(data_yahoo(),input$ticker)})
  re_ticker <- eventReactive(input$add, {
    ticks <- unique(strsplit(toupper(trimws(input$ticker_sel)), "[,;[:space:]]+")[[1]])
    if(!length(ticks) || any(!grepl("^[A-Z0-9.^=-]+$",ticks))){
      warn("กรอกชื่อย่อหุ้น เช่น XOM, CVX")
      req(FALSE)
    }
    main_port <<- unique(c(main_port,ticks))
    step_done(1,paste("เพิ่มแล้ว",length(main_port),"ตัว · ดูรายชื่อในหุ้นรอเลือกที่ขั้น 2"),all(oil_symbols %in% main_port))
    main_port
  })

  output$lev_esg <- renderValueBox({
    valueBox(
      value = tags$p(data_stock()[4], style = "font-size: 70%;"),
      subtitle = tags$p(data_stock()[10], style = "font-size: 70%;"),
      color = ifelse(data_stock()[5] %in% validcol,data_stock()[5],'black'),
      icon = icon('seedling')
    )})
  output$total_esg <- renderValueBox({
    valueBox(
      value = tags$p(data_stock()[6], style = "font-size: 70%;"),
      subtitle = tags$p("Total ESG Score ", style = "font-size: 70%;"),
      color = ifelse(data_stock()[5] %in% validcol,data_stock()[5],'black'),
      icon = icon('tree')
    )})#icon("thumbs-up", lib = "glyphicon")
  output$e_score<- renderValueBox({
    valueBox(
      value = tags$p(data_stock()[7], style = "font-size: 70%;"),
      subtitle = tags$p('Environment', style = "font-size: 70%;"),
      color = 'light-blue',
      icon = icon('solar-panel')
    )})
  output$s_score<- renderValueBox({
    valueBox(
      value = tags$p(data_stock()[8], style = "font-size: 70%;"),
      subtitle = tags$p('Social', style = "font-size: 70%;"),
      color = 'aqua',
      icon = icon('hashtag')
    )})
  output$g_score <- renderValueBox({
    valueBox(
      value = tags$p(data_stock()[9], style = "font-size: 70%;"),
      subtitle = tags$p('Governance', style = "font-size: 70%;"),
      color = 'blue',
      icon = icon('handshake')
    )})
  
  
  #######Panel B; File 1######### 
  table_esg <- eventReactive(input$subesg, {
    port <- unique(c(as.character(input$source),as.character(input$divt)));
    if(!length(port)) {
      warn("ลากหุ้นเข้ากลุ่มหรือใช้ปุ่มจัดกลุ่มตัวอย่างก่อน")
      req(FALSE)
    }
    local_status <<- isTRUE(input$localAssets) && all(port %in% oil_symbols)
    if(local_status) {
      file1_Status <<- industry_status(as.character(input$source),as.character(input$divt))
      return(file1_Status)
    }
    tab_esg <- sapply(seq_along(port), function(i) unlist(get_esg_profile(port[i]))) %>% t() %>% data.frame();
    tab_esg$ESG <- as.numeric(tab_esg$ESG)
    tab_esg$Enironment <- as.numeric(tab_esg$Enironment)
    tab_esg$Social <- as.numeric(tab_esg$Social)
    tab_esg$Governance <- as.numeric(tab_esg$Governance)
    tab_esg$Status <- ifelse((port %in% as.character(input$source)),"Invest","Divest");
    file1_Status <<- tab_esg;
    output$ui_esg_table <- DTtable(file1_Status)
    file1_Status
  })
  
  
  
  #######Panel B; File 2######### 
  
  
  observeEvent(input$subup, {
    if(is.null(file1_Status)){
      feedbackWarning(
        inputId = "subup",
        show = FALSE,
        text = "Upload File before")
    }else{
      port <- unique(c(as.character(input$source),as.character(input$divt)))
      port_up <- setdiff(port,file1_Status$Ticker)
      if(length(port_up) != 0){
        tab_esg <- sapply(seq_along(port_up), function(i) unlist(get_esg_profile(port_up[i]))) %>% t() %>% data.frame()
        tab_esg$ESG <- as.numeric(tab_esg$ESG)
        tab_esg$Enironment <- as.numeric(tab_esg$Enironment)
        tab_esg$Social <- as.numeric(tab_esg$Social)
        tab_esg$Governance <- as.numeric(tab_esg$Governance)
        tab_esg$Status <- ifelse((port_up %in% as.character(input$source)),"Invest","Divest")
        file1_Status <<- rbind(file1_Status,tab_esg) %>% subset(Ticker %in% port)
      }else{
        dum <- rep(0,nrow(file1_Status))
        for(i in 1:length(file1_Status$Ticker)){
          dum[i] <-  ifelse((file1_Status$Ticker[i] %in% as.character(input$source)),"Invest","Divest")
        }
        file1_Status$Status <<- dum 
        file1_Status <<- file1_Status %>% subset(Ticker %in% port)
      }
      
      output$ui_esg_table <- DTtable(file1_Status)
    }
  })
  
  
  
  observeEvent(input$fileticker, {
    File <- input$fileticker
    shiny::validate(
      need(File != "", "No data has been uploaded")
    )
    tick <- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    if(ncol(tick) == 1){
      tick$inv <- rep("Invest",nrow(tick))
    }else if(ncol(tick) == 2){
      tick <- tick
    }else{
      tick <- NULL
    }
    inv_asset <<- as.character(tick[,1][tick[,2] == "Invest"])
    div_asset <<- as.character(tick[,1][tick[,2] == "Divest"])
    updateOrderInput(session,inputId = "source", items =  inv_asset, item_class = 'info')
    updateOrderInput(session,inputId = "divt", items =  div_asset, item_class = 'info')
  })
  
  observeEvent(input$file1, {
    File <- input$file1
    shiny::validate(
      need(File != "", "No data has been uploaded")
    )
    f1 <<- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    con1 <- (sum(sapply(f1, class) %in% c('interger', 'numeric')) == 0)
    con2 <- (sum(c("Status",'Ticker') %in% colnames(f1)) != 2)
    if(con1){
      showFeedbackWarning(
        inputId = "file1",
        text = "Require at least on column to be numeric")
    }else if(con2){
      showFeedbackWarning(
        inputId = "file1",
        text = "Missing columns of the names 'Ticker' and 'Status'" )
    }
    else if(FALSE %in% (unlist(f1$Status) %in% c('Invest', 'Divest'))){
      showFeedbackWarning(
        inputId = "file1",
        text = "Require Status to be 'Invest' or 'Divest'" )
    }else if(sum(is.na(f1)) != 0){
      showFeedbackWarning(
        inputId = "file1",
        text = "Missing Data Detected" )
    }else{
      local_status <<- local_prices <<- FALSE
      file1_Status <<- read.csv(File$datapath, header = TRUE, check.names = FALSE)
      step_done(2,"ใช้ตารางสถานะหุ้นจาก F1",FALSE)
      output$ui_esg_table <- DTtable(file1_Status)
      inv_asset <<- (file1_Status %>% dplyr::filter(Status == 'Invest'))$Ticker 
      div_asset <<- (file1_Status %>% dplyr::filter(Status == 'Divest'))$Ticker
      updateOrderInput(session,inputId = "source", items =  inv_asset, item_class = 'info')
      updateOrderInput(session,inputId = "divt", items =  div_asset, item_class = 'info')
    }
  }, ignoreNULL = FALSE)
  
  
  observeEvent(input$file2, {
    File <- input$file2
    shiny::validate(
      need(File != "", "No data has been uploaded")
    )
    f2 <- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    cons <- req.cons.file(f2,c("Date"))
    
    if(cons[1]){
      showFeedbackWarning(
        inputId = "file2",
        text = "Require at least on column to be numeric")
    }else if(cons[2]){
      showFeedbackWarning(
        inputId = "file2",
        text = "Missing the column of the names 'Date'" )
    }else if(cons[3]){
      showFeedbackWarning(
        inputId = "file2",
        text = "Missing Data Detected" )
    }else{
      local_prices <<- FALSE
      file2_Historical <<- read.csv(File$datapath, header = TRUE, check.names = FALSE)
      step_done(3,"ใช้ผลตอบแทนจาก F2",FALSE)
      plottab <- file2_Historical
      output$tab_return <- DTtable(round_tab(plottab))
      output$reportreturn <-  DTtable(return_summary_update(file2_Historical))
      output$naheatmap <- renderPlotly(NA_heatmap(file2_Historical))
    }
    
  }, ignoreNULL = FALSE)
  
  
  observeEvent(input$add, {
    remaining <- setdiff(re_ticker(),c(input$source,input$divt))
    updateOrderInput(session,inputId = "inter",items=remaining,item_class='info')
  })  
  
  observeEvent(input$reasset, {
    updateOrderInput(session,inputId = "inter", items =  NULL, item_class = 'info')
  })  
  
  
  batch <- eventReactive(input$subtime, {
    if(is.null(file1_Status)) { warn("กดสรุปการจัดกลุ่มในขั้น 2 ก่อน"); req(FALSE) }
    if(!isTRUE(input$stdate<=input$enddate)) {warn("ตรวจสอบวันที่เริ่มต้นและวันที่สิ้นสุด");req(FALSE)}
    local_prices <<- local_status
    if(local_prices) {
      daily <- oil_returns("all")
      d <- daily[daily$Date>=input$stdate & daily$Date<=input$enddate,c("Date",file1_Status$Ticker),drop=FALSE]
      if(nrow(d)<2) {warn("เลือกอย่างน้อย 2 วันซื้อขายในช่วงที่มีข้อมูล");req(FALSE)}
      file2_Historical <<- d
      return(d)
    }
    if(is.null(file1_Status)){
      noty(text = "Require Uploading File in Step 2 before", type = "warning")
    }else{
      
      data <- BatchGetSymbols(file1_Status$Ticker,
                              as.Date(input$stdate),
                              as.Date(input$enddate),
                              0.1)
      dataframe <- data[[2]] %>% dplyr::select(ticker,ref.date,ret.adjusted.prices) %>% drop_na() %>% dcast(ref.date ~ ticker) 
      colnames(dataframe)[which(names(dataframe) == "ref.date")] <- "Date"
      file2_Historical <<- dataframe
      file2_Historical}
  })
  
  output$tab_return <- DTtable(NULL);
  
  observeEvent(input$subtime,{
    plottab <- batch()
    file3_Weight <<- file5_Weight_Div <<- NULL
    step_done(3,paste(plottab$Date[1],"ถึง",tail(plottab$Date,1),"·",format(nrow(plottab),big.mark=","),"วันซื้อขาย"),local_prices)
    plottab[,2:ncol(plottab)] <- round(plottab[,2:ncol(plottab)],6);
    output$tab_return <- DTtable(plottab);
    output$reportreturn <-  DTtable(return_summary_update(batch()))
    output$naheatmap <- renderPlotly(NA_heatmap(file2_Historical))})
  
  
  
  
  output$comp_name <- renderText(data_stock()[1])
  output$comp_market <- renderText(data_stock()[14])
  output$comp_sec <- renderText(paste0("Sector: ", data_stock()[2],", Subsector: ",data_stock()[3]))
  output$comp_sum <- renderText(paste0("Market Cap : ", data_stock()[11],", PE Ratio: ",data_stock()[12],", Forward Dividend & Yield: ",data_stock()[13]))
  output$perf_fig <- renderPlotly(perf_stock()[[2]])  
  output$perf_table <- DTtable(perf_stock()[[1]]) 
  output$verb <- renderText(paste(re_ticker(),collapse="   ·   "))
  
  observeEvent(input$subesg, {
    status <- table_esg()
    file2_Historical <<- file3_Weight <<- file5_Weight_Div <<- NULL
    local_prices <<- FALSE
    output$ui_esg_table <- DTtable(status)
    sold <- status$Ticker[status$Status=="Divest"]
    step_done(2,paste("ถือไว้",nrow(status)-length(sold),"ตัว · ลด",length(sold),"ตัว",
           if(local_status) "· ค่า 1 คืออยู่ในหมวดนั้น 0 คืออยู่นอกหมวด" else ""),
           local_status && setequal(status$Ticker,oil_symbols) && setequal(sold,oil_symbols[1:3]))
  },priority=20)
  
  output$reportreturn <- DTtable(NULL)
  
  output$tab_return <- DTtable(NULL)
  
  
  output$ui_esg_table_com <-  DTtable(NULL)
  
  observeEvent(list(input$file1, input$subesg, input$subup), {
    shiny::validate(
      need((!is.null(input$file1))||(input$subesg == TRUE)||(input$subup == TRUE), "Please select a weight")
    )
    output$ui_esg_table_com  <- DTtable(round(plotstart(file1_Status),2) %>% rownames_to_column('Status'));
    updatePickerInput(session, inputId = "selq", choices = file1_Status[, sapply(file1_Status, class) %in% c('numeric','integer'), drop=FALSE] %>% colnames())})
  
  observeEvent(input$subman, {
    if((as.numeric(input$perc) > 1)||(as.numeric(input$perc) < 0)||(is.na(as.numeric(input$perc)))){
      feedbackWarning(
        inputId = "perc",
        show = TRUE,
        text = "Please input number from 0 to 1"
      )}else if(is.null(file1_Status)){
        noty("Require Table of Attributes", type = 'warning')
      }else{
        file1_Status <<- auto_selection(file1_Status, input$selq, as.numeric(input$perc),input$seldec)
        output$ui_esg_table <- DTtable(file1_Status)
        output$ui_esg_table_com  <- DTtable(round(plotstart(file1_Status),2) %>% rownames_to_column('Status'))
        updateOrderInput(session,inputId = "source", items = (file1_Status %>% dplyr::filter(Status == "Invest") %>% drop_na())$Ticker, item_class = 'info')
        updateOrderInput(session,inputId = "divt", items =  (file1_Status %>% dplyr::filter(Status == "Divest") %>% drop_na())$Ticker, item_class = 'info')
        
      }})
  
  
  observeEvent(input$subremove, {
    if(is.null(file1_Status)){
      noty("Require Table of Attributes", type = 'warning')
    }else{
      file1_Status <<- na.omit(file1_Status)
      output$ui_esg_table <- DTtable(file1_Status)
      output$ui_esg_table_com  <- DTtable(round(plotstart(file1_Status),2) %>% rownames_to_column('Status'))
      updateOrderInput(session,inputId = "source", items = (file1_Status %>% dplyr::filter(Status == "Invest") %>% drop_na())$Ticker, item_class = 'info')
      updateOrderInput(session,inputId = "divt", items =  (file1_Status %>% dplyr::filter(Status == "Divest") %>% drop_na())$Ticker, item_class = 'info')
      
    }})
  
  #####Render Radar Chart
  output$candel <- renderPlotly(candel_stock())
  
  
  #####Render Boxlot of Assset Returns
  
  observeEvent(input$file2,{
    updatePickerInput(session, "rankby", choices =list("Ticker","Return", "Volatility", "Sharpe", "MDD", "Sortino", "Return.cumulative", "VaR"))
  })
  observeEvent(input$subtime,{
    shiny::validate(need(!is.null(file1_Status)," "))
    updatePickerInput(session, "rankby", choices =list("Ticker","Return", "Volatility", "Sharpe", "MDD", "Sortino", "Return.cumulative", "VaR"))
  })
  
  
  output$boxasset <- renderPlotly(NULL)
  
  observeEvent(input$rankby, {
    shiny::validate(
      need(!is.null(input$rankby),"Please upload Historical Return")
    )
    output$boxasset <- renderPlotly(boxplot_assets(file2_Historical, as.character(input$rankby)))
  })
  
  
  ############################Panel B: File 3####################################
  
  observeEvent(input$file3, {
    File <- input$file3
    shiny::validate(
      need(File != "", "No data has been uploaded")
    )
    
    f3 <- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    cons <- req.cons.file(f3,c("Date"))
    
    if(cons[1]){
      showFeedbackWarning(
        inputId = "file3",
        text = "Require at least on column to be numeric")
    }else if(cons[2]){
      showFeedbackWarning(
        inputId = "file3",
        text = "Missing the column of the names 'Date'" )
    }else if(cons[3]){
      showFeedbackWarning(
        inputId = "file3",
        text = "Missing Data Detected" )
    }else if(sum(sapply(f3[,-1],class) %in% c('integer','numeric')) != ncol(f3[,-1])){
      showFeedbackWarning(
        inputId = "file3",
        text = "Detected Non-numeric Colunms" )
    }else if(ncol(f3) <= 2){
      showFeedbackWarning(
        inputId = "file3",
        text = "Portfolio need more than one asset" )
    }else{
      file3_Weight <<- f3
      output$weight <- DTtable(file3_Weight)
    }
  }, ignoreNULL = FALSE)
  
  
  ###Calculate Weight
  get_weight <- eventReactive(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    if(is.null(file1_Status)||is.null(file2_Historical)){
      warn("สรุปกลุ่มหุ้นในขั้น 2 และดึงข้อมูลในขั้น 3 ก่อน")
      req(FALSE)
    }else{
      if(is.null(input$file3)){
        updateProgressBar(id = 'pb', value = 0, total = 100, title = "กำลังคำนวณน้ำหนัก")
        x <- file2_Historical
        type <- input$type
        tau <- as.integer(input$tau)
        reb <- as.integer(input$reb)
        lim <- as.integer(input$limselect)*as.numeric(input$shortlim)
        filew <- NULL
        
        one <- as.matrix(rep(1,ncol(x)-1))

        
        if(!is.finite(reb) || reb<1) {warn("ระยะห่างต้องเป็นจำนวนวันตั้งแต่ 1 ขึ้นไป");req(FALSE)}
        if(type=="0") {
          # Equal weights require no look-back. Keep full precision for broker fees.
          dates <- x$Date[seq(1,nrow(x),reb)]
          n <- ncol(x)-1L
          file3_Weight <<- data.frame(Date=dates,matrix(1/n,length(dates),n,dimnames=list(NULL,names(x)[-1])),check.names=FALSE)
          return(list(file3_Weight,NULL,NULL,dates))
        }
        if(!is.finite(tau)||tau<2||tau>reb||reb>nrow(x)){
          warn("จำนวนวันย้อนหลังต้องไม่น้อยกว่า 2 และไม่เกินระยะห่างของรอบหรือช่วงข้อมูล")
          req(FALSE)
        }
        rebdate <- x[seq(reb,nrow(x),reb),]$Date
        
        returnmat <- lapply(seq_along(rebdate), function(i) {rowre <- which(x$Date == as.Date(rebdate[i])); x[(rowre-tau):(rowre-1),-1]}) %>%
          lapply(function(m) {m[is.na(m)] <- 0; m}) %>% lapply(function(m) {ifelse(length(m[m == 0]) == 0, m <- m,m[m == 0] <- rnorm(length(m[m == 0]),0.0001,0.0001)); m}) 
        
        if(!(as.character(type) %in% c("0","1"))){
          covmat <- vector("list", length = length(returnmat))
          invcov <- vector("list", length = length(returnmat))
          
          for(j in 1:length(returnmat)){
            covmat[[j]] <- cov(returnmat[[j]])
            if(log10(kappa(covmat[[j]])) >= 5){
              covmat[[j]] <- as.matrix(covOGK(returnmat[[j]],sigmamu = s_mad)$cov)  
              dimnames(covmat[[j]]) <- list(colnames(x)[-1],colnames(x)[-1])
              s <- as.matrix(solve(as.matrix(covmat[[j]],tol = 1E-1000)))
              s[lower.tri(s)] <- t(s)[lower.tri(s)]
              invcov[[j]] <- s
            }else{
              s <- as.matrix(solve(as.matrix(covmat[[j]],tol = 1E-1000)))
              s[lower.tri(s)] <- t(s)[lower.tri(s)]
              invcov[[j]] <- s
            }
            title <- ifelse(j == length(returnmat),"Done","Calculating, please wait")
            updateProgressBar(id = 'pb', value = j, total = length(returnmat), title = title)
          }
        }else{
          covmat <- NULL
        }
        
        
        if(is.null(filew)){
          switch(as.character(type),
                 "0" = {w <- matrix(rep(1/ncol(x[,-1]),(ncol(x[,-1])*length(rebdate))),length(rebdate),ncol(x[,-1])) %>% `colnames<-`(colnames(x[,-1])) %>% as.data.frame(check.names = FALSE); covmat <- NULL},
                 "1" = {w <- lapply(returnmat, function(y) {m <- apply(y,2,mean); m <- m+ifelse(min(m) >= 0,0,-min(m)+0.001); m/sum(m)}) %>% bind_rows() %>% as.data.frame(check.names = FALSE); covmat <- NULL},
                 "2" = {w <- lapply(invcov, function(y) {numer <- t(one)%*%y;  numer/sum(numer)}) %>% lapply(as.data.frame, check.names = FALSE) %>% bind_rows()},
                 "3" = {w <- sapply(seq_along(invcov), function(i) {mu <- matrix(apply(returnmat[[i]] ,2,mean)); numer <- t(mu)%*%invcov[[i]];
                 numer/sum(numer)}) %>% t() %>% as.data.frame(check.names = FALSE) %>% `colnames<-`(colnames(x)[-1])},
                 "4" = {w <- lapply(covmat, function(y) {ec <- eigen(y); as.matrix(apply(ec$vectors,2,function(n) n/sum(n)))%*%matrix(ec$values/sum(ec$values))}) %>%
                   lapply(function(m) as.data.frame(t(m), check.names = FALSE)) %>% bind_rows() %>% `colnames<-`(colnames(x)[-1]) }
          )
          
          if(lim != 0){w <- apply(w,1,box_constrain, Short_Limit = lim) %>% t() %>% data.frame(check.names = FALSE)}
          
          w <- cbind(rebdate,w) %>% as.data.frame(check.names = FALSE) %>% `colnames<-`(c('Date',colnames(w)))
        }else{
          w <- filew
          w[,2:ncol(w)] <- round(w[,2:ncol(w)],6)
        }
        Weightset <- list(w,returnmat,covmat,rebdate)
      }else{
        Weightset <-  list(file3_Weight, multipywtoreturn(file3_Weight,file2_Historical),NULL,file3_Weight$Date)
      }
      file3_Weight <<- Weightset[[1]];
      file3_Weight[,2:ncol(file3_Weight)] <<- round(file3_Weight[,2:ncol(file3_Weight)],6);
      list(file3_Weight,Weightset[[2]],Weightset[[3]],Weightset[[4]])}})
  

  
  
  
  output$weight <- DTtable(NULL) #For render
  
  
  observeEvent(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    req(!is.null(get_weight()))
    file5_Weight_Div <<- NULL
    output$weight <- DTtable(round_tab(get_weight()[[1]]))
    updateProgressBar(id="pb",value=100,total=100,title="คำนวณน้ำหนักแล้ว")
    step_done(4,if(input$type=="0" && is.null(input$file3)) paste("แบ่งเท่ากัน · หุ้นละ",round(100/(ncol(file3_Weight)-1),2),"%") else "ได้ตารางน้ำหนักแล้ว",input$type=="0" && is.null(input$file3))
  }) #For update
  
  
  output$plotw3 <- renderPlotly(NULL) 
  
  shiny_asset_weight_plot <- eventReactive(input$selcom, asset_weight_plot(get_weight()[[1]],as.character(input$selcom)))
  observeEvent(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    updatePickerInput(session, "selcom", choices = colnames(get_weight()[[1]])[-1])
  }) #For update choice
  observeEvent(input$selcom, output$plotw3 <- renderPlotly(shiny_asset_weight_plot())) #For update plot
  
  
  output$plotw3F <- renderPlotly(NULL)  #For render
  output$plotw3Fshort <- renderPlotly(NULL)  #For render
  output$plotw3Flong <- renderPlotly(NULL)  #For render
  output$plotw3Ftab <- renderDT(NULL)  #For render
  
  
  shiny_plot_fundamental <- eventReactive(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    plot_fundamental(get_weight()[[1]],file1_Status)})
  observeEvent(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    output$plotw3F <- renderPlotly(shiny_plot_fundamental()[[1]])
    output$plotw3Fshort <- renderPlotly(shiny_plot_fundamental()[[3]])
    output$plotw3Flong <- renderPlotly(shiny_plot_fundamental()[[2]])
    output$plotw3Ftab <- DTtable(shiny_plot_fundamental()[[4]])
  }) #For update plot
  
  
  ###Render Asset Weight Plot (Dummy)
  output$plotw3port <- renderPlotly(NULL)  #For render
  
  ###Render Asset Weight Plot
  shiny_plot_portfolio_weight <- eventReactive(list(input$subweight,input$file3), plot_portfolio_weight(get_weight()[[1]],file1_Status,as.character(input$selcat),as.Date(input$seldate)))
  observeEvent(list(input$subweight,input$file3), {
    output$plotw3Ftab <- DTtable(shiny_plot_fundamental()[[4]])
    updatePickerInput(session, "selcat", choices = colnames(file1_Status))
    updatePickerInput(session, "seldate", choices = as.character(unlist(get_weight()[[1]]$Date), use.names = FALSE))
  }) #For update choice
  observeEvent(input$selcat, output$plotw3pOort  <- renderPlotly(plot_portfolio_weight(get_weight()[[1]],file1_Status,as.character(input$selcat),as.Date(input$seldate)))) #For update plot
  observeEvent(input$seldate, output$plotw3port  <- renderPlotly(plot_portfolio_weight(get_weight()[[1]],file1_Status,as.character(input$selcat),as.Date(input$seldate)))) #For update plot
  
  
  ###Calculate Risk Profiles
  
  risk <- eventReactive(list(input$subweight,input$file3),{
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    all_performance_table(file2_Historical, file3_Weight)})
  
  ###Render Risk Profiles (Dummy)
  output$plotw3risk <- DTtable(NULL)  #For render
  
  ###Render Risk Profiles
  observeEvent(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    output$plotw3risk <- DTtable({tabr <- risk();
    tabr[,sapply(tabr, class) %in% c('numeric','integer')] <- round(tabr[,sapply(tabr, class) %in% c('numeric','integer')],6);
    tabr})}) #For update plot
  
  
  ###Render Risk Profiles Plot (Dummy)
  output$plotw3riskplot <- renderPlotly(NULL)  #For render
  
  ###Render Risk Profiles Plot
  shiny_plot_performance_table <- eventReactive(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    plot_performance_table(risk())})
  observeEvent(list(input$subweight,input$file3) , {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    output$plotw3riskplot <- renderPlotly(shiny_plot_performance_table())}) #For update plot
  
  
  ###Render Radar Plot (Dummy)
  output$radar <- renderPlotly(NULL)  #For render
  
  ###Render Risk Profiles Plot
  shiny_plot_radar <- eventReactive(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    plot_radar(risk())})
  
  observeEvent(list(input$subweight,input$file3) , {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    output$radar <- renderPlotly(plot_radar(risk()))}) #For update plot
  
  ###Render Efficiency Frontier (Dummy)
  output$eff <- renderPlotly(NULL)  #For render
  
  ###Render Efficiency Frontier
  shiny_efficient_fontier <- eventReactive(input$subeff, efficient_fontier(file2_Historical,file3_Weight))
  observeEvent(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    updatePickerInput(session, "seldateeff", choices = as.character(unlist(get_weight()[[1]]$Date), use.names = FALSE))}) #For update choice
  observeEvent(input$subeff , output$eff <- renderPlotly(plot_efficient_fontier(shiny_efficient_fontier()[[1]],file2_Historical,shiny_efficient_fontier()[[2]],input$seldateeff)))
  observeEvent(input$seldateff, output$eff  <- renderPlotly(plot_efficient_fontier(shiny_efficient_fontier()[[1]],file2_Historical,shiny_efficient_fontier()[[2]],input$seldateeff))) #For update plot
  
  
  ############################Panel B: File 4####################################
  
  observeEvent(input$file4, {
    File <- input$file4
    shiny::validate(
      need(File != "", "No data has been uploaded")
    )
    
    f4 <- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    cons <- req.cons.file(f4,c("Date","Bound"))
    
    if(cons[1]){
      showFeedbackWarning(
        inputId = "file4",
        text = "Require at least on column to be numeric")
    }else if(cons[2]){
      showFeedbackWarning(
        inputId = "file4",
        text = "Missing the column of the names 'Date' or 'Bound'" )
    }else if(cons[3]){
      showFeedbackWarning(
        inputId = "file4",
        text = "Missing Data Detected" )
    }else{
      file4_Schedule  <<- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    }
  }, ignoreNULL = FALSE)
  
  
  observeEvent(input$subdiv, {
    if((is.null(file1_Status))||(is.null(file2_Historical))||(is.null(file3_Weight))){
      warn("ทำขั้น 2 ถึง 4 ก่อนคำนวณแผนลดหุ้น")
      req(FALSE)
    }else{
      if(!all(c("Divest","Invest") %in% file1_Status$Status)) {
        file4_Schedule <<- NULL
        return(warn("ต้องมีทั้งหุ้นที่จะถือและหุ้นที่จะลดในขั้น 2"))
      }
      file5_Weight_Div <<- NULL
      file4_Schedule <<- tryCatch(oil_plan(input$rate,input$m,input$a,input$lastdate,file3_Weight),
        error=function(e) { warn(conditionMessage(e)); NULL })
    }
  },priority=20)
  
  
  ###Update End Date Selection
  observeEvent(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    dates <- as.character(get_weight()[[1]]$Date[-1])
    updateSelectInput(session,"lastdate",choices=dates,selected=tail(dates,1))}) #For update choice
  
  ###Render Divestment Schedule (Dummy)
  output$plot4divtab <- DTtable(NULL)  #For render
  
  ###Render Divestment Schedule
  
  observeEvent(list(input$subdiv,input$file4), {
    shiny::validate(need((!is.null(file3_Weight)),""))
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    output$plot4divtab <- DTtable({file4_Schedule})}) #For update plot
  
  ###Render Divestment Table (Dummy)
  output$plot4divtabsum <- DTtable(NULL)  #For render
  
  
  ###Render Divestment Preview
  output$plot4divpreview <- renderPlotly(NULL)
  observeEvent(input$subdivpreview,{ 
    shiny::validate(need((!is.null(file3_Weight)),""))
    shiny::validate(need((input$subdivpreview >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    plan <- tryCatch(oil_plan(input$rate,input$m,input$a,input$lastdate,file3_Weight),
                     error=function(e) { warn(conditionMessage(e)); NULL })
    req(plan)
    remaining <- rowSums(div_weight(file3_Weight,plan,file1_Status)[file1_Status$Ticker[file1_Status$Status=="Divest"]])
    output$plot4divpreview <- renderPlotly({
      fig <- plotly::plot_ly(x=plan$Date,y=remaining,type="scatter",mode="lines+markers",
                            hovertemplate="%{x|%Y-%m-%d} · %{y:.2%}<extra></extra>")
      plotly::layout(fig,xaxis=list(title="",nticks=4),yaxis=list(title="น้ำหนักหุ้นกลุ่มที่จะลด",tickformat=".1%",rangemode="tozero"))
    })
  })
  
  ###Render Divestment Table
  shiny_div_weight <- eventReactive(list(input$subdiv,input$file4),{ 
    shiny::validate(need((!is.null(file3_Weight)),""))
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    req(file4_Schedule)
    updateProgressBar(id = 'pb2', value = 0, total = 100, title = "กำลังคำนวณแผน")
    div_weight(w = file3_Weight,Schedule = file4_Schedule, found = file1_Status)
  })
  
  observeEvent(list(input$subdiv,input$file4),{
    shiny::validate(need((!is.null(file3_Weight)),""))
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    file5_Weight_Div <<- shiny_div_weight()
    output$plot4divtabsum <- DTtable(round_tab(shiny_div_weight()))
    updateProgressBar(id="pb2",value=100,total=100,title="คำนวณแผนแล้ว")
    sold <- file1_Status$Ticker[file1_Status$Status=="Divest"]
    method <- if (is.null(input$file4)) oil_methods[[input$rate]] else "แผนจาก F4"
    summary <- oil_plan_text(method,file3_Weight,file5_Weight_Div,sold)
    if (input$rate=="2" && is.null(input$file4) && all(file4_Schedule$Bound[file4_Schedule$Bound>0] >= max(rowSums(file3_Weight[sold]))))
      summary <- paste(summary,"· ก่อนวันสิ้นสุด น้ำหนักยังไม่เกินเพดาน ถ้าอยากเห็นการทยอยลดเร็วขึ้น ลองเพิ่มค่า a หรือเลือกช่วงเวลาที่ยาวขึ้น")
    step_done(5,summary,is.null(input$file4))
  }) #For update plot
  
  
  
  
  #input$test1 | input$test2
  
  ###Render In-Div Sum (Dummy)
  output$plotw3InDiv1 <- renderPlotly(NULL)  #For render
  output$plotw3InDiv2 <- renderPlotly(NULL)  #For render
  
  ###Render In-Div Sum
  shiny_plot_div_Sch <- eventReactive(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    plot_div_Sch(file3_Weight,file1_Status,file4_Schedule, file5_Weight_Div)})
  observeEvent(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    output$plotw3InDiv1 <- renderPlotly(shiny_plot_div_Sch()[[1]])}) #For update plot
  observeEvent(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    output$plotw3InDiv2 <- renderPlotly(shiny_plot_div_Sch()[[2]])}) #For update plot
  
  
  
  ###
  ###Render Asset Weight Plot (Dummy)
  output$plotw3div <- renderPlotly(NULL)  #For render
  
  ###Render Asset Weight Plot
  shiny_asset_weight_plot_div <- eventReactive(input$selcomdiv, asset_weight_plot_div(file3_Weight,file5_Weight_Div,as.character(input$selcomdiv)))
  observeEvent(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    updatePickerInput(session, "selcomdiv", choices = colnames(shiny_div_weight())[-1])}) #For update choice
  observeEvent(input$selcomdiv, output$plotw3div <- renderPlotly(shiny_asset_weight_plot_div())) #For update plot
  
  ###Render Asset Weight Plot (Dummy)
  output$plotw3portdiv <- renderPlotly(NULL)  #For render
  
  ###Render Asset Weight Plot
  shiny_plot_portfolio_weight_div <- eventReactive(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    plot_portfolio_weight_div(file3_Weight,shiny_div_weight(),file1_Status,as.character(input$selcatdiv),as.Date(input$seldatediv))
  })
  observeEvent(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    updatePickerInput(session, "selcatdiv", choices = colnames(file1_Status))
    updatePickerInput(session, "seldatediv", choices = as.character(unlist(shiny_div_weight()$Date), use.names = FALSE))}) #For update choice
  
  observeEvent(input$selcatdiv, output$plotw3portdiv  <- renderPlotly(plot_portfolio_weight_div(file3_Weight, shiny_div_weight(),file1_Status,as.character(input$selcatdiv),as.Date(input$seldatediv)))) #For update plot
  observeEvent(input$seldatediv, output$plotw3portdiv  <- renderPlotly(plot_portfolio_weight_div(file3_Weight, shiny_div_weight(),file1_Status,as.character(input$selcatdiv),as.Date(input$seldatediv)))) #For update plot
  
  
  ###Calculate Risk Profiles
  
  riskdiv <- eventReactive(list(input$subdiv,input$file4),{
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    all_performance_table(file2_Historical, shiny_div_weight())})
  
  ###Render Risk Profiles (Dummy)
  output$plotw3riskdiv <- DTtable(NULL)  #For render
  
  ###Render Risk Profiles
  observeEvent(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    output$plotw3riskdiv <- DTtable({tabr <- riskdiv();
    tabr[,sapply(tabr, class) %in% c('numeric','integer')] <- round(tabr[,sapply(tabr, class) %in% c('numeric','integer')],6);
    tabr})}) #For update plot
  
  
  ###Render Risk Profiles Plot (Dummy)
  output$plotw3riskplotdiv <- renderPlotly(NULL)  #For render
  
  ###Render Risk Profiles Plot
  shiny_plot_performance_table_div <- eventReactive(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    plot_performance_table_div(risk(),riskdiv())})
  observeEvent(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    output$plotw3riskplotdiv <- renderPlotly(shiny_plot_performance_table_div())}) #For update plot
  
  ###Render Fundamental (Dummy)
  ###Render Asset Weight Plot
  shiny_asset_weight_plot <- eventReactive(input$selcom, asset_weight_plot(get_weight()[[1]],as.character(input$selcom)))
  observeEvent(list(input$subweight,input$file3), {
    shiny::validate(need((input$subweight >= 1)||(!is.null(input$file3)), "Data is needed"))
    updatePickerInput(session, "selcom", choices = colnames(get_weight()[[1]])[-1])}) #For update choice
  observeEvent(input$selcom, output$plotw3 <- renderPlotly(shiny_asset_weight_plot())) #For update plot
  
  ###Render Fundamental (Dummy)
  output$plotw3Fdiv <- renderPlotly(NULL)  #For render
  output$plotw3Fshortdiv <- renderPlotly(NULL)  #For render
  output$plotw3Flongdiv <- renderPlotly(NULL)  #For render
  output$plotw3Ftabdiv <- renderDT(NULL)  #For render
  
  ###Render Fundamental
  shiny_plot_fundamental_div <- eventReactive(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    plot_fundamental_div(file3_Weight, file5_Weight_Div, file1_Status)})
  observeEvent(list(input$subdiv,input$file4), 
               {shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
                 output$plotw3Fdiv <- renderPlotly(shiny_plot_fundamental_div()[[1]])
                 output$plotw3Fshortdiv <- renderPlotly(shiny_plot_fundamental_div()[[3]])
                 output$plotw3Flongdiv <- renderPlotly(shiny_plot_fundamental_div()[[2]])
                 output$plotw3Ftabdiv <- DTtable(shiny_plot_fundamental_div()[[4]])
               }) #For update plot
  
  
  
  
  
  ###Render Radar Plot (Dummy)
  output$radardiv <- renderPlotly(NULL)  #For render
  
  ###Render Risk Profiles Plot
  shiny_plot_radar_div <- eventReactive(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    plot_radar(risk(),riskdiv())})
  observeEvent(list(input$subdiv,input$file4), {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    output$radardiv <- renderPlotly(plot_radar_div(risk(),riskdiv()))}) #For update plot
  
  
  ###Render Different Table (Dummy)
  output$plotdiftable <- renderDT(NULL)  #For render
  
  ###Render Different Table (Dummy)
  output$plotdifboxplot <- renderPlotly(NULL)  #For render
  
  ###Render Different Table 
  shiny_diff_summary <- eventReactive(input$sub.ly.st5, {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    diff_summary(risk(),riskdiv(),shiny_plot_fundamental()[[4]],shiny_plot_fundamental_div()[[4]],as.numeric(input$ly.st5))})  
  observeEvent(input$sub.ly.st5, {
    shiny::validate(need((input$subdiv >= 1)||(!is.null(input$file4)),"data required to be uploaded"))
    output$plotdiftable <- DTtable(cbind(Date = shiny_diff_summary()[[1]][,1],round(shiny_diff_summary()[[1]][,-1],6)))
    output$plotdifboxplot <- renderPlotly(shiny_diff_summary()[[2]])}) #For update plot
  
  
  # output$tablefile <- renderTable({
  #   File <- input$fileticker
  #   shiny::validate(
  #     need(File != "", "No data has been uploaded")
  #   )
  #   read.csv(File$datapath, header = TRUE, check.names = FALSE)
  # })
  
  
  ################################################################################
  ########################File 5 Optional#########################################
  
  output$div_dynamic <- DTtable(NULL)
  output$hist_return  <- DTtable(NULL)
  output$found  <- DTtable(NULL)
  
  observeEvent(input$file6, {
    File <- input$file6
    shiny::validate(
      need(File != "", "No data has been uploaded")
    )
    
    f6 <- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    cons <- req.cons.file(f6,c("Date","PORTNAME"))
    
    if(cons[1]){
      showFeedbackWarning(
        inputId = "file6",
        text = "Require at least on column to be numeric")
    }else if(cons[2]){
      showFeedbackWarning(
        inputId = "file6",
        text = "Missing the column of the names 'PORTNAME' or 'Date" )
    }else if(cons[3]){
      showFeedbackWarning(
        inputId = "file6",
        text = "Missing Data Detected" )
    }else{
      file6_Div_Dynamic <<- read.csv(File$datapath, header = TRUE, check.names = FALSE)
      output$div_dynamic <- DTtable(file6_Div_Dynamic)
    }
  }, ignoreNULL = FALSE)
  
  
  observeEvent(input$file7, {
    File <- input$file7
    shiny::validate(
      need(File != "", "No data has been uploaded")
    )
    #change name
    f7 <- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    cons <- req.cons.file(f7,c("Ticker","Status"))
    
    if(cons[1]){
      showFeedbackWarning(
        inputId = "file7",
        text = "Require at least on column to be numeric")
    }else if(cons[2]){
      showFeedbackWarning(
        inputId = "file7",
        text = "Missing the column of the names 'PORTNAME' or 'Date" )
    }else if(cons[3]){
      showFeedbackWarning(
        inputId = "file7",
        text = "Missing Data Detected" )
    }else{
      file7_Attribute  <<- read.csv(File$datapath, header = TRUE, check.names = FALSE)
      output$found <- DTtable(file7_Attribute)
    }
  }, ignoreNULL = FALSE)
  
  observeEvent(input$file8, {
    File <- input$file8
    shiny::validate(
      need(File != "", "No data has been uploaded")
    )
    #change name
    
    f8 <- read.csv(File$datapath, header = TRUE, check.names = FALSE)
    cons <- req.cons.file(f8,c("Date"))
    
    if(cons[1]){
      showFeedbackWarning(
        inputId = "file8",
        text = "Require at least on column to be numeric")
    }else if(cons[2]){
      showFeedbackWarning(
        inputId = "file8",
        text = "Missing the column of the name 'Date" )
    }else if(cons[3]){
      showFeedbackWarning(
        inputId = "file8",
        text = "Missing Data Detected" )
    }else{
      file8_Return  <<- read.csv(File$datapath, header = TRUE, check.names = FALSE)
      output$hist_return  <- DTtable(round_tab(file8_Return))
    }
  }, ignoreNULL = FALSE)
  
  
  ###Render Different Table (Dummy)
  observeEvent(input$subcomp, {
    comparison(NULL)
    if(input$compareSource=="files") {
      if(is.null(input$file6)||is.null(input$file7)||is.null(input$file8))
        return(warn("เลือกไฟล์ F5, F1 และ F2 ในส่วนเพิ่มเติมให้ครบ"))
      file6_Div_Dynamic <<- read.csv(input$file6$datapath,check.names=FALSE)
      file7_Attribute <<- read.csv(input$file7$datapath,check.names=FALSE)
      file8_Return <<- read.csv(input$file8$datapath,check.names=FALSE)
      step_done(6,"ดูตารางและกราฟจากไฟล์ในส่วนเพิ่มเติม",FALSE)
      return()
    }
    if(is.null(file5_Weight_Div)||is.null(file3_Weight)||is.null(file2_Historical))
      return(warn("คำนวณน้ำหนักในขั้น 4 และ 5 ก่อน"))
    d <- file2_Historical
    w <- file3_Weight
    after <- file5_Weight_Div
    file6_Div_Dynamic <<- rbind(transform(w,PORTNAME="Original"),transform(after,PORTNAME="After"))
    file7_Attribute <<- file1_Status
    file8_Return <<- d
    output$found <- DTtable(file7_Attribute)
    output$hist_return <- DTtable(round_tab(d))
    output$div_dynamic <- DTtable(round_tab(file6_Div_Dynamic))
    if(!local_prices || any(w[-1]<0) || any(after[-1]<0)){
      step_done(6,"ดูกราฟก่อนหักค่าธรรมเนียมในส่วนเพิ่มเติม · การเทียบโบรกเกอร์ใช้กับข้อมูลในเครื่องและน้ำหนักที่ไม่ติดลบเท่านั้น",FALSE)
      return()
    }
    if(!isTRUE(input$oilFee>=1 && input$oilFee<=100))return(warn("กรอกอัตราแลกเปลี่ยน 1–100 บาทต่อดอลลาร์"))
    tryCatch({
      result <- compare_current(d,w,after,input$oilBroker,input$oilFee,input$oilFree)
      method <- if (is.null(input$file4)) oil_methods[[input$rate]] else "แผนจาก F4"
      pair <- analysis_data(file6_Div_Dynamic,d)
      pair$method <- method
      comparison(pair)
      for (id in c("op2Source","op3Source")) updateSelectInput(session,id,selected="current")
      step_done(6,paste(method,"· พร้อมใช้ทั้งสองพอร์ตในขั้น 7 และ 8"),TRUE,result)
    },error=function(e) {
      message(conditionMessage(e))
      warn("ตรวจสอบวันที่และน้ำหนักในขั้น 3–5 แล้วลองอีกครั้ง")
    })
  },priority=20)
  output$plotcom1 <- renderPlotly(NULL)  #For render
  
  
  ###Render Different Table 
  observeEvent(input$subcomp, {req(file6_Div_Dynamic);updatePickerInput(session, "selcomcom", choices = colnames(file6_Div_Dynamic)[-c(1,ncol(file6_Div_Dynamic))])}) #For update choice
  observeEvent(input$subcomp, output$plotcom1 <- renderPlotly(multicomp(file6_Div_Dynamic,as.character(input$selcomcom)))) #For update plot
  
  
  
  ###Render Different Table (Dummy)
  output$plotcom2 <- renderPlotly(NULL)  #For render
  output$plotcom3 <- renderPlotly(NULL)  #For render
  
  ###Render Different Table 
  shiny_plot_div_Sch_comp <- eventReactive(input$subcomp, plot_div_Sch_comp(file6_Div_Dynamic,file7_Attribute)) 
  observeEvent(input$subcomp, output$plotcom2 <- renderPlotly(shiny_plot_div_Sch_comp()[[1]])) #For update plot
  observeEvent(input$subcomp, output$plotcom3 <- renderPlotly(shiny_plot_div_Sch_comp()[[2]])) #For update plot
  
  
  
  ###Render Different Table (Dummy)
  output$plotcom4 <- renderPlotly(NULL)  #For render
  output$plotcom5 <- renderPlotly(NULL)  #For render
  output$plotcom6 <- renderPlotly(NULL)  #For render
  output$plotcom7 <- renderPlotly(NULL)  #For render
  output$plotcom8 <- renderPlotly(NULL)  #For render
  output$tab1 <- DTtable(NULL)
  output$tab2 <- DTtable(NULL)
  
  shiny_compareplot <- eventReactive(input$subcomp, compareplot(file8_Return, file6_Div_Dynamic,file7_Attribute)) 
  observeEvent(input$subcomp, output$plotcom4 <- renderPlotly(shiny_compareplot()[[3]])) #For update plot
  observeEvent(input$subcomp, output$plotcom5 <- renderPlotly(shiny_compareplot()[[4]]))
  observeEvent(input$subcomp, output$plotcom6 <- renderPlotly(shiny_compareplot()[[5]]))
  observeEvent(input$subcomp, output$plotcom7 <- renderPlotly(shiny_compareplot()[[6]]))
  observeEvent(input$subcomp, output$plotcom8 <- renderPlotly(shiny_compareplot()[[7]]))
  observeEvent(input$subcomp, output$tab1 <- DTtable(round_tab(shiny_compareplot()[[1]])))
  observeEvent(input$subcomp, output$tab2 <- DTtable(round_tab(shiny_compareplot()[[2]])))
  
  ####BoxPlot
  #output$tabben.op1 <- DTtable(NULL)
  #output$plotben.op1 <- renderPlotly(NULL)
  observeEvent(input$subcomp, updatePickerInput(session, inputId = 'selben.op1', choices = unique(file6_Div_Dynamic$PORTNAME)))
  shiny_diff_summary_mul <- eventReactive(input$submul, {diff_summary_mul(shiny_compareplot()[[1]],shiny_compareplot()[[2]],as.character(input$selben.op1), as.numeric(input$ly.opt1)) })
  observeEvent(input$submul, output$tabben.op1 <- DTtable(round_tab(shiny_diff_summary_mul()[[1]]))) #For update plot
  observeEvent(input$submul, output$plotben.op1 <- renderPlotly(shiny_diff_summary_mul()[[2]])) #For update plot
  
  analysis_server(input, output, session, comparison, step_done)

  shiny_index_map <- eventReactive(input$selindex, map_index(input$selindex))
  observeEvent(input$selindex, output$map <- renderPlot(shiny_index_map()[[1]]))
  
  observeEvent(input$subindex, {
    updateOrderInput(session,inputId = "source", items = (shiny_index_map()[[2]]), item_class = 'info')
  })
  
  
  observeEvent(input$subnahandle,{
    shiny::validate(need(!is.null(file1_Status)," "))
    file2_Historical <<- NA_handle(file2_Historical, as.integer(input$selmethod))
    output$tab_return <- DTtable(file2_Historical);
    output$reportreturn <-  DTtable(return_summary_update(file2_Historical))
    output$naheatmap <- renderPlotly(NA_heatmap(file2_Historical))}
  )
  
  
  output$naheatmap <- renderPlotly(NULL) 
  
}

shinyApp(ui, server, options = list(launch.browser = T))


#rsconnect::deployApp('D:/PhD Heriot-Watt/Publiplication/Portfolio Divestisfiacation/Package/ShinyApp/DivfolioServerI', account = "quantfilab")

