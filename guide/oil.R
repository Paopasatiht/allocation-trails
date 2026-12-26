# Local price source and shared controls for the main analysis tabs.
oil_symbols <- c("XOM","CVX","SHEL","NEE","DUK","SO","HCA","UNH","JNJ","MSFT","AAPL","GOOGL")
oil_groups <- c("น้ำมัน","ไฟฟ้า","สุขภาพ","เทคโนโลยี")
oil_names <- c("ExxonMobil","Chevron","Shell","NextEra Energy","Duke Energy","Southern Company","HCA Healthcare","UnitedHealth","Johnson & Johnson","Microsoft","Apple","Alphabet")
oil_capital <- 1200000
oil_prices <- read.csv("guide/adjusted.csv", check.names=FALSE)
stopifnot(identical(names(oil_prices),c("Date",oil_symbols)),!anyNA(oil_prices),
          all(oil_prices[-1]>0), !is.unsorted(oil_prices$Date,strictly=TRUE))
oil_years <- unique(substr(oil_prices$Date[-1],1,4))
oil_returns <- function(year) {
  p <- oil_prices
  if (year != "all") {
    idx <- which(substr(p$Date,1,4)==year)
    p <- p[c(min(idx)-1L,idx),]
  }
  m <- as.matrix(p[-1])
  data.frame(Date=as.Date(p$Date[-1]),m[-1,,drop=FALSE]/m[-nrow(m),,drop=FALSE]-1)
}

source("guide/brokers.R", local=TRUE, encoding="UTF-8")
oil_compare <- function(d,weights,broker="none",fx=35,free=TRUE) {
  lapply(weights,function(w) {
    symbols <- names(d)[-1]
    rows <- findInterval(as.numeric(d$Date),as.numeric(as.Date(w$Date)))
    stopifnot(all(rows>0), all(symbols %in% names(w)))
    target <- as.matrix(w[rows,symbols,drop=FALSE])
    gross <- rowSums(as.matrix(d[symbols])*target)
    path <- oil_capital*cumprod(1+gross)
    if(broker=="none") {
      res <- list(path=path,end=unname(tail(path,1)),fees=0,firstFee=0,stats=all_performance_measure(gross))
    } else res <- oil_broker_path(d,target,broker,fx,free)
    res$grossEnd <- unname(tail(path,1))
    res
  })
}

# Industry flags use the same numeric attribute interface as uploaded files.
industry_status <- function(held,sold) {
  symbols <- oil_symbols[oil_symbols %in% c(held,sold)]
  idx <- match(symbols,oil_symbols)
  sector <- rep(oil_groups,each=3)[idx]
  flags <- outer(sector,oil_groups,"==")*1
  colnames(flags) <- oil_groups
  data.frame(Ticker=symbols,Status=ifelse(symbols %in% sold,"Divest","Invest"),
             Name=oil_names[idx],Sector=sector,flags,check.names=FALSE)
}

portfolio_step <- function(n,title,...) {
  tags$section(class="portfolio-step",id=paste0("step",n),
    tags$h3(title),p(class="step-description",thai_steps[n]),
    div(class="step-assist"), ...,
    step_navigation(n))
}

step_navigation <- function(n) {
  tagList(div(class="step-status",role="status"),
    div(class="step-nav",
        if(n>1) tags$button(type="button",class="step-prev","← ย้อนกลับ"),
        if(n==8) tags$button(type="button",id="oilRetry",hidden=NA,"ลองวิธีลดหุ้นแบบอื่น"),
        tags$button(type="button",class="step-next","ยืนยัน")))
}

shiny::addResourcePath("portfolio-ui", "guide/web")
oil_ui <- function() tagList(
  tags$link(rel="stylesheet", href="portfolio-ui/oil.css"),
  div(id="oilLaunch",
      tags$strong("วิเคราะห์พอร์ต · หุ้นน้ำมัน 3 ตัวจาก 12 ตัว"),
      tags$button(type="button",id="oilStart",disabled=NA,"เริ่มไกด์ทีละขั้น")),
  div(id="oilGuide",hidden=NA,
    div(class="oilLine",tags$strong(id="oilProgress"),tags$button(type="button",id="oilExit","ปิดไกด์ · ทำต่อเอง")),
    div(id="oilTrack",tags$i()),p(id="oilTip",role="status")),
  tags$script(src="portfolio-ui/oil.js")
)

compare_current <- function(d,w,reduced,broker,fx,free) {
  stopifnot(broker %in% c("dime","webull","none"))
  weights <- list(w,reduced)
  d <- d[as.Date(d$Date)>=as.Date(w$Date[1]),,drop=FALSE]
  d$Date <- as.Date(d$Date)
  both <- lapply(c("dime","webull"),function(b)oil_compare(d,weights,b,fx,free))
  names(both) <- c("dime","webull")
  out <- if(broker=="none") oil_compare(d,weights) else both[[broker]]
  metrics <- function(x) list(end=x$end,grossEnd=x$grossEnd,fees=x$fees,firstFee=x$firstFee,
    ret=x$end/oil_capital-1,draw=as.numeric(x$stats$MDD),
    vol=as.numeric(x$stats$Volatility)*sqrt(252),path=unname(x$path))
  list(first=as.character(d$Date[1]),last=as.character(tail(d$Date,1)),days=nrow(d),
       original=metrics(out[[1]]),reduced=metrics(out[[2]]),broker=broker,
       totals=lapply(both,function(pair) lapply(pair,function(x)list(end=x$end,fees=x$fees))),
       capital=oil_capital)
}

# The guide uses the exact weights passed to the comparison, before broker fees.
oil_methods <- c("0"="ลดทันที","1"="ลดด้วยอัตราคงที่","2"="ลดเร็วแล้วค่อยช้าลง")

oil_plan <- function(rate, m, a, end, w) {
  rate <- as.character(rate)
  if (rate == "0") return(div_schedule(0,NULL,w))
  dates <- as.character(w$Date[-1])
  if (!length(dates)) stop("ต้องมีอย่างน้อย 2 รอบจึงจะทยอยลดได้ ย้อนกลับขั้น 4 แล้วลดระยะห่างของรอบคำนวณ")
  if (!isTRUE(end %in% dates)) stop("เลือกวันสิ้นสุดการลดหุ้นหลังวันเริ่มพอร์ต")
  slope <- suppressWarnings(as.numeric(m))
  power <- suppressWarnings(as.numeric(a))
  if (rate == "1" && !isTRUE(is.finite(slope) && slope < 0)) stop("ความชันต้องเป็นจำนวนลบ เช่น -0.1")
  if (rate == "2" && !isTRUE(is.finite(power) && power > 0)) stop("เลขชี้กำลังต้องมากกว่า 0 เช่น 0.5")
  div_schedule(rate,c(slope,power),w,as.Date(end))
}

oil_plan_text <- function(method, before, after, sold) {
  old <- rowSums(before[sold])
  new <- rowSums(after[sold])
  first <- which(new < old-1e-10)[1]
  change <- if (is.na(first)) "น้ำหนักยังไม่เปลี่ยน" else
    sprintf("เริ่มลด %s จาก %.2f%% เหลือ %.2f%%",before$Date[first],100*old[first],100*new[first])
  sprintf("%s · %s · น้ำหนักกลุ่มนี้ในรอบสุดท้าย %.2f%%",method,change,100*tail(new,1))
}
