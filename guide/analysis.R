# Both analyses can use the same comparison or independent CSV uploads.
analysis_metrics <- c("ผลตอบแทนเฉลี่ย", "ผลรวมของผลตอบแทน", "ความผันผวน",
                      "อัตราส่วนชาร์ป", "ผลตอบแทนที่เปอร์เซ็นไทล์ 5 (VaR)",
                      "ส่วนต่างต่ำสุดเทียบกับสูงสุด", "อัตราส่วนซอร์ติโน")
metric_help <- c("ค่าเฉลี่ยของผลตอบแทนรายวันในช่วงที่เลือก",
                 "นำผลตอบแทนรายวันในช่วงนั้นมาบวกกันโดยไม่ทบต้น",
                 "ส่วนเบี่ยงเบนมาตรฐานของผลตอบแทนรายวัน ค่าสูงแปลว่าผลตอบแทนแกว่งมาก",
                 "ผลตอบแทนเฉลี่ยหารด้วยความผันผวน โดยใช้อัตราปลอดความเสี่ยงเป็นศูนย์",
                 "ค่าที่แบ่งผลตอบแทนรายวันต่ำสุด 5% ออกจากวันที่เหลือ",
                 "สูตรเดิมของโปรแกรมใช้ผลตอบแทนรายวันต่ำสุดลบสูงสุด แล้วหารด้วยค่าสูงสุด จึงต่างจากการวัด Max Drawdown จากมูลค่าพอร์ต",
                 "เปรียบเทียบผลตอบแทนเฉลี่ยกับความผันผวนด้านลบ โปรแกรมเดิมเว้นค่าที่อยู่นอกช่วง −5 ถึง 5")

analysis_inputs <- function(page) {
  upload <- function(id, label) fileInput(paste0(id, ".", page), label, accept = ".csv",
      buttonLabel = "เลือกไฟล์", placeholder = "ยังไม่ได้เลือกไฟล์", width = "100%")
  div(class = "an-files",
      selectInput(paste0(page,"Source"),"แหล่งข้อมูล",
        choices=c("ใช้ไฟล์ CSV"="files","ใช้สองพอร์ตจากขั้น 6"="current"),selectize=FALSE),
      conditionalPanel(paste0("input.",page,"Source == 'files'"),
      div(class = "an-grid",
          upload("file6", "F5 · น้ำหนักหุ้นของแต่ละพอร์ต"),
          upload("file8", "F2 · ผลตอบแทนรายวันของหุ้น"),
          if (page == "op3") upload("file7", "F6 · สถานะการลงทุน (ไม่บังคับ)")),
      tags$details(tags$summary("วิธีเตรียมไฟล์ CSV"),
          p("F5 ใช้คอลัมน์ Date ระบุวันที่ปรับพอร์ต และ PORTNAME ระบุชื่อพอร์ต เช่น Original หรือ After ส่วน F2 ใช้ Date ระบุวันที่มีผลตอบแทน"),
          p("ใช้วันที่แบบ ปี-เดือน-วัน เช่น 2026-12-08 ตั้งชื่อคอลัมน์หุ้นให้ตรงกันทั้งสองไฟล์ และใส่ค่าเป็นทศนิยม เช่น 0.05 หมายถึง 5%"),
          if (page == "op3") p("F6 ใช้คอลัมน์ Ticker ระบุชื่อย่อหุ้น และ Status ระบุ Invest (ลงทุนได้) หรือ Divest (ต้องลดการลงทุน)"))),
      uiOutput(paste0(page, "status")))
}

analysis_tables <- function(page) {
  panel <- function(id, title) tags$details(tags$summary(title), DT::DTOutput(id))
  tagList(panel(paste0("tab.",page), "ดูน้ำหนักหุ้นในแต่ละพอร์ต · F5"),
          panel(paste0("tab.",page,".2"), "ดูผลตอบแทนรายวัน · F2"),
          if (page == "op3") conditionalPanel("output.hasStatus", panel("tab.op3.1", "ดูสถานะการลงทุน · F6")))
}

stability_ui <- function() {
  div(class = "an-page analysis-step", id="step7",
    h3("เสถียรภาพของพอร์ต"),
    p("เมื่อเวลาผ่านไป พอร์ตไหนยังเคลื่อนไหวคล้ายกันบ้าง? เลือกแหล่งข้อมูลและกำหนดจำนวนวันก่อนกดคำนวณ"),
    div(class="step-assist"), analysis_inputs("op2"),
    div(class = "an-controls",
        numericInput("tau.op2", "คำนวณย้อนหลัง (วันซื้อขาย)", 20, min = 2, step = 1),
        numericInput("sept.op2", "จัดกลุ่มทุกกี่วันซื้อขาย", 20, min = 2, step = 1),
        actionButton("subclust", "คำนวณเสถียรภาพ", class = "an-go")),
    p("เช่น เมื่อใส่ 20 ทั้งสองช่อง โปรแกรมจะใช้ข้อมูลย้อนหลัง 20 วันคำนวณตัวชี้วัดของแต่ละวัน แล้วนำค่าที่ได้มาแบ่งทีละ 20 วันเพื่อจัดกลุ่มพอร์ต"),
    uiOutput("op2hm"),
    conditionalPanel("output.hasStability",
      h4("เปรียบเทียบตัวชี้วัดตามเวลา"),
      selectInput("anMetric", "เลือกตัวชี้วัด", setNames(seq_along(analysis_metrics), analysis_metrics), selectize = FALSE, width = "100%"),
      uiOutput("anMeaning"),
      plotly::plotlyOutput("op2graph", width = "100%", height = "340px"),
      tags$details(tags$summary("ดูค่าตัวชี้วัดรายวัน"), DT::DTOutput("op2tab1")),
      tags$details(tags$summary("ดูคะแนนการแบ่งกลุ่ม (Silhouette)"),
        p("คะแนนยิ่งใกล้ 1 กลุ่มยิ่งแยกจากกันชัดเจน หากคำนวณคะแนนไม่ได้จะแสดงขีด (—)"),
        DT::DTOutput("op2tab2"))),
    conditionalPanel("output.op2ready", analysis_tables("op2")),
    step_navigation(7))
}

network_ui <- function() {
  slot <- function(i) {
    panel <- div(div(class = "an-controls",
                  selectInput(paste0("gdate",i), "วันที่ปรับพอร์ต", NULL, selectize = FALSE),
                  actionButton(paste0("subgdate",i), "คำนวณเครือข่าย", class = "an-go")),
                 uiOutput(paste0("op3.",i)))
    if (i == 1) panel else tags$details(tags$summary(paste("เพิ่มวันเปรียบเทียบ · กราฟชุดที่", i)), panel)
  }
  div(class = "an-page analysis-step", id="step8",
      h3("เครือข่ายความสัมพันธ์ของหุ้น"),
      p("เลือกวันที่ปรับพอร์ตเพื่อดูว่าหุ้นคู่ไหนมีแนวโน้มเคลื่อนไหวไปด้วยกันหรือสวนทางกัน"),
      div(class="step-assist"), analysis_inputs("op3"),
      lapply(1:3, slot),
      conditionalPanel("output.op3ready", analysis_tables("op3")),
    step_navigation(8))
}

read_analysis_file <- function(file, type) {
  required <- switch(type, F5 = c("Date","PORTNAME"), F2 = "Date", F6 = c("Ticker","Status"))
  x <- tryCatch(read.csv(file$datapath, check.names = FALSE, fileEncoding = "UTF-8-BOM",
                         stringsAsFactors = FALSE, strip.white = TRUE),
                error = function(e) stop("อ่านไฟล์ ", type, " ไม่ได้ กรุณาเลือกไฟล์ CSV"))
  if (!nrow(x) || !all(required %in% names(x)) || anyDuplicated(names(x)) || any(!nzchar(names(x))))
    stop("ตรวจสอบชื่อคอลัมน์ใน ",type," ต้องมี ",paste(required, collapse = " และ ")," และไม่มีชื่อซ้ำ")
  if (type == "F6") {
    if (anyNA(x$Ticker) || anyDuplicated(x$Ticker) || !all(x$Status %in% c("Invest", "Divest")))
      stop("ตรวจสอบ F6 ให้มีหุ้นละหนึ่งแถวและระบุ Invest หรือ Divest")
    return(x)
  }
  x$Date <- as.Date(as.character(x$Date), "%Y-%m-%d")
  if (anyNA(x$Date) || anyDuplicated(x[required])) stop("ตรวจสอบวันที่ใน ",type," ให้ครบและไม่มีแถวซ้ำกัน")
  if (type == "F5" && (anyNA(x$PORTNAME) || any(!nzchar(trimws(x$PORTNAME))))) stop("กรุณาระบุชื่อพอร์ตใน F5 ให้ครบ")
  ticks <- setdiff(names(x), required)
  if (!length(ticks) || !all(vapply(x[ticks], function(z) is.numeric(z) && all(is.finite(z)), logical(1))))
    stop("ตรวจสอบ ",type," ให้มีคอลัมน์หุ้นและกรอกตัวเลขให้ครบทุกช่อง")
  x[order(x$Date), , drop = FALSE]
}

analysis_data <- function(w, r, status = NULL) {
  ticks <- setdiff(names(w), c("Date","PORTNAME"))
  missing <- setdiff(ticks, names(r))
  if (length(missing)) stop("F2 ขาดคอลัมน์หุ้น ",paste(missing, collapse = ", "))
  ports <- unique(as.character(w$PORTNAME))
  ports <- c(intersect(c("Original","After"),ports), setdiff(ports,c("Original","After")))
  weights <- setNames(lapply(ports, function(n) w[w$PORTNAME == n, , drop = FALSE]), ports)
  dates <- unique(w$Date)
  if (!all(vapply(weights, function(z) identical(z$Date, dates), logical(1))))
    stop("วันที่ปรับพอร์ตใน F5 ต้องตรงกันทุกพอร์ตเพื่อให้เทียบช่วงเดียวกันได้")
  r <- r[r$Date >= dates[1], c("Date",ticks), drop = FALSE]
  if (!nrow(r)) stop("F2 ไม่มีข้อมูลตั้งแต่วันที่เริ่มต้นของ F5")
  list(w = weights, r = r, ticks = ticks, ports = ports, dates = dates[dates <= max(r$Date)], status = status)
}

# Preserve the original rolling metrics and CLARA method. Silhouette needs 2 <= k < n.
cluster_period <- function(values) {
  n <- ncol(values)
  scores <- rep(NA_real_, n - 1L)
  best <- rep(1L,n)
  if (n > 2) {
    values <- values[complete.cases(values), , drop = FALSE]
    if (nrow(values) < 2 || any(apply(values, 2, sd) == 0))
      return(list(group = rep(NA_integer_,n), scores = scores))
    z <- t(scale(values))
    for (k in 2:(n-1)) {
      fit <- tryCatch(cluster::clara(z, k, samples = 4000, pamLike = TRUE), error = function(e) NULL)
      score <- fit$silinfo$avg.width
      if (length(score) && is.finite(score)) {
        scores[k] <- score
        if (score > max(0, scores[seq_len(k-1)], na.rm = TRUE)) best <- fit$clustering
      }
    }
    if (all(is.na(scores))) best[] <- NA_integer_
  }
  list(group = unname(best), scores = scores)
}

stability_result <- function(d, tau, sept) {
  if (length(d$ports) < 2) stop("กรุณาเลือกไฟล์ F5 ที่มีอย่างน้อย 2 พอร์ต")
  if (length(c(tau,sept)) != 2 || any(!is.finite(c(tau,sept))) || any(c(tau,sept) < 2 | c(tau,sept) %% 1 != 0) || tau > nrow(d$r))
    stop("ใส่จำนวนวันเป็นจำนวนเต็มตั้งแต่ 2 ขึ้นไป และใช้ช่วงย้อนหลังไม่เกิน ",nrow(d$r)," วัน")
  idx <- findInterval(d$r$Date, d$dates)
  returns <- as.matrix(d$r[d$ticks])
  daily <- lapply(d$w, function(w) {
    weighted <- returns * as.matrix(w[idx,d$ticks,drop = FALSE])
    agg.perf(rowSums(weighted), tau, d$r$Date)
  })
  dates <- daily[[1]]$Date
  periods <- split(seq_along(dates), ceiling(seq_along(dates)/sept))
  start <- as.character(dates[vapply(periods, min, integer(1))])
  end <- as.character(dates[vapply(periods, max, integer(1))])
  clusters <- lapply(seq_along(analysis_metrics), function(i) {
    values <- do.call(cbind, lapply(daily, function(x) x[[i+1]]))
    fits <- lapply(periods, function(ix) cluster_period(values[ix,,drop = FALSE]))
    groups <- do.call(cbind, lapply(fits, "[[", "group"))
    scores <- do.call(rbind, lapply(fits, "[[", "scores"))
    colnames(scores) <- paste(seq_len(ncol(scores)), "กลุ่ม")
    tab <- data.frame(`เริ่ม` = start, `สิ้นสุด` = end, `ตัวชี้วัด` = analysis_metrics[i],
                      `จำนวนกลุ่ม` = apply(groups, 2, max), scores, check.names = FALSE)
    list(groups = groups, tab = tab)
  })
  list(daily = daily, start = start, end = end, clusters = clusters)
}

network_result <- function(d, date) {
  i <- match(date, as.character(d$dates))
  if (length(i) != 1 || is.na(i)) stop("กรุณาเลือกวันที่ปรับพอร์ต")
  rows <- which(findInterval(d$r$Date, d$dates) == i)
  if (length(rows) < 2) stop("ช่วงนี้มีผลตอบแทนน้อยกว่า 2 วัน กรุณาเลือกวันที่อื่น")
  returns <- as.matrix(d$r[rows,d$ticks,drop = FALSE])
  graphs <- lapply(d$w, function(w) {
    weights <- unlist(w[i,d$ticks,drop = FALSE], use.names = FALSE)
    x <- sweep(returns, 2, weights, "*")
    use <- which(apply(x, 2, sd) > 0)
    cov <- matrix(0, length(weights), length(weights))
    if (length(use) >= 2) {
      # Keep zero-weight nodes in the same positions for all portfolios.
      cov[use,use] <- withr::with_seed(42, {
        npn <- huge::huge.npn(x[,use,drop = FALSE], npn.func = "truncation", verbose = FALSE)
        fit <- huge::huge(npn, method = "glasso", verbose = FALSE)
        h <- huge::huge.select(fit, criterion = "ric", verbose = FALSE)$opt.lambda
        opt <- huge::huge(npn, lambda = h, method = "glasso", cov.output = TRUE, verbose = FALSE)
        as.matrix(opt$path[[1]] * opt$cov[[1]])
      })
    }
    list(weights = weights, cov = cov)
  })
  list(graphs = graphs, dates = d$r$Date[rows], date = date, ticks = d$ticks, status = d$status)
}

stability_map <- function(a) {
  payload <- list(ports = names(a$daily), metrics = analysis_metrics,
                  start = unname(a$start), end = unname(a$end),
                  groups = lapply(a$clusters, "[[", "groups"))
  tagList(h4("ผลการจัดกลุ่ม"),
          p(sprintf("%s ถึง %s · %d ช่วง · %d ตัวชี้วัด", a$start[1], tail(a$end,1), length(a$start), length(a$clusters))),
          if (length(a$daily) == 2)
            div(class = "an-note","มีเพียง 2 พอร์ต วิธีนี้จึงแสดงกลุ่มเดียวทุกช่วง ต้องมีอย่างน้อย 3 พอร์ตจึงจะใช้คะแนน Silhouette เปรียบเทียบการแบ่งกลุ่มได้ ดูความต่างของสองพอร์ตจากกราฟตัวชี้วัดด้านล่าง")
          else p("ในช่วงเวลาเดียวกัน สีเดียวกันหมายถึงพอร์ตที่มีรูปแบบการเปลี่ยนแปลงคล้ายกันในตัวชี้วัดนั้น หมายเลขกลุ่มเริ่มใหม่ในแต่ละช่วง"),
          div(class = "an-map", "data-series" = as.character(jsonlite::toJSON(payload, na = "null"))))
}

network_card <- function(net, port, peak) {
  g <- net$graphs[[port]]
  n <- length(net$ticks)
  angle <- 2*pi*(seq_len(n)-1)/n
  radius <- max(153, n*7)
  center <- radius+27
  x <- center + radius*sin(angle)
  y <- center - radius*cos(angle)
  pairs <- which(upper.tri(g$cov) & g$cov != 0, arr.ind = TRUE)
  status <- net$status$Status[match(net$ticks,net$status$Ticker)]
  colors <- c(Invest = "#31688e", Divest = "#ffdc68")
  fill <- unname(colors[status])
  if (!length(fill)) fill <- rep("#e3f1f5",n)
  fill[is.na(fill)] <- "#e3f1f5"
  weights <- sprintf("%.2f%%", 100*g$weights)
  drawing <- tags$svg(viewBox = sprintf("0 0 %d %d", center*2,center*2),
      role = "img", "aria-label" = paste("เครือข่ายพอร์ต",port),
      lapply(seq_len(nrow(pairs)), function(k) {
        i <- pairs[k,1]; j <- pairs[k,2]; v <- g$cov[i,j]
        tags$line(x1=x[i], y1=y[i], x2=x[j], y2=y[j], stroke = if (v>0) "#00816e" else "#c24c41",
                  "stroke-dasharray" = if (v<0) "6 4", "stroke-width" = 1 + 5*abs(v)/peak, opacity = .8,
                  tags$title(sprintf("%s ↔ %s · %.4f",net$ticks[i],net$ticks[j],v)))
      }),
      lapply(seq_len(n), function(i) {
        zero <- g$weights[i] == 0
        tags$g(tags$title(paste(net$ticks[i],weights[i])),
               tags$circle(cx=x[i],cy=y[i],r=18,fill=fill[i],stroke=if (zero) "#8293a0" else "#295370",
                           "stroke-width"=2,"stroke-dasharray"=if(zero) "4 3"),
               tags$text(x=x[i],y=y[i]+6,"text-anchor"="middle","font-size"=18,"font-weight"=600,
                         fill=if (fill[i] == colors["Invest"]) "white" else "#153452", i))
      }))
  div(class = "an-card",
      h5(port), p(sprintf("ถือหุ้น %d จาก %d ตัว · เชื่อมโยงกัน %d คู่",sum(g$weights != 0),n,nrow(pairs))),
      div(class = "an-drawing", style = sprintf("--draw-min:%dpx",min(n*18,center*2)),drawing),
      if (!nrow(pairs)) p("แบบจำลองไม่พบคู่หุ้นที่เชื่อมโยงกันในช่วงนี้"),
      div(class = "an-key", lapply(seq_len(n), function(i)
        div(class = if (g$weights[i] == 0) "an-zero",
            tags$b(i), div(tags$strong(net$ticks[i]),tags$small(weights[i]))))))
}

network_view <- function(net) {
  peak <- max(vapply(net$graphs, function(g) max(abs(g$cov)), numeric(1)))
  tagList(h4(paste("เครือข่าย ณ วันที่",net$date)),
          p(sprintf("ใช้ผลตอบแทนตั้งแต่ %s ถึง %s รวม %d วันซื้อขาย",min(net$dates),max(net$dates),length(net$dates))),
          div(class = "an-lines",
              span(tags$i(),"เคลื่อนไหวไปทางเดียวกัน"),
              span(tags$i(class="an-neg"),"เคลื่อนไหวสวนทางกัน")),
          p("เส้นหนาแสดงความสัมพันธ์ที่มากขึ้นตามแบบจำลอง Graphical Lasso หมายเลขวงกลมตรงกับรายชื่อหุ้นและน้ำหนักใต้กราฟ วงกลมขอบประหมายถึงน้ำหนักเป็นศูนย์"),
          if (is.null(net$status)) p("ไม่ได้ใช้ F6 จึงไม่แยกสีตามสถานะการลงทุน")
          else p("สีฟ้าเข้ม = ลงทุนได้ · สีเหลือง = ต้องลดการลงทุน · สีฟ้าอ่อน = ไม่มีข้อมูลสถานะ"),
          div(class = "an-cards", lapply(names(net$graphs), function(port) network_card(net,port,peak))))
}

analysis_table <- function(x) {
  names(x)[names(x) == "Date"] <- "วันที่"
  names(x)[names(x) == "PORTNAME"] <- "พอร์ต"
  num <- vapply(x, is.numeric, logical(1))
  x[num] <- lapply(x[num], function(v) round(v, 6))
  DT::datatable(x, rownames = FALSE, extensions = "Buttons", options = list(
    pageLength = 5, scrollX = TRUE, dom = "Bfrtip",
    buttons = list(list(extend="csv", bom=TRUE, text="ดาวน์โหลด CSV"),
                   list(extend="excel", text="ดาวน์โหลด Excel")),
    columnDefs = list(list(targets="_all", defaultContent="—")),
    language = list(search="ค้นหา", info="แถวที่ _START_ ถึง _END_ จาก _TOTAL_ แถว",
                    infoEmpty="ไม่มีข้อมูล", infoFiltered="(จากทั้งหมด _MAX_ แถว)",
                    zeroRecords="ไม่พบข้อมูลที่ค้นหา", processing="กำลังโหลด",
                    paginate=list(previous="ก่อนหน้า", "next"="ถัดไป"))))
}

analysis_server <- function(input, output, session, comparison, step_done) {
  # Replace invalid inputs with an inline message, never reuse a previous upload.
  capture <- function(expr) tryCatch(expr, error = function(e) {
    msg <- conditionMessage(e)
    if (!grepl("[ก-๙]",msg)) {
      message("DivFolio analysis: ", msg)
      msg <- "คำนวณไม่ได้ กรุณาตรวจสอบไฟล์และจำนวนวันในช่วงที่เลือก"
    }
    msg
  })
  warning_box <- function(msg) div(class = "an-note",role="alert",msg)
  files <- function(page) {
    data <- reactive({
      if (identical(input[[paste0(page,"Source")]],"current")) {
        pair <- comparison()
        if (is.null(pair)) return("กลับไปกดคำนวณทั้งสองพอร์ตในขั้น 6 เพื่อใช้แผนล่าสุด")
        return(pair)
      }
      f5 <- input[[paste0("file6.",page)]]
      f2 <- input[[paste0("file8.",page)]]
      f6 <- if (page == "op3") input$file7.op3
      capture({
        if (!is.null(f5)) w <- read_analysis_file(f5, "F5")
        if (!is.null(f2)) r <- read_analysis_file(f2, "F2")
        status <- if (!is.null(f6)) read_analysis_file(f6, "F6")
        if (!is.null(f5) && !is.null(f2)) analysis_data(w,r,status)
      })
    })
    output[[paste0(page,"status")]] <- renderUI({
      d <- data()
      if (is.character(d)) warning_box(d)
      else if (!is.null(d)) tagList(
        div(class="an-ok",sprintf("%s · %d หุ้น · %d วันซื้อขาย",paste(d$ports,collapse=" / "),length(d$ticks),nrow(d$r))),
        if (!is.null(d$method)) tagList(
          tags$strong(paste(d$method,"·",min(d$r$Date),"ถึง",max(d$r$Date))),
          p("Original คือพอร์ตเดิม ส่วน After คือพอร์ตตามแผนในขั้น 5 ใช้น้ำหนักและผลตอบแทนก่อนหักค่าซื้อขาย ดูยอดสุทธิที่หน้าเทียบพอร์ต")))
    })
    ready <- paste0(page, "ready")
    output[[ready]] <- reactive(is.list(data()) && length(data()) > 0)
    outputOptions(output, ready, suspendWhenHidden=FALSE)
    valid <- reactive({ d <- data(); req(is.list(d), length(d)); d })
    output[[paste0("tab.",page)]] <- DT::renderDT(analysis_table(do.call(rbind, valid()$w)),server=FALSE)
    output[[paste0("tab.",page,".2")]] <- DT::renderDT(analysis_table(valid()$r),server=FALSE)
    data
  }
  stability <- files("op2")
  network <- files("op3")
  result <- reactiveVal(NULL)
  observeEvent(list(stability(),input$tau.op2,input$sept.op2), result(NULL), priority=10)
  observeEvent(input$subclust, {
    d <- stability()
    if (!is.list(d) || !length(d)) return(result("กรุณาเลือกไฟล์ F5 และ F2 ให้ครบและตรวจสอบข้อมูล"))
    result(withProgress(message="กำลังจัดกลุ่มพอร์ต",value=.5,
                        capture(stability_result(d,input$tau.op2,input$sept.op2))))
    if (!is.null(d$method) && is.list(result()))
      step_done(7,sprintf("%s · เทียบครบ 7 ตัวชี้วัด รวม %d ช่วง",d$method,length(result()$start)))
  })
  output$hasStability <- reactive(is.list(result()) && length(result()) > 0)
  outputOptions(output, "hasStability", suspendWhenHidden=FALSE)
  output$op2hm <- renderUI({
    a <- req(result())
    if (is.character(a)) warning_box(a) else stability_map(a)
  })
  current <- reactive({ a <- result(); req(is.list(a),length(a)); a })
  output$op2tab1 <- DT::renderDT({
    daily <- current()$daily
    rows <- lapply(names(daily), function(n) {
      x <- daily[[n]]
      names(x)[-1] <- analysis_metrics
      data.frame(Date=x$Date,PORTNAME=n,x[-1],check.names=FALSE)
    })
    analysis_table(do.call(rbind, rows))
  },server=FALSE)
  output$op2tab2 <- DT::renderDT(analysis_table(do.call(rbind,lapply(current()$clusters,"[[","tab"))),server=FALSE)
  output$anMeaning <- renderUI(p(metric_help[as.integer(req(input$anMetric))]))
  output$op2graph <- plotly::renderPlotly({
    daily <- current()$daily
    i <- as.integer(req(input$anMetric))
    fig <- plotly::plot_ly()
    for (n in names(daily)) {
      x <- daily[[n]]
      fig <- plotly::add_trace(fig, x=x$Date, y=x[[i+1]], name=n, type="scatter", mode="lines",
        hovertemplate="%{x|%Y-%m-%d} · %{y:.5f}<extra>%{fullData.name}</extra>")
    }
    plotly::config(plotly::layout(fig, autosize=TRUE, margin=list(l=10,r=12,b=10,t=10),
      font=list(family="Thonburi, sans-serif"), legend=list(orientation="h",y=-.25),
      xaxis=list(title="",nticks=4,automargin=TRUE,
                 tickformatstops=list(list(dtickrange=list(NULL, "M12"),value="%Y-%m-%d"),
                                      list(dtickrange=list("M12", NULL),value="%Y"))),
      yaxis=list(title="",automargin=TRUE)),displaylogo=FALSE)
  })

  output$hasStatus <- reactive(!is.character(network()) && !is.null(network()$status))
  outputOptions(output, "hasStatus", suspendWhenHidden=FALSE)
  output$tab.op3.1 <- DT::renderDT({
    d <- network()
    req(is.list(d), !is.null(d$status))
    x <- d$status[c("Ticker","Status")]
    names(x) <- c("ชื่อย่อหุ้น","สถานะ")
    x[[2]] <- ifelse(x[[2]] == "Invest","ลงทุนได้","ต้องลดการลงทุน")
    analysis_table(x)
  },server=FALSE)
  lapply(1:3,function(i) {
    dateId <- paste0("gdate",i)
    graph <- reactiveVal(NULL)
    observeEvent(network(), {
      d <- network()
      dates <- if (is.list(d)) as.character(d$dates) else character()
      if (length(dates) && !is.null(d$method)) {
        counts <- tabulate(findInterval(d$r$Date,d$dates),nbins=length(dates))
        if (any(counts >= 2)) dates <- dates[counts >= 2]
      }
      updateSelectInput(session,dateId,choices=dates,selected=if(length(dates)) tail(dates,i)[1] else character())
      graph(NULL)
    },ignoreNULL=FALSE,priority=10)
    observeEvent(input[[dateId]],graph(NULL),priority=10)
    observeEvent(input[[paste0("subgdate",i)]], {
      d <- network()
      if (!is.list(d) || !length(d)) return(graph("กรุณาเลือกไฟล์ F5 และ F2 ให้ครบและตรวจสอบข้อมูล"))
      graph(withProgress(message="กำลังคำนวณเครือข่าย",value=.5,
                         capture(network_result(d,input[[dateId]]))))
      if (i == 1 && !is.null(d$method) && is.list(graph())) {
        counts <- vapply(graph()$graphs,function(g) sum(g$weights != 0),integer(1))
        step_done(8,sprintf("%s · %s · พอร์ตเดิมถือ %d หุ้น หลังปรับถือ %d หุ้น",
                            d$method,graph()$date,counts[1],counts[2]))
      }
    })
    output[[paste0("op3.",i)]] <- renderUI({
      x <- req(graph())
      if (is.character(x)) warning_box(x) else network_view(x)
    })
  })
  invisible(NULL)
}
