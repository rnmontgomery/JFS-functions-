# JFS plot

jfsplot <- function(definitive_n = NULL, rec_window = NULL,
                    recmeasure = "proportion", enrollable = NULL ,fill = TRUE, points = FALSE,
                    Fpt = NULL, Ipt = NULL, retlim = c(0.5,1), reclim = NULL, infeasible = FALSE,
                    infeasible_n = NULL, infeasible_delay = NULL, scatterplotdata = NULL){
  
  
  inf_data <- NULL
  
  if (!is.null(Fpt) && length(Fpt) != 2)
    stop("'Fpt' must be a numeric vector of length 2: c(x, y).")
  
  if (!is.null(Ipt) && length(Ipt) != 2)
    stop("'Ipt' must be a numeric vector of length 2: c(x, y).")
  
  if (!is.null(Fpt) && !is.numeric(Fpt))
    stop("'Fpt' must be numeric.")
  
  if (!is.null(Ipt) && !is.numeric(Ipt))
    stop("'Ipt' must be numeric.")
  
  if (recmeasure == "proportion" & is.null(enrollable))
    stop("The number 'enrollable' must be defined if recmeasure = proportion")
  
  if (!is.null(retlim) && length(retlim) != 2)
    stop("'retlim' must be length 2.")
  
  if (!is.null(reclim) && length(reclim) != 2)
    stop("'reclim' must be length 2.")
  
  if (!is.null(reclim) && recmeasure =="proportion" && reclim[2] > 1)
    stop("For recruitment measured as a proportion 'reclim' must be < 2.")
  
  if (recmeasure =="proportion" && !is.null(Fpt) && max(Fpt)>1)
    stop("For recruitment measured as a proportion Fpt <= 1.")
  
  if (recmeasure =="proportion" && !is.null(Ipt) && max(Ipt)>1)
    stop("For recruitment measured as a proportion Ipt <= 1.")
  
  if (infeasible == TRUE && !is.null(infeasible_n)){
    if (infeasible_n >= definitive_n){
      stop("infeasible_n must be less than definitive_n")
    }
  }
  
  if (!is.null(infeasible_n) && !is.null(infeasible_delay))
    stop("Only one of 'infeasible_n' or 'infeasible_delay' can be given. ")
  
  
  retention <- (1:1000)/1000
  retentionrev <- rev(retention)
  
  definitive_n <- ceiling(definitive_n/retention)
  
  if (recmeasure == "rate"){
    
    rate <- (definitive_n/rec_window)
    figdata <- as.data.frame(cbind(definitive_n, rate, retention))
    
    
    if (infeasible == TRUE && !is.null(infeasible_n)) {
      infeasible_n <- ceiling(infeasible_n/retention)
      inf_data <- data.frame(retention, rate = infeasible_n/rec_window)
    }
    
    if (infeasible == TRUE && !is.null(infeasible_delay)) {
      inf_data <- data.frame(retention, rate = definitive_n/infeasible_delay)
    }
    
    
    
    add <- c(NA, max(rate), max(retention))
    fil <- rbind(figdata, add)
    
    plotboundary <- ggplot(figdata, aes(retention, rate)) +
      geom_line() +
      coord_cartesian(
        xlim = c(if (is.null(retlim)) 0 else retlim[1], if (is.null(retlim)) 1 else retlim[2]),
        ylim = c(if (is.null(reclim)) 0 else reclim[1], if (is.null(reclim)) 20 else reclim[2])
      ) +
      labs(
        x = "Retention",
        y = "Recruitment rate"
      ) +
      theme_bw()
    
    if (fill) {
      plotboundary <- plotboundary+
        geom_polygon(
          data = fil,
          aes(retention, rate),
          fill = "blue",
          alpha = 0.2
        )
    }
    
    if (!is.null(inf_data) ) {
      plotboundary <- plotboundary +
        geom_line(
          data = inf_data,
          aes(retention, rate),
          linetype = "dashed"
        )
    }
    
    if (points) {
      plotboundary <- plotboundary +
        annotate("point",
                 x = Fpt[1], y = Fpt[2],
                 size = 4, shape = 19) +
        annotate("point",
                 x = Ipt[1], y = Ipt[2],
                 size = 4, shape = 17)
    }
    
    if (!is.null(scatterplotdata)){
      plotboundary <-  plotboundary +
        geom_point(
          data = scatterplotdata,
          aes(x = retention, y = recruitment),
          inherit.aes = FALSE,
          size = 0.3
        )
    }
    
    
    plotboundary
    
  } else if (recmeasure =="proportion"){
    
    props <- definitive_n/enrollable
    
    figdata <- as.data.frame(cbind(definitive_n, props, retention))
    figdata <- figdata[figdata$props<=1,]
    
    if (infeasible == TRUE && !is.null(infeasible_n)) {
      infeasible_n <- ceiling(infeasible_n/retention)
      propI <- infeasible_n/enrollable
      inf_data <- as.data.frame(cbind(infeasible_n, propI, retention))
      inf_data <- inf_data[inf_data$propI <= 1, ]
    }
    
    
    
    add <- c(NA, max(figdata$props), max(figdata$retention))
    fil <- rbind(figdata, add)
    
    plotboundary <- ggplot(figdata, aes(retention, props)) +
      geom_line() + 
      coord_cartesian(
        xlim = c(if (is.null(retlim)) 0 else retlim[1], if (is.null(retlim)) 1 else retlim[2]),
        ylim = c(if (is.null(reclim)) 0 else reclim[1], if (is.null(reclim)) 1 else reclim[2])
      ) + labs(
        x = "Retention",
        y = "Recruitment proportion"
      ) +
      theme_bw()
    
    if (fill) {
      plotboundary <- plotboundary+
        geom_polygon(
          data = fil,
          aes(retention, props),
          fill = "blue",
          alpha = 0.2
        )
    }
    
    if (!is.null(inf_data) ) {
      plotboundary <- plotboundary +
        geom_line(
          data = inf_data,
          aes(retention, propI),
          linetype = "dashed"
        )
    }
    
    
    if (points == TRUE) {
      if (!is.null(Fpt)){
        plotboundary <- plotboundary +
          annotate("point",
                   x = Fpt[1], y = Fpt[2],
                   size = 4, shape = 19)
        
      }
      if (!is.null(Ipt)){
        annotate("point",
                 x = Ipt[1], y = Ipt[2],
                 size = 4, shape = 17)
      }
      
      if (!is.null(scatterplotdata)){
        plotboundary <-  plotboundary +
          geom_point(
            data = scatterplotdata,
            aes(x = retention, y = recruitment),
            inherit.aes = FALSE,
            size = 0.3
          )
      }
      
    }
    
    plotboundary
    
  }
  
}