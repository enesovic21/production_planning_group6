# End-to-end server wiring and chronological holdout checks.
local({
  arg <- sub("^--file=", "", grep("^--file=",commandArgs(),value=TRUE)[1])
  app <- dirname(dirname(normalizePath(arg)))
  version <- paste(R.version$major,strsplit(R.version$minor,".",fixed=TRUE)[[1]][1],sep=".")
  .libPaths(c(file.path(dirname(app),".R-library"),file.path(Sys.getenv("USERPROFILE"),"AppData","Local","R","win-library",version),.libPaths()))
  for (file in list.files(file.path(app,"R"),pattern="[.]R$",full.names=TRUE)) sys.source(file,envir=environment())
  fixture <- file.path(app,"tests","fixtures","seasonal_demand.csv")
  data <- read.csv(fixture)
  parent <- function(input,output,session) {
    methods <- forecasting_server("forecasting")
  }
  shiny::testServer(parent,{
    ids <- pp_catalog()$id
    for (id in ids) {
      prefix <- paste0("forecasting-method_",id,"-data-")
      inputs <- list(file=data.frame(name="seasonal_demand.csv",size=file.info(fixture)$size,
        type="text/csv",datapath=fixture),target="Demand",period_column="Period",
        time_unit="period",separator="auto",decimal=".")
      do.call(session$setInputs,setNames(inputs,paste0(prefix,names(inputs))))
      stopifnot(length(methods[[id]]$current()$data$y)==48L)
      if (id=="moving_average") stopifnot(!is.null(methods$holt$current()$error))
      values <- list(n=3,weights="0.5, 0.3, 0.2",parameter_mode="manual",alpha=.2,beta=.1,gamma=.1,
        init_mode="regression",init_count=NA_real_,init_level=NA_real_,init_slope=NA_real_,period=4,start_phase=1,
        season_type="additive",p=1,d=1,q=1,include_constant=TRUE,run=0)
      names(values) <- paste0("forecasting-method_",id,"-",names(values))
      do.call(session$setInputs,values)
      do.call(session$setInputs,setNames(list(1),paste0("forecasting-method_",id,"-run")))
      result <- methods[[id]]$result()
      stopifnot(!is.null(result),is.finite(result$forecast),result$metrics$count>0)
    }
    # Replace just one series with a different worksheet and column names.
    book <- tempfile(fileext=".xlsx")
    writexl::write_xlsx(list(Other=data,Monthly=data.frame(Month=1:12,Sales=101:112)),book)
    session$setInputs(`forecasting-method_moving_average-data-file`=data.frame(
      name="sales.xlsx",size=file.info(book)$size,type="application/octet-stream",datapath=book),
      `forecasting-method_moving_average-data-sheet`="Monthly",
      `forecasting-method_moving_average-data-target`="Sales",
      `forecasting-method_moving_average-data-period_column`="Month")
    stopifnot(is.null(methods$moving_average$result()))
    session$setInputs(`forecasting-method_moving_average-run`=2)
    stopifnot(methods$moving_average$result()$forecast == 111)
    session$setInputs(`forecasting-method_moving_average-data-table_cell_edit`=list(row=12L,col=1L,value="115"))
    stopifnot(is.null(methods$moving_average$result()))
    session$setInputs(`forecasting-method_moving_average-run`=3)
    stopifnot(methods$moving_average$result()$forecast==112)
    session$setInputs(`forecasting-method_moving_average-data-table_cell_edit`=list(row=1L,col=1L,value=""))
    stopifnot(!is.null(methods$moving_average$current()$error))
    for(other in methods[-1]) stopifnot(!is.null(other$result()),all(other$current()$data$y==data$Demand))
    unlink(book)
  })
  cat("PASS: all 11 methods accept separate uploads. Worksheet changes and edits affect only one method.\n")
  y <- data$Demand
  cutoff <- length(y)-4L
  base <- y[seq_len(cutoff)]
  selected_n <- pp_moving_average(base,mode="auto")$parameters$N
  rows <- lapply(pp_catalog()$id,function(id) {
    predictions <- vapply(seq.int(cutoff,length(y)-1L),function(origin) {
      history <- y[seq_len(origin)]
      params <- list(period=4,n=if(id=="moving_average")selected_n else 3L)
      pp_fit(id,history,params)$forecast
    },numeric(1))
    actual <- tail(y,4)
    stopifnot(all(is.finite(predictions)))
    errors <- actual-predictions
    data.frame(Method=id,Test_observations=4L,MAD=mean(abs(errors)),MSE=mean(errors^2),MAPE=100*mean(abs(errors/actual)))
  })
  report <- do.call(rbind,rows)
  write.csv(report,file.path(app,"tests","holdout_results.csv"),row.names=FALSE)
  cat("PASS: chronological one-step holdout predictions for all 11 methods; automatic choices fixed before holdout.\n")
  print(report,row.names=FALSE)
})
