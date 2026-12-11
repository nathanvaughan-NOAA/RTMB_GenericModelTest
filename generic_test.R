library(RTMB)
library(R6)
library(S7)

N<-500
x <- numeric(N)
sd <- 1
sdo <- .5
phi <- .9
x[1] <- rnorm(1, sd=sqrt(sd*sd/(1-phi*phi)))
for(i in 2:N){
  x[i] <- phi*x[i-1]+rnorm(1,sd=sd)
}
y <- x+rnorm(length(x), sd=sdo)

dat <- list(y=y, code=0, predict=100)
par <- list(logSigma=0, tPhi=1, logSigmaObs=log(0.1), x=rep(0,length(x)+dat$predict))

## Make some S7 classes that accept user input to define model structure and data setup

Model_component <- S7::new_class("ModelComponent", properties = list(
  Strata = "character",
  x = "numeric",
  sd = "numeric",
  sdo = "numeric",
  phi = "numeric"
))


## Make some R6 classes that will hold the calculated values and functions needs to define
## a TMB tape

Model_values <- R6::R6Class("ModelValues",
  public = list(
    nll = NULL,
    components = NULL,
    last_value = NULL,
    last_function = NULL,
    last_input = NULL,
    last_output = NULL,
    initialize = function() {
      self$nll <- 0
      self$components <- list()
      self$components$values <- vector("numeric", length=100000)
      self$components$functions <- vector("list", length=100000)
      self$components$inputs <- vector("list", length=100000)
      self$components$outputs <- vector("list", length=100000)
      self$last_value <- 0
      self$last_function <- 0
      self$last_input <- 0
      self$last_output <- 0
      
    },
    trim = function() {
      ## Trim the components to remove unused entries
      
      self$components$values <- self$components$values[1:self$last_component]
      self$components$functions <- self$components$functions[1:self$last_component]
      self$components$inputs <- self$components$inputs[1:self$last_component]
    },
    update = function() {
      for(i in seq_len(self$last_component)) {
        ## Update each value based on the model logic
        self$components$values[i] <- self$components$functions[[i]](self$components$values[self$components$inputs[[i]]])   
      }
      self$nll <- self$components$values[self$last_component]
    }
  )
)

f<-function(par){
  getAll(dat,par)

  mv <- Model_values$new()
  mv$update()
  ##Here we need logic that accesses the R6 class holding the target values and functions and 
  ##then runs them to update the values and return NLL

  mv$components$values[mv$last_component]
}

pdf("ar1hess%03d.pdf", width=6, height=6, onefile=FALSE)
dat$code = -1
obj <- MakeADFun(f,par, silent=TRUE, random="x")
cat("Deviance formulation:   ", paste0(round(system.time(opt<-nlminb(obj$par,obj$fn,obj$gr)),5)[3], "s, par = "))
cat(c(opt$obj, opt$par), "\n")
plot(Matrix::image(obj$env$spHess(random=TRUE), main="Deviances"))
dat$code=0
obj <- MakeADFun(f,par, silent=TRUE, random="x")
cat("Sequential:             ", paste0(round(system.time(opt<-nlminb(obj$par,obj$fn,obj$gr)),5)[3], "s, par = "))
cat(c(opt$obj, opt$par), "\n")
plot(Matrix::image(obj$env$spHess(random=TRUE), main="Sequential"))
dat$code=1
obj <- MakeADFun(f,par, silent=TRUE, random="x")
cat("dautoreg:               ", paste0(round(system.time(opt<-nlminb(obj$par,obj$fn,obj$gr)),5)[3], "s, par = "))
cat(c(opt$obj, opt$par), "\n")
plot(Matrix::image(obj$env$spHess(random=TRUE), main="dautoreg"))
# works but really slow so turned off
#dat$code=2
#obj <- MakeADFun(f,par, silent=TRUE, random="x")
#cat("dmvnorm:                ", paste0(round(system.time(opt<-nlminb(obj$par,obj$fn,obj$gr)),5)[3], "s, par = "))
#cat(c(opt$obj, opt$par), "\n")
#plot(Matrix::image(obj$env$spHess(random=TRUE), main="dmvnorm"))
dat$code=3
obj <- MakeADFun(f,par, silent=TRUE, random="x")
cat("dgmrf:                  ", paste0(round(system.time(opt<-nlminb(obj$par,obj$fn,obj$gr)),5)[3], "s, par = "))
cat(c(opt$obj, opt$par), "\n")
plot(Matrix::image(obj$env$spHess(random=TRUE), main="dgmrf"))
dev.off()

pdf("predictar1.pdf", width=12, height=6)
  sdr <- sdreport(obj)
  pl <- as.list(sdr, "Est")
  plsd <- as.list(sdr, "Std")
  plot(y, xlim=c(1,length(pl$x)), ylim=c(min(pl$x-2*plsd$x), max(pl$x+2*plsd$x)))
  lines(pl$x, lwd=2, col="navy")
  lines(pl$x-2*plsd$x, lwd=2, lty="dashed", col="navy")
  lines(pl$x+2*plsd$x, lwd=2, lty="dashed", col="navy")
dev.off()
