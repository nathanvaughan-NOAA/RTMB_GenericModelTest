library(RTMB)
library(R6)
library(S7)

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

FIMSModel <- R6::R6Class("FIMSModel",
  public = list(
    nll_value = NULL,
    components = NULL,
    last_value = NULL,
    last_function = NULL,
    last_input = NULL,
    last_output = NULL,
    initialize = function() {
      self$nll_value <- 0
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
      
      self$components$values <- self$components$values[1:self$last_value]
      self$components$functions <- self$components$functions[1:self$last_function]
      self$components$inputs <- self$components$inputs[1:self$last_input]
      self$components$outputs <- self$components$outputs[1:self$last_output]
    },
    update_dervived_values = function() {
      for(i in seq_len(self$last_input)) {
        ## Update each value based on the model logic
        self$components$values[self$components$outputs[[i]]] <- 
        self$components$functions[[self$components$inputs[[i]][1]]](self$components$values[self$components$inputs[[i]][-1]])   
      }
    },
    add_component = function(value=NULL, func=NULL, input=NULL, output=NULL) {
      self$components$values[(self$last_value + 1):(self$last_value + length(value))] <- value
      self$components$functions[[(self$last_function + 1):(self$last_function + length(func))]] <- func
      self$components$inputs[[(self$last_input + 1):(self$last_input + length(input))]] <- input
      self$components$outputs[[(self$last_output + 1):(self$last_output + length(output))]] <- output

      self$last_value <- self$last_value + length(value)
      self$last_function <- self$last_function + length(func)
      self$last_input <- self$last_input + length(input)  
      self$last_output <- self$last_output + length(output)
    }
  )
)

model$trim()

f<-function(par){
  getAll(,par)

  if(!exists("model")) stop("FIMS model object does not exist")
  if(!inherits(model, "FIMSModel")) stop("FIMS model object is not of class FIMSModel")
  
  
  model$update_dervived_values()

  model$components$values[model$nll_value]
}
