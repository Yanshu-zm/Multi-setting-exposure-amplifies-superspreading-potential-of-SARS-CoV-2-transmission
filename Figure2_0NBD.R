# 
normalize_probabilities <- function(probabilities) {
  probabilities_nonzero = probabilities[2:length(probabilities)]  # 
  total_probability = sum(probabilities_nonzero)
  return(probabilities_nonzero / total_probability)  # 
}

# 
get_mse <- function(k, Ro, y_values, target_probs) {
  # 
  probabilities = dnbinom(y_values, size = k, mu = Ro)
  
  # 
  normalized_probabilities = normalize_probabilities(probabilities)
  
  # 
  mse = mean((target_probs - normalized_probabilities)^2)
  return(mse)
}

# 
find_best_k <- function(obs_array, Ro_est, y_values, target_probs, k_min = 0.01, k_max = 100, k_step = 0.01) {
  k_values = seq(k_min, k_max, by = k_step)
  mse_values = sapply(k_values, function(k) get_mse(k, Ro_est, y_values, target_probs))
  
  best_k = k_values[which.min(mse_values)]  # 
  return(best_k)
}

get.one.ll = function(obs.array, Ro, disp.k, is.trunc = TRUE){
  # （offspring array）obs.array
  if (is.trunc) {
    obs.array = obs.array[which(obs.array > 0)]  # 
  }
  
  obs.tab = as.data.frame(table(obs.array)); colnames(obs.tab) = c('offspring', 'freq')
  
  # 
  ll.base.array = dnbinom(x = as.numeric(as.character(obs.tab$offspring)), mu = Ro, size = disp.k, log = TRUE)
  ll.base.sum = sum(ll.base.array * obs.tab$freq, na.rm = TRUE)
  
  # 
  ll.adj = ifelse(is.trunc, pnbinom(q = 0, mu = Ro, size = disp.k, lower.tail = FALSE, log = TRUE), 0)
  
  # 
  ll.sum = ll.base.sum - ll.adj * length(obs.array)
  return(ll.sum)
}

get.crude.ll.profile.of.Ro_and_k = function(obs.array, Ro.min = 0.01, Ro.max = 5, k.min = 0.01, k.max = 100){
  Ro.array = exp(seq(from = log(Ro.min), to = log(Ro.max), length.out = 101))  # 
  k.array = exp(seq(from = log(k.min), to = log(k.max), length.out = 101))  # 
  ll.mat = NULL
  
  for(Ro.i in 1:length(Ro.array)){
    temp.Ro = Ro.array[Ro.i]
    for(k.i in 1:length(k.array)){
      temp.k = k.array[k.i]
      temp.ll = get.one.ll(obs.array = obs.array, Ro = temp.Ro, disp.k = temp.k)  #
      ll.mat = rbind(ll.mat, c(temp.Ro, temp.k, temp.ll))  # 
    }
  }
  
  # 
  ll.profile = data.frame(
    Ro = ll.mat[,1],
    k = ll.mat[,2],
    ll = ll.mat[,3]
  )
  return(ll.profile)
}


# 
get.k.est = function(ll.profile){
  max.ll.index = which.max(ll.profile$ll); max.ll.index = median(max.ll.index)
  best.Ro = ll.profile$Ro[max.ll.index]; best.k = ll.profile$k[max.ll.index]
  #
  sel.index.array = which(ll.profile$Ro == best.Ro); sel.ll.profile = ll.profile[sel.index.array,]
  #  plot(sel.ll.profile$k, sel.ll.profile$ll, log = 'x')
  k.ci = range(sel.ll.profile$k[sel.ll.profile$ll > (max(sel.ll.profile$ll) -3.84)])
  k.est.array = c(best.k, k.ci)
  return(k.est.array)
}

get.Ro.est = function(ll.profile){
  max.ll.index = which.max(ll.profile$ll); max.ll.index = median(max.ll.index)
  best.Ro = ll.profile$Ro[max.ll.index]; best.k = ll.profile$k[max.ll.index]
  #
  sel.index.array = which(ll.profile$k == best.k); sel.ll.profile = ll.profile[sel.index.array,]
  #  plot(sel.ll.profile$Ro, sel.ll.profile$ll, log = 'x')
  Ro.ci = range(sel.ll.profile$Ro[sel.ll.profile$ll > (max(sel.ll.profile$ll) -3.84)])
  Ro.est.array = c(best.Ro, Ro.ci)
  return(Ro.est.array)
}

# 
file_path <- ""
library(readxl)
data <- read_excel(file_path)
individual_secondary_cases <- as.numeric(data[1, -1])  # 

# 
ll.profile = get.crude.ll.profile.of.Ro_and_k(obs.array = individual_secondary_cases, Ro.min = 0.01, Ro.max = 5, k.min = 0.01, k.max = 100)
k.est = get.k.est(ll.profile)
R.est = get.Ro.est(ll.profile)

# 
cat("best k:", k.est[1], "\n")
cat("k 95%CI: [", k.est[2], ", ", k.est[3], "]\n")

cat("best R:", R.est[1], "\n")
cat("R 95%CI: [", R.est[2], ", ", R.est[3], "]\n")


# 
histogram_data <- as.data.frame(table(individual_secondary_cases))
colnames(histogram_data) <- c("offspring", "count")
histogram_data$density <- histogram_data$count / sum(histogram_data$count)

# 
x_vals <- 1:max(individual_secondary_cases)
y_vals <- dnbinom(x_vals, size = k.est[1], mu = R.est[1])
fitted_data <- data.frame(offspring = x_vals, density = y_vals)

# 
write.csv(histogram_data, "", row.names = FALSE)
write.csv(fitted_data, "", row.names = FALSE)




