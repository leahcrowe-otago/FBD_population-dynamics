## model ----

model<-function(){
  
  
  
  # constraints
  for (i in 1:n_ind){
    for (t in 1:(n_occ-1)){
      
      logit(p[i,t]) <-  season_p[pod[i],season[1,t]] + epsilon[1,pod[i],t] #season as [1,t] because it is in wide form, should maybe consider long form
      logit(phi[i,t]) <- season_phi[pod[i],season[1,t]] + epsilon[2,pod[i],t]
      
    }
  }
  
  for (t in 1:(n_occ-1)){
    for (j in 1:2){ # pod
      logit(p.est[j,t]) <- season_p[j,season[1,t]] + epsilon[1,j,t]    
      logit(phi.est[j,t]) <- season_phi[j,season[1,t]] + epsilon[2,j,t]
      
    }}
  
  # priors
  
  # For each pod j (1:2) and season s (1:3)
  for (j in 1:2) {
    for (s in 1:3) {
      season_p[j, s] ~ dt(0, 1, 3)   # Direct seasonal intercept for p
      season_phi[j, s] ~ dt(0, 1, 3) # Direct seasonal intercept for phi
    }
  }
  
  for (t in 1:(n_occ-1)){
    for (j in 1:2){
      epsilon[1,j,t] ~ dnorm(0, tau[1])
      epsilon[2,j,t] ~ dnorm(0, tau[2])
    }}
  
for (m in 1:2){
  tau[m] ~ dscaled.gamma(1,3)
  sigma[m] = 1/sqrt(tau[m])
  sigma2[m] <- pow(sigma[m], 2)
}
  # likelihood
  for (i in 1:n_ind){
    # latent state at first capture
    z[i,f[i]] <- y[i,f[i]]
    
    for (t in (f[i]+1):n_occ){
      # state process
      z[i,t] ~ dbern(phi[i,t-1] * z[i,t-1])
      # observation process
      #p is t-1 because there are n_occ-1 occasions
      y[i,t] ~ dbern(p[i,t-1] * eff[pod[i],t] * z[i,t])
    }
  }

#Abundance
  #Doubtful
  for (i in 1:doubtful_n){
    for (t in (f[i]+1):n_occ){
      Doubtful_a[i,t]<-equals(z[i,t],1) #alive doubtful
    }
    for (t in 1:f[i]){
      Doubtful_a[i,t]<-0 # not alive doubtful
    }}
    
  ##Dusky
  for (i in (doubtful_n+1):n_ind){
    for (t in (f[i]+1):n_occ){
      Dusky_a[i,t]<-equals(z[i,t],1) #alive dusky
    }
    for (t in 1:(f[i])){
      Dusky_a[i,t]<-0 # not alive doubtful
    }}

  for (t in 1:n_occ){
    Doubtful_N[t] <- sum(Doubtful_a[,t])
    Dusky_N[t] <- sum(Dusky_a[(doubtful_n+1):n_ind,t])
  }
  
} 

## global params ----
#mcmc.params<-c("p.est","phi.est","beta","alpha", "gamma","sigma","tau","epsilon","Doubtful_N","Dusky_N")
mcmc.params<-c("p.est","phi.est","season_p","season_phi","sigma","tau","epsilon","Doubtful_N","Dusky_N")

## global inits ----
z.inits <- function(ch){
  state <- ch
  state[state==0] <- 1
  get.first <- function(x) min(which(x!=0))
  f <- apply(ch, 1, get.first)
  for (i in 1:nrow(ch)){
    state[i,1:f[i]] <- NA
  }
  return(state)
}

mcmc.inits<-function(){list(z = z.inits(obs_ch_mat),
                            # beta = runif(2, 0, 1),
                            # alpha = runif(2, 0, 1),
                            tau = runif(2, 1, 5)
)}

## write model ----
R2OpenBUGS::write.model(model,con="pod_surv_cap-2026.txt") # write JAGS model code to file
