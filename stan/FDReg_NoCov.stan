data {
	int<lower=1> N; // Sample size
	int<lower=2> D; // Dimension of the composition
	vector[N] X; // Design matrix
	matrix[N,D] Y; // Outcome matrix
	real sd_prior; // Prior standard deviation
}
parameters {
	vector[D-1] beta_raw; // coefficients (raw)
	real<lower=0> aplus;
	simplex[D] p;
	real<lower=0, upper=1> w_norm;
}

transformed parameters{
	vector[D] beta; // coefficients
	
	matrix[N,D] mu;
	
	matrix[N,D] etas; 
	// Baseline Category has all the betas equal to 0:
		beta[D] = 0.0;	
	for (r in 1:(D-1)) {
			beta[r] = beta_raw[r];
	}
	
	for(n in 1:N){
	    for (j in 1:D){
			etas[n,j] = X[n] * beta[j];
	    }
	    mu[n,] = to_row_vector(softmax(transpose(etas[n,])));
	}
	
}

model {
// prior:
	p ~ dirichlet(rep_vector(1, D));
	aplus ~ gamma(0.001, 0.001);
	w_norm ~ beta(1,1);
	
	for (r in 1:(D-1)) {
			beta_raw[r] ~ normal(0,sd_prior);
	}
// likelihood
	for(n in 1:N){
		vector[D] Y_temp;
		vector[D] alpha;
		real tau;
		real w;
		vector[D] mu_over_p;

		for(j in 1:D){
			mu_over_p[j] = mu[n,j]/p[j];
		}
		
		w = w_norm*fmin(1,min(mu_over_p));
		tau = aplus*w/(1-w);
		
		for(j in 1:D){
			alpha[j] = aplus*((mu[n,j] - p[j]*w)/(1-w));
			
			Y_temp[j] = log(p[j]) + tau*log(Y[n,j]) + lgamma(alpha[j]) + lgamma(aplus+tau) - lgamma(alpha[j]+tau);
		}
		target +=  (transpose(alpha) * transpose(log(Y[n,]))) -sum(lgamma(alpha)) + log_sum_exp(Y_temp);
	}
}

generated quantities{
	vector[N] log_lik;
	for(n in 1:N){
		vector[D] Y_temp;
		vector[D] alpha;
		real tau;
		real w;
		vector[D] mu_over_p;

		for(j in 1:D){
			mu_over_p[j] = mu[n,j]/p[j];
		}
		
		w = w_norm*fmin(1,min(mu_over_p));
		tau = aplus*w/(1-w);
		
		for(j in 1:D){
			alpha[j] = aplus*((mu[n,j] - p[j]*w)/(1-w));
			
			Y_temp[j] = log(p[j]) + tau*log(Y[n,j]) + lgamma(alpha[j]) + lgamma(aplus+tau) - lgamma(alpha[j]+tau);
		}
		log_lik[n] = (transpose(alpha-1) * transpose(log(Y[n,]))) -sum(lgamma(alpha)) + log_sum_exp(Y_temp);
	}
}

