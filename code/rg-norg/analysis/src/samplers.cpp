// -*- mode: C++; c-indent-level: 4; c-basic-offset: 4; indent-tabs-mode: nil; -*-

// we only include RcppArmadillo.h which pulls Rcpp.h in for us
#include "RcppArmadillo.h"
#include <RcppDist.h>

// we need R.h to manage RNG when repeated calls to R functions (see customPDF)
#include <R.h>

// [[Rcpp::depends(RcppArmadillo, RcppDist)]]

// Enable C++11 via this plugin (Rcpp 0.10.3 or later)
// [[Rcpp::plugins("cpp11")]]


using namespace Rcpp;

typedef std::function<double(NumericVector)> dfunc;

// UTILS

NumericVector gradient(dfunc &func, const NumericVector &x, double Temp = 1)
{
  
  int n_dim = x.size();
  // only one density function so the Jacobian has only one row
  NumericVector returnVector(n_dim);
  
  double h = 1e-8;
  NumericVector above, below;
  
  for (int i = 0; i < n_dim; i++){
    above = clone(x);
    below = clone(x);
    
    above(i) = above(i) + h;
    below(i) = below(i) - h;
    
    returnVector(i) = ((func(above)/Temp) - (func(below)/Temp)) / (2 * h);
  }
  return returnVector;
}

double dotProduct(const NumericVector &x, const NumericVector &y)
{
  if (x.size() != y.size()){
    stop("Cannot calculate the dot product of vectors of different length");
  }
  double dotProduct = 0;
  for (int i = 0; i < x.size(); i++){
    dotProduct += x(i) * y(i);
  }
  return dotProduct;
}


double joint_d(
    const NumericVector &theta, 
    const NumericVector &momentum, 
    dfunc &log_func, 
    double Temp=1
  ){
  return (log_func(theta) - (.5 * dotProduct(momentum, momentum) / Temp)) / Temp;
}
//[[Rcpp::export]]
NumericVector alpha_trick(
  NumericVector random_jump,
  NumericVector last_jump,
  double alpha
){
  return alpha * last_jump + pow((1 - pow(alpha, 2)), .5) * random_jump;
}

NumericVector autocorrelated_metropolis_step_cpp(
    NumericMatrix &chain, 
    NumericMatrix &proposals, 
    NumericMatrix &jumps, 
    NumericMatrix &true_jumps, 
    const int &currentIndex, 
    const double &lastP, 
    const NumericMatrix &sigma_prop, 
    dfunc &pdf, 
    const bool &discreteValues, 
    const double &beta, 
    const double &alpha
){
  NumericVector current_x = chain.row(currentIndex - 1);
  NumericVector last_jump = jumps.row(currentIndex - 1);
  NumericVector zeros (current_x.size());
  arma::mat random_jump_ = rmvnorm(1, as<arma::vec>(zeros), as<arma::mat>(sigma_prop));
  NumericVector random_jump = NumericVector(random_jump_.begin(), random_jump_.end());
  
  NumericVector next_jump = alpha_trick(random_jump, last_jump, alpha);
  true_jumps.row(currentIndex) = next_jump;
  NumericVector proposal = current_x + next_jump;
  
  // if dist is discrete round the proposal to nearest int
  if (discreteValues){
    for (int i = 0; i < proposal.length(); i++){
      proposal(i) = round(proposal(i));
    }
  }
  
  // update proposals matrix
  proposals.row(currentIndex) = proposal;
  
  // calculate proposal density
  double prob_prop = pdf(proposal);
  double last_prob = pdf(current_x);
  
  // proposal is accepted with probability prob_prop / prob_curr
  if (last_prob != 0){
    double ratio = prob_prop / last_prob;
    
    // The beta parameter (temperature), beta <= 1, 
    // increases the value of the ratio making hotter chains 
    // more likely to accept proposals
    if ((ratio >= 1) || (R::runif(0,1) < pow(ratio, beta))){
      chain.row(currentIndex) = proposal;
      jumps.row(currentIndex) = next_jump;
      return NumericVector::create(prob_prop, 1);

    }
  } else if (prob_prop > 0) {
    chain.row(currentIndex) = proposal;
    jumps.row(currentIndex) = next_jump;
    return NumericVector::create(prob_prop, 1);
  }
  chain.row(currentIndex) = current_x;
  jumps.row(currentIndex) = next_jump * -1;
  return NumericVector::create(last_prob, 0);
}
///'@export
//[[Rcpp::export]]
NumericVector propose(
  NumericVector current_x,
  NumericMatrix sigma_prop, 
  double alpha
){
  NumericVector zeros (current_x.size());
  arma::mat perturbance_ = rmvnorm(1, as<arma::vec>(zeros), as<arma::mat>(sigma_prop));
  NumericVector perturbance = NumericVector(perturbance_.begin(), perturbance_.end());
  
  NumericVector proposal = alpha * current_x + pow((1 - pow(alpha, 2)), .5) * perturbance;
  return(proposal);
}


NumericVector metropolis_step_cpp(
    NumericMatrix &chain, 
    NumericMatrix &proposals, 
    const int &currentIndex, 
    const double &lastP, 
    const NumericMatrix &sigma_prop, 
    dfunc &pdf, 
    const bool &discreteValues, 
    const double &beta
  ){
  NumericVector current_x = chain.row(currentIndex - 1);
  arma::mat proposal_ = rmvnorm(1, as<arma::vec>(current_x), as<arma::mat>(sigma_prop));
  
  NumericVector proposal = NumericVector(proposal_.begin(), proposal_.end());

  // if dist is discrete round the proposal to nearest int
  if (discreteValues){
    for (int i = 0; i < proposal.length(); i++){
      proposal(i) = round(proposal(i));
    }
  }

  // update proposals matrix
  proposals.row(currentIndex) = proposal;

  // calculate proposal density
  double prob_prop = pdf(proposal);

  // proposal is accepted with probability prob_prop / prob_curr
  if (lastP != 0){
    double ratio = prob_prop / lastP;
    if ((ratio >= 1) || (R::runif(0,1) < pow(ratio, beta))){
      chain.row(currentIndex) = proposal;
      return NumericVector::create(prob_prop, 1);
      // The beta parameter (temperature), beta <= 1, 
      // increases the value of the ratio making hotter chains 
      // more likely to accept proposals
    }
  } else if (prob_prop > 0) {
    chain.row(currentIndex) = proposal;
    return NumericVector::create(prob_prop, 1);
  }
  chain.row(currentIndex) = current_x;
  return NumericVector::create(lastP, 0);
}


void leapfrog_step_cpp(
    NumericVector &theta, 
    NumericVector &momentum, 
    const double &epsilon, 
    dfunc &log_pdf, 
    const int &L, 
    double Temp=1
  )
{
  // start with half step for momentum
  momentum = momentum + (epsilon/2) * gradient(log_pdf, theta, Temp);
  
  // alternate full steps for position and momentum
  for (int i = 0; i<L;i++){
    theta = theta + epsilon * momentum;
    if (i != (L-1)){
      // full step for momentum except for the end of trajectory
      momentum = momentum + epsilon * gradient(log_pdf, theta, Temp);
    }
  }
  
  // make a half step (instead of a full one) for the momentum at the end
  momentum = momentum + (epsilon/2) * gradient(log_pdf, theta, Temp);
  
  // negate momentum to make the proposal symmetric
  momentum = -1 * momentum;
}

NumericVector RecycledMomentumUpdate(
    NumericVector momentum, 
    double alpha, 
    double Temp=1
  ){
  return alpha * momentum + pow((1 - pow(alpha, 2)), .5) * Rcpp::rnorm(momentum.size(), 0, Temp);
}

dfunc getPDF(
    const String &distr_name, 
    const List &distr_params, 
    const bool &log=false
  )
{
  dfunc pdf;
  // CONTINUOUS
  if (distr_name == "unif"){
    pdf = [distr_params, log](NumericVector x){return R::dunif(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "norm"){
    pdf = [distr_params, log](NumericVector x){return R::dnorm(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "lnorm"){
    pdf = [distr_params, log](NumericVector x){return R::dlnorm(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "gamma"){
    pdf = [distr_params, log](NumericVector x){return R::dgamma(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "beta"){
    pdf = [distr_params, log](NumericVector x){return R::dbeta(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "nbeta"){
    pdf = [distr_params, log](NumericVector x){return R::dnbeta(x(0), distr_params(0), distr_params(1), distr_params(2), log);};
  } else if (distr_name == "chisq"){
    pdf = [distr_params, log](NumericVector x){return R::dchisq(x(0), distr_params(0), log);};
  } else if (distr_name == "nchisq"){
    pdf = [distr_params, log](NumericVector x){return R::dnchisq(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "t"){
    pdf = [distr_params, log](NumericVector x){return R::dt(x(0), distr_params(0), log);};
  } else if (distr_name == "nt"){
    pdf = [distr_params, log](NumericVector x){return R::dnt(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "f"){
    pdf = [distr_params, log](NumericVector x){return R::df(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "nf"){
    pdf = [distr_params, log](NumericVector x){return R::dnf(x(0), distr_params(0), distr_params(1), distr_params(2), log);};
  } else if (distr_name == "cauchy"){
    pdf = [distr_params, log](NumericVector x){return R::dcauchy(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "exp"){
    pdf = [distr_params, log](NumericVector x){return R::dexp(x(0), distr_params(0), log);};
  } else if (distr_name == "logis"){
    pdf = [distr_params, log](NumericVector x){return R::dlogis(x(0), distr_params(0), distr_params(1), log);};
  } else if (distr_name == "weibull"){
    pdf = [distr_params, log](NumericVector x){return R::dweibull(x(0), distr_params(0), distr_params(1), log);};
    
    // RCPP-DIST Distributions
  } else if (distr_name == "4beta"){
    pdf = [distr_params, log](NumericVector x){return d4beta(x, distr_params(0), distr_params(1), distr_params(2), distr_params(3), log)[0];};
  } else if (distr_name == "lst"){
    pdf = [distr_params, log](NumericVector x){return dlst(x, distr_params(0), distr_params(1), distr_params(2), log)[0];};
  } else if (distr_name == "truncnorm"){
    pdf = [distr_params, log](NumericVector x){return dtruncnorm(x, distr_params(0), distr_params(1), distr_params(2), distr_params(3), log)[0];};
  } else if (distr_name == "trunct"){
    pdf = [distr_params, log](NumericVector x){return dtrunct(x, distr_params(0), distr_params(1), distr_params(2), log)[0];};
  } else if (distr_name == "trunclst"){
    pdf = [distr_params, log](NumericVector x){return dtrunclst(x, distr_params(0), distr_params(1), distr_params(2), distr_params(3), distr_params(4), log)[0];};
  } else if (distr_name == "triangular"){
    pdf = [distr_params, log](NumericVector x){return dtri(x, distr_params(0), distr_params(1), distr_params(2), log)[0];};
    // mv distributions use armadillo
  } else if (distr_name == "mvnorm"){
    pdf = [distr_params, log](NumericVector x){
      return dmvnorm(as<arma::rowvec>(x), as<arma::vec>(distr_params(0)), as<arma::mat>(distr_params(1)), log)[0];
    };
  } else if (distr_name == "mvt"){
    pdf = [distr_params, log](NumericVector x){
      return dmvt(as<arma::rowvec>(x), as<arma::vec>(distr_params(0)), as<arma::mat>(distr_params(1)), distr_params(2), log)[0];
    };
  }
  // DISCRETE
  else if (distr_name == "binom"){
    pdf = [distr_params, log](NumericVector x){return R::dbinom(x(0), distr_params(0), distr_params(1), log);};
  }else if (distr_name == "nbinom"){
    pdf = [distr_params, log](NumericVector x){return R::dnbinom(x(0), distr_params(0), distr_params(1), log);};
  }else if (distr_name == "nbinom_mu"){
    pdf = [distr_params, log](NumericVector x){return R::dnbinom_mu(x(0), distr_params(0), distr_params(1), log);};
  }else if (distr_name == "pois"){
    pdf = [distr_params, log](NumericVector x){return R::dpois(x(0), distr_params(0), log);};
  }else if (distr_name == "geom"){
    pdf = [distr_params, log](NumericVector x){return R::dgeom(x(0), distr_params(0), log);};
  }else if (distr_name == "hyper"){
    pdf = [distr_params, log](NumericVector x){return R::dhyper(x(0), distr_params(0), distr_params(1), distr_params(2), log);};
  }else if (distr_name == "wilcox"){
    pdf = [distr_params, log](NumericVector x){return R::dwilcox(x(0), distr_params(0), distr_params(1), log);};
  }else if (distr_name == "signrank"){
    pdf = [distr_params, log](NumericVector x){return R::dsignrank(x(0), distr_params(0), log);};
  }
  return pdf;
}

double safe_log(const double &x){
  if (x < 0){
    const unsigned int zero = 0;
    return log(zero);
  } else {
    return log(x);
  }
  
  
}

dfunc getMixturePDF(
    std::vector<dfunc> &pdfs, 
    const NumericVector &weights, 
    const bool &logarithm = false
  ){
  dfunc pdf;
  
  pdf = [pdfs, weights, logarithm](NumericVector x){
    double total_density = 0;
    for (unsigned i = 0; i < weights.size(); i++){
      dfunc p = pdfs[i];
      
      total_density +=  p(x) * weights[i];
    }
    if (logarithm){
      return safe_log(total_density);
    } else{
      return total_density;
    }
  };
  return pdf;
  
}

dfunc customPDF (const Function &f, const bool log = false){
  dfunc pdf = [f, log](NumericVector x){
    double d = 0;
    PutRNGstate();
    d = as<double>(f(x));
    GetRNGstate();
    if (log){
      d = safe_log(d);
    }
    return d;
  };
  return pdf;
}

dfunc managePDF(
    const StringVector &distr_name, 
    const List &distr_params, 
    const bool &isMix, 
    const NumericVector &weights, 
    const bool &log, 
    const Function &custom_func, 
    const bool &useCustom
  ){
  dfunc pdf;
  std::vector<dfunc> pdfs;
  
  if (useCustom){
    pdf  = customPDF(custom_func, log);
  } else if (!isMix){
    pdf = getPDF(distr_name(0), distr_params, log);
  } else {
    for (int i = 0; i < distr_name.size(); i++){
      pdfs.push_back(getPDF(distr_name(i), distr_params(i), false));
    }
    pdf = getMixturePDF(pdfs, weights, log);
  }
  
  return pdf;
}


///'@export
//[[Rcpp::export]]
List sampler_mh_cpp(
    NumericVector start,
    NumericMatrix sigma_prop,
    int iterations,
    StringVector distr_name,
    List distr_params,
    bool discreteValues,
    bool isMix,
    NumericVector weights,
    Function custom_func,
    bool useCustom,
    double alpha=0
)
{
  // Initialize variables ---------------------------------
  LogicalVector acceptances(iterations);
  int n_dim = start.size();
  dfunc pdf = managePDF(distr_name, distr_params, isMix, weights, false, custom_func, useCustom);
  
  NumericMatrix chain(iterations, n_dim);
  NumericMatrix proposals(iterations, n_dim);
  NumericMatrix jumps(iterations, n_dim);
  NumericMatrix true_jumps(iterations, n_dim);
  NumericMatrix ps(1, iterations);
  
  // first row is start
  chain.row(0) = start;
  ps(0,0) = pdf(start);
  
  
  // Run the sampler ------------------------------------------------
  for (int i = 1; i < iterations; i++){
    NumericVector accept;
    if (i == 1){
      accept = autocorrelated_metropolis_step_cpp(
        chain,      // NumericMatrix &chain, 
        proposals, // NumericMatrix &proposals, 
        jumps, // NumericMatrix &jumps, 
        true_jumps, // NumericMatrix &true_jumps, 
        i,        // const int &currentIndex, 
        ps(0,i-1), // const double &lastP, 
        sigma_prop, // const NumericMatrix &sigma_prop, 
        pdf, // dfunc &pdf, 
        discreteValues, // const bool &discreteValues, 
        1, // const double &beta, 
        0 // const double &alpha
      );
    } else{
      accept = autocorrelated_metropolis_step_cpp(
        chain,      // NumericMatrix &chain, 
        proposals, // NumericMatrix &proposals, 
        jumps, // NumericMatrix &jumps, 
        true_jumps, // NumericMatrix &true_jumps, 
        i,        // const int &currentIndex, 
        ps(0,i-1), // const double &lastP, 
        sigma_prop, // const NumericMatrix &sigma_prop, 
        pdf, // dfunc &pdf, 
        discreteValues, // const bool &discreteValues, 
        1, // const double &beta, 
        alpha // const double &alpha
      );
    }

    ps(0,i) = accept(0);
    acceptances(i) = (bool)(accept(1));
  }
  
  return List::create(chain, proposals, acceptances, ps, jumps, true_jumps);
}

///'@export
// [[Rcpp::export]]
List sampler_mc3_cpp(
    NumericVector start,
    int nChains,
    NumericMatrix sigma_prop,
    double delta_T,
    bool swap_all,
    double iterations,
    StringVector distr_name,
    List distr_params,
    bool discreteValues,
    bool isMix,
    NumericVector weights,
    Function custom_func,
    bool useCustom,
    double alpha=0
)
{
  NumericVector acceptances(nChains);
  int swap_attempts = 0;
  int swap_accepts= 0;
  NumericMatrix swaps(iterations*nChains, 3);
  int n_dim = start.length();
  
  NumericMatrix chain(iterations*nChains, n_dim);
  NumericMatrix proposals(iterations*nChains, n_dim);
  NumericVector beta(nChains);
  NumericMatrix ps(nChains, iterations);
  NumericMatrix jumpsHistory(iterations*nChains, n_dim);
  NumericMatrix jumpsUse(iterations*nChains, n_dim);
  NumericVector momentum;
  
  dfunc pdf = managePDF(distr_name, distr_params, isMix, weights, false, custom_func, useCustom);
  double initial_probability = pdf(start);
  
  
  for (int i = 0; i < nChains; i++){
    chain.row(0 + iterations * i) = start;
    beta(i) = 1 / (1 + delta_T * i);
    ps(i,0) = initial_probability;
  }
  int nSwaps;
  if (swap_all){
    nSwaps = floor(nChains/2);
  } else {
    nSwaps = 1;
  }
  
  NumericVector v(nChains);
  v = seq(0, nChains - 1);
  
  // run the sampler ------------------------------------------------
  for (int i = 1; i < iterations; i++){
    
    for (int ch = 0; ch < nChains; ch++){
      NumericVector accept;
      if (i ==1){
        accept =  autocorrelated_metropolis_step_cpp(
          chain, // NumericMatrix &chain, 
          proposals, // NumericMatrix &proposals, 
          jumpsUse, // NumericMatrix &jumps, 
          jumpsHistory,// NumericMatrix &true_jumps, 
          i + iterations * ch, // const int &currentIndex, 
          ps(ch, i-1), // const double &lastP, 
          sigma_prop, // const NumericMatrix &sigma_prop, 
          pdf, // dfunc &pdf, 
          discreteValues, // const bool &discreteValues, 
          beta(ch), // const double &beta, 
          0  // const double &alpha
        );  
      } else{
        accept =  autocorrelated_metropolis_step_cpp(
          chain, // NumericMatrix &chain, 
          proposals, // NumericMatrix &proposals, 
          jumpsUse, // NumericMatrix &jumps, 
          jumpsHistory,// NumericMatrix &true_jumps, 
          i + iterations * ch, // const int &currentIndex, 
          ps(ch, i-1), // const double &lastP, 
          sigma_prop, // const NumericMatrix &sigma_prop, 
          pdf, // dfunc &pdf, 
          discreteValues, // const bool &discreteValues, 
          beta(ch), // const double &beta, 
          alpha // const double &alpha
        );  
      }

      ps(ch, i) = accept(0);
      acceptances(ch) = acceptances(ch) + accept(1);
    }
    
    // once a step in every chain has been done, proceed to swap chains
    if (nChains > 1){
      
      // arrange chains randomly
      v = sample(v, nChains, false);
      
      // swap nSwaps times (depending on swap_all)
      for (int k = 0; k < nSwaps; k++){
        swap_attempts++;
        int m = v[k*2];
        int n = v[k*2 + 1];
        // chains are swapped with probability alpha, which is the ratio between:
        // - the product of the density of each chain's location at the temperature of the other chain, and
        // - the product of the density of each chain's location at their own temperatures
        NumericVector t1 = chain.row(i+iterations * m);
        NumericVector t2 = chain.row(i+iterations * n);
        double m_pdf = pdf(chain.row(i + iterations * m));
        double n_pdf = pdf(chain.row(i + iterations * n));
        
        double top = pow(m_pdf, beta(n)) * pow(n_pdf, beta(m));
        double bottom = pow(m_pdf,beta(m)) * pow(n_pdf, beta(n));
        
        
        if ((bottom != 0 && R::runif(0,1) <= top/bottom) || (bottom == 0 && top > 0)){
          // Swap Positions
          NumericVector temp = chain.row(i + iterations * m);
          chain.row(i + iterations * m) = chain.row(i + iterations * n);
          chain.row(i + iterations * n) = temp;
          // Record Swap
          swaps.row(swap_accepts) = NumericVector::create(i+1, m, n);
          swap_accepts++;
          // Swap probabilities
          t1 = chain.row(i+iterations * m);
          t2 = chain.row(i+iterations * n);
          double TEMP = ps(m, i);
          ps(m,i) = ps(n, i);
          ps(n,i) = TEMP;
          // Swap last jump
          if (i != (iterations-1)){
            // Reset jump after swap
            NumericVector zeros (n_dim);
            arma::mat random_jump_ = rmvnorm(1, as<arma::vec>(zeros), as<arma::mat>(sigma_prop));
            NumericVector random_jump = NumericVector(random_jump_.begin(), random_jump_.end());
            
            jumpsUse.row(i + iterations * m) = random_jump;
            
            
            random_jump_ = rmvnorm(1, as<arma::vec>(zeros), as<arma::mat>(sigma_prop));
            random_jump = NumericVector(random_jump_.begin(), random_jump_.end());
            
            jumpsUse.row(i + iterations * n) = random_jump;
          }
        }
      }
    }
  }
  
  
  return List::create(
    _["chain"] = chain,
    _["proposals"] = proposals,
    _["beta"] = beta,
    _["swaps"] = swaps,
    _["swap_accepts_attempts"] = NumericVector::create(swap_accepts, swap_attempts),
    _["acceptances"] = acceptances,
    _["jumps"] = jumpsUse,
    _["jumpsHistory"] = jumpsHistory
  );
}




NumericVector drawMomentum(int dimensions){
  NumericVector retV(dimensions);
  for (int i = 0; i < dimensions; i++){
    retV(i) = R::rnorm(0,1);
  }
  return retV;
  
}
///'@export
// [[Rcpp::export]]
List sampler_hmc_cpp(
    NumericVector start,
    StringVector distr_name,
    List distr_params,
    double epsilon,
    int L,
    int iterations,
    bool isMix,
    NumericVector weights,
    Function custom_func,
    bool useCustom
)
{
  // init vars
  dfunc log_pdf = managePDF(distr_name, distr_params, isMix, weights, true, custom_func, useCustom);
  int dim = start.size();
  NumericMatrix chain(iterations, dim);
  NumericMatrix momentums(iterations, dim);
  int acceptances = 0;
  chain.row(0) = start;
  NumericVector momentum;
  
  for (int i = 1; i < iterations; i++){
    // draw a sample of momentum
    
    momentum = drawMomentum(dim);
    
    // initialize vars
    NumericVector theta_prime  = chain.row(i-1);
    NumericVector momentum_prime = clone(momentum);
    
    // leapfrog for each L step
    leapfrog_step_cpp(theta_prime, momentum_prime, epsilon, log_pdf, L);
    
    // Metropolis - Hastings Acceptance, using the joint density of position + momentum
    double top =  exp(joint_d(theta_prime, momentum_prime, log_pdf));
    double bottom =  exp(joint_d(chain.row(i-1), momentum, log_pdf));
    
    double alpha = top/bottom;
    
    if (R::runif(0,1) <= alpha){
      chain.row(i) = theta_prime;
      momentums.row(i) = momentum_prime;
      acceptances++;
    } else{
      chain.row(i) = chain.row(i-1);
      momentums.row(i) = momentums.row(i-1);
    }
  }
  
  return List::create(
    chain, 
    momentums, 
    ((double)(acceptances)/(double)(iterations))
  );
  
}


///'@export
// [[Rcpp::export]]
List sampler_mc_rec_cpp(
    NumericVector start,
    int nChains, // for non-tempered versions of HMC and HOR, set this to one
    double delta_T, // for all chains having the same temp, set to 0
    bool swap_all,
    double iterations,
    StringVector distr_name,
    List distr_params,
    bool discreteValues,
    bool isMix,
    NumericVector weights,
    Function custom_func,
    bool useCustom,
    double epsilon,
    int L,
    double alpha // for HMC, set this to zero
)
{
  if (alpha < -1 || alpha > 1){
    stop("Alpha must be between -1 and +1 (inclusive)");
  }
  
  // init vars
  NumericVector acceptances(nChains); // counts accept per chain
  int swap_attempts = 0; // counter
  int swap_accepts= 0; // counter
  NumericMatrix swaps(iterations*nChains, 3); //swap History. Columns: iteration, chain1, chain2
  int n_dim = start.length();
  
  NumericMatrix chain(iterations * nChains, n_dim);
  NumericMatrix proposals(iterations*nChains, n_dim);
  NumericVector beta(nChains); // vector of temperatures
  NumericMatrix ps(nChains, iterations); // densities
  NumericMatrix momentumsHistory(iterations*nChains, n_dim);
  NumericMatrix momentumsUse(iterations*nChains, n_dim);
  NumericVector momentum;
  
  dfunc log_pdf = managePDF(distr_name, distr_params, isMix, weights, true, custom_func, useCustom);
  // init the chain information
  for (int i = 0; i < nChains; i++){
    chain.row(0 + iterations * i) = start;
    beta(i) = (1 + delta_T * i);
  }
  
  int nSwaps; // how many swaps per iteration?
  if (swap_all){
    nSwaps = floor(nChains/2);
  } else {
    nSwaps = 1;
  }
  
  // v holds the chain ids so that they are swapped
  NumericVector v(nChains);
  v = seq(0, nChains - 1);
  
  // run the sampler ------------------------------------------------
  for (int i = 1; i < iterations; i++){
    
    if (i % 1000 == 0){
      Rcpp::checkUserInterrupt();
    }
    
    for (int ch = 0; ch < nChains; ch++){
      if (i == 1){
        momentum = drawMomentum(n_dim) * beta(ch);
      } else{
        momentum = momentumsUse.row((i + iterations * ch) - 1);
        momentum = RecycledMomentumUpdate(momentum, alpha, beta(ch));
      }
      
      NumericVector theta_prime  = chain.row((i + iterations * ch) - 1);
      NumericVector momentum_prime = clone(momentum);
      
      // leapfrog for each L step
      leapfrog_step_cpp(theta_prime, momentum_prime, epsilon, log_pdf, L, beta(ch));
      
      // Metropolis - Hastings Acceptance, using the joint density of position + momentum
      
      double top =  exp(joint_d(theta_prime, momentum_prime, log_pdf, beta(ch)));
      double bottom =  exp(joint_d(chain.row((i + iterations * ch) - 1), momentum, log_pdf, beta(ch)));
      
      double alpha = top/bottom;
      if (R::runif(0,1) <= alpha){
        chain.row(i + iterations * ch) = theta_prime;
        momentumsUse.row(i + iterations * ch) = -1 * momentum_prime;
        momentumsHistory.row(i + iterations * ch) = -1 * momentum_prime;
        acceptances(ch) = acceptances(ch) + 1;
      } else{
        chain.row(i + iterations * ch) = chain.row((i + iterations * ch) -1);
        momentumsUse.row(i + iterations * ch) = -1 * momentumsUse.row((i + iterations * ch) -1);
        momentumsHistory.row(i + iterations * ch) = -1 * momentumsUse.row((i + iterations * ch) -1);
      }
    }
    
    // once a step in every chain has been done, proceed to swap chains
    if (nChains > 1){
      
      // arrange chains randomly
      v = sample(v, nChains, false);
      
      // swap nSwaps times (depending on swap_all)
      for (int k = 0; k < nSwaps; k++){
        swap_attempts++;
        int m = v[k*2];
        int n = v[k*2 + 1];
        // chains are swapped with probability alpha, which is the ratio between:
        // - the product of the density of each chain's location at the temperature of the other chain, and
        // - the product of the density of each chain's location at their own temperatures
        
        double m_pdf = exp(joint_d(chain.row(i + iterations * m), momentumsUse.row(i + iterations * m), log_pdf, beta(m)));
        double n_pdf = exp(joint_d(chain.row(i + iterations * n), momentumsUse.row(i + iterations * n), log_pdf, beta(n)));
        
        double m_pdf_swapped = exp(joint_d(chain.row(i + iterations * m), momentumsUse.row(i + iterations * m), log_pdf, beta(n)));
        double n_pdf_swapped = exp(joint_d(chain.row(i + iterations * n), momentumsUse.row(i + iterations * n), log_pdf, beta(m)));        // double n_pdf_swapped = exp(joint_d(chain.row(i + iterations * n), momentums.row(i + iterations * n), log_pdf, beta(m)));
        
        double top = m_pdf_swapped * n_pdf_swapped; // pow(m_pdf, beta(n)) * pow(n_pdf, beta(m));
        double bottom = m_pdf * n_pdf; //pow(m_pdf,beta(m)) * pow(n_pdf, beta(n));
        
        
        if ((bottom != 0 && R::runif(0,1) <= top/bottom) || (bottom == 0 && top > 0)){
          
          NumericVector temp = chain.row(i + iterations * m);
          chain.row(i + iterations * m) = chain.row(i + iterations * n);
          chain.row(i + iterations * n) = temp;
          
          NumericVector tempMomentum_m = momentumsUse.row(i + iterations * m);
          NumericVector tempMomentum_n = momentumsUse.row(i + iterations * n);
          
          if (i != (iterations-1)){
            momentumsUse.row(i + iterations * m) = drawMomentum(n_dim) * beta(m);
            momentumsUse.row(i + iterations * n) = drawMomentum(n_dim) * beta(n);
          }
          
          swaps.row(swap_accepts) = NumericVector::create(i+1, m, n);
          swap_accepts++;
        }
      }
    }
  }
  
  
  return List::create(
    _["chain"] = chain,
    _["proposals"] = proposals,
    _["beta"] = beta,
    _["swaps"] = swaps,
    _["swap_accepts_attempts"] = NumericVector::create(swap_accepts, swap_attempts),
    _["acceptances"] = acceptances,
    _["momentums"] = momentumsUse,
    _["momentumsHistory"] = momentumsHistory
  );
}
