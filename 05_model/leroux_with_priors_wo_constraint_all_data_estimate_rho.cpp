#include <TMB.hpp>

template<class Type>
  Type objective_function<Type>::operator()() {
    
    // ── Data ──────────────────────────────────────────────────────────────────
    DATA_VECTOR(y);            // response, NAs filled with 0
    DATA_VECTOR(n);            // trials (1 for Bernoulli)
    DATA_MATRIX(X);            // design matrix, all N rows
    DATA_SPARSE_MATRIX(W);     // weighted adjacency [N x N]
    DATA_VECTOR(eig_DmW);      // eigenvalues of (D - W), length N
    DATA_IVECTOR(obs_idx);     // 0-based indices of observed (non-NA) rows
    
    DATA_SCALAR(beta_prior_sd);
    DATA_SCALAR(tau_prior_shape);
    DATA_SCALAR(tau_prior_scale);
    //DATA_SCALAR(rho);   
    //Type rho = Type(rho);
    DATA_SCALAR(logit_rho_prior_mean);
    DATA_SCALAR(logit_rho_prior_sd);
    
    // ── Parameters ────────────────────────────────────────────────────────────
    PARAMETER_VECTOR(beta);
    PARAMETER_VECTOR(phi);     // length N -- all areas, observed + missing
    PARAMETER(log_tau);
    PARAMETER(logit_rho);
    
    // ── Derived ───────────────────────────────────────────────────────────────
    Type tau = exp(log_tau);
    
    
    Type rho = invlogit(logit_rho);
    
    int  N   = y.size();
    
    // ── Row sums of W ─────────────────────────────────────────────────────────
    typedef Eigen::SparseMatrix<Type> SpMat;
    typedef typename SpMat::InnerIterator SpIt;
    
    vector<Type> d(N);
    d.setZero();
    for (int j = 0; j < W.outerSize(); ++j)
      for (SpIt it(W, j); it; ++it)
        d(it.row()) += it.value();
    
    // ── Quadratic form ────────────────────────────────────────────────────────
    Type phiDphi = Type(0);
    for (int i = 0; i < N; i++) phiDphi += d(i) * phi(i) * phi(i);
    
    Type phiWphi = Type(0);
    for (int j = 0; j < W.outerSize(); ++j)
      for (SpIt it(W, j); it; ++it)
        phiWphi += it.value() * phi(it.row()) * phi(it.col());
    
    Type phiDWphi = phiDphi - phiWphi;
    Type phiphiT  = (phi * phi).sum();
    
    Type quadform = Type(0.5) * tau * (rho * phiDWphi + (Type(1) - rho) * phiphiT);
    
    // ── Log-determinant of Q ──────────────────────────────────────────────────
    Type logdetQ = Type(N) * log_tau;
    for (int i = 0; i < N; i++)
      logdetQ += log(rho * eig_DmW(i) + (Type(1) - rho));
    
    
    // ── GMRF prior (all N areas) ──────────────────────────────────────────────
    Type nll = Type(0);
    nll -= Type(0.5) * logdetQ;
    nll += quadform;
    
    
    // ── Likelihood (observed areas only) ─────────────────────────────────────
    
    // Weakly informative prior on beta

    // ── Explicit priors ─────────────────────────────────────────────────────────
    nll -= dnorm(beta(0), Type(-7), Type(1.5), true);   
    for (int j = 1; j < beta.size(); j++) {
      nll -= dnorm(beta(j), Type(0), beta_prior_sd, true);
    }
    
    nll -= dgamma(tau, tau_prior_shape, tau_prior_scale, true);
    
    nll -= dnorm(logit_rho, logit_rho_prior_mean, logit_rho_prior_sd, true);
    
    
    vector<Type> eta = X * beta + phi;
    for (int k = 0; k < N; k++) {
      int i = k;
      nll -= dbinom_robust(y(i), n(i), eta(i), true);
    }
    
    // ── Report ────────────────────────────────────────────────────────────────
    ADREPORT(tau);
    ADREPORT(rho);
    REPORT(eta);                     // raw linear predictor -- used for post-hoc calibration
    REPORT(phi);
    
    vector<Type> p = invlogit(eta);   // predicted probability all N areas
    REPORT(p);
    
    return nll;
  }