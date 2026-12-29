// Order-restricted multinomial MAP by a primal-dual interior point method.
//
// maximise   sum_{c,q} M[c,q] log P[c,q]
// subject to every row of P being a distribution and, for every boundary b,
//            S[c,b] <= S[c+1,b] with S[c,b] = P[c,b+1] + ... + P[c,Q].
//
// The multiplier lambda_c belongs to the row sum of rank c, theta[c,b] >= 0 to
// the order constraint, and s[c,b] = S[c+1,b] - S[c,b] >= 0 is its slack. With
// z = lambda - (order part of the dual), the optimality conditions are
//            P * z = M   and   s * theta = 0;
// the method replaces the second by s * theta = mu and drives mu to zero.
//
// This replaces the dual coordinate ascent used up to 2.3.1. With counts near
// zero the dual function is all but non-smooth, and moving one multiplier at a
// time could stall away from the optimum; the interior point method moves all
// of them together.
#include <Rcpp.h>
using namespace Rcpp;

// Counts are divided by the mean total count of a rank, so eps is relative to
// that. The solver stops when the duality gap bound and the residuals of
// P * z = M and of the definition of z are below eps, and the row sums and the
// slacks are met within feas. feas is a separate, looser limit: where several
// categories have almost no count the linear system is nearly singular and
// rounding leaves errors of up to about 1e-8 there. The caller removes them.
// [[Rcpp::export]]
List iso_ipm_cpp(NumericMatrix M, double eps, double feas, int maxit) {
  const int C = M.nrow(), Q = M.ncol(), B = Q - 1, K = (C - 1) * B, N = C + K;
  double tot = 0;
  for (double v : M) tot += v;
  const double sc = tot / C;
  auto I = [&](int c, int q) { return q * C + c; };
  auto T = [&](int c, int b) { return C + (b - 1) * (C - 1) + c; };
  std::vector<double> m(C * Q), p(C * Q), z(C * Q), s(N), rz(C * Q), r1(C * Q), D(C * Q),
      dz(C * Q), dp(C * Q), y(N), dy(N), ds(N), H(N * N), v(C * Q), rhs(N), res(N),
      cor(N);
  for (int i = 0; i < C * Q; i++) m[i] = M[i] / sc;
  auto G0 = [&](int c, int b) {
    return b == 0 ? 1.0 : (b == Q ? 0.0 : (double)(Q - b) / Q * 0.8 + 0.15 * (c + 1) / C);
  };
  for (int c = 0; c < C; c++)
    for (int q = 0; q < Q; q++) p[I(c, q)] = G0(c, q) - G0(c, q + 1);
  // o = z implied by the multipliers u; Bm is its transpose
  auto Bt = [&](const std::vector<double>& u, std::vector<double>& o) {
    for (int c = 0; c < C; c++) {
      double a = u[c];
      o[I(c, 0)] = a;
      for (int b = 1; b <= B; b++) {
        if (c < C - 1) a += u[T(c, b)];
        if (c > 0) a -= u[T(c - 1, b)];
        o[I(c, b)] = a;
      }
    }
  };
  auto Bm = [&](const std::vector<double>& x, std::vector<double>& o) {
    for (int c = 0; c < C; c++) {
      double a = 0;
      for (int q = Q - 1; q >= 0; q--) {
        a += x[I(c, q)];
        if (q > 0) {
          if (c < C - 1) o[T(c, q)] = a;
          if (c > 0) o[T(c - 1, q)] -= a;
        }
      }
      o[c] = a;
    }
  };
  for (int c = 0; c < C; c++) y[c] = 1;
  for (int k = C; k < N; k++) y[k] = 1;
  Bm(p, rhs);
  for (int k = C; k < N; k++) s[k] = -rhs[k];
  Bt(y, z);
  for (double& x : z) x = std::max(x, 1.0);
  double mu = 1;
  int it = 0;
  bool ok = false;
  double comp = 0, pz = 0, st = 0, pr = 0;
  while (it < maxit) {
    ++it;
    double gap = 0;
    for (int k = C; k < N; k++) gap += s[k] * y[k];
    gap /= K;
    mu = std::max(std::min(mu, gap) * 0.2, std::min(eps / 10, 1e-9) * 1e-1);
    Bt(y, rz);
    for (int i = 0; i < C * Q; i++) {
      rz[i] -= z[i];
      r1[i] = (std::max(m[i], mu) - p[i] * z[i]) / z[i];
      D[i] = p[i] / z[i];
      v[i] = p[i] + r1[i] - D[i] * rz[i];
    }
    // Normal equations: row c touches lambda_c, theta[c,b] and theta[c-1,b]
    // only, through cumulative sums of D
    std::fill(H.begin(), H.end(), 0.0);
    for (int c = 0; c < C; c++) {
      std::vector<double> cs(Q);
      double a = 0;
      for (int q = Q - 1; q >= 0; q--) {
        a += D[I(c, q)];
        cs[q] = a;
      }
      H[c * N + c] += cs[0];
      for (int b = 1; b <= B; b++) {
        if (c < C - 1) H[T(c, b) * N + c] += cs[b];
        if (c > 0) H[T(c - 1, b) * N + c] -= cs[b];
        for (int e = 1; e <= b; e++) {
          double w = cs[b];
          if (c < C - 1) H[T(c, b) * N + T(c, e)] += w;
          if (c > 0) H[T(c - 1, b) * N + T(c - 1, e)] += w;
          if (c < C - 1 && c > 0) {
            H[T(c, b) * N + T(c - 1, e)] -= w;
            if (e < b) H[T(c - 1, b) * N + T(c, e)] -= w;
          }
        }
      }
    }
    // The pairs above have b >= e; fold them into the lower triangle
    for (int i = 0; i < N; i++)
      for (int j = 0; j < i; j++) {
        double w = H[i * N + j] + H[j * N + i];
        H[i * N + j] = w;
        H[j * N + i] = 0;
      }
    for (int k = C; k < N; k++) H[k * N + k] += s[k] / y[k];
    Bm(v, rhs);
    for (int c = 0; c < C; c++) rhs[c] -= 1;
    for (int k = C; k < N; k++) rhs[k] += mu / y[k];
    // Cholesky factorisation and the two triangular solves
    for (int j = 0; j < N; j++) {
      double d = H[j * N + j];
      const double d0 = d;
      for (int k = 0; k < j; k++) d -= H[j * N + k] * H[j * N + k];
      if (!(d > 1e-15 * d0)) d = 1e-15 * d0;
      double l = std::sqrt(d);
      H[j * N + j] = l;
      for (int i = j + 1; i < N; i++) {
        double a = H[i * N + j];
        for (int k = 0; k < j; k++) a -= H[i * N + k] * H[j * N + k];
        H[i * N + j] = a / l;
      }
    }
    auto solve = [&](const std::vector<double>& b, std::vector<double>& x) {
      for (int i = 0; i < N; i++) {
        double a = b[i];
        for (int k = 0; k < i; k++) a -= H[i * N + k] * x[k];
        x[i] = a / H[i * N + i];
      }
      for (int i = N - 1; i >= 0; i--) {
        double a = x[i];
        for (int k = i + 1; k < N; k++) a -= H[k * N + i] * x[k];
        x[i] = a / H[i * N + i];
      }
    };
    solve(rhs, dy);
    // Iterative refinement. The matrix is badly scaled near the solution, and
    // without this the rounding errors of the steps add up in the row sums and
    // the slacks.
    for (int r = 0; r < 2; r++) {
      Bt(dy, dz);
      for (int i = 0; i < C * Q; i++) v[i] = D[i] * dz[i];
      Bm(v, res);
      for (int k = C; k < N; k++) res[k] += s[k] / y[k] * dy[k];
      for (int k = 0; k < N; k++) res[k] = rhs[k] - res[k];
      solve(res, cor);
      for (int k = 0; k < N; k++) dy[k] += cor[k];
    }
    Bt(dy, dz);
    double ap = 1, ad = 1;
    for (int i = 0; i < C * Q; i++) {
      dz[i] += rz[i];
      dp[i] = r1[i] - D[i] * dz[i];
      if (dp[i] < 0) ap = std::min(ap, -0.95 * p[i] / dp[i]);
      if (dz[i] < 0) ad = std::min(ad, -0.95 * z[i] / dz[i]);
    }
    for (int k = C; k < N; k++) {
      ds[k] = (mu - s[k] * y[k]) / y[k] - s[k] / y[k] * dy[k];
      if (ds[k] < 0) ap = std::min(ap, -0.95 * s[k] / ds[k]);
      if (dy[k] < 0) ad = std::min(ad, -0.95 * y[k] / dy[k]);
    }
    // A step that is not finite would pass every test below (comparisons with
    // NaN are false), so keep the last good point and report no convergence
    bool finite = std::isfinite(ap) && std::isfinite(ad);
    for (int i = 0; i < C * Q; i++)
      finite = finite && std::isfinite(dp[i]) && std::isfinite(dz[i]);
    for (int k = 0; k < N; k++) finite = finite && std::isfinite(dy[k]);
    for (int k = C; k < N; k++) finite = finite && std::isfinite(ds[k]);
    if (!finite) break;
    for (int i = 0; i < C * Q; i++) {
      p[i] += ap * dp[i];
      z[i] += ad * dz[i];
    }
    for (int c = 0; c < C; c++) y[c] += ad * dy[c];
    for (int k = C; k < N; k++) {
      s[k] += ap * ds[k];
      y[k] += ad * dy[k];
    }
    comp = pz = st = pr = 0;
    for (int k = C; k < N; k++) comp = std::max(comp, s[k] * y[k]);
    Bt(y, rz);
    for (int i = 0; i < C * Q; i++) {
      pz = std::max(pz, std::fabs(p[i] * z[i] - m[i]));
      st = std::max(st, std::fabs(rz[i] - z[i]));
    }
    Bm(p, rhs);
    for (int c = 0; c < C; c++) pr = std::max(pr, std::fabs(rhs[c] - 1));
    for (int k = C; k < N; k++) pr = std::max(pr, std::fabs(rhs[k] + s[k]));
    if (K * comp < eps && pz < eps && st < eps && pr < feas) {
      ok = true;
      break;
    }
  }
  // Boundary probabilities, the active constraints (theta > slack) and P
  NumericMatrix G(C, B);
  LogicalMatrix tie(C - 1, B);
  for (int c = 0; c < C; c++) {
    double a = 0;
    std::vector<double> u(Q);
    for (int q = Q - 1; q >= 0; q--) {
      a += p[I(c, q)];
      u[q] = a;
    }
    for (int b = 1; b <= B; b++) G(c, b - 1) = u[b] / a;
  }
  for (int b = 1; b <= B; b++)
    for (int c = 0; c < C - 1; c++) tie(c, b - 1) = y[T(c, b)] > s[T(c, b)];
  return List::create(_["S"] = G, _["tie"] = tie, _["converged"] = ok, _["iter"] = it,
                      _["gap"] = K * comp);
}
