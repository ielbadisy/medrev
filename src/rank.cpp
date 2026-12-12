// Ranking of titles and abstracts for screening: BM25-weighted words and word pairs, and a linear
// support vector machine (squared hinge loss) trained by dual coordinate descent (Hsieh et al. 2008).
#include <algorithm>
#include <cfloat>
#include <cmath>
#include <cstdint>
#include <numeric>
#include <string>
#include <unordered_map>
#include <vector>
#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
using std::vector;

namespace {

const double K1 = 1.2, B = 0.75;        // BM25 term saturation and length correction

struct Sparse {                         // rows of term weights, each of unit length
  vector<size_t> p{0}; vector<int> j; vector<float> x; int nc = 0;
};

// Plural to singular (the S-stemmer of Harman 1991), so "trials" matches "trial".
void singular(std::string& w) {
  size_t n = w.size();
  if (n < 4 || w[n-1] != 's') return;
  if (n > 4 && w.compare(n-3, 3, "ies") == 0 && w[n-4] != 'e' && w[n-4] != 'a') w.replace(n-3, 3, "y");
  else if (w[n-2] == 'e' && w[n-3] != 'a' && w[n-3] != 'e' && w[n-3] != 'o') w.resize(n-1);
  else if (w[n-2] != 'u' && w[n-2] != 's') w.resize(n-1);
}

// Words of two or more letters or digits. Text arrives in lower case; bytes >= 0x80 are UTF-8 letters.
void words(const char* s, vector<std::string>& out) {
  out.clear(); std::string w;
  for (;; ++s) {
    unsigned char c = *s;
    if ((c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c >= 0x80 || c == '_') w.push_back(c);
    else { if (w.size() > 1) { singular(w); out.push_back(w); } w.clear(); }
    if (!c) break;
  }
}

// One row per text. The last text is the criteria: it adds no term and does not count in frequencies.
Sparse weigh(SEXP text) {
  const int n = Rf_length(text) - 1;
  std::unordered_map<std::string, int> voc; std::unordered_map<int, int> tf;
  vector<int> df; vector<std::string> w; vector<double> len(n + 1); Sparse X, Y;
  std::string key;
  for (int i = 0; i <= n; i++) {
    tf.clear(); words(CHAR(STRING_ELT(text, i)), w); len[i] = (double)w.size();
    for (size_t k = 0; k < w.size(); k++)
      for (int pair = 0; pair < (k + 1 < w.size() ? 2 : 1); pair++) {
        key = w[k]; if (pair) { key += ' '; key += w[k+1]; }
        auto it = voc.find(key);
        if (it == voc.end()) {
          if (i == n) continue;
          it = voc.emplace(key, (int)df.size()).first; df.push_back(0);
        }
        tf[it->second]++;
      }
    vector<std::pair<int, int>> r(tf.begin(), tf.end()); std::sort(r.begin(), r.end());
    for (auto& e : r) { X.j.push_back(e.first); X.x.push_back((float)e.second); if (i < n) df[e.first]++; }
    X.p.push_back(X.j.size());
    if (i % 1000 == 0) R_CheckUserInterrupt();
  }
  const double mean = std::max(std::accumulate(len.begin(), len.end() - 1, 0.0) / n, 1.0);
  Y = X; Y.nc = (int)df.size();
  for (int i = 0; i <= n; i++) {
    double ss = 0;
    for (size_t k = X.p[i]; k < X.p[i+1]; k++) {
      double t = X.x[k], v = t * (K1 + 1) / (t + K1 * (1 - B + B * len[i] / mean));
      v *= std::log((1.0 + n) / (1.0 + df[X.j[k]])) + 1; Y.x[k] = (float)v; ss += v * v;
    }
    if (ss > 0) for (size_t k = X.p[i]; k < X.p[i+1]; k++) Y.x[k] = (float)(Y.x[k] / std::sqrt(ss));
  }
  return Y;
}

double dot(const Sparse& X, int i, const vector<double>& w) {
  double s = w[X.nc]; for (size_t k = X.p[i]; k < X.p[i+1]; k++) s += X.x[k] * w[X.j[k]]; return s;
}
void add(const Sparse& X, int i, double a, vector<double>& w) {
  w[X.nc] += a; for (size_t k = X.p[i]; k < X.p[i+1]; k++) w[X.j[k]] += a * X.x[k];
}

// min 0.5 |w|^2 + sum_i cost_i max(0, 1 - y_i w'x_i)^2, the intercept being a constant feature.
vector<double> svm(const Sparse& X, const vector<int>& id, const vector<int>& y, const vector<double>& cost) {
  const int m = (int)id.size(); uint64_t seed = 88172645463325252ULL;      // own generator: R's is untouched
  vector<double> w(X.nc + 1, 0), a(m, 0), q(m, 1); vector<int> o(m); std::iota(o.begin(), o.end(), 0);
  for (int i = 0; i < m; i++) for (size_t k = X.p[id[i]]; k < X.p[id[i]+1]; k++) q[i] += (double)X.x[k] * X.x[k];
  for (int pass = 0; pass < 1000; pass++) {
    double worst = 0;
    for (int i = m - 1; i > 0; i--) {
      seed ^= seed << 13; seed ^= seed >> 7; seed ^= seed << 17; std::swap(o[i], o[(seed >> 11) % (i + 1)]);
    }
    for (int s : o) {
      double d = 0.5 / cost[s], g = y[s] * dot(X, id[s], w) - 1 + d * a[s], pg = a[s] == 0 ? std::min(g, 0.0) : g;
      worst = std::max(worst, std::fabs(pg)); if (std::fabs(pg) < 1e-12) continue;
      double next = std::max(a[s] - g / (q[s] + d), 0.0); add(X, id[s], (next - a[s]) * y[s], w); a[s] = next;
    }
    if (worst < 1e-3) break;
    if (pass % 20 == 0) R_CheckUserInterrupt();
  }
  return w;
}

}  // namespace

// text: n documents then the criteria. label: 1 include, 0 exclude, NA unread. par: C, weight ratio.
// Without an excluded record the score is the similarity to the criteria and to the included records.
extern "C" SEXP mr_rank(SEXP text, SEXP label, SEXP par) {
  const int n = Rf_length(label); const int* lab = INTEGER(label); const double C = REAL(par)[0], ratio = REAL(par)[1];
  SEXP out = PROTECT(Rf_allocVector(REALSXP, n));
  {
    Sparse X = weigh(text); vector<double> w(X.nc + 1, 0);
    vector<int> id, y; double n1 = 0, n0 = 0;
    for (int i = 0; i < n; i++) if (lab[i] != NA_INTEGER) { id.push_back(i); y.push_back(lab[i] ? 1 : -1); (lab[i] ? n1 : n0)++; }
    if (X.p[n+1] > X.p[n]) { id.push_back(n); y.push_back(1); n1++; }      // the criteria count as an included record
    if (n0 > 0 && n1 > 0) {
      const double c0 = n1 / (ratio * n0), scale = (n1 + n0) / (n1 + c0 * n0); vector<double> cost;
      for (int v : y) cost.push_back(C * scale * (v > 0 ? 1 : c0));
      w = svm(X, id, y, cost);
    } else if (n1 > 0) { for (int i : id) add(X, i, 1 / n1, w); w[X.nc] = 0; }
    for (int i = 0; i < n; i++) REAL(out)[i] = dot(X, i, w);
  }
  UNPROTECT(1);
  return out;
}

static const R_CallMethodDef calls[] = {{"mr_rank", (DL_FUNC)&mr_rank, 3}, {NULL, NULL, 0}};
extern "C" void R_init_medrev(DllInfo* dll) {
  R_registerRoutines(dll, NULL, calls, NULL, NULL); R_useDynamicSymbols(dll, FALSE);
}
