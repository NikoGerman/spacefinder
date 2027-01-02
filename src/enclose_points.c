/* The smallest ellipsoid or parallelotope around points, with the barrier method
 * that R/enclose_points.R describes. tests/testthat/helper-reference_barrier.R has
 * a shorter and slower version in R, which the tests compare with this one.
 *
 * Plain C99 without BLAS or LAPACK: the matrices are tiny, so calling a library
 * would not be faster, and the result does not depend on which one R uses.
 *
 * Matrices are stored by rows. Of symmetric ones only the upper triangle is used,
 * except for the small ones with k = p + 1 rows, which are filled completely.
 * The inner loops run along rows, which compilers can turn into vector
 * instructions.
 */

#include <float.h>
#include <math.h>
#include <string.h>
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Utils.h>
#include "spacefinder.h"

/* A point of the search: the matrix B = [A b; b' 0] and what follows from it. */
typedef struct {
  double *B;         /* k x k */
  double *z;         /* m x p, the points u B without the last column */
  double *slack;     /* m (ellipsoid) or m x p (parallelotope) */
  double *force;     /* one per slack, see improve() */
  double *root;      /* p x p, Cholesky factor of A */
  double *root_room; /* p x p, Cholesky factor of largest I - A */
  double log_volume;
  double barrier;
} state;

typedef struct {
  int p, k, m;     /* parameters, p + 1, points */
  int products;    /* number of pairs i <= j of 0..p */
  int q;           /* unknowns: the same pairs without (p, p) */
  int ellipsoid;   /* or parallelotope */
  int slacks;      /* length of state.slack */
  double largest;  /* largest eigenvalue that A may have */
  double *u;       /* m x k, centred points, last column 1 */
  double *product; /* m x products, u_i u_j of every point */
  int *i, *j;      /* q, the pairs in the order of pair() */
  double *half;    /* q, 0.5 for i = j, because B[i, j] and B[j, i] both move */
  /* work space */
  double *gradient, *step, *unit, *work; /* q */
  double *hessian;         /* q x q */
  double *slope;           /* m x q, only for an ellipsoid */
  double *weight;          /* m */
  double *sums;            /* products */
  double *change;          /* k x k */
  double *inverse, *upper; /* k x k, last row and column 0 */
} problem;

/* number of the pair (i, j), in either order */
static int pair(int i, int j)
{
  return i <= j ? j * (j + 1) / 2 + i : i * (i + 1) / 2 + j;
}

/* sums += weights' * rows, for m rows of length n. Four rows at a time save most
 * of the loads and stores. `first` is the first column to fill. */
static void add_rows(double *sums, const double *weights, int stride, const double *rows,
                     int m, int n, int first)
{
  int r = 0;
  for (; r + 4 <= m; r += 4) {
    const double *x0 = rows + (size_t) r * n;
    const double *x1 = x0 + n, *x2 = x1 + n, *x3 = x2 + n;
    double w0 = weights[(size_t) r * stride];
    double w1 = weights[(size_t) (r + 1) * stride];
    double w2 = weights[(size_t) (r + 2) * stride];
    double w3 = weights[(size_t) (r + 3) * stride];
    for (int c = first; c < n; c++) {
      sums[c] += w0 * x0[c] + w1 * x1[c] + w2 * x2[c] + w3 * x3[c];
    }
  }
  for (; r < m; r++) {
    const double *x = rows + (size_t) r * n;
    double w = weights[(size_t) r * stride];
    for (int c = first; c < n; c++) sums[c] += w * x[c];
  }
}

/* Replace the upper triangle of the n x n matrix a by R with R'R = a.
 * Returns 0 if a is not positive definite (or not a number). `work` has length n. */
static int cholesky(double *a, int n, double *work)
{
  for (int r = 0; r < n; r++) {
    double *row = a + (size_t) r * n;
    for (int c = 0; c < r; c++) work[c] = -a[(size_t) c * n + r];
    add_rows(row, work, 1, a, r, n, r);
    if (!(row[r] > 0) || !(row[r] <= DBL_MAX)) return 0;
    double scale = 1 / sqrt(row[r]);
    for (int c = r; c < n; c++) row[c] *= scale;
  }
  return 1;
}

/* log det from the Cholesky factor */
static double log_det(const double *root, int n)
{
  double sum = 0;
  for (int r = 0; r < n; r++) sum += log(root[(size_t) r * n + r]);
  return 2 * sum;
}

/* x := (R'R)^-1 x */
static void solve_root(const double *root, int n, double *x)
{
  for (int r = 0; r < n; r++) {
    const double *row = root + (size_t) r * n;
    x[r] /= row[r];
    for (int c = r + 1; c < n; c++) x[c] -= x[r] * row[c];
  }
  for (int r = n - 1; r >= 0; r--) {
    const double *row = root + (size_t) r * n;
    double sum = x[r];
    for (int c = r + 1; c < n; c++) sum -= row[c] * x[c];
    x[r] = sum / row[r];
  }
}

/* (R'R)^-1 for the p x p factor, in a k x k matrix with zeros around it */
static void invert(const problem *pr, const double *root, double *out)
{
  int p = pr->p, k = pr->k;
  memset(out, 0, sizeof(double) * k * k);
  for (int r = 0; r < p; r++) {
    double *row = out + r * k;
    row[r] = 1;
    solve_root(root, p, row);
  }
  for (int r = 0; r < p; r++) {
    for (int c = 0; c < r; c++) {
      out[r * k + c] = out[c * k + r] = (out[r * k + c] + out[c * k + r]) / 2;
    }
  }
}

/* Fill in what follows from now->B. Returns 0 if a constraint is violated. */
static int evaluate(const problem *pr, state *now)
{
  int p = pr->p, k = pr->k, m = pr->m;
  for (int r = 0; r < p; r++) {
    for (int c = 0; c < p; c++) {
      double value = now->B[r * k + c];
      now->root[r * p + c] = value;
      now->root_room[r * p + c] = (r == c ? pr->largest : 0) - value;
    }
  }
  if (!cholesky(now->root, p, pr->work) || !cholesky(now->root_room, p, pr->work)) return 0;
  now->log_volume = -log_det(now->root, p);
  double barrier = -log_det(now->root_room, p);

  for (int r = 0; r < m; r++) {
    const double *u = pr->u + (size_t) r * k;
    double *z = now->z + (size_t) r * p;
    for (int c = 0; c < p; c++) z[c] = 0;
    for (int s = 0; s < k; s++) {
      const double *row = now->B + s * k;
      for (int c = 0; c < p; c++) z[c] += u[s] * row[c];
    }
    if (pr->ellipsoid) {
      double slack = 1;
      for (int c = 0; c < p; c++) slack -= z[c] * z[c];
      if (!(slack > 0)) return 0;
      now->slack[r] = slack;
      barrier -= log(slack);
    } else {
      double *slack = now->slack + (size_t) r * p;
      double product = 1;
      for (int c = 0; c < p; c++) {
        slack[c] = 1 - z[c] * z[c];
        if (!(slack[c] > 0)) return 0;
        /* one logarithm for several slacks, as long as nothing underflows */
        product *= slack[c];
        if (product < 1e-200) {
          barrier -= log(product);
          product = 1;
        }
      }
      barrier -= log(product);
    }
  }
  now->barrier = barrier;
  return R_FINITE(barrier) && R_FINITE(now->log_volume);
}

/* Gradient and Hessian of -sum(log(slack)) for an ellipsoid. In the Hessian, the
 * part of each slack is multiplied by its force, see improve(). */
static void ellipsoid_terms(const problem *pr, const state *now)
{
  int p = pr->p, k = pr->k, q = pr->q, m = pr->m;
  double *M = pr->sums;
  for (int r = 0; r < m; r++) {
    const double *u = pr->u + (size_t) r * k;
    const double *z = now->z + (size_t) r * p;
    double *s = pr->slope + (size_t) r * q;
    double twice = 2 / now->slack[r];
    double root = sqrt(now->force[r]);
    pr->weight[r] = twice * now->force[r];
    /* derivative of ||z||^2 divided by the slack */
    int a = 0;
    for (int j = 0; j < p; j++) {
      double u_j = twice * u[j], z_j = twice * z[j];
      for (int i = 0; i < j; i++) s[a++] = z[i] * u_j + z_j * u[i];
      s[a++] = z[j] * u_j;
    }
    for (int i = 0; i < p; i++) s[a++] = twice * z[i]; /* u[p] = 1, z[p] = 0 */
    for (a = 0; a < q; a++) {
      pr->gradient[a] += s[a];
      s[a] *= root;
    }
  }
  for (int a = 0; a < q; a++) {
    add_rows(pr->hessian + (size_t) a * q, pr->slope + a, q, pr->slope, m, q, a);
  }
  /* The second derivative of ||z||^2 / 2. M holds the sums of
   * 2 force u_i u_j / slack in the order of the pairs, and the unit matrix without its last 1 picks the
   * elements. */
  memset(M, 0, sizeof(double) * pr->products);
  add_rows(M, pr->weight, 1, pr->product, m, pr->products, 0);
  for (int a = 0; a < q; a++) {
    int i = pr->i[a], j = pr->j[a];
    double *row = pr->hessian + (size_t) a * q;
    for (int b = a; b < q; b++) {
      int g = pr->i[b], h = pr->j[b];
      double sum = 0;
      if (i == g) sum += M[pair(j, h)];
      if (i == h) sum += M[pair(j, g)];
      if (j < p) {
        if (j == h) sum += M[pair(i, g)];
        if (j == g) sum += M[pair(i, h)];
      }
      row[b] += pr->half[a] * pr->half[b] * sum;
    }
  }
}

/* The same for a parallelotope. Column c of z is u B[, c], so its slacks involve
 * only the k unknowns of that column. */
static void parallelotope_terms(const problem *pr, const state *now)
{
  int p = pr->p, k = pr->k, q = pr->q, m = pr->m;
  for (int c = 0; c < p; c++) {
    for (int r = 0; r < m; r++) {
      pr->weight[r] = 2 * now->z[(size_t) r * p + c] / now->slack[(size_t) r * p + c];
    }
    memset(pr->sums, 0, sizeof(double) * k);
    add_rows(pr->sums, pr->weight, 1, pr->u, m, k, 0);
    for (int a = 0; a < k; a++) pr->gradient[pair(a, c)] += pr->sums[a];
    for (int r = 0; r < m; r++) {
      size_t at = (size_t) r * p + c;
      double z = now->z[at], slack = now->slack[at];
      pr->weight[r] = now->force[at] * 2 * (1 + z * z) / (slack * slack);
    }
    memset(pr->sums, 0, sizeof(double) * pr->products);
    add_rows(pr->sums, pr->weight, 1, pr->product, m, pr->products, 0);
    for (int a = 0; a < k; a++) {
      /* pair(b, c) increases with b, so this is the upper triangle */
      double *row = pr->hessian + (size_t) pair(a, c) * q;
      for (int b = a; b < k; b++) row[pair(b, c)] += pr->sums[pair(a, b)];
    }
  }
}

/* Gradient and Hessian of t log_volume + barrier */
static void derivatives(const problem *pr, const state *now, double t)
{
  int p = pr->p, k = pr->k, q = pr->q;
  const double *V = pr->inverse, *U = pr->upper;
  memset(pr->gradient, 0, sizeof(double) * q);
  memset(pr->hessian, 0, sizeof(double) * q * q);
  invert(pr, now->root, pr->inverse);
  invert(pr, now->root_room, pr->upper);
  if (pr->ellipsoid) {
    ellipsoid_terms(pr, now);
  } else {
    parallelotope_terms(pr, now);
  }
  for (int a = 0; a < q; a++) {
    int i = pr->i[a], j = pr->j[a];
    pr->gradient[a] += 2 * pr->half[a] * (U[i * k + j] - t * V[i * k + j]);
  }
  /* V and U are 0 where a pair contains p */
  for (int a = 0; a < q - p; a++) {
    int i = pr->i[a], j = pr->j[a];
    const double *V_i = V + i * k, *V_j = V + j * k, *U_i = U + i * k, *U_j = U + j * k;
    for (int h = j; h < p; h++) {
      /* the pairs (g, h) from a on */
      double *row = pr->hessian + (size_t) a * q + pair(0, h);
      double weight = 2 * pr->half[a];
      double v_i = t * weight * V_i[h], v_j = t * weight * V_j[h];
      double u_i = weight * U_i[h], u_j = weight * U_j[h];
      for (int g = h == j ? i : 0; g < h; g++) {
        row[g] += V_i[g] * v_j + V_j[g] * v_i + U_i[g] * u_j + U_j[g] * u_i;
      }
      row[h] += V_i[h] * v_j + U_i[h] * u_j; /* times 0.5, as (h, h) */
    }
  }
}

/* The forces after a step of the given size, see improve() */
static void update_forces(const problem *pr, const state *now, state *after, double size)
{
  int p = pr->p, each = pr->ellipsoid ? p : 1;
  for (int r = 0; r < pr->slacks; r++) {
    const double *z = now->z + (size_t) r * each, *moved = after->z + (size_t) r * each;
    double change = 0; /* of the slack for a full step, to first order */
    for (int c = 0; c < each; c++) change -= 2 * z[c] * (moved[c] - z[c]);
    change /= size;
    double slack = now->slack[r];
    double force = (1 - now->force[r] * change / slack) * after->slack[r] / slack;
    after->force[r] = fmin(fmax(force, 0.1), 10);
  }
}

enum outcome { MOVED, DONE, STUCK };

/* One step from *now to *after, which reduces t log_volume + barrier.
 *
 * DONE means that Newton's method would not reduce it by more than about
 * `enough` / 2, STUCK that no smaller value was found.
 *
 * Newton's method for this sum alone goes much too far after t has grown, because
 * the slacks of the points that hold the region open shrink like 1 / t, and it
 * then needs many short steps. Therefore this is a primal-dual method: it also
 * estimates the multiplier of each slack, which should be 1 / (t slack) in the
 * end. `force` is the ratio of the two. The multipliers change little when t
 * grows, so the force grows with t. All forces 1 give Newton's method. Any positive
 * forces give a direction in which the sum falls, so the estimates affect only the
 * speed. */
static enum outcome improve(const problem *pr, const state *now, state *after, double t,
                            double enough)
{
  int k = pr->k, q = pr->q;
  derivatives(pr, now, t);
  for (int a = 0; a < q; a++) pr->unit[a] = 1 / sqrt(pr->hessian[(size_t) a * q + a]);
  for (int a = 0; a < q; a++) {
    double *row = pr->hessian + (size_t) a * q;
    for (int b = a; b < q; b++) row[b] *= pr->unit[a] * pr->unit[b];
    pr->step[a] = -pr->unit[a] * pr->gradient[a];
  }
  /* If this fails, rounding error dominates. */
  if (!cholesky(pr->hessian, q, pr->work)) return STUCK;
  solve_root(pr->hessian, q, pr->step);
  double decrease = 0, strongest = 1;
  for (int a = 0; a < q; a++) {
    pr->step[a] *= pr->unit[a];
    decrease -= pr->gradient[a] * pr->step[a];
  }
  for (int r = 0; r < pr->slacks; r++) strongest = fmax(strongest, now->force[r]);
  /* The Hessian is at most `strongest` times that of Newton's method, whose
   * decrease is therefore at most this. */
  if (decrease * strongest < enough) return DONE;
  memset(pr->change, 0, sizeof(double) * k * k);
  for (int a = 0; a < q; a++) {
    pr->change[pr->i[a] * k + pr->j[a]] = pr->step[a];
    pr->change[pr->j[a] * k + pr->i[a]] = pr->step[a];
  }
  for (double size = 1; size > 1e-9; size *= 0.8) {
    for (int a = 0; a < k * k; a++) after->B[a] = now->B[a] + size * pr->change[a];
    if (evaluate(pr, after) &&
        t * (after->log_volume - now->log_volume) + after->barrier - now->barrier <
          -0.1 * size * decrease) {
      update_forces(pr, now, after, size);
      return MOVED;
    }
  }
  return STUCK;
}

static double *doubles(size_t n) { return (double *) R_alloc(n, sizeof(double)); }

static state new_state(const problem *pr)
{
  state out;
  out.B = doubles((size_t) pr->k * pr->k);
  out.z = doubles((size_t) pr->m * pr->p);
  out.slack = doubles(pr->slacks);
  out.force = doubles(pr->slacks);
  out.root = doubles((size_t) pr->p * pr->p);
  out.root_room = doubles((size_t) pr->p * pr->p);
  out.log_volume = out.barrier = 0;
  return out;
}

/* The problem for the m points numbered `active` among the n rows of u, which is
 * stored by columns as in R */
static problem new_problem(const double *u, const double *centre, int n, int p,
                           const int *active, int m, double min_width, int ellipsoid)
{
  problem pr;
  int k = p + 1;
  pr.p = p;
  pr.k = k;
  pr.m = m;
  pr.products = k * (k + 1) / 2;
  pr.q = pr.products - 1;
  pr.ellipsoid = ellipsoid;
  pr.slacks = ellipsoid ? m : m * p;
  pr.largest = 2 / min_width;
  int q = pr.q;
  pr.u = doubles((size_t) m * k);
  pr.product = doubles((size_t) m * pr.products);
  for (int r = 0; r < m; r++) {
    double *row = pr.u + (size_t) r * k;
    double *product = pr.product + (size_t) r * pr.products;
    for (int c = 0; c < p; c++) row[c] = u[(size_t) c * n + active[r]] - centre[c];
    row[p] = 1;
    for (int j = 0, a = 0; j < k; j++) {
      for (int i = 0; i <= j; i++) product[a++] = row[i] * row[j];
    }
  }
  pr.i = (int *) R_alloc(q, sizeof(int));
  pr.j = (int *) R_alloc(q, sizeof(int));
  pr.half = doubles(q);
  for (int j = 0, a = 0; j < k; j++) {
    for (int i = 0; i <= j && a < q; i++, a++) {
      pr.i[a] = i;
      pr.j[a] = j;
      pr.half[a] = i == j ? 0.5 : 1;
    }
  }
  pr.slope = ellipsoid ? doubles((size_t) m * q) : NULL;
  pr.weight = doubles(m);
  pr.sums = doubles(pr.products);
  pr.gradient = doubles(q);
  pr.step = doubles(q);
  pr.unit = doubles(q);
  pr.work = doubles(q);
  pr.hessian = doubles((size_t) q * q);
  pr.change = doubles((size_t) k * k);
  pr.inverse = doubles((size_t) k * k);
  pr.upper = doubles((size_t) k * k);
  return pr;
}

/* The barrier method. The result is in *now, and the last t is returned, or 0
 * after giving up. */
static double solve(const problem *pr, state *now, double gap, double give_up)
{
  int p = pr->p, k = pr->k;
  state after = new_state(pr);
  /* start with a ball around all points */
  double radius = 0;
  for (int r = 0; r < pr->m; r++) {
    const double *row = pr->u + (size_t) r * k;
    double sum = 0;
    for (int c = 0; c < p; c++) sum += row[c] * row[c];
    if (sum > radius) radius = sum;
  }
  radius = 1.5 * fmax(sqrt(radius), 1 / pr->largest);
  memset(now->B, 0, sizeof(double) * k * k);
  for (int c = 0; c < p; c++) now->B[c * k + c] = 1 / radius;
  if (!evaluate(pr, now)) error("The values of `u` are too large.");

  for (int r = 0; r < pr->slacks; r++) now->force[r] = 1;
  double constraints = (double) pr->slacks + p;
  double t = constraints, last = constraints / gap;
  for (;;) {
    /* Before the last t, an approximate solution is enough. The exact one is at most
     * n / t from the optimum, for n constraints. With a decrease below 0.05, it is
     * within r = s / (1 - s) for s = sqrt(0.05), in the norm of the Hessian, because
     * the sum is self-concordant. Between the two, log_volume changes by at most
     * (s + sqrt(n)) r / t, which is below 0.3 n / t because n is at least 2. */
    double enough = t >= last ? fmin(gap, 0.05) : 0.05;
    int newton = 0;
    /* far fewer steps are needed; the limit is only a safeguard */
    for (int steps = 0; steps < 1000; steps++) {
      R_CheckUserInterrupt(); /* a step takes long with many parameters */
      enum outcome result = improve(pr, now, &after, t, enough);
      if (result == MOVED) {
        state swap = *now;
        *now = after;
        after = swap;
        newton = 0;
      } else if (result == STUCK && !newton) {
        for (int r = 0; r < pr->slacks; r++) now->force[r] = 1;
        newton = 1;
      } else {
        break;
      }
    }
    if (now->log_volume - 1.3 * constraints / t > give_up) return 0;
    if (t >= last) return t;
    double growth = fmin(100, last / t);
    t = growth < 100 ? last : 100 * t;
    for (int r = 0; r < pr->slacks; r++) now->force[r] *= growth;
  }
}

/* The norm of A u + b for all n points. For a parallelotope, b is first replaced by
 * the best one for this A, which centres it between the points. It matters where
 * the minimum width leaves room. */
static void norms(double *B, const double *u, const double *centre, int n, int p, int ellipsoid,
                  double *z, double *norm)
{
  int k = p + 1;
  for (int r = 0; r < n; r++) norm[r] = 0;
  for (int c = 0; c < p; c++) {
    double shift = B[c * k + p];
    for (int r = 0; r < n; r++) z[r] = 0;
    for (int s = 0; s < p; s++) {
      const double *column = u + (size_t) s * n;
      double weight = B[c * k + s], mid = centre[s];
      for (int r = 0; r < n; r++) z[r] += weight * (column[r] - mid);
    }
    if (ellipsoid) {
      for (int r = 0; r < n; r++) norm[r] += (z[r] + shift) * (z[r] + shift);
    } else {
      double low = z[0], high = z[0];
      for (int r = 1; r < n; r++) {
        if (z[r] < low) low = z[r];
        if (z[r] > high) high = z[r];
      }
      shift = B[c * k + p] = B[p * k + c] = -(low + high) / 2;
      for (int r = 0; r < n; r++) {
        double size = fabs(z[r] + shift);
        if (size > norm[r]) norm[r] = size;
      }
    }
  }
  if (ellipsoid) {
    for (int r = 0; r < n; r++) norm[r] = sqrt(norm[r]);
  }
}

/* Put the numbers of the m points with the largest distance first. */
static void furthest_first(int *points, const double *distance, double *work, int n, int m)
{
  if (m >= n) return;
  memcpy(work, distance, sizeof(double) * n);
  rPsort(work, n, n - m);
  double limit = work[n - m];
  int first = 0;
  for (int r = 0; r < n; r++) {
    if (distance[r] > limit) points[first++] = r;
  }
  for (int r = 0; r < n && first < m; r++) {
    if (distance[r] == limit) points[first++] = r;
  }
}

/* enclose_points() in R/enclose_points.R describes the arguments and the result */
SEXP enclose_points(SEXP u_, SEXP min_width_, SEXP gap_, SEXP give_up_, SEXP distance_,
                    SEXP ellipsoid_)
{
  if (!isReal(u_) || !isMatrix(u_) || nrows(u_) < 1 || ncols(u_) < 1) {
    error("`u` must be a numeric matrix with at least one row and column.");
  }
  double min_width = asReal(min_width_), gap = asReal(gap_), give_up = asReal(give_up_);
  if (!R_FINITE(min_width) || min_width <= 0 || !R_FINITE(gap) || gap <= 0) {
    error("`min_width` and `gap` must be positive numbers.");
  }
  if (ISNAN(give_up)) error("`give_up` must not be missing.");
  int p = ncols(u_), n = nrows(u_), k = p + 1;
  int ellipsoid = asLogical(ellipsoid_) == TRUE;
  /* keeps the sizes below within the range of an integer */
  if (p > 1000 || (double) n * k > 1e9) error("Too many points or parameters.");
  if (!isReal(distance_) || XLENGTH(distance_) != n) {
    error("`distance` must have one number per point.");
  }
  const double *u = REAL(u_), *distance = REAL(distance_);
  for (R_xlen_t r = 0; r < XLENGTH(u_); r++) {
    if (!R_FINITE(u[r])) error("`u` must not have missing or infinite values.");
  }
  for (int r = 0; r < n; r++) {
    if (ISNAN(distance[r])) error("`distance` must not have missing values.");
  }

  /* Without centring, A and b nearly cancel for a tiny ellipsoid far from 0. */
  double *centre = doubles(p);
  for (int c = 0; c < p; c++) {
    const double *column = u + (size_t) c * n;
    double low = column[0], high = column[0];
    for (int r = 1; r < n; r++) {
      if (column[r] < low) low = column[r];
      if (column[r] > high) high = column[r];
    }
    centre[c] = (low + high) / 2;
  }

  /* Few points touch the region. Start with the outermost ones and add those that
   * end up outside. */
  int size = p * (p + 3);
  int m = n > 1.5 * size && n > size + 4 ? size + 4 : n;
  int *active = (int *) R_alloc(n, sizeof(int));
  int *missed = (int *) R_alloc(n, sizeof(int));
  char *is_active = R_alloc(n, sizeof(char));
  double *norm = doubles(n), *work = doubles(n);
  for (int r = 0; r < n; r++) {
    active[r] = r;
    is_active[r] = 0;
  }
  furthest_first(active, distance, work, n, m);
  for (int r = 0; r < m; r++) is_active[active[r]] = 1;

  double *B = doubles((size_t) k * k);
  double *pull = doubles(n);
  double log_volume, scale;
  for (;;) {
    const void *used = vmaxget();
    problem pr = new_problem(u, centre, n, p, active, m, min_width, ellipsoid);
    state now = new_state(&pr);
    double t = solve(&pr, &now, gap, give_up);
    if (t == 0) return R_NilValue;
    log_volume = now.log_volume;
    memcpy(B, now.B, sizeof(double) * k * k);
    for (int r = 0; r < n; r++) pull[r] = 0;
    for (int r = 0; r < m; r++) {
      double sum = 0;
      if (ellipsoid) {
        sum = 1 / now.slack[r];
      } else {
        for (int c = 0; c < p; c++) {
          size_t at = (size_t) r * p + c;
          sum += fabs(now.z[at]) / now.slack[at];
        }
      }
      pull[active[r]] = 2 * sum / t;
    }
    vmaxset(used);

    norms(B, u, centre, n, p, ellipsoid, work, norm);
    scale = 1;
    int found = 0;
    for (int r = 0; r < n; r++) {
      if (norm[r] > scale) scale = norm[r];
      if (!is_active[r] && norm[r] > 1 + gap / (4 * p)) {
        missed[found] = r;
        work[found++] = norm[r];
      }
    }
    if (found == 0) break;
    revsort(work, missed, found); /* decreasing */
    for (int r = 0; r < found && r < (size + 1) / 2; r++) {
      active[m++] = missed[r];
      is_active[missed[r]] = 1;
    }
  }

  const char *names[] = {"A", "b", "log_volume", "pull"};
  SEXP out = PROTECT(allocVector(VECSXP, 4));
  SEXP out_names = PROTECT(allocVector(STRSXP, 4));
  for (int r = 0; r < 4; r++) SET_STRING_ELT(out_names, r, mkChar(names[r]));
  setAttrib(out, R_NamesSymbol, out_names);
  SEXP A = SET_VECTOR_ELT(out, 0, allocMatrix(REALSXP, p, p));
  SEXP b = SET_VECTOR_ELT(out, 1, allocVector(REALSXP, p));
  SET_VECTOR_ELT(out, 2, ScalarReal(log_volume + p * log(scale)));
  SEXP out_pull = SET_VECTOR_ELT(out, 3, allocVector(REALSXP, n));
  for (int c = 0; c < p; c++) {
    double shift = B[c * k + p];
    for (int r = 0; r < p; r++) {
      REAL(A)[(size_t) c * p + r] = B[r * k + c] / scale;
      shift -= B[c * k + r] * centre[r];
    }
    REAL(b)[c] = shift / scale;
  }
  for (int r = 0; r < n; r++) REAL(out_pull)[r] = pull[r];
  UNPROTECT(2);
  return out;
}
