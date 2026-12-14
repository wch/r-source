/*  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 2010-2026	The R Core Team
 *  Copyright (C) 2010-2026	The R Foundation
 *
 *  This program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2 of the License, or
 *  (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program; if not, a copy is available at
 *  https://www.R-project.org/Licenses/
 */

#include "modreg.h"
#include <float.h> /* DBL_MAX .. */
#include <math.h>

/* Fix piece k = (m[k], m[k+1]); return true if it was rescaled
 * or a nonzero m[k] was zeroed */
static bool monoFC_piece(double *m, const double S[], int k)
{
    double Sk = S[k];
    int k1 = k + 1;
    double
	alpha = m[k ] / Sk,
	beta  = m[k1] / Sk;
    bool changed = false;
    if(Sk == 0. || !R_FINITE(alpha) || !R_FINITE(beta)) { /* |Sk| too small */
	changed = (m[k] != 0. || m[k1] != 0.);
	if(changed)
	    m[k] = m[k1] = 0.;
    } else {
	double a2b3, ab23;
	changed = ((a2b3 = 2*alpha + beta - 3) > 0 &&
		   (ab23 = alpha + 2*beta - 3) > 0 &&
		   ((alpha * (a2b3 + ab23) < a2b3*a2b3) ||
		    (!R_FINITE(a2b3*a2b3) && R_FINITE(m[k]) && R_FINITE(m[k1]))));
	if(changed) { /* we are outside the monotonicity region ==> fix slopes */
	    double tauS = 3*Sk / hypot(alpha, beta);
	    if(R_FINITE(tauS) && fabs(tauS) >= DBL_MIN) {
		m[k ] = tauS * alpha;
		m[k1] = tauS * beta;
	    } else { /* alpha^2 overflowed or tauS is subnormal */
		double h = hypot(m[k], m[k1]), t = 3*fabs(Sk);
		m[k ] = t * (m[k ] / h);
		m[k1] = t * (m[k1] / h);
	    }
	}
    }
    return changed;
}

/* To be "exported" (as part of R's C API): */
/**
 * Modify the slopes  m_k := s'(x_k) using Fritsch & Carlson (1980)'s algorithm
 * (their full region, re-checking left neighbours whose right slope was lowered)
 *
 * @param m  numeric vector of length n, the preliminary desired slopes s'(x_i), i = 1:n
 * @param S the divided differences (y_{i+1} - y_i) / (x_{i+1} - x_i);        i = 1:(n-1)
 * @param n  == length(m) == 1 + length(S)
 * @param ver integer _version_ of the algorithm, in {1, 2};
 * @return m*: the modified m[]'s: Note that m[] is modified in place
 * @author Martin Maechler, Date: 19 Apr 2010
 */
void monoFC_mod(double *m, double S[], int n, int ver)
{
    if(n < 2)
	error(_("n must be at least two"));

    switch(ver) {
    case 1: /* "monoH.FC" and "monoH.FCv1" */
	for(int k = 0; k < n - 1; k++) {
	    /* modify both (m[k] & m[k+1]) if needed : */
	    double Sk = S[k];
	    int k1 = k + 1;
	    if(Sk == 0.) {
		m[k] = m[k1] = 0.;
	    } else {
		double
		    alpha = m[k ] / Sk,
		    beta  = m[k1] / Sk, a2b3, ab23;
		if((a2b3 = 2*alpha + beta - 3) > 0 &&
		   (ab23 = alpha + 2*beta - 3) > 0 &&
		   alpha * (a2b3 + ab23) < a2b3*a2b3) {
		    /* we are outside the monotonicity region ==> fix slopes */
		    double tauS = 3*Sk / hypot(alpha, beta);
		    m[k ] = tauS * alpha;
		    m[k1] = tauS * beta;
		}
	    }
	} /* end for */
	break;

    case 2: /* "monoH.FCv2" (from R >= 4.7.0 -- fixing PR#19344)  */
	/* Fixing piece j may lower m[j], the right slope of the checked piece j-1:
	 * re-check leftwards until a piece is left unchanged. */
	for(int k = 0; k < n - 1; k++)
	    for(int j = k; j >= 0; j--) {
		if(!monoFC_piece(m, S, j))
		    break;
	    }
	break;
    default:
	error(_("\"monoH.FC\" version invalid (%d) -- should never happen!"), ver);
    }
}

SEXP monoFC_m(SEXP m, SEXP Sx, SEXP ver)
{
    SEXP val;
    if (isInteger(m))
	val = PROTECT(coerceVector(m, REALSXP));
    else {
	if (!isReal(m))
	    error(_("Argument m must be numeric"));
	val = PROTECT(duplicate(m));
    }
    int n = LENGTH(m);
    if(n < 2) error(_("length(m) must be at least two"));
    if(!isReal(Sx) || LENGTH(Sx) != n-1)
	error(_("Argument Sx must be numeric vector one shorter than m[]"));

    /* Fix up the slopes m[] := val[]: */
    monoFC_mod(REAL(val), REAL(Sx), n, asInteger(ver));

    UNPROTECT(1);
    return(val);
}
