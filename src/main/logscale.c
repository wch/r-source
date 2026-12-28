/*
 *  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 2026 The R Core Team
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

#ifdef HAVE_CONFIG_H
#include <config.h>
#endif

#include <Defn.h>
#include <Internal.h>
#include <Rmath.h> /* logspace_{add,sub} */
#include <R_ext/Itermacros.h>
#include "arithmetic.h" /* R_allocOrReuseVector */

#ifdef HAVE_LONG_DOUBLE
# define EXP expl
# define LOG logl
#else
# define EXP exp
# define LOG log
#endif

/* TODO? Change to using R_ITERATE_CHECK and MOD_ITERATE<N>_CHECK  */
/*       after deciding on a reasonable period for periodic checks */

attribute_hidden
SEXP do_logaddexp(SEXP call, SEXP op, SEXP args, SEXP env)
{
    SEXP ans = R_NilValue, x = R_NilValue, y = R_NilValue;
    int argc = 0, nprotect = 8;
    if (args != R_NilValue) {
	argc++; x = CAR(args);
	if (CDR(args) != R_NilValue) {
	    argc++; y = CADR(args);
	    if (CDDR(args) != R_NilValue)
		argc++;
	}
    }
    bool xattr = ATTRIB(x) != R_NilValue, yattr = ATTRIB(y) != R_NilValue;
    if (xattr || yattr) {
	if (DispatchGroup("Ops", call, op, args, env, &ans))
	    return ans;
    }
    if (argc != 2)
	errorcall(call, _("operator needs two arguments"));
    PROTECT_INDEX xpi, ypi;
    PROTECT_WITH_INDEX(x, &xpi);
    PROTECT_WITH_INDEX(y, &ypi);

#define LOGSPACE_SWITCH_TYPEOF(x, xpi) \
    do { \
	switch (TYPEOF(x)) { \
	case NILSXP: \
	    REPROTECT(x = allocVector(REALSXP, 0), xpi); \
	case LGLSXP: \
	case INTSXP: \
	case REALSXP: \
	    break; \
	case CPLXSXP: \
	    errorcall(call, _("unimplemented complex operation")); \
	    break; \
	default: \
	    errorcall(call, _("non-numeric argument to binary operator")); \
	    break; \
	} \
    } while (0)

    LOGSPACE_SWITCH_TYPEOF(x, xpi);
    LOGSPACE_SWITCH_TYPEOF(y, ypi);

#undef LOGSPACE_SWITCH_TYPEOF

    SEXP dim = R_NilValue, xnames = R_NilValue, ynames = R_NilValue;
    bool xarray = xattr && isArray(x), yarray = yattr && isArray(y);
    R_xlen_t nx = XLENGTH(x), ny = XLENGTH(y);
    if (xarray || yarray) {
	if (xarray && yarray) {
	    if (!conformable(x, y))
		errorcall(call, _("non-conformable arrays"));
	    PROTECT(dim = getAttrib(x, R_DimSymbol));
	}
	else if (xarray && (ny != 0 || nx == 0))
	    PROTECT(dim = getAttrib(x, R_DimSymbol));
	else if (yarray && (nx != 0 || ny == 0))
	    PROTECT(dim = getAttrib(y, R_DimSymbol));
	else
	    nprotect -= 1;
	PROTECT(xnames = getAttrib(x, R_DimNamesSymbol));
	PROTECT(ynames = getAttrib(y, R_DimNamesSymbol));
    } else {
	nprotect -= 1;
	PROTECT(xnames = getAttrib(x, R_NamesSymbol));
	PROTECT(ynames = getAttrib(y, R_NamesSymbol));
    }
    SEXP tsp = R_NilValue, class = R_NilValue;
    bool xts = xattr && isTs(x), yts = yattr && isTs(y);
    if (xts || yts) {
	if (xts && yts) {
	    PROTECT(tsp = getAttrib(x, R_TspSymbol));
	    PROTECT(class = getAttrib(x, R_ClassSymbol));
	}
	else if (xts) {
	    if (nx < ny)
		ErrorMessage(call, ERROR_TSVEC_MISMATCH);
	    PROTECT(tsp = getAttrib(x, R_TspSymbol));
	    PROTECT(class = getAttrib(x, R_ClassSymbol));
	}
	else {
	    if (ny < nx)
		ErrorMessage(call, ERROR_TSVEC_MISMATCH);
	    PROTECT(tsp = getAttrib(y, R_TspSymbol));
	    PROTECT(class = getAttrib(y, R_ClassSymbol));
	}
    }
    else
	nprotect -= 2;
    if (nx == 0 || ny == 0)
	ans = allocVector(REALSXP, 0);
    else {
	if (((nx > ny) ? nx % ny : ny % nx) != 0)
	    warningcall(call, _("longer object length is not a multiple of shorter object length"));
	R_xlen_t na = (nx > ny) ? nx : ny, ja;
	REPROTECT(x = coerceVector(x, REALSXP), xpi);
	REPROTECT(y = coerceVector(y, REALSXP), ypi);
	ans = R_allocOrReuseVector(x, y, REALSXP, na);
	double tx, ty;
	const double *px = REAL_RO(x), *py = REAL_RO(y);
	double *pa = REAL(ans);
	int naflag = 0;

#define LOGSPACE_ITERATE(f) \
	do { \
	    if (ny == 1) { \
		ty = py[0]; \
		R_ITERATE(na, ja, \
		    tx = px[ja]; \
		    f(pa[ja], tx, ty); \
		); \
	    } \
	    else if (nx == 1) { \
		tx = px[0]; \
		R_ITERATE(na, ja, \
		    ty = py[ja]; \
		    f(pa[ja], tx, ty); \
		); \
	    } \
	    else if (nx == ny) \
		R_ITERATE(na, ja, \
		    tx = px[ja]; \
		    ty = py[ja]; \
		    f(pa[ja], tx, ty); \
		); \
	    else { \
		R_xlen_t jx, jy; \
		MOD_ITERATE2(na, nx, ny, ja, jx, jy, \
		    tx = px[jx]; \
		    ty = py[jy]; \
		    f(pa[ja], tx, ty); \
		); \
	    } \
	} while (0)

#define LOGSPACE_ADD(a, x, y) \
	do { \
	    if (ISNAN(x) || ISNAN(y)) \
		a = (ISNA(x) || ISNA(y)) ? NA_REAL : R_NaN; \
	    else if (x == y && (x == R_NegInf || x == R_PosInf)) \
		a = x; \
	    else { \
		a = logspace_add(x, y); \
		if (!naflag) \
		    naflag = ISNAN(a); \
	    } \
	} while (0) \

#define LOGSPACE_SUB(a, x, y) \
	do { \
	    if (ISNAN(x) || ISNAN(y)) \
		a = (ISNA(x) || ISNA(y)) ? NA_REAL : R_NaN; \
	    else if (x <= y) { \
		if (x == y) \
		    a = (x == R_PosInf) ? R_NaN : R_NegInf; \
		else { \
		    a = R_NaN; \
		    naflag = 1; \
		} \
	    } \
	    else { \
		a = logspace_sub(x, y); \
		if (!naflag) \
		    naflag = ISNAN(a); \
	    } \
	} while (0) \

	switch (PRIMVAL(op)) {
	case 0: /* logaddexp */
	    LOGSPACE_ITERATE(LOGSPACE_ADD);
	    break;
	case 1: /* logsubexp */
	    LOGSPACE_ITERATE(LOGSPACE_SUB);
	    break;
	default:
	    error(_("unimplemented offset=%d in '%s'"), PRIMVAL(op), __func__);
	    break;
	}

#undef LOGSPACE_ITERATE
#undef LOGSPACE_ADD
#undef LOGSPACE_SUB

	if (naflag)
	    warningcall(call, _("NaNs produced"));
    }
    PROTECT(ans);
    if (dim != R_NilValue) {
	setAttrib(ans, R_DimSymbol, dim);
	if (xnames != R_NilValue)
	    setAttrib(ans, R_DimNamesSymbol, xnames);
	else if (ynames != R_NilValue)
	    setAttrib(ans, R_DimNamesSymbol, ynames);
    }
    else if (xnames != R_NilValue && XLENGTH(ans) == XLENGTH(xnames))
	setAttrib(ans, R_NamesSymbol, xnames);
    else if (ynames != R_NilValue && XLENGTH(ans) == XLENGTH(ynames))
	setAttrib(ans, R_NamesSymbol, ynames);
    if (xts || yts) {
	setAttrib(ans, R_TspSymbol, tsp);
	setAttrib(ans, R_ClassSymbol, class);
    }
    UNPROTECT(nprotect);
    return ans;
}

attribute_hidden
SEXP do_logsumexp(SEXP call, SEXP op, SEXP args, SEXP env)
{
    SEXP ans = R_NilValue;
    PROTECT(args = fixup_NaRm(args));
    SEXP call2 = PROTECT(shallow_duplicate(call));
    R_args_enable_refcnt(args);
    SETCDR(call2, args);
    if (DispatchGroup("Summary", call2, op, args, env, &ans)) {
	SETCDR(call2, R_NilValue);
	R_try_clear_args_refcnt(args);
	UNPROTECT(2);
	return(ans);
    }
    SETCDR(call2, R_NilValue);
    R_try_clear_args_refcnt(args);
    UNPROTECT(1); /* call2 */
    bool narm = asBool2(matchArgExact(R_NaRmSymbol, &args), call);
    double value, mx = R_NegInf;
    for (SEXP a = args; a != R_NilValue; a = CDR(a)) {
	SEXP x = CAR(a), s = R_NilValue;
	R_xlen_t nx = 0, ns = 0, jx, js;
	bool anySignZero = false;
	switch (TYPEOF(x)) {
	case NILSXP:
	    continue;
	case LGLSXP:
	case INTSXP:
	case REALSXP:
	    nx = XLENGTH(x);
	    break;
	case CPLXSXP:
	    errorcall(call, _("unimplemented complex summation"));
	    break;
	case VECSXP:
	    if (XLENGTH(x) != 2)
		errorcall(call, _("list argument has length not equal to %d"), 2);
	    if (!isNumeric(s = VECTOR_ELT(x, 1)) ||
	        !isNumeric(x = VECTOR_ELT(x, 0)))
		errorcall(call, _("list argument has non-numeric components"));
	    nx = XLENGTH(x);
	    ns = XLENGTH(s);
	    if (ns > nx)
		ns = nx;
	    else if (ns == 0 && nx > 0)
		errorcall(call, _("list argument has second component of length 0; cannot recycle"));
	    js = 0;
	    if (TYPEOF(s) != REALSXP) {
		const int *ps = INTEGER_RO(s);
		while (js < ns && ps[js] != NA_INTEGER)
		    if (ps[js++] == 0)
			anySignZero = true;
	    } else {
		const double *ps = REAL_RO(s);
		while (js < ns && !ISNAN(ps[js]))
		    if (ps[js++] == 0.0)
			anySignZero = true;
	    }
	    if (js < ns)
		errorcall(call, _("list argument has second component with NA/NaN"));
	    break;
	default:
	    errorcall(call, _("argument has invalid type \"%s\""),
	              type2char((SEXPTYPE) TYPEOF(x)));
	    break;
	}
#define TEST0(s, js) ((TYPEOF(s) == REALSXP) ? REAL_RO(s)[js] == 0.0 : INTEGER_RO(s)[js] == 0)
	switch (TYPEOF(x)) {
	case LGLSXP:
	case INTSXP:
	{
	    double tx;
	    const int *px = INTEGER_RO(x);
	    R_ITERATE(nx, jx, {
		if (px[jx] != NA_INTEGER) {
		    tx = (double) px[jx];
		    if (mx < tx && !(anySignZero && TEST0(s, jx % ns)))
			mx = tx;
		}
		else if (!narm) {
		    value = NA_REAL;
		    goto done;
		}
	    });
	    break;
	}
	case REALSXP:
	{
	    double tx;
	    const double *px = REAL_RO(x);
	    R_ITERATE(nx, jx, {
		tx = px[jx];
		if (!ISNAN(tx)) {
		    if (mx < tx && !(anySignZero && TEST0(s, jx % ns) && tx != R_PosInf))
			mx = tx;
		}
		else if (!narm) {
		    value = tx;
		    goto done;
		}
	    });
	    break;
	}
	}
#undef TEST0
    }
    /* NA/NaN values are ignored from here, but care is still needed */
    /* for infinite offsets, as x-x=NaN if x=-Inf or x=Inf           */
    if (mx == R_NegInf) {
	/* terms are all {-1,0,1}*exp(-Inf) => sum is 0 */
	value = R_NegInf;
    }
    else if (mx == R_PosInf) {
	/* one term is {-1,0,1}*exp(Inf) => sum is {-Inf,NaN,Inf} */
	value = R_PosInf;
	for (SEXP a = args; a != R_NilValue; a = CDR(a)) {
	    SEXP x = CAR(a), s = R_NilValue;
	    if (TYPEOF(x) != VECSXP)
		continue;
	    s = VECTOR_ELT(x, 1);
	    x = VECTOR_ELT(x, 0);
	    if (TYPEOF(x) != REALSXP || XLENGTH(x) == 0)
		continue;
	    s = coerceVector(s, REALSXP);
	    R_xlen_t nx = XLENGTH(x), ns = XLENGTH(s), jx, js;
	    const double *px = REAL_RO(x), *ps = REAL_RO(s);
	    MOD_ITERATE1(nx, ns, jx, js, {
		if (px[jx] == R_PosInf && ps[js] <= 0.0) {
		    value = R_NaN;
		    goto done;
		}
	    });
	}
    }
    else {
	/* terms are all finite */
	LDOUBLE sum = 0.0, offset = mx;
	for (SEXP a = args; a != R_NilValue; a = CDR(a)) {
	    SEXP x = CAR(a), s = R_NilValue;
	    if (x == R_NilValue)
		continue;
	    if (TYPEOF(x) == VECSXP) {
		s = VECTOR_ELT(x, 1);
		x = VECTOR_ELT(x, 0);
	    }
	    if (XLENGTH(x) == 0)
		continue;
	    double ts = 0.0;
	    R_xlen_t ns = 0, js;
	    const double *ps = NULL;
	    if (s != R_NilValue) {
		ns = XLENGTH(s);
		if (ns == 1) {
		    ts = (TYPEOF(s) == REALSXP) ? REAL_RO(s)[0] : (double) INTEGER_RO(s)[0];
		    if (ts == 0.0)
			continue; /* finite terms vanish */
		} else {
		    s = coerceVector(s, REALSXP);
		    ps = REAL_RO(s);
		}
	    }
	    PROTECT(s);
	    x = coerceVector(x, REALSXP);
	    double tx;
	    R_xlen_t nx = XLENGTH(x), jx;
	    const double *px = REAL_RO(x);
	    LDOUBLE term = 0.0;
	    if (ns == 0 || (ns == 1 && ts >= 0.0))
		R_ITERATE(nx, jx, {
		    tx = px[jx];
		    if (!(narm && ISNAN(tx)))
			term += EXP(tx - offset);
		});
	    else if (ns == 1)
		R_ITERATE(nx, jx, {
		    tx = px[jx];
		    if (!(narm && ISNAN(tx)))
			term -= EXP(tx - offset);
		});
	    else if (ns >= nx)
		R_ITERATE(nx, jx, {
		    tx = px[jx];
		    if (!(narm && ISNAN(tx))) {
			ts = ps[jx];
			if (ts > 0.0)
			    term += EXP(tx - offset);
			else if (ts < 0.0)
			    term -= EXP(tx - offset);
		    }
		});
	    else
		MOD_ITERATE1(nx, ns, jx, js, {
		    tx = px[jx];
		    if (!(narm && ISNAN(tx))) {
			ts = ps[js];
			if (ts > 0.0)
			    term += EXP(tx - offset);
			else if (ts < 0.0)
			    term -= EXP(tx - offset);
		    }
		});
	    sum += term;
	    UNPROTECT(1); /* s */
	}
	value = (sum > 0.0) ? (double) (offset + LOG(sum)) :
	    (sum == 0.0) ? R_NegInf : R_NaN;
	if (ISNAN(value))
	    warningcall(call, _("NaN produced"));
    }
done:
    ans = ScalarReal(value);
    UNPROTECT(1); /* args */
    return ans;
}
