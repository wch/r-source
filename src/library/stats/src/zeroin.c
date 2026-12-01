/*
 *  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 1999-2026  The R Core Team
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

/* from NETLIB c/brent.shar with max.iter, add'l info and convergence
   details hacked in by Peter Dalgaard */

/*************************************************************************
 *			    C math library
 * function ZEROIN - obtain a function zero within the given range
 *
 * Input
 *	double zeroin(a,b, f, info, Tol,eps, Maxit)
 *	double a;			Root will be seeked for within
 *	double b;			the range [a,b]
 *	double (*f)(double x, void *info);   function whose zero will be seeked for
 *	void *info;			Add'l info passed to f
 *	double *Tol;			Acceptable tolerance for the root value.
 *					May be specified as 0, requiring to find
 *                                      the root as accurately as possible.
 *                                      If (Tol < 0) just do  *Maxit iterations,
 *                                                   NOT checking for convergence
 *      double *eps;                    _relative_ tolerance (if <= 0, do not check conv.)
 *                                      was hard-wired to DBL_EPSILON till Nov.2026
 *
 *	int *Maxit;			Max. iterations
 *
 *
 * Output
 *	Zeroin returns an estimate for the root with accuracy
 *	4*eps*abs(x) + tol
 *	*Tol   returns estimated precision
*	*eps   returns f(root)
 *	*Maxit returns actual # of iterations, or -1 if maxit was
 *             reached without convergence.
 *
 * Algorithm
 *	G.Forsythe, M.Malcolm, C.Moler, Computer methods for mathematical
 *	computations. M., Mir, 1980, p.180 of the Russian edition
 *
 *	The function makes use of the bisection procedure combined with
 *	the linear or quadratic inverse interpolation.
 *	At every step program operates on three abscissae - a, b, and c.
 *	b - the last and the best approximation to the root
 *	a - the last but one approximation
 *	c - the last but one or even earlier approximation than a that
 *		1) |f(b)| <= |f(c)|
 *		2) f(b) and f(c) have opposite signs, i.e. b and c confine
 *		   the root
 *	At every step Zeroin selects one of the two new approximations, the
 *	former being obtained by the bisection procedure and the latter
 *	resulting in the interpolation (if a,b, and c are all different
 *	the quadratic interpolation is utilized, otherwise the linear one).
 *	If the latter (i.e. obtained by the interpolation) point is
 *	reasonable (i.e. lies within the current interval [b,c] not being
 *	too close to the boundaries) it is accepted. The bisection result
 *	is used in the other case. Therefore, the range of uncertainty is
 *	ensured to be reduced at least by the factor 1.6
 *
 ************************************************************************
 *
 * NOTE: R's uniroot() --> do_zeroin2() -->  R_zeroin2()
 *		   see ../main/optimize.c    ~~{here}~~~
 */

#include <float.h>
#include <math.h>

#include <R_ext/Applic.h>

/* R_zeroin2() is faster for "expensive" f(), in those typical cases where
 *             f(a) and f(b) are available anyway,
 * apropos "expensive" ==>> now also return fb = f(b) = f(<root>)  in *eps
 */
double R_zeroin2(			/* Returns an estimate of the root, 'root' */
    double a,				/* Left border  | of the range */
    double b,				/* Right border | the root is seeked */
    double fa, double fb,		/* f(a), f(b) */
    double (*f)(double x, void *info),	/* Function under investigation	*/
    void *info,				/* Add'l info passed on to f	*/
    double *Tol,			/* Acceptable (absolute) tolerance	|| out: prec */
    double *eps,			/* Relative tolerance (was DBL_EPSILON)	|| out: f(root) */
    int *Maxit)				/* Max # of iterations			|| out: # of iterations used */
{
    /* First test if we have found a root at an endpoint */
    if(fa == 0.0) {
	*Tol = 0.; *eps = 0.;
	*Maxit = 0;
	return a;
    }
    if(fb == 0.0) {
	*Tol = 0.; *eps = 0.;
	*Maxit = 0;
	return b;
    }

    double c = a,
	fc = fa;			/* Abscissae, descr. see above,  f(c) */
    int maxit = *Maxit + 1;
    double  tol_half = ldexp(*Tol, -1),
	EPSILON = *eps;
    bool conv_chk = tol_half >= 0.  &&  EPSILON > 0.;

    while(maxit--)		/* Main iteration loop	*/
    {
	double prev_step = b-a;		/* Distance from the last but one
					   to the last approximation	*/
	if( fabs(fc) < fabs(fb) )
	{				/* Swap data for b to be the	*/
	    a = b;  b = c;  c = a;	/* best approximation		*/
	    fa=fb;  fb=fc;  fc=fa;
	}
	double tol_act = -1.;           /* Actual tolerance -- only if(conv_chk) */
	double new_step = (c-b)/2;	/* Step at this iteration	*/
	if(conv_chk) tol_act = 2*EPSILON*fabs(b) + tol_half; /* Actual tolerance */
	if(fb == 0. || (conv_chk && fabs(new_step) <= tol_act))
	{
	    *Maxit -= maxit;
	    *Tol = fabs(c-b);
	    *eps = fb;
	    return b;			/* Acceptable approx. is found	*/
	}

	/* Decide if the interpolation can be tried	*/
	if((!conv_chk || (fabs(prev_step) >= tol_act)) /* If prev_step was large enough*/
	   && fabs(fa) > fabs(fb) ) {	/* and was in true direction,
					 * Interpolation may be tried	*/

	    double p;			/* Interpolation step is calcu- */
	    double q;			/* lated in the form p/q; divi-
					 * sion operations is delayed
					 * until the last moment	*/

	    register double cb = c-b, t1,t2;
	    if( a==c ) {		/* If we have only two distinct	*/
					/* points linear interpolation	*/
		t1 = fb/fa;		/* can only be applied		*/
		p = cb*t1;
		q = 1.0 - t1;
	    }
	    else {			/* Quadric inverse interpolation*/

		q = fa/fc;  t1 = fb/fc;	 t2 = fb/fa;
		p = t2 * ( cb*q*(q-t1) - (b-a)*(t1-1.0) );
		q = (q-1.0) * (t1-1.0) * (t2-1.0);
	    }
	    if( p > 0. )		/* p was calculated with the */
		q = -q;			/* opposite sign; make p positive */
	    else			/* and assign possible minus to	*/
		p = -p;			/* q				*/

	    if( p < (0.75*cb*q-fabs(tol_act*q)/2) /* If b+p/q falls in [b,c]*/
		&& p < fabs(prev_step*q/2) )	/* and isn't too large	*/
		new_step = p/q;			/* it is accepted
						 * If p/q is too large then the
						 * bisection procedure can
						 * reduce [b,c] range to more
						 * extent */
	}

	if(fabs(new_step) < tol_act) {/* Adjust the step to be not less than tolerance */
	    if( new_step > 0. )
		new_step = tol_act;
	    else
		new_step = -tol_act;
	}
	a = b;	fa = fb;			/* Save the previous approx. */
	b += new_step;	fb = (*f)(b, info);	/* Do step to a new approxim. */
	if( (fb > 0 && fc > 0) || (fb < 0 && fc < 0) ) {
	    /* Adjust c for it to have a sign opposite to that of b */
	    c = a;  fc = fa;
	}

    } // while(.)

    *Tol = fabs(c-b);
    if(conv_chk) /* failed ! */
	*Maxit = -1;
    *eps = fb;
    return b;
}
