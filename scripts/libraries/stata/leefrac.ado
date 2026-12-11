*! leefrac 1.0  2026-12-09  (field study, audit 2026-12-08 B8)
*! Lee (2009) bounds with EXACT fractional trimming, stratified bootstrap SEs and the
*! Imbens-Manski (2004) confidence interval for the treatment effect.
*!
*! Why not -leebounds-: it trims tied values at the trimming quantile as whole units, so the
*! bounds depend on storage precision (float vs double) when outcomes tie, as restaurant means of
*! a binary indicator do. Here the trimmed arm's sorted outcomes get weight 1 up to the kept
*! mass (1 - p) * n and a fractional weight for the observation at the cutoff, so tied values
*! cannot change the result.
*!
*! Syntax:  leefrac depvar [if] [in], treat(var) select(var) [reps(#) seed(#) level(#)]
*!   depvar  outcome, required non-missing where select == 1
*!   treat   0/1 arm;  select  0/1, 1 = outcome observed. All units enter the selection shares.
*! Returns r(lower) r(upper) r(se_lower) r(se_upper) r(ci_lower) r(ci_upper) r(trim)
*!         r(trimmed_arm) r(N) r(N_sel) r(reps)
program define leefrac, rclass
    version 16
    syntax varname(numeric) [if] [in], TReat(varname numeric) SELect(varname numeric) ///
        [Reps(integer 999) SEed(integer 20261209) Level(real 95)]
    marksample touse, novarlist
    markout `touse' `treat' `select'
    capture assert inlist(`treat', 0, 1) & inlist(`select', 0, 1) if `touse'
    if _rc {
        di as error "treat() and select() must be 0/1"
        exit 450
    }
    capture assert !missing(`varlist') if `touse' & `select' == 1
    if _rc {
        di as error "`varlist' is missing for selected observations"
        exit 416
    }
    mata: _leefrac_main("`varlist'", "`treat'", "`select'", "`touse'", `reps', `seed', `level')
    foreach s in lower upper se_lower se_upper ci_lower ci_upper trim trimmed_arm N N_sel reps {
        return scalar `s' = __lf_`s'
        capture scalar drop __lf_`s'
    }
    di as text "leefrac: trim " %6.4f return(trim) " (arm " return(trimmed_arm) "), bounds [" ///
        %9.3f return(lower) ", " %9.3f return(upper) "], IM " `level' "% CI [" ///
        %9.3f return(ci_lower) ", " %9.3f return(ci_upper) "], reps " return(reps)
end

mata:
real scalar _lf_tmean(real colvector y, real scalar p, real scalar drop_top)
{
    real colvector ys, w
    real scalar n, k, f
    n  = rows(y)
    ys = sort(y, 1)
    if (!drop_top) ys = ys[n..1]
    k = (1 - p) * n                     // kept mass
    f = floor(k + 1e-9)
    w = J(n, 1, 0)
    if (f > 0) w[1..f] = J(f, 1, 1)
    if (f < n) w[f + 1] = k - f
    return(sum(w :* ys) / k)
}

real rowvector _lf_point(real colvector y, real colvector t, real colvector s)
{
    real scalar q1, q0, p, m, lo, hi
    real colvector y1, y0
    q1 = mean(s[selectindex(t :== 1)])
    q0 = mean(s[selectindex(t :== 0)])
    y1 = select(y, (t :== 1) :& (s :== 1))
    y0 = select(y, (t :== 0) :& (s :== 1))
    if (q1 >= q0) {
        p  = (q1 - q0) / q1
        m  = mean(y0)
        lo = _lf_tmean(y1, p, 1) - m
        hi = _lf_tmean(y1, p, 0) - m
        return((lo, hi, p, 1))
    }
    p  = (q0 - q1) / q0
    m  = mean(y1)
    lo = m - _lf_tmean(y0, p, 0)
    hi = m - _lf_tmean(y0, p, 1)
    return((lo, hi, p, 0))
}

real scalar _lf_imc(real scalar delta, real scalar smax, real scalar level)
{
    // Imbens-Manski: c solves Phi(c + delta/smax) - Phi(-c) = level/100
    real scalar a, b, c, i
    if (smax <= 0) return(invnormal(1 - (1 - level / 100) / 2))
    a = invnormal(level / 100)
    b = invnormal(1 - (1 - level / 100) / 2)
    for (i = 1; i <= 200; i++) {
        c = (a + b) / 2
        if (normal(c + delta / smax) - normal(-c) < level / 100) a = c
        else b = c
    }
    return((a + b) / 2)
}

void _leefrac_main(string scalar yv, string scalar tv, string scalar sv, string scalar touse,
                   real scalar reps, real scalar seed, real scalar level)
{
    real colvector y, t, s, i1, i0, idx
    real matrix B
    real rowvector pt, bt
    real scalar r, n1, n0, sel, seu, c
    st_view(y = ., ., yv, touse)
    st_view(t = ., ., tv, touse)
    st_view(s = ., ., sv, touse)
    y = editmissing(y, 0)               // unselected outcomes are never used
    pt = _lf_point(y, t, s)
    i1 = selectindex(t :== 1)
    i0 = selectindex(t :== 0)
    n1 = rows(i1)
    n0 = rows(i0)
    rseed(seed)
    B = J(reps, 2, .)
    for (r = 1; r <= reps; r++) {
        idx = i1[runiformint(n1, 1, 1, n1)] \ i0[runiformint(n0, 1, 1, n0)]
        if (sum(s[idx] :* (t[idx] :== 1)) == 0 | sum(s[idx] :* (t[idx] :== 0)) == 0) continue
        bt = _lf_point(y[idx], t[idx], s[idx])
        B[r, .] = bt[1..2]
    }
    B   = select(B, rowmissing(B) :== 0)
    sel = sqrt(variance(B[., 1]))
    seu = sqrt(variance(B[., 2]))
    c   = _lf_imc(pt[2] - pt[1], max((sel, seu)), level)
    st_numscalar("__lf_lower", pt[1])
    st_numscalar("__lf_upper", pt[2])
    st_numscalar("__lf_se_lower", sel)
    st_numscalar("__lf_se_upper", seu)
    st_numscalar("__lf_ci_lower", pt[1] - c * sel)
    st_numscalar("__lf_ci_upper", pt[2] + c * seu)
    st_numscalar("__lf_trim", pt[3])
    st_numscalar("__lf_trimmed_arm", pt[4])
    st_numscalar("__lf_N", rows(y))
    st_numscalar("__lf_N_sel", sum(s))
    st_numscalar("__lf_reps", rows(B))
}
end
