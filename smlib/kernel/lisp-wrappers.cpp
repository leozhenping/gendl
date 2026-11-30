/*
 * Copyright © 2026 Genworks International
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.  Distributed WITHOUT
 * ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
 *
 * lisp-wrappers.cpp -- NLib routines that take or return structures by
 * value, behind functions that take pointers, for Gendl's smlib system to
 * bind (smlib/source/calls.lisp): a foreign-function interface passes
 * pointers.  NLib is the NURBS library inside SMLib 10, from NVIDIA's
 * open-source usd-brep; see ../NOTICE.  Its headers are C++, so this file
 * is C++ with C linkage.  The routines are named here by the short names
 * NLib's NL_Defines2.h maps to its long ones.
 */

#include <nurbs.h>

extern "C" {

#include "lisp-wrappers.h"

NL_BOOLEAN LISP_U_arecpe(NL_CPOINT * a, NL_CPOINT * b)
{
 return (U_arecpe (*a, *b));
}



NL_VOID LISP_A_comcpt(NL_REAL a, NL_CPOINT * b, NL_REAL c, NL_CPOINT * d, NL_CPOINT * e)
{
 A_comcpt (a, *b, c, *d, e);
}

NL_VOID LISP_A_vcocpt(NL_VECTOR * a, NL_CPOINT * b, NL_VECTOR * c, NL_CPOINT * d, NL_CPOINT * e)
{
 A_vcocpt (*a, *b, *c, *d, e);
}

NL_VOID LISP_A_compoi(NL_REAL a, NL_POINT * b, NL_REAL c, NL_POINT * d, NL_POINT * e)
{
 A_compoi (a, *b, c, *d, e);
}

NL_VOID LISP_A_vcopoi(NL_VECTOR * a, NL_POINT * b, NL_VECTOR * c, NL_POINT * d, NL_POINT * e)
{
 A_vcopoi (*a, *b, *c, *d, e);
}

NL_VOID LISP_A_cirpoi(NL_POINT * a, NL_REAL b, NL_POINT * c, NL_REAL d, NL_POINT * e, NL_POINT * f)
{
 A_cirpoi (*a, b, *c, d, *e, f);
}

NL_VOID LISP_A_circpt(NL_CPOINT * a, NL_REAL b, NL_CPOINT * c, NL_REAL d, NL_CPOINT * e, NL_CPOINT * f)
{
 A_circpt (*a, b, *c, d, *e, f);
}

NL_VOID LISP_A_bilpoi(NL_REAL a, NL_POINT * b, NL_REAL c, NL_POINT * d, NL_REAL e, NL_POINT * f, NL_REAL g, NL_POINT * h, NL_POINT * i)
{
 A_bilpoi (a, *b, c, *d, e, *f, g, *h, i);
}

NL_VOID LISP_A_bilcpt(NL_REAL a, NL_CPOINT * b, NL_REAL c, NL_CPOINT * d, NL_REAL e, NL_CPOINT * f, NL_REAL g, NL_CPOINT * h, NL_CPOINT * i)
{
 A_bilcpt (a, *b, c, *d, e, *f, g, *h, i);
}

NL_VOID LISP_A_initcp(NL_CPOINT * a, NL_CPOINT * b)
{
 A_initcp (*a, b);
}

NL_VOID LISP_A_initpo(NL_POINT * a, NL_POINT * b)
{
 A_initpo (*a, b);
}

NL_VOID LISP_A_euclid(NL_CPOINT * a, NL_POINT * b)
{
 A_euclid (*a, b);
}

NL_VOID LISP_A_mapcpt(NL_CPOINT * a, NL_POINT * b, NL_REAL * c)
{
 A_mapcpt (*a, b, c);
}

NL_VOID LISP_A_weight(NL_POINT * a, NL_REAL b, NL_CPOINT * c)
{
 A_weight (*a, b, c);
}

NL_VOID LISP_A_updcpt(NL_REAL a, NL_CPOINT * b, NL_CPOINT * c)
{
 A_updcpt (a, *b, c);
}

NL_VOID LISP_A_scacpt(NL_REAL a, NL_CPOINT * b, NL_CPOINT * c)
{
 A_scacpt (a, *b, c);
}

NL_VOID LISP_A_scacpo(NL_REAL a, NL_CPOINT * b, NL_CPOINT * c)
{
 A_scacpo (a, *b, c);
}

NL_VOID LISP_A_updpoi(NL_REAL a, NL_POINT * b, NL_POINT * c)
{
 A_updpoi (a, *b, c);
}

NL_VOID LISP_A_scapoi(NL_REAL a, NL_POINT * b, NL_POINT * c)
{
 A_scapoi (a, *b, c);
}

NL_VOID LISP_A_tracpt(NL_CPOINT * a, NL_RMATRIX * b, NL_CPOINT * c)
{
 A_tracpt (*a, b, c);
}

NL_VOID LISP_A_trapoi(NL_POINT * a, NL_RMATRIX * b, NL_POINT * c)
{
 A_trapoi (*a, b, c);
}

NL_VOID LISP_A_trlcpt(NL_CPOINT * a, NL_VECTOR * b, NL_CPOINT * c)
{
 A_trlcpt (*a, *b, c);
}

NL_VOID LISP_A_sclcpt(NL_CPOINT * a, NL_POINT * b, NL_VECTOR * c, NL_CPOINT * d)
{
 A_sclcpt (*a, *b, *c, d);
}

NL_VOID LISP_A_poicpt(NL_POINT * a, NL_CPOINT * b)
{
 A_poicpt (*a, b);
}

NL_VOID LISP_A_extwei(NL_CPOINT * a, NL_REAL * b)
{
 A_extwei (*a, b);
}

NL_VOID LISP_A_extpoc(NL_POINT * a, NL_REAL * b, NL_REAL * c, NL_REAL * d)
{
 A_extpoc (*a, b, c, d);
}

NL_VOID LISP_A_extcpc(NL_CPOINT * a, NL_REAL * b, NL_REAL * c, NL_REAL * d, NL_REAL * e)
{
 A_extcpc (*a, b, c, d, e);
}

NL_VOID LISP_A_sumpoi(NL_POINT * a, NL_POINT * b, NL_POINT * c)
{
 A_sumpoi (*a, *b, c);
}

NL_VOID LISP_A_sumcpt(NL_CPOINT * a, NL_CPOINT * b, NL_CPOINT * c)
{
 A_sumcpt (*a, *b, c);
}

NL_VOID LISP_A_sumpcp(NL_CPOINT * a, NL_POINT * b, NL_CPOINT * c)
{
 A_sumpcp (*a, *b, c);
}

NL_VOID LISP_A_difpoi(NL_POINT * a, NL_POINT * b, NL_POINT * c)
{
 A_difpoi (*a, *b, c);
}

NL_VOID LISP_A_difcpt(NL_CPOINT * a, NL_CPOINT * b, NL_CPOINT * c)
{
 A_difcpt (*a, *b, c);
}

NL_VOID LISP_A_difpcp(NL_CPOINT * a, NL_POINT * b, NL_CPOINT * c)
{
 A_difpcp (*a, *b, c);
}

NL_VOID LISP_A_dotpoi(NL_POINT * a, NL_POINT * b, NL_REAL * c)
{
 A_dotpoi (*a, *b, c);
}

NL_VOID LISP_A_dotcpt(NL_CPOINT * a, NL_CPOINT * b, NL_REAL * c)
{
 A_dotcpt (*a, *b, c);
}

NL_VOID LISP_A_dotcpo(NL_CPOINT * a, NL_CPOINT * b, NL_REAL * c, NL_REAL* d)
{
 A_dotcpo (*a, *b, c, d);
}

NL_VOID LISP_A_crocpo(NL_CPOINT * a, NL_CPOINT * b, NL_CPOINT * c)
{
 A_crocpo (*a, *b, c);
}

NL_VOID LISP_A_magpoi(NL_POINT * a, NL_REAL * b)
{
 A_magpoi (*a, b);
}

NL_VOID LISP_A_magcpt(NL_CPOINT * a, NL_REAL * b)
{
 A_magcpt (*a, b);
}

NL_VOID LISP_A_ratder(NL_CPOINT * a, NL_VECTOR * b, NL_REAL c, NL_CVECTOR * d)
{
 A_ratder (*a, *b, c, d);
}

NL_VOID LISP_A_exteco(NL_CPOINT * a, NL_REAL * b, NL_REAL * c, NL_REAL * d)
{
 A_exteco (*a, b, c, d);
}

NL_VOID LISP_A_euccpt(NL_CPOINT * a, NL_CPOINT * b)
{
 A_euccpt (*a, b);
}

NL_VOID LISP_A_extzco(NL_CPOINT * a, NL_REAL * b)
{
 A_extzco (*a, b);
}

NL_VOID LISP_A_rewecp(NL_CPOINT * a, NL_REAL b, NL_CPOINT * c)
{
 A_rewecp (*a, b, c);
}

NL_VOID LISP_A_cptpoi(NL_CPOINT * a, NL_POINT * b)
{
 A_cptpoi (*a, b);
}

NL_VOID LISP_G_vecdot(NL_VECTOR * a, NL_VECTOR * b, NL_REAL * c)
{
 G_vecdot (*a, *b, c);
}

NL_VOID LISP_G_veccro(NL_VECTOR * a, NL_VECTOR * b, NL_VECTOR * c)
{
 G_veccro (*a, *b, c);
}

NL_VOID LISP_G_vecsca(NL_VECTOR * a, NL_REAL b, NL_VECTOR * c)
{
 G_vecsca (*a, b, c);
}

NL_VOID LISP_G_vecrev(NL_VECTOR * a, NL_VECTOR * b)
{
 G_vecrev (*a, b);
}

NL_VOID LISP_G_vecsum(NL_VECTOR * a, NL_VECTOR * b, NL_VECTOR * c)
{
 G_vecsum (*a, *b, c);
}

NL_VOID LISP_G_veccmb(NL_REAL a, NL_VECTOR * b, NL_REAL c, NL_VECTOR * d, NL_VECTOR * e)
{
 G_veccmb (a, *b, c, *d, e);
}

NL_VOID LISP_G_vecdif(NL_VECTOR * a, NL_VECTOR * b, NL_VECTOR * c)
{
 G_vecdif (*a, *b, c);
}

NL_VOID LISP_G_vecdcp(NL_CPOINT * a, NL_CPOINT * b, NL_VECTOR * c)
{
 G_vecdcp (*a, *b, c);
}

NL_VOID LISP_G_vecdir(NL_POINT * a, NL_POINT * b, NL_VECTOR * c)
{
 G_vecdir (*a, *b, c);
}

NL_VOID LISP_G_veccop(NL_VECTOR * a, NL_VECTOR * b)
{
 G_veccop (*a, b);
}

NL_VOID LISP_G_vecmix(NL_VECTOR * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL * d)
{
 G_vecmix (*a, *b, *c, d);
}

NL_VOID LISP_G_vecmag(NL_VECTOR * a, NL_REAL * b)
{
 G_vecmag (*a, b);
}

NL_FLAG LISP_G_vecnor(NL_VECTOR * a, NL_VECTOR * b, NL_REAL * c)
{
 return (G_vecnor (*a, b, c));
}

NL_VOID LISP_G_vecper(NL_VECTOR * a, NL_VECTOR * b)
{
 G_vecper (*a, b);
}

NL_VOID LISP_G_vecpfv(NL_POINT * a, NL_REAL b, NL_VECTOR * c, NL_POINT * d)
{
 G_vecpfv (*a, b, *c, d);
}

NL_FLAG LISP_G_intlnl(NL_LINESEG * a, NL_LINESEG * b, NL_POINT * c, NL_REAL * d, NL_REAL * e, NL_FLAG * f)
{
 return (G_intlnl (*a, *b, c, d, e, f));
}

NL_FLAG LISP_G_intlsg(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_POINT * d, NL_POINT * e, NL_FLAG * f)
{
 return (G_intlsg (*a, *b, *c, *d, e, f));
}

NL_FLAG LISP_G_intcpl(NL_EPOLYGON * a, NL_POINT * b, NL_POINT * c, NL_INDEX d, NL_POINT * e, NL_INDEX * f, NL_FLAG * g)
{
 return (G_intcpl (a, *b, *c, d, e, f, g));
}

NL_FLAG LISP_G_intlnp(NL_LINESEG * a, NL_PLANE * b, NL_POINT * c, NL_REAL * d, NL_FLAG * e)
{
 return (G_intlnp (*a, *b, c, d, e));
}

NL_FLAG LISP_G_prjpln(NL_LINESEG * a, NL_POINT * b, NL_POINT * c, NL_REAL * d, NL_FLAG * e)
{
 return (G_prjpln (*a, *b, c, d, e));
}

NL_FLAG LISP_G_prjppl(NL_PLANE * a, NL_POINT * b, NL_POINT * c)
{
 return (G_prjppl (*a, *b, c));
}

NL_VOID LISP_G_dispop(NL_POINT * a, NL_POINT * b, NL_REAL * c)
{
 G_dispop (*a, *b, c);
}

NL_FLAG LISP_G_dispab(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_REAL * d)
{
 return (G_dispab (*a, *b, *c, d));
}

NL_FLAG LISP_G_disqab(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_REAL * d)
{
 return (G_disqab (*a, *b, *c, d));
}

NL_VOID LISP_G_discpp(NL_CPOINT * a, NL_CPOINT * b, NL_REAL * c)
{
 G_discpp (*a, *b, c);
}

NL_VOID LISP_G_discpo(NL_CPOINT * a, NL_CPOINT * b, NL_REAL * c)
{
 G_discpo (*a, *b, c);
}

NL_FLAG LISP_G_displn(NL_LINESEG * a, NL_POINT * b, NL_REAL * c)
{
 return (G_displn (*a, *b, c));
}

NL_FLAG LISP_G_disppl(NL_PLANE * a, NL_POINT * b, NL_REAL * c)
{
 return (G_disppl (*a, *b, c));
}

NL_VOID LISP_G_linbox(NL_POINT * a, NL_POINT * b, NL_REAL c, NL_MINMAXBOX * d)
{
 G_linbox (*a, *b, c, d);
}

NL_FLAG LISP_G_polleg(NL_EPOLYGON * a, NL_POINT * b, NL_POINT * c, NL_INDEX * d, NL_REAL * e, NL_FLAG * f)
{
 return (G_polleg (a, *b, c, d, e, f));
}

NL_FLAG LISP_G_netleg(NL_ENET * a, NL_POINT * b, NL_POINT * c, NL_INDEX * d, NL_INDEX * e, NL_FLAG * f, NL_REAL * g, NL_FLAG * h)
{
 return (G_netleg (a, *b, c, d, e, f, g, h));
}

NL_VOID LISP_G_makln1(NL_LINESEG * a, NL_POINT * b, NL_POINT * c, NL_FLAG d)
{
 G_makln1 (a, *b, *c, d);
}

NL_VOID LISP_G_makln2(NL_LINESEG * a, NL_POINT * b, NL_VECTOR * c, NL_FLAG d)
{
 G_makln2 (a, *b, *c, d);
}

NL_VOID LISP_G_makpln(NL_PLANE * a, NL_POINT * b, NL_VECTOR * c)
{
 G_makpln (a, *b, *c);
}

NL_FLAG LISP_G_tragnr(NL_POINT * a, NL_VECTOR * b, NL_REAL c, NL_RMATRIX * d, NL_STACKS * e)
{
 return (G_tragnr (*a, *b, c, d, e));
}

NL_FLAG LISP_G_traort(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_VECTOR * d, NL_POINT * e, NL_VECTOR * f, NL_VECTOR * g, NL_VECTOR * h, NL_RMATRIX * i, NL_STACKS * j)
{
 return (G_traort (*a, *b, *c, *d, *e, *f, *g, *h, i, j));
}

NL_FLAG LISP_G_tratrl(NL_POINT * a, NL_POINT * b, NL_RMATRIX * c, NL_STACKS * d)
{
 return (G_tratrl (*a, *b, c, d));
}

NL_FLAG LISP_G_travec(NL_POINT * a, NL_VECTOR * b, NL_POINT * c, NL_VECTOR * d, NL_RMATRIX * e, NL_STACKS * f)
{
 return (G_travec (*a, *b, *c, *d, e, f));
}

NL_BOOLEAN LISP_G_ispppl(NL_EPOLYGON * a, NL_POINT * b)
{
 return (G_ispppl (a, *b));
}

NL_BOOLEAN LISP_G_arevps(NL_VECTOR * a, NL_VECTOR * b)
{
 return (G_arevps (*a, *b));
}

NL_FLAG LISP_G_lipost(NL_LINESEG * a, NL_POINT * b)
{
 return (G_lipost (a, *b));
}

NL_FLAG LISP_G_plpost(NL_PLANE * a, NL_POINT * b)
{
 return (G_plpost (a, *b));
}

NL_VOID LISP_G_dispnp(NL_REAL a, NL_REAL b, NL_REAL c, NL_REAL d, NL_POINT * e, NL_REAL * f)
{
 G_dispnp (a, b, c, d, *e, f);
}

NL_FLAG LISP_G_veccos(NL_VECTOR * a, NL_VECTOR * b, NL_REAL * c)
{
 return (G_veccos (*a, *b, c));
}

NL_FLAG LISP_G_vecang(NL_VECTOR * a, NL_VECTOR * b, NL_REAL * c)
{
 return (G_vecang (*a, *b, c));
}

NL_VOID LISP_G_disqpp(NL_POINT * a, NL_POINT * b, NL_REAL * c)
{
 G_disqpp (*a, *b, c);
}

NL_FLAG LISP_G_reflcp(NL_CPOINT * a, NL_PLANE * b, NL_CPOINT * c)
{
 return (G_reflcp (*a, *b, c));
}

NL_BOOLEAN LISP_G_arecpl(NL_CPOINT * a, NL_CPOINT * b, NL_CPOINT * c, NL_FLAG d)
{
 return (G_arecpl (*a, *b, *c, d));
}

NL_FLAG LISP_G_gweabc(NL_CPOINT * a, NL_CPOINT * b, NL_CPOINT * c, NL_REAL * d)
{
 return (G_gweabc (*a, *b, *c, d));
}

NL_BOOLEAN LISP_G_arepos(NL_POINT * a, NL_POINT * b)
{
 return (G_arepos (*a, *b));
}

NL_FLAG LISP_G_plnimp(NL_POINT * a, NL_VECTOR * b, NL_REAL * c, NL_REAL * d, NL_REAL * e, NL_REAL * f)
{
 return (G_plnimp (*a, *b, c, d, e, f));
}

NL_FLAG LISP_G_dispca(NL_POINT * a, NL_POINT * b, NL_REAL c, NL_REAL d, NL_REAL e, NL_POINT * f, NL_POINT * g, NL_REAL * h)
{
 return (G_dispca (*a, *b, c, d, e, *f, *g, h));
}

NL_FLAG LISP_G_vecdan(NL_VECTOR * a, NL_VECTOR * b, NL_REAL * c)
{
 return (G_vecdan (*a, *b, c));
}

NL_VOID LISP_G_dispnl(NL_REAL a, NL_REAL b, NL_REAL c, NL_POINT * d, NL_REAL * e)
{
 G_dispnl (a, b, c, *d, e);
}

NL_FLAG LISP_G_intplp(NL_PLANE * a, NL_PLANE * b, NL_POINT * c, NL_VECTOR * d, NL_FLAG * e)
{
 return (G_intplp (*a, *b, c, d, e));
}

NL_FLAG LISP_G_ln2imp(NL_POINT * a, NL_VECTOR * b, NL_REAL * c, NL_REAL * d, NL_REAL * e)
{
 return (G_ln2imp (*a, *b, c, d, e));
}

NL_VOID LISP_G_dispp2(NL_POINT * a, NL_POINT * b, NL_REAL * c)
{
 G_dispp2 (*a, *b, c);
}

NL_VOID LISP_G_disqp2(NL_POINT * a, NL_POINT * b, NL_REAL * c)
{
 G_disqp2 (*a, *b, c);
}

NL_VOID LISP_G_traro2(NL_POINT * a, NL_INDEX b, NL_POINT * c, NL_REAL d, NL_POINT * e)
{
 G_traro2 (a, b, *c, d, e);
}

NL_VOID LISP_G_trasc2(NL_POINT * a, NL_INDEX b, NL_POINT * c, NL_VECTOR * d, NL_POINT * e)
{
 G_trasc2 (a, b, *c, *d, e);
}

NL_VOID LISP_G_trash2(NL_POINT * a, NL_INDEX b, NL_VECTOR * c, NL_POINT * d)
{
 G_trash2 (a, b, *c, d);
}

NL_VOID LISP_G_tratr2(NL_POINT * a, NL_INDEX b, NL_VECTOR * c, NL_POINT * d)
{
 G_tratr2 (a, b, *c, d);
}

NL_VOID LISP_G_vecrwp(NL_VECTOR * a, NL_VECTOR * b)
{
 G_vecrwp (*a, b);
}

NL_VOID LISP_G_vecrwv(NL_VECTOR * a, NL_VECTOR * b, NL_VECTOR * c)
{
 G_vecrwv (*a, *b, c);
}

NL_FLAG LISP_G_prjphp(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_POINT * d, NL_POINT * e, NL_REAL f, NL_REAL g, NL_REAL h, NL_REAL i, NL_REAL j, NL_POINT * k, NL_REAL * l, NL_REAL * m, NL_REAL * n, NL_FLAG * o)
{
 return (G_prjphp (*a, *b, *c, *d, *e, f, g, h, i, j, k, l, m, n, o));
}

NL_FLAG LISP_G_prjpab(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_POINT * d, NL_REAL * e)
{
 return (G_prjpab (*a, *b, *c, d, e));
}

NL_VOID LISP_G_cirder(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_INDEX f, NL_VECTOR * g)
{
 G_cirder (*a, *b, *c, d, e, f, g);
}

NL_FLAG LISP_G_dislci(NL_POINT * a, NL_REAL b, NL_REAL c, NL_REAL d, NL_POINT * e, NL_POINT * f, NL_POINT * g, NL_POINT * h, NL_REAL * i)
{
 return (G_dislci (*a, b, c, d, *e, *f, *g, *h, i));
}

NL_BOOLEAN LISP_G_aretrl(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_REAL d)
{
 return (G_aretrl (*a, *b, *c, d));
}

NL_FLAG LISP_G_circer(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_POINT * d, NL_REAL * e, NL_FLAG * f)
{
 return (G_circer (*a, *b, *c, d, e, f));
}

NL_FLAG LISP_G_sphcer(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_POINT * d, NL_POINT * e, NL_REAL * f, NL_FLAG * g)
{
 return (G_sphcer (*a, *b, *c, *d, e, f, g));
}

NL_FLAG LISP_G_traxyz(NL_VECTOR * a, NL_FLAG b, NL_RMATRIX * c, NL_STACKS * d)
{
 return (G_traxyz (*a, b, c, d));
}

NL_FLAG LISP_G_polppr(NL_POINT * a, NL_REAL * b, NL_INDEX c, NL_POINT * d, NL_POINT * e, NL_REAL * f, NL_REAL * g)
{
 return (G_polppr (a, b, c, *d, e, f, g));
}

NL_FLAG LISP_B_makcon(NL_POINT * a, NL_VECTOR * b, NL_POINT * c, NL_VECTOR * d, NL_POINT * e, NL_POINT * f, NL_REAL * g)
{
 return (B_makcon (*a, *b, *c, *d, *e, f, g));
}

NL_FLAG LISP_B_makcir(NL_POINT * a, NL_VECTOR * b, NL_POINT * c, NL_VECTOR * d, NL_CPOINT * e, NL_INDEX * f)
{
 return (B_makcir (*a, *b, *c, *d, e, f));
}

NL_VOID LISP_B_getciw(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_REAL * d)
{
 B_getciw (*a, *b, *c, d);
}

NL_FLAG LISP_B_cubapt(NL_POINT * a, NL_VECTOR * b, NL_POINT * c, NL_VECTOR * d, NL_POINT * e, NL_VECTOR * f, NL_POINT * g, NL_POINT * h)
{
 return (B_cubapt (*a, *b, *c, *d, *e, *f, g, h));
}

NL_FLAG LISP_B_circra(NL_CPOINT * a, NL_CPOINT * b, NL_CPOINT * c, NL_POINT * d, NL_REAL * e, NL_REAL * f, NL_REAL * g, NL_POINT * h, NL_POINT * i)
{
 return (B_circra (*a, *b, *c, d, e, f, g, h, i));
}

NL_VOID LISP_B_circpt(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_CPOINT * d)
{
 B_circpt (*a, *b, *c, d);
}

NL_FLAG LISP_N_curali(NL_CURVE * a, NL_PARAMETER b, NL_POINT * c, NL_VECTOR * d, NL_VECTOR * e, NL_VECTOR * f)
{
 return (N_curali (a, b, *c, *d, *e, *f));
}

NL_FLAG LISP_N_curpoi(NL_POINT * a, NL_INDEX b, NL_DEGREE c, NL_CURVE * d, NL_STACKS * e)
{
 return (N_curpoi (*a, b, c, d, e));
}

NL_FLAG LISP_N_curlin(NL_POINT * a, NL_VECTOR * b, NL_CURVE * c, NL_STACKS * d)
{
 return (N_curlin (*a, *b, c, d));
}

NL_VOID LISP_N_cursca(NL_CURVE * a, NL_POINT * b, NL_VECTOR * c)
{
 N_cursca (a, *b, *c);
}

NL_VOID LISP_N_curtrl(NL_CURVE * a, NL_VECTOR * b)
{
 N_curtrl (a, *b);
}

NL_FLAG LISP_N_currot(NL_CURVE * a, NL_POINT * b, NL_VECTOR * c, NL_REAL d)
{
 return (N_currot (a, *b, *c, d));
}

NL_FLAG LISP_N_curprj(NL_CURVE * a, NL_POINT * b, NL_VECTOR * c, NL_VECTOR * d, NL_FLAG e, NL_CURVE * f, NL_STACKS * g)
{
 return (N_curprj (a, *b, *c, *d, e, f, g));
}

NL_FLAG LISP_N_curxcp(NL_CURVE * a, NL_POINT * b, NL_FLAG c, NL_FLAG d, NL_CURVE * e, NL_STACKS * f, NL_STACKS * g)
{
 return (N_curxcp (a, *b, c, d, e, f, g));
}

NL_FLAG LISP_N_curmep(NL_CURVE * a, NL_POINT * b, NL_FLAG c, NL_REAL d, NL_FLAG e, NL_POINT * f, NL_FLAG g, NL_CURVE * h, NL_STACKS * i, NL_STACKS * j)
{
 return (N_CrvModifyEndPt (a, *b, c, d, e, *f, g, h, i, j));
}

NL_FLAG LISP_N_curodr(NL_CURVE * a, NL_PARAMETER b, NL_REAL c, NL_VECTOR * d, NL_FLAG e, NL_POINT * f)
{
 return (N_curodr (a, b, c, *d, e, f));
}

NL_FLAG LISP_N_curbod(NL_CURVE * a, NL_REAL b, NL_VECTOR * c, NL_REAL * d)
{
 return (N_curbod (a, b, *c, d));
}

NL_FLAG LISP_N_curln2(NL_POINT * a, NL_POINT * b, NL_CURVE * c, NL_STACKS * d)
{
 return (N_curln2 (*a, *b, c, d));
}

NL_FLAG LISP_N_curtrn(NL_CURVE * a, NL_VECTOR * b, NL_CURVE * c, NL_STACKS * d)
{
 return (N_curtrn (a, *b, c, d));
}

NL_VOID LISP_N_sursca(NL_SURFACE * a, NL_POINT * b, NL_VECTOR * c)
{
 N_sursca (a, *b, *c);
}

NL_VOID LISP_N_surtrl(NL_SURFACE * a, NL_VECTOR * b)
{
 N_surtrl (a, *b);
}

NL_FLAG LISP_N_surrot(NL_SURFACE * a, NL_POINT * b, NL_VECTOR * c, NL_REAL d)
{
 return (N_surrot (a, *b, *c, d));
}

NL_FLAG LISP_N_surprj(NL_SURFACE * a, NL_POINT * b, NL_VECTOR * c, NL_VECTOR * d, NL_FLAG e, NL_SURFACE * f, NL_STACKS * g)
{
 return (N_surprj (a, *b, *c, *d, e, f, g));
}

NL_FLAG LISP_N_toocik(NL_CURVE * a, NL_POINT * b, NL_CURVE * c, NL_STACKS * d, NL_STACKS * e)
{
 return (N_toocik (a, *b, c, d, e));
}

NL_FLAG LISP_N_toosik(NL_SURFACE * a, NL_POINT * b, NL_SURFACE * c, NL_STACKS * d, NL_STACKS * e)
{
 return (N_toosik (a, *b, c, d, e));
}

NL_FLAG LISP_N_conci2(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_CURVE * g, NL_STACKS * h)
{
 return (N_conci2 (*a, *b, *c, d, e, f, g, h));
}

NL_FLAG LISP_N_conci4(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_CURVE * g, NL_STACKS * h)
{
 return (N_conci4 (*a, *b, *c, d, e, f, g, h));
}

NL_FLAG LISP_N_conci5(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_CURVE * g, NL_STACKS * h)
{
 return (N_conci5 (*a, *b, *c, d, e, f, g, h));
}

NL_FLAG LISP_N_concir(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_FLAG g, NL_CURVE * h, NL_STACKS * i)
{
 return (N_concir (*a, *b, *c, d, e, f, g, h, i));
}

NL_FLAG LISP_N_conell(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_REAL g, NL_FLAG h, NL_CURVE * i, NL_STACKS * j)
{
 return (N_conell (*a, *b, *c, d, e, f, g, h, i, j));
}

NL_FLAG LISP_N_conarc(NL_POINT * a, NL_VECTOR * b, NL_POINT * c, NL_VECTOR * d, NL_POINT * e, NL_CURVE * f, NL_STACKS * g)
{
 return (N_conarc (*a, *b, *c, *d, *e, f, g));
}

NL_FLAG LISP_N_concsc(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_CURVE * f, NL_STACKS * g)
{
 return (N_concsc (*a, *b, *c, d, e, f, g));
}

NL_FLAG LISP_N_conbca(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_FLAG g, NL_CURVE * h, NL_STACKS * i)
{
 return (N_conbca (*a, *b, *c, d, e, f, g, h, i));
}

NL_FLAG LISP_N_cmsbil(NL_POINT * a, NL_POINT * b, NL_POINT * c, NL_POINT * d, NL_SURFACE * e, NL_STACKS * f)
{
 return (N_cmsbil (*a, *b, *c, *d, e, f));
}

NL_FLAG LISP_N_cmsgcl(NL_CURVE * a, NL_VECTOR * b, NL_REAL c, NL_FLAG d, NL_SURFACE * e, NL_STACKS * f)
{
 return (N_cmsgcl (a, *b, c, d, e, f));
}

NL_FLAG LISP_N_cmsccp(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_REAL g, NL_REAL h, NL_FLAG i, NL_FLAG j, NL_SURFACE * k, NL_STACKS * l)
{
 return (N_cmsccp (*a, *b, *c, d, e, f, g, h, i, j, k, l));
}

NL_FLAG LISP_N_cmsrev(NL_CURVE * a, NL_POINT * b, NL_VECTOR * c, NL_REAL d, NL_FLAG e, NL_SURFACE * f, NL_STACKS * g)
{
 return (N_cmsrev (a, *b, *c, d, e, f, g));
}

NL_FLAG LISP_N_cmssph(NL_POINT * a, NL_REAL b, NL_REAL c, NL_REAL d, NL_REAL e, NL_FLAG f, NL_FLAG g, NL_SURFACE * h, NL_STACKS * i)
{
 return (N_cmssph (*a, b, c, d, e, f, g, h, i));
}

NL_FLAG LISP_N_cmstor(NL_POINT * a, NL_VECTOR * b, NL_POINT * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_REAL g, NL_FLAG h, NL_FLAG i, NL_SURFACE * j, NL_STACKS * k)
{
 return (N_cmstor (*a, *b, *c, d, e, f, g, h, i, j, k));
}

NL_FLAG LISP_N_cmsgco(NL_CURVE * a, NL_POINT * b, NL_FLAG c, NL_SURFACE * d, NL_STACKS * e, NL_STACKS * f)
{
 return (N_cmsgco (a, *b, c, d, e, f));
}

NL_FLAG LISP_N_gprpin(NL_CURVE * a, NL_POINT * b, NL_PARAMETER c, NL_REAL d, NL_REAL e, NL_PARAMETER * f, NL_POINT * g)
{
 return (N_gprpin (a, *b, c, d, e, f, g));
}

NL_FLAG LISP_N_gprsin(NL_SURFACE * a, NL_POINT * b, NL_PARAMETER c, NL_PARAMETER d, NL_REAL e, NL_REAL f, NL_PARAMETER * g, NL_PARAMETER * h, NL_POINT * i)
{
 return (N_gprsin (a, *b, c, d, e, f, g, h, i));
}

NL_FLAG LISP_N_gprsti(NL_SURFACE * a, NL_VECTOR * b, NL_PARAMETER c, NL_PARAMETER d, NL_VECTOR * e)
{
 return (N_gprsti (a, *b, c, d, e));
}

NL_FLAG LISP_N_gprgcp(NL_CURVE * a, NL_POINT * b, NL_REAL c, NL_REAL d, NL_REAL e, NL_GCPTEMP * f, NL_PARAMETER * g, NL_POINT * h, NL_FLAG * i, NL_STACKS * j)
{
 return (N_gprgcp (a, *b, c, d, e, f, g, h, i, j));
}

NL_FLAG LISP_N_fitgcd(NL_POINT * a, NL_INDEX b, NL_DEGREE c, NL_VECTOR * d, NL_VECTOR * e, NL_FLAG f, NL_CURVE * g, NL_STACKS * h)
{
 return (N_fitgcd (a, b, c, *d, *e, f, g, h));
}

NL_FLAG LISP_N_fitcsp(NL_POINT * a, NL_INDEX b, NL_VECTOR * c, NL_VECTOR * d, NL_FLAG e, NL_CURVE * f, NL_STACKS * g)
{
 return (N_fitcsp (a, b, *c, *d, e, f, g));
}

NL_FLAG LISP_N_fitbia(NL_POINT * a, NL_VECTOR * b, NL_POINT * c, NL_VECTOR * d, NL_CPOINT * e, NL_INDEX * f)
{
 return (N_fitbia (*a, *b, *c, *d, e, f));
}

NL_FLAG LISP_N_fitlqa(NL_POINT * a, NL_INDEX b, NL_INDEX c, NL_VECTOR * d, NL_VECTOR * e, NL_REAL f, NL_REAL g, NL_REAL h, NL_CPOINT * i, NL_INDEX * j)
{
 return (N_fitlqa (a, b, c, *d, *e, f, g, h, i, j));
}

NL_FLAG LISP_N_fitrp1(NL_POINT * a, NL_INDEX b, NL_FLAG c, NL_POINT * d, NL_VECTOR * e, NL_VECTOR * f, NL_VECTOR * g, NL_PARAMETER h, NL_PARAMETER i, NL_PARAMETER j, NL_PARAMETER k, NL_PARAMETER * l, NL_PARAMETER * m)
{
 return (N_fitrp1 (a, b, c, *d, *e, *f, *g, h, i, j, k, l, m));
}

NL_FLAG LISP_N_fither(NL_POINT * a, NL_POINT * b, NL_VECTOR * c, NL_VECTOR * d, NL_CURVE * e, NL_STACKS * f)
{
 return (N_fither (*a, *b, *c, *d, e, f));
}

NL_FLAG LISP_N_ascssk(NL_CURVE ** a, NL_INDEX b, NL_FLAG c, NL_CURVE * d, NL_PARAMETER * e, NL_FLAG f, NL_VECTOR * g, NL_INDEX h, NL_FLAG i, NL_DEGREE j, NL_FLAG k, NL_SURFACE * l, NL_STACKS * m, NL_STACKS * n)
{
 return (N_ascssk (a, b, c, d, e, f, *g, h, i, j, k, l, m, n));
}

NL_FLAG LISP_N_asccbv(NL_CURVE * a, NL_VECTOR * b, NL_PARAMETER * c, NL_INDEX d, NL_VECTOR * e)
{
 return (N_asccbv (a, *b, c, d, e));
}

NL_FLAG LISP_N_ascswe(NL_CURVE * a, NL_CURVE * b, NL_INDEX c, NL_VECTOR * d, NL_INDEX e, NL_CURVE * f, NL_DEGREE g, NL_FLAG h, NL_REAL i, NL_SURFACE * j, NL_STACKS * k)
{
 return (N_ascswe (a, b, c, *d, e, f, g, h, i, j, k));
}

NL_FLAG LISP_N_ascdfv(NL_CURVE * a, NL_VECTOR * b, NL_FLAG c, NL_SURFACE * d, NL_STACKS * e)
{
 return (N_ascdfv (a, *b, c, d, e));
}

NL_FLAG LISP_N_ascsws(NL_CURVE * a, NL_CURVE * b, NL_VECTOR * c, NL_CURVE * d, NL_CURVE * e, NL_FLAG f, NL_PARAMETER g, NL_DEGREE h, NL_FLAG i, NL_REAL j, NL_SURFACE * k, NL_STACKS * l)
{
 return (N_ascsws (a, b, *c, d, e, f, g, h, i, j, k, l));
}

NL_FLAG LISP_N_ascgws(NL_CPOINT * a, NL_CPOINT * b, NL_CPOINT * c, NL_REAL * d, NL_REAL * e)
{
 return (N_ascgws (*a, *b, *c, d, e));
}

NL_FLAG LISP_N_ascacb(NL_CURVE * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_CURVE * e, NL_STACKS * f)
{
 return (N_ascacb (a, *b, *c, d, e, f));
}

NL_FLAG LISP_N_asccbd(NL_CURVE * a, NL_VECTOR * b, NL_VECTOR * c, NL_VECTOR * d, NL_VECTOR * e, NL_CURVE * f, NL_STACKS * g)
{
 return (N_asccbd (a, *b, *c, *d, *e, f, g));
}

NL_FLAG LISP_N_appcra(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_DEGREE g, NL_INDEX h, NL_INDEX i, NL_REAL j, NL_FLAG k, NL_CURVE * l, NL_STACKS * m)
{
 return (N_appcra (*a, *b, *c, d, e, f, g, h, i, j, k, l, m));
}

/*
FLAG LISP_N_appoca(CURVE * a, VECTOR * b, REAL c, DEGREE d, FLAG e, FLAG f, FLAG g)
{
 return (N_appoca (a, *b, c, d, e, f, g));
}
*/

NL_FLAG LISP_N_appocs(NL_CURVE * a, NL_VECTOR * b, NL_REAL c, NL_DEGREE d, NL_FLAG e, NL_FLAG f, NL_REAL g, NL_CURVE * h, NL_STACKS * i)
{
 return (N_appocs (a, *b, c, d, e, f, g, h, i));
}

NL_FLAG LISP_N_appcu2(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_POINT * g, NL_POINT * h, NL_DEGREE i, NL_INDEX j, NL_CURVE * k, NL_STACKS * l)
{
 return (N_appcu2 (*a, *b, *c, d, e, f, *g, *h, i, j, k, l));
}

NL_FLAG LISP_N_appcir(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_POINT * g, NL_POINT * h, NL_DEGREE i, NL_REAL j, NL_FLAG k, NL_CURVE * l, NL_STACKS * m)
{
 return (N_appcir (*a, *b, *c, d, e, f, g, h, i, j, k, l, m));
}

/*
FLAG LISP_N_appocp(CURVE * a, VECTOR * b, REAL c, DEGREE d, FLAG e, FLAG f, FLAG g)
{
 return (N_appocp (a, *b, c, d, e, f, g));
}
*/

NL_FLAG LISP_N_appccp(NL_POINT * a, NL_VECTOR * b, NL_VECTOR * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_REAL g, NL_REAL h, NL_DEGREE i, NL_INDEX j, NL_REAL k, NL_SURFACE * l, NL_STACKS * m)
{
 return (N_appccp (*a, *b, *c, d, e, f, g, h, i, j, k, l, m));
}

NL_FLAG LISP_N_apprev(NL_CURVE * a, NL_POINT * b, NL_VECTOR * c, NL_REAL d, NL_DEGREE e, NL_INDEX f, NL_REAL g, NL_SURFACE * h, NL_STACKS * i)
{
 return (N_apprev (a, *b, *c, d, e, f, g, h, i));
}

NL_FLAG LISP_N_appsph(NL_POINT * a, NL_REAL b, NL_REAL c, NL_REAL d, NL_REAL e, NL_DEGREE f, NL_DEGREE g, NL_INDEX h, NL_INDEX i, NL_REAL j, NL_SURFACE * k, NL_STACKS * l)
{
 return (N_appsph (*a, b, c, d, e, f, g, h, i, j, k, l));
}

NL_FLAG LISP_N_apptor(NL_POINT * a, NL_VECTOR * b, NL_POINT * c, NL_REAL d, NL_REAL e, NL_REAL f, NL_REAL g, NL_DEGREE h, NL_DEGREE i, NL_INDEX j, NL_INDEX k, NL_REAL l, NL_SURFACE * m, NL_STACKS * n)
{
 return (N_apptor (*a, *b, *c, d, e, f, g, h, i, j, k, l, m, n));
}

NL_FLAG LISP_N_shacrp(NL_CURVE * a, NL_INDEX * b, NL_REAL * c, NL_INDEX d, NL_PARAMETER e, NL_VECTOR * f, NL_REAL g, NL_REAL * h, NL_FLAG i)
{
 return (N_shacrp (a, b, c, d, e, *f, g, h, i));
}

NL_FLAG LISP_N_shasrp(NL_SURFACE * a, NL_INDEX * b, NL_REAL * c, NL_INDEX d, NL_PARAMETER e, NL_PARAMETER f, NL_VECTOR * g, NL_REAL h, NL_REAL * i, NL_FLAG j)
{
 return (N_shasrp (a, b, c, d, e, f, *g, h, i, j));
}

NL_FLAG LISP_N_shacwa(NL_CURVE * a, NL_PARAMETER b, NL_PARAMETER c, NL_INDEX d, NL_INDEX e, NL_INDEX f, NL_CURVE * g, NL_VECTOR * h, NL_CFUN * i, NL_REAL j, NL_REAL k, NL_FLAG l, NL_FLAG m, NL_REAL ** n, NL_INDEX * o, NL_INDEX * p, NL_CURVE * q, NL_STACKS * r, NL_STACKS * s)
{
 return (N_shacwa (a, b, c, d, e, f, g, *h, i, j, k, l, m, n, o, p, q, r, s));
}

NL_FLAG LISP_N_shasrw(NL_SURFACE * a, NL_EPOLYGON * b, NL_INDEX c, NL_INDEX d, NL_INDEX e, NL_INDEX f, NL_INDEX g, NL_INDEX h, NL_SURFACE * i, NL_VECTOR * j, NL_SFUN * k, NL_REAL l, NL_REAL m, NL_FLAG n, NL_FLAG o, NL_REAL ** p, NL_REAL ** q, NL_INDEX * r, NL_INDEX * s, NL_INDEX * tee, NL_INDEX * u, NL_BOOLEAN *** v, NL_SURFACE * w, NL_STACKS * x, NL_STACKS * y)
{
 return (N_shasrw (a, b, c, d, e, f, g, h, i, *j, k, l, m, n, o, p, q, r, s, tee, u, v, w, x, y));
}

NL_FLAG LISP_N_shaspw(NL_SURFACE * a, NL_EPOLYGON * b, NL_INDEX c, NL_INDEX d, NL_CURVE * e, NL_VECTOR * f, NL_CFUN * g, NL_REAL h, NL_REAL i, NL_REAL j, NL_FLAG k, NL_FLAG l, NL_REAL *** m, NL_INDEX * n, NL_INDEX * o, NL_INDEX * p, NL_INDEX * q, NL_SURFACE * r, NL_STACKS * s, NL_STACKS * tee)
{
 return (N_shaspw (a, b, c, d, e, *f, g, h, i, j, k, l, m, n, o, p, q, r, s, tee));
}

NL_FLAG LISP_N_shacfl(NL_CURVE * a, NL_PARAMETER b, NL_PARAMETER c, NL_INDEX d, NL_INDEX e, NL_INDEX f, NL_LINESEG * g, NL_PLANE * h, NL_VECTOR * i, NL_REAL j, NL_FLAG k, NL_FLAG l, NL_FLAG m, NL_CURVE * n, NL_STACKS * o, NL_STACKS * p)
{
 return (N_shacfl (a, b, c, d, e, f, g, h, *i, j, k, l, m, n, o, p));
}

NL_FLAG LISP_N_shasfl(NL_SURFACE * a, NL_EPOLYGON * b, NL_INDEX c, NL_INDEX d, NL_INDEX e, NL_INDEX f, NL_INDEX g, NL_INDEX h, NL_PLANE * i, NL_VECTOR * j, NL_REAL k, NL_FLAG l, NL_FLAG m, NL_FLAG n, NL_SURFACE * o, NL_STACKS * p, NL_STACKS * q)
{
 return (N_shasfl (a, b, c, d, e, f, g, h, i, *j, k, l, m, n, o, p, q));
}

NL_FLAG LISP_N_shacbe(NL_CURVE * a, NL_PARAMETER b, NL_PARAMETER c, NL_INDEX d, NL_CURVE * e, NL_POINT * f, NL_REAL g, NL_REAL h, NL_FLAG i, NL_FLAG j, NL_INDEX * k, NL_INDEX * l, NL_CURVE * m, NL_STACKS * n, NL_STACKS * o)
{
 return (N_shacbe (a, b, c, d, e, *f, g, h, i, j, k, l, m, n, o));
}

NL_FLAG LISP_N_symcpc(NL_CURVE * a, NL_VECTOR * b, NL_FLAG c)
{
 return (N_symcpc (a, *b, c));
}

NL_FLAG LISP_N_symspc(NL_SURFACE * a, NL_VECTOR * b, NL_FLAG c)
{
 return (N_symspc (a, *b, c));
}

NL_FLAG LISP_N_igs124(NL_REAL a [3][3], NL_VECTOR * b, NL_RMATRIX * c, NL_STACKS * d)
{
 return (N_igs124 (a, *b, c, d));
}

NL_FLAG LISP_N_igs122(NL_CURVE * a, NL_POINT * b, NL_SURFACE * c, NL_STACKS * d)
{
 return (N_igs122 (a, *b, c, d));
}

NL_FLAG LISP_N_igs120(NL_POINT * a, NL_POINT * b, NL_CURVE * c, NL_REAL d, NL_REAL e, NL_SURFACE * f, NL_STACKS * g)
{
 return (N_igs120 (*a, *b, c, d, e, f, g));
}

NL_VOID MakeNRC (NL_CPOINT * a, NL_INDEX d)
{
  int i;
  
  for (i=0;i<d;i++)
    {
      N_CPtSetW(NL_NOW, &a[i]);
    }
}

} /* extern "C" */
