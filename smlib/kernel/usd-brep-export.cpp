/*
 * Copyright © 2026 Genworks International
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.  Distributed WITHOUT
 * ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
 *
 * usd-brep-export.cpp -- extract flat OpenUSD omniSolid BrepArray topology
 * and geometry arrays directly from a live SMLib 10 SmBrep*, with zero
 * OpenUSD headers or libraries.
 *
 * Portions of the SMLib-to-BrepArray extraction logic (analytic face UV
 * orientation scoping, bounded analytic face domains, radial edgeuse list
 * decoding, wire-edge/vertex-shell index compaction, and NURBS/analytic
 * packing) are adapted from source/BREP_SM_USD/src/SmuConvert.cpp in
 * NVIDIA's open-source usd-brep (Copyright (c) 2020-2026 NVIDIA CORPORATION
 * & AFFILIATES, Apache License, Version 2.0; see ../NOTICE).
 */

#include <SmSmlibAll.h>
#include <SmBrepData.h>
#include <SmPlane.h>
#include <SmSphere.h>
#include <SmCylinder.h>
#include <SmCone.h>
#include <SmTorus.h>
#include <SmBSplineCurve.h>
#include <SmBSplineSurface.h>
#include <SmEdge.h>
#include <SmFace.h>
#include <SmVertex.h>
#include <SmLoop.h>
#include <nurbs.h>

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <unordered_map>
#include <vector>

namespace {

static constexpr uint32_t kNoObjectIndex = static_cast<uint32_t>(SM_NO_OBJECT);

enum GendlUsdBrepArrayId : int {
    ARR_BREP_INTERSECT_TOL3D          = 0,
    ARR_BREP_EXTENT                   = 1,
    ARR_BREP_REGION_COUNT             = 2,

    ARR_REGION_SHELL_COUNT            = 3,
    ARR_REGION_TYPE                   = 4,

    ARR_SHELL_FACEUSE_COUNT           = 5,
    ARR_SHELL_WIREEDGE_COUNT          = 6,
    ARR_SHELL_POINT_TYPE              = 7,
    ARR_SHELL_POINT_POSITIONS         = 8,

    ARR_FACEUSE_FACE_INDEX            = 9,
    ARR_FACEUSE_ORIENTATION_TYPE      = 10,

    ARR_FACE_LOOP_COUNT               = 11,
    ARR_FACE_SURFACE_TYPE             = 12,
    ARR_FACE_TRIM_TYPE                = 13,
    ARR_FACE_RANGE                    = 14,

    ARR_LOOP_EDGEUSE_COUNT            = 15,
    ARR_LOOP_VERTEX_INDEX             = 16,

    ARR_EDGEUSE_EDGE_INDEX            = 17,
    ARR_EDGEUSE_ORIENTATION_TYPE      = 18,
    ARR_EDGEUSE_NEXT_RADIAL_EU_INDEX  = 19,
    ARR_EDGEUSE_THIS_RADIAL_ENTRY     = 20,

    ARR_EDGE_CURVE_TYPE               = 21,
    ARR_EDGE_RANGE                    = 22,
    ARR_EDGE_VERTEX_INDICES           = 23,

    ARR_WIREEDGE_CURVE_TYPE           = 24,
    ARR_WIREEDGE_RANGE                = 25,
    ARR_WIREEDGE_VERTEX_INDICES       = 26,

    ARR_VERTEX_POINT_TYPE             = 27,
    ARR_VERTEX_POINT_POSITIONS        = 28,

    ARR_EDGE_NURB_CVS                 = 29,
    ARR_EDGE_NURB_WEIGHTS             = 30,
    ARR_EDGE_NURB_KNOTS               = 31,
    ARR_EDGE_NURB_ORDER               = 32,
    ARR_EDGE_NURB_VERTEX_COUNT        = 33,

    ARR_WIREEDGE_NURB_CVS             = 34,
    ARR_WIREEDGE_NURB_WEIGHTS         = 35,
    ARR_WIREEDGE_NURB_KNOTS           = 36,
    ARR_WIREEDGE_NURB_ORDER           = 37,
    ARR_WIREEDGE_NURB_VERTEX_COUNT    = 38,

    ARR_UV_NURB_CVS                   = 39,
    ARR_UV_NURB_WEIGHTS               = 40,
    ARR_UV_NURB_KNOTS                 = 41,
    ARR_UV_NURB_ORDER                 = 42,
    ARR_UV_NURB_VERTEX_COUNT          = 43,

    ARR_SURF_PLANE_ORIGIN             = 44,
    ARR_SURF_PLANE_AXIS               = 45,
    ARR_SURF_PLANE_REFDIR             = 46,

    ARR_SURF_CYL_ORIGIN               = 47,
    ARR_SURF_CYL_AXIS                 = 48,
    ARR_SURF_CYL_REFDIR               = 49,
    ARR_SURF_CYL_RADIUS               = 50,

    ARR_SURF_CONE_ORIGIN              = 51,
    ARR_SURF_CONE_AXIS                = 52,
    ARR_SURF_CONE_REFDIR              = 53,
    ARR_SURF_CONE_RADIUS              = 54,
    ARR_SURF_CONE_SEMIANGLE           = 55,

    ARR_SURF_SPH_CENTER               = 56,
    ARR_SURF_SPH_AXIS                 = 57,
    ARR_SURF_SPH_REFDIR               = 58,
    ARR_SURF_SPH_RADIUS               = 59,

    ARR_SURF_TOR_ORIGIN               = 60,
    ARR_SURF_TOR_AXIS                 = 61,
    ARR_SURF_TOR_REFDIR               = 62,
    ARR_SURF_TOR_MAJOR_RADIUS         = 63,
    ARR_SURF_TOR_MINOR_RADIUS         = 64,

    ARR_SURF_NURB_CVS                 = 65,
    ARR_SURF_NURB_WEIGHTS             = 66,
    ARR_SURF_NURB_UKNOTS              = 67,
    ARR_SURF_NURB_VKNOTS              = 68,
    ARR_SURF_NURB_UORDER              = 69,
    ARR_SURF_NURB_VORDER              = 70,
    ARR_SURF_NURB_UVERTEX_COUNT       = 71,
    ARR_SURF_NURB_VVERTEX_COUNT       = 72
};

enum SurfaceTypeCode : int32_t {
    SURF_NURB     = 0,
    SURF_PLANE    = 1,
    SURF_CYLINDER = 2,
    SURF_CONE     = 3,
    SURF_SPHERE   = 4,
    SURF_TORUS    = 5
};

struct RigidWorldToLocal {
    bool active = false;
    double ox = 0.0, oy = 0.0, oz = 0.0;
    double r0[3] = {1.0, 0.0, 0.0};
    double r1[3] = {0.0, 1.0, 0.0};
    double r2[3] = {0.0, 0.0, 1.0};

    void init(const double* xform12) {
        if (xform12 == nullptr) {
            active = false;
            return;
        }
        active = true;
        ox = xform12[0]; oy = xform12[1]; oz = xform12[2];
        r0[0] = xform12[3]; r0[1] = xform12[4]; r0[2] = xform12[5];
        r1[0] = xform12[6]; r1[1] = xform12[7]; r1[2] = xform12[8];
        r2[0] = xform12[9]; r2[1] = xform12[10]; r2[2] = xform12[11];
    }

    void pushPoint(std::vector<double>& out, double x, double y, double z) const {
        if (!active) {
            out.push_back(x);
            out.push_back(y);
            out.push_back(z);
            return;
        }
        const double dx = x - ox;
        const double dy = y - oy;
        const double dz = z - oz;
        out.push_back(dx * r0[0] + dy * r0[1] + dz * r0[2]);
        out.push_back(dx * r1[0] + dy * r1[1] + dz * r1[2]);
        out.push_back(dx * r2[0] + dy * r2[1] + dz * r2[2]);
    }

    void pushVector(std::vector<double>& out, double x, double y, double z) const {
        if (!active) {
            out.push_back(x);
            out.push_back(y);
            out.push_back(z);
            return;
        }
        out.push_back(x * r0[0] + y * r0[1] + z * r0[2]);
        out.push_back(x * r1[0] + y * r1[1] + z * r1[2]);
        out.push_back(x * r2[0] + y * r2[1] + z * r2[2]);
    }
};

struct GendlUsdBrepExport {
    bool hasUvCurves = false;

    std::vector<double>   brepIntersectTol3d;
    std::vector<double>   brepExtent;
    std::vector<uint32_t> brepRegionCount;

    std::vector<uint32_t> regionShellCount;
    std::vector<int32_t>  regionType;

    std::vector<uint32_t> shellFaceuseCount;
    std::vector<uint32_t> shellWireEdgeCount;
    std::vector<int32_t>  shellPointType;
    std::vector<double>   shellPointPositions;

    std::vector<uint32_t> faceuseFaceIndex;
    std::vector<int32_t>  faceuseOrientationType;

    std::vector<uint32_t> faceLoopCount;
    std::vector<int32_t>  faceSurfaceType;
    std::vector<int32_t>  faceTrimType;
    std::vector<double>   faceRange;

    std::vector<uint32_t> loopEdgeuseCount;
    std::vector<uint32_t> loopVertexIndex;

    std::vector<uint32_t> edgeuseEdgeIndex;
    std::vector<int32_t>  edgeuseOrientationType;
    std::vector<uint32_t> edgeuseNextRadialEUIndex;
    std::vector<int32_t>  edgeuseThisRadialEntry;

    std::vector<int32_t>  edgeCurveType;
    std::vector<double>   edgeRange;
    std::vector<int32_t>  edgeVertexIndices;

    std::vector<int32_t>  wireEdgeCurveType;
    std::vector<double>   wireEdgeRange;
    std::vector<int32_t>  wireEdgeVertexIndices;

    std::vector<int32_t>  vertexPointType;
    std::vector<double>   vertexPointPositions;

    std::vector<double>   edgeNurbCvs;
    std::vector<double>   edgeNurbWeights;
    std::vector<double>   edgeNurbKnots;
    std::vector<uint32_t> edgeNurbOrder;
    std::vector<uint32_t> edgeNurbVertexCount;

    std::vector<double>   wireEdgeNurbCvs;
    std::vector<double>   wireEdgeNurbWeights;
    std::vector<double>   wireEdgeNurbKnots;
    std::vector<uint32_t> wireEdgeNurbOrder;
    std::vector<uint32_t> wireEdgeNurbVertexCount;

    std::vector<double>   uvNurbCvs;
    std::vector<double>   uvNurbWeights;
    std::vector<double>   uvNurbKnots;
    std::vector<uint32_t> uvNurbOrder;
    std::vector<uint32_t> uvNurbVertexCount;

    std::vector<double>   surfPlaneOrigin;
    std::vector<double>   surfPlaneAxis;
    std::vector<double>   surfPlaneRefDir;

    std::vector<double>   surfCylOrigin;
    std::vector<double>   surfCylAxis;
    std::vector<double>   surfCylRefDir;
    std::vector<double>   surfCylRadius;

    std::vector<double>   surfConeOrigin;
    std::vector<double>   surfConeAxis;
    std::vector<double>   surfConeRefDir;
    std::vector<double>   surfConeRadius;
    std::vector<double>   surfConeSemiAngle;

    std::vector<double>   surfSphCenter;
    std::vector<double>   surfSphAxis;
    std::vector<double>   surfSphRefDir;
    std::vector<double>   surfSphRadius;

    std::vector<double>   surfTorOrigin;
    std::vector<double>   surfTorAxis;
    std::vector<double>   surfTorRefDir;
    std::vector<double>   surfTorMajorRadius;
    std::vector<double>   surfTorMinorRadius;

    std::vector<double>   surfNurbCvs;
    std::vector<double>   surfNurbWeights;
    std::vector<double>   surfNurbUKnots;
    std::vector<double>   surfNurbVKnots;
    std::vector<uint32_t> surfNurbUOrder;
    std::vector<uint32_t> surfNurbVOrder;
    std::vector<uint32_t> surfNurbUVertexCount;
    std::vector<uint32_t> surfNurbVVertexCount;
};

template <typename T>
static void accumulateMaxTol(const SmTArray<T*>& items, double& maxTol) {
    for (ULONG i = 0; i < items.GetSize(); ++i) {
        const double t = static_cast<double>(SmTol::GetZoneTol3d(items[i]));
        if (std::isfinite(t) && t >= 0.0 && t > maxTol) {
            maxTol = t;
        }
    }
}

static double getMaxZoneTol3d(const SmBrep* pBrep) {
    double maxTol = SmTol::GetZoneTol3d(pBrep);
    SmTArray<SmFace*> faces;
    pBrep->GetFaces(faces);
    accumulateMaxTol(faces, maxTol);
    SmTArray<SmEdge*> edges;
    pBrep->GetEdges(edges);
    accumulateMaxTol(edges, maxTol);
    SmTArray<SmVertex*> verts;
    pBrep->GetVertices(verts);
    accumulateMaxTol(verts, maxTol);
    return maxTol;
}

static SmExtent2d getBoundedFaceRangeForUsd(const SmFace* pFace, const SmExtent2d& domain) {
    if (domain.IsBounded() || pFace == NULL || pFace->GetSurface() == NULL) {
        return domain;
    }
    SmExtent2d trimDom;
    if (pFace->CalculateUVDomainFromUVTrimCurves(trimDom) != SM_SUCCESS || !trimDom.IsBounded()) {
        return domain;
    }
    SmExtent2d surfDom = pFace->GetSurface()->GetNaturalUVDomain();
    const double tol = trimDom.GetSize().Length() / 1000.0;
    SmPoint2d mn = trimDom.GetMin();
    SmPoint2d mx = trimDom.GetMax();
    if (mn.x - surfDom.GetMin().x < tol) mn.x = surfDom.GetMin().x;
    if (mn.y - surfDom.GetMin().y < tol) mn.y = surfDom.GetMin().y;
    if (surfDom.GetMax().x - mx.x < tol) mx.x = surfDom.GetMax().x;
    if (surfDom.GetMax().y - mx.y < tol) mx.y = surfDom.GetMax().y;
    SmExtent2d bounded(mn, mx);
    return bounded.IsBounded() ? bounded : domain;
}

static bool analyticUsdNormalOpposesFaceNormal(SmSurface* pSurface) {
    if (pSurface == NULL ||
        !(pSurface->IsKindOf(SmSphere_TYPE) ||
          pSurface->IsKindOf(SmCylinder_TYPE) ||
          pSurface->IsKindOf(SmCone_TYPE) ||
          pSurface->IsKindOf(SmTorus_TYPE))) {
        return false;
    }
    auto* pRev = static_cast<SmSurfOfRevolution*>(pSurface);
    return (pRev->GetSwapUVBit() != FALSE) != (pRev->GetInsideOut() != FALSE);
}

class ScopedAnalyticFaceOrientation {
public:
    ScopedAnalyticFaceOrientation() = default;
    ScopedAnalyticFaceOrientation(const ScopedAnalyticFaceOrientation&) = delete;
    ScopedAnalyticFaceOrientation& operator=(const ScopedAnalyticFaceOrientation&) = delete;

    ~ScopedAnalyticFaceOrientation() {
        restore();
    }

    SmStatus apply(SmBrep* pBrep) {
        SmTArray<SmFace*> faces;
        pBrep->GetFaces(faces);
        std::unordered_map<const SmSurface*, ULONG> useCounts;
        for (ULONG i = 0; i < faces.GetSize(); ++i) {
            ++useCounts[faces[i]->GetSurface()];
        }
        for (ULONG i = 0; i < faces.GetSize(); ++i) {
            SmFace* f = faces[i];
            SmSurface* s = f->GetSurface();
            if (!analyticUsdNormalOpposesFaceNormal(s)) continue;
            if (useCounts[s] != 1) continue;
            m_swapped.push_back(f);
        }
        for (size_t i = 0; i < m_swapped.size(); ++i) {
            const SmStatus st = m_swapped[i]->SwapUV();
            if (st != SM_SUCCESS) {
                m_swapped.resize(i);
                return st;
            }
        }
        return SM_SUCCESS;
    }

    void restore() {
        for (size_t i = m_swapped.size(); i > 0; --i) {
            m_swapped[i - 1]->SwapUV();
        }
        m_swapped.clear();
    }

private:
    std::vector<SmFace*> m_swapped;
};

static int32_t compactLocalIndex(int32_t localIndex, const std::vector<ULONG>& removed) {
    if (localIndex == static_cast<int32_t>(SM_UNDEF_ULONG)) {
        return static_cast<int32_t>(SM_UNDEF_ULONG);
    }
    int32_t out = localIndex;
    for (ULONG r : removed) {
        if (localIndex > static_cast<int32_t>(r)) {
            --out;
        }
    }
    return out;
}

static bool containsIndex(const std::vector<ULONG>& items, ULONG val) {
    return std::find(items.begin(), items.end(), val) != items.end();
}

static SmEdgeData* findEdgeDataForSmEdge(SmEdge* pEdge, SmTArray<SmEdgeData>& vEdges) {
    for (ULONG i = 0; i < vEdges.GetSize(); ++i) {
        if (vEdges[i].m_pEdge == pEdge) {
            return &(vEdges[i]);
        }
    }
    return NULL;
}

static void appendBSplineCurve3d(SmBSplineCurve& crv,
                                 const RigidWorldToLocal& xform,
                                 std::vector<double>& cvs,
                                 std::vector<double>& weights,
                                 std::vector<double>& knots,
                                 std::vector<uint32_t>& orders,
                                 std::vector<uint32_t>& vcounts) {
    gw_CURVE* nurb = crv.GetOrCreateGwNurbPointer();
    const uint32_t numKnots = static_cast<uint32_t>(nurb->knt->m + 1);
    const uint32_t degree   = static_cast<uint32_t>(nurb->p);
    const uint32_t numCpts  = static_cast<uint32_t>(nurb->pol->n + 1);
    const NL_REAL* knts     = nurb->knt->U;
    const NL_CPOINT* cpts   = nurb->pol->Pw;

    vcounts.push_back(numCpts);
    orders.push_back(degree + 1);
    for (uint32_t i = 0; i < numKnots; ++i) {
        knots.push_back(static_cast<double>(knts[i]));
    }
    for (uint32_t i = 0; i < numCpts; ++i) {
        double x = cpts[i].x, y = cpts[i].y, z = cpts[i].z;
        double w = 1.0;
        if (cpts[i].w != NL_NOW) {
            w = cpts[i].w;
            x /= w; y /= w; z /= w;
        }
        xform.pushPoint(cvs, x, y, z);
        weights.push_back(w);
    }
}

static bool appendBSplineCurve2d(SmBSplineCurve* pCrv2d,
                                 SmBoolean sameOrientation,
                                 GendlUsdBrepExport& out) {
    if (pCrv2d == NULL) {
        out.uvNurbVertexCount.push_back(0);
        out.uvNurbOrder.push_back(0);
        return true;
    }
    gw_CURVE* nurb = pCrv2d->GetOrCreateGwNurbPointer();
    if (nurb == NULL) {
        out.uvNurbVertexCount.push_back(0);
        out.uvNurbOrder.push_back(0);
        return false;
    }
    const bool reverse = (sameOrientation != TRUE);
    NL_CURVE reversedNurb;
    NL_STACKS sc;
    if (reverse) {
        N_InitNurbs(&sc);
        N_CrvInitArrays(&reversedNurb);
        if (NL_YES == N_CrvReverse(nurb, &reversedNurb, &sc)) {
            N_EndNurbs(&sc);
            out.uvNurbVertexCount.push_back(0);
            out.uvNurbOrder.push_back(0);
            return false;
        }
        nurb = &reversedNurb;
    }

    const uint32_t numKnots = static_cast<uint32_t>(nurb->knt->m + 1);
    const uint32_t degree   = static_cast<uint32_t>(nurb->p);
    const uint32_t numCpts  = static_cast<uint32_t>(nurb->pol->n + 1);
    const NL_REAL* knts     = nurb->knt->U;
    const NL_CPOINT* cpts   = nurb->pol->Pw;

    out.uvNurbVertexCount.push_back(numCpts);
    out.uvNurbOrder.push_back(degree + 1);
    for (uint32_t i = 0; i < numKnots; ++i) {
        out.uvNurbKnots.push_back(static_cast<double>(knts[i]));
    }
    for (uint32_t i = 0; i < numCpts; ++i) {
        double u = cpts[i].x, v = cpts[i].y;
        double w = 1.0;
        if (cpts[i].w != NL_NOW) {
            w = cpts[i].w;
            u /= w; v /= w;
        }
        out.uvNurbCvs.push_back(u);
        out.uvNurbCvs.push_back(v);
        out.uvNurbWeights.push_back(w);
    }
    if (numCpts > 0) {
        out.hasUvCurves = true;
    }
    if (reverse) {
        N_EndNurbs(&sc);
    }
    return true;
}

static bool appendBSplineSurface(SmBSplineSurface& srf,
                                 const RigidWorldToLocal& xform,
                                 GendlUsdBrepExport& out) {
    NL_SURFACE* surf = srf.GetOrCreateGwNurbPointer();
    if (surf == NULL) return false;
    NL_CNET* cnet       = surf->net;
    const NL_REAL* uKnt = surf->knu->U;
    const NL_REAL* vKnt = surf->knv->U;
    const uint32_t nUK  = static_cast<uint32_t>(surf->knu->m + 1);
    const uint32_t nVK  = static_cast<uint32_t>(surf->knv->m + 1);
    const uint32_t degU = static_cast<uint32_t>(surf->p);
    const uint32_t degV = static_cast<uint32_t>(surf->q);
    const uint32_t nU   = static_cast<uint32_t>(cnet->n + 1);
    const uint32_t nV   = static_cast<uint32_t>(cnet->m + 1);

    if (!(uKnt[0] < uKnt[nUK - 1]) || !(vKnt[0] < vKnt[nVK - 1])) {
        return false;
    }

    out.surfNurbUVertexCount.push_back(nU);
    out.surfNurbVVertexCount.push_back(nV);
    out.surfNurbUOrder.push_back(degU + 1);
    out.surfNurbVOrder.push_back(degV + 1);
    for (uint32_t i = 0; i < nUK; ++i) out.surfNurbUKnots.push_back(static_cast<double>(uKnt[i]));
    for (uint32_t i = 0; i < nVK; ++i) out.surfNurbVKnots.push_back(static_cast<double>(vKnt[i]));

    for (uint32_t u = 0; u < nU; ++u) {
        for (uint32_t v = 0; v < nV; ++v) {
            const NL_CPOINT cp = cnet->Pw[u][v];
            double x = cp.x, y = cp.y, z = cp.z;
            double w = 1.0;
            if (cp.w != NL_NOW) {
                w = cp.w;
                x /= w; y /= w; z /= w;
            }
            xform.pushPoint(out.surfNurbCvs, x, y, z);
            out.surfNurbWeights.push_back(w);
        }
    }
    return true;
}

static const std::vector<double>* getDoubleVec(const GendlUsdBrepExport* exp, int arrayId) {
    switch (arrayId) {
        case ARR_BREP_INTERSECT_TOL3D:  return &exp->brepIntersectTol3d;
        case ARR_BREP_EXTENT:           return &exp->brepExtent;
        case ARR_SHELL_POINT_POSITIONS: return &exp->shellPointPositions;
        case ARR_FACE_RANGE:            return &exp->faceRange;
        case ARR_EDGE_RANGE:            return &exp->edgeRange;
        case ARR_WIREEDGE_RANGE:        return &exp->wireEdgeRange;
        case ARR_VERTEX_POINT_POSITIONS:return &exp->vertexPointPositions;
        case ARR_EDGE_NURB_CVS:         return &exp->edgeNurbCvs;
        case ARR_EDGE_NURB_WEIGHTS:     return &exp->edgeNurbWeights;
        case ARR_EDGE_NURB_KNOTS:       return &exp->edgeNurbKnots;
        case ARR_WIREEDGE_NURB_CVS:     return &exp->wireEdgeNurbCvs;
        case ARR_WIREEDGE_NURB_WEIGHTS: return &exp->wireEdgeNurbWeights;
        case ARR_WIREEDGE_NURB_KNOTS:   return &exp->wireEdgeNurbKnots;
        case ARR_UV_NURB_CVS:           return &exp->uvNurbCvs;
        case ARR_UV_NURB_WEIGHTS:       return &exp->uvNurbWeights;
        case ARR_UV_NURB_KNOTS:         return &exp->uvNurbKnots;
        case ARR_SURF_PLANE_ORIGIN:     return &exp->surfPlaneOrigin;
        case ARR_SURF_PLANE_AXIS:       return &exp->surfPlaneAxis;
        case ARR_SURF_PLANE_REFDIR:     return &exp->surfPlaneRefDir;
        case ARR_SURF_CYL_ORIGIN:       return &exp->surfCylOrigin;
        case ARR_SURF_CYL_AXIS:         return &exp->surfCylAxis;
        case ARR_SURF_CYL_REFDIR:       return &exp->surfCylRefDir;
        case ARR_SURF_CYL_RADIUS:       return &exp->surfCylRadius;
        case ARR_SURF_CONE_ORIGIN:      return &exp->surfConeOrigin;
        case ARR_SURF_CONE_AXIS:        return &exp->surfConeAxis;
        case ARR_SURF_CONE_REFDIR:      return &exp->surfConeRefDir;
        case ARR_SURF_CONE_RADIUS:      return &exp->surfConeRadius;
        case ARR_SURF_CONE_SEMIANGLE:   return &exp->surfConeSemiAngle;
        case ARR_SURF_SPH_CENTER:       return &exp->surfSphCenter;
        case ARR_SURF_SPH_AXIS:         return &exp->surfSphAxis;
        case ARR_SURF_SPH_REFDIR:       return &exp->surfSphRefDir;
        case ARR_SURF_SPH_RADIUS:       return &exp->surfSphRadius;
        case ARR_SURF_TOR_ORIGIN:       return &exp->surfTorOrigin;
        case ARR_SURF_TOR_AXIS:         return &exp->surfTorAxis;
        case ARR_SURF_TOR_REFDIR:       return &exp->surfTorRefDir;
        case ARR_SURF_TOR_MAJOR_RADIUS: return &exp->surfTorMajorRadius;
        case ARR_SURF_TOR_MINOR_RADIUS: return &exp->surfTorMinorRadius;
        case ARR_SURF_NURB_CVS:         return &exp->surfNurbCvs;
        case ARR_SURF_NURB_WEIGHTS:     return &exp->surfNurbWeights;
        case ARR_SURF_NURB_UKNOTS:      return &exp->surfNurbUKnots;
        case ARR_SURF_NURB_VKNOTS:      return &exp->surfNurbVKnots;
        default: return nullptr;
    }
}

static const std::vector<uint32_t>* getUInt32Vec(const GendlUsdBrepExport* exp, int arrayId) {
    switch (arrayId) {
        case ARR_BREP_REGION_COUNT:           return &exp->brepRegionCount;
        case ARR_REGION_SHELL_COUNT:          return &exp->regionShellCount;
        case ARR_SHELL_FACEUSE_COUNT:         return &exp->shellFaceuseCount;
        case ARR_SHELL_WIREEDGE_COUNT:        return &exp->shellWireEdgeCount;
        case ARR_FACEUSE_FACE_INDEX:          return &exp->faceuseFaceIndex;
        case ARR_FACE_LOOP_COUNT:             return &exp->faceLoopCount;
        case ARR_LOOP_EDGEUSE_COUNT:          return &exp->loopEdgeuseCount;
        case ARR_LOOP_VERTEX_INDEX:           return &exp->loopVertexIndex;
        case ARR_EDGEUSE_EDGE_INDEX:          return &exp->edgeuseEdgeIndex;
        case ARR_EDGEUSE_NEXT_RADIAL_EU_INDEX:return &exp->edgeuseNextRadialEUIndex;
        case ARR_EDGE_NURB_ORDER:             return &exp->edgeNurbOrder;
        case ARR_EDGE_NURB_VERTEX_COUNT:      return &exp->edgeNurbVertexCount;
        case ARR_WIREEDGE_NURB_ORDER:         return &exp->wireEdgeNurbOrder;
        case ARR_WIREEDGE_NURB_VERTEX_COUNT:  return &exp->wireEdgeNurbVertexCount;
        case ARR_UV_NURB_ORDER:               return &exp->uvNurbOrder;
        case ARR_UV_NURB_VERTEX_COUNT:        return &exp->uvNurbVertexCount;
        case ARR_SURF_NURB_UORDER:            return &exp->surfNurbUOrder;
        case ARR_SURF_NURB_VORDER:            return &exp->surfNurbVOrder;
        case ARR_SURF_NURB_UVERTEX_COUNT:     return &exp->surfNurbUVertexCount;
        case ARR_SURF_NURB_VVERTEX_COUNT:     return &exp->surfNurbVVertexCount;
        default: return nullptr;
    }
}

static const std::vector<int32_t>* getInt32Vec(const GendlUsdBrepExport* exp, int arrayId) {
    switch (arrayId) {
        case ARR_REGION_TYPE:             return &exp->regionType;
        case ARR_SHELL_POINT_TYPE:        return &exp->shellPointType;
        case ARR_FACEUSE_ORIENTATION_TYPE:return &exp->faceuseOrientationType;
        case ARR_FACE_SURFACE_TYPE:       return &exp->faceSurfaceType;
        case ARR_FACE_TRIM_TYPE:          return &exp->faceTrimType;
        case ARR_EDGEUSE_ORIENTATION_TYPE:return &exp->edgeuseOrientationType;
        case ARR_EDGEUSE_THIS_RADIAL_ENTRY:return &exp->edgeuseThisRadialEntry;
        case ARR_EDGE_CURVE_TYPE:         return &exp->edgeCurveType;
        case ARR_EDGE_VERTEX_INDICES:     return &exp->edgeVertexIndices;
        case ARR_WIREEDGE_CURVE_TYPE:     return &exp->wireEdgeCurveType;
        case ARR_WIREEDGE_VERTEX_INDICES: return &exp->wireEdgeVertexIndices;
        case ARR_VERTEX_POINT_TYPE:       return &exp->vertexPointType;
        default: return nullptr;
    }
}

} // namespace

extern "C" {

SM_EXPORT void* GendlUsdBrep_Create(SmBrep* pBrep, int bExportUVCurves, const double* pWorldToLocal12) {
    if (pBrep == nullptr) return nullptr;
    const SmContext* cpContext = pBrep->GetContext();
    if (cpContext == nullptr) return nullptr;

    RigidWorldToLocal xform;
    xform.init(pWorldToLocal12);

    // Scoped swap declared before SmBrepData so swaps are undone after SmBrepData is destroyed.
    ScopedAnalyticFaceOrientation analyticOrientation;
    if (analyticOrientation.apply(pBrep) != SM_SUCCESS) {
        return nullptr;
    }

    // Compute bounded domains for unbounded faces before FromBrep snapshots UV trims.
    std::unordered_map<const SmFace*, SmExtent2d> boundedFaceRanges;
    {
        SmTArray<SmFace*> faces;
        pBrep->GetFaces(faces);
        for (ULONG i = 0; i < faces.GetSize(); ++i) {
            SmFace* f = faces[i];
            const SmExtent2d dom = f->GetUVDomain();
            if (!dom.IsBounded()) {
                boundedFaceRanges.emplace(f, getBoundedFaceRangeForUsd(f, dom));
            }
        }
    }

    SmBrepData* pBrepData = new (*cpContext) SmBrepData(FALSE, SM_DS_SMLIB);
    if (pBrepData == nullptr) return nullptr;
    SmObjDelete cleanBrepData(pBrepData);

    SmTArray<SmAttribute*> attributes;
    if (pBrepData->FromBrep(*pBrep, attributes) != SM_SUCCESS) {
        return nullptr;
    }

    const uint32_t lNumRegions  = static_cast<uint32_t>(pBrepData->m_lNumRegions);
    const uint32_t lNumShells   = static_cast<uint32_t>(pBrepData->m_vShells.GetSize());
    const uint32_t lNumFaceuses = static_cast<uint32_t>(pBrepData->m_vFaceuses.GetSize());
    const uint32_t lNumFaces    = static_cast<uint32_t>(pBrepData->m_vFaces.GetSize());
    const uint32_t lNumLoops    = static_cast<uint32_t>(pBrepData->m_vLoops.GetSize());
    const uint32_t lNumEdgeuses = static_cast<uint32_t>(pBrepData->m_vEdgeuses.GetSize());
    const uint32_t lNumEdges    = static_cast<uint32_t>(pBrepData->m_vEdges.GetSize());
    const uint32_t lNumVertices = static_cast<uint32_t>(pBrepData->m_vVertices.GetSize());

    if (lNumEdges != static_cast<uint32_t>(pBrepData->m_v3DCurves.GetSize()) ||
        lNumFaces != static_cast<uint32_t>(pBrepData->m_vSurfaces.GetSize())) {
        return nullptr;
    }

    auto* out = new GendlUsdBrepExport();

    const double zoneTol3d = getMaxZoneTol3d(pBrep);
    SmXSectTol3d xsectTol3d = SM_ZONE_TO_XSECTTOL3D(zoneTol3d);
    const SmApproxTol3d approxTol3d = SmTol::GetApproxTol3d(xsectTol3d);

    SmExtent3d bbox;
    pBrep->CalculateBoundingBox(bbox, FALSE, FALSE, FALSE);
    out->brepIntersectTol3d.push_back(static_cast<double>(xsectTol3d));
    if (!xform.active) {
        out->brepExtent.push_back(bbox.GetUMin());
        out->brepExtent.push_back(bbox.GetVMin());
        out->brepExtent.push_back(bbox.GetWMin());
        out->brepExtent.push_back(bbox.GetUMax());
        out->brepExtent.push_back(bbox.GetVMax());
        out->brepExtent.push_back(bbox.GetWMax());
    } else {
        const double xs[2] = {bbox.GetUMin(), bbox.GetUMax()};
        const double ys[2] = {bbox.GetVMin(), bbox.GetVMax()};
        const double zs[2] = {bbox.GetWMin(), bbox.GetWMax()};
        double mnX = 0.0, mnY = 0.0, mnZ = 0.0;
        double mxX = 0.0, mxY = 0.0, mxZ = 0.0;
        bool first = true;
        std::vector<double> tmp;
        tmp.reserve(3);
        for (int ix = 0; ix < 2; ++ix) {
            for (int iy = 0; iy < 2; ++iy) {
                for (int iz = 0; iz < 2; ++iz) {
                    tmp.clear();
                    xform.pushPoint(tmp, xs[ix], ys[iy], zs[iz]);
                    if (first) {
                        mnX = mxX = tmp[0];
                        mnY = mxY = tmp[1];
                        mnZ = mxZ = tmp[2];
                        first = false;
                    } else {
                        if (tmp[0] < mnX) mnX = tmp[0];
                        if (tmp[1] < mnY) mnY = tmp[1];
                        if (tmp[2] < mnZ) mnZ = tmp[2];
                        if (tmp[0] > mxX) mxX = tmp[0];
                        if (tmp[1] > mxY) mxY = tmp[1];
                        if (tmp[2] > mxZ) mxZ = tmp[2];
                    }
                }
            }
        }
        out->brepExtent.push_back(mnX);
        out->brepExtent.push_back(mnY);
        out->brepExtent.push_back(mnZ);
        out->brepExtent.push_back(mxX);
        out->brepExtent.push_back(mxY);
        out->brepExtent.push_back(mxZ);
    }
    out->brepRegionCount.push_back(lNumRegions);

    // Regions
    for (uint32_t j = 0; j < lNumRegions; ++j) {
        const SmRegionData& rd = pBrepData->m_vRegions[j];
        out->regionShellCount.push_back(static_cast<uint32_t>(rd.m_lNumShells));
        out->regionType.push_back(rd.m_bIsVoidFlag ? 1 : 0);
    }

    std::vector<ULONG> removedVertexIndices;
    std::vector<ULONG> removedEdgeIndices;
    std::vector<ULONG> removedEUIndices;

    // Shells, wire edges, and vertex shells
    for (uint32_t j = 0; j < lNumShells; ++j) {
        const SmShellData& sd = pBrepData->m_vShells[j];
        SmShell* pShell = sd.m_pShell1;
        SmTArray<SmFaceuse*> shellFUs;
        SmTArray<SmEdge*> shellWEs;
        pShell->GetFaceuses(shellFUs);
        pShell->GetWireEdges(shellWEs);

        const uint32_t fuCnt = static_cast<uint32_t>(shellFUs.GetSize());
        const uint32_t weCnt = static_cast<uint32_t>(shellWEs.GetSize());
        const bool isVertexShell = (fuCnt == 0 && weCnt == 0);

        out->shellFaceuseCount.push_back(fuCnt);
        out->shellWireEdgeCount.push_back(weCnt);
        out->shellPointType.push_back(isVertexShell ? 1 : 0);

        for (uint32_t k = 0; k < weCnt; ++k) {
            SmEdge* pWE = shellWEs[k];
            SmEdgeData* pWED = findEdgeDataForSmEdge(pWE, pBrepData->m_vEdges);
            if (pWED == NULL || pWE == NULL || pWE->GetCurve() == NULL) {
                delete out;
                return nullptr;
            }
            removedEdgeIndices.push_back(pWED->m_lCurve);

            out->wireEdgeCurveType.push_back(0); // BrepCurve3dNurbAPI
            out->wireEdgeRange.push_back(pWED->m_vInterval.GetMin());
            out->wireEdgeRange.push_back(pWED->m_vInterval.GetMax());
            out->wireEdgeVertexIndices.push_back(static_cast<int32_t>(pWED->m_lStartVertex));
            out->wireEdgeVertexIndices.push_back(static_cast<int32_t>(pWED->m_lEndVertex));

            SmCurve* pCrv = pWE->GetCurve();
            SmBSplineCurve* pBsp = NULL;
            SmObjDelete cleanBsp;
            if (pCrv->IsKindOf(SmBSplineCurve_TYPE)) {
                pBsp = SM_REINTERPRET_CAST(SmBSplineCurve*, pCrv);
            } else {
                SmTArray<double> breaks;
                breaks.Add(pWED->m_vInterval.GetMin());
                breaks.Add(pWED->m_vInterval.GetMax());
                double achieved = 0.0;
                pCrv->ApproximateCurve(*(pCrv->GetContext()), breaks, approxTol3d, achieved, pBsp);
                cleanBsp.SetObj(pBsp);
            }
            if (pBsp == NULL) {
                delete out;
                return nullptr;
            }
            appendBSplineCurve3d(*pBsp, xform,
                                 out->wireEdgeNurbCvs, out->wireEdgeNurbWeights,
                                 out->wireEdgeNurbKnots, out->wireEdgeNurbOrder,
                                 out->wireEdgeNurbVertexCount);
        }

        if (isVertexShell) {
            removedVertexIndices.push_back(sd.m_lVertex);
            const SmPoint3d pt = pShell->GetVertex()->GetPoint();
            xform.pushPoint(out->shellPointPositions, pt.x, pt.y, pt.z);
        }
    }

    // Compact wireEdge vertex indices now that removedVertexIndices is complete
    if (!out->wireEdgeVertexIndices.empty() && !removedVertexIndices.empty()) {
        for (int32_t& idx : out->wireEdgeVertexIndices) {
            idx = compactLocalIndex(idx, removedVertexIndices);
        }
    }

    // Faceuses
    for (uint32_t j = 0; j < lNumFaceuses; ++j) {
        const SmFaceuseData& fud = pBrepData->m_vFaceuses[j];
        out->faceuseFaceIndex.push_back(static_cast<uint32_t>(fud.m_lFace));
        out->faceuseOrientationType.push_back((fud.m_bOrientation == TRUE) ? 0 : 1);
    }

    // Faces and surfaces
    std::vector<bool> loopExportsUv(lNumLoops, false);
    for (uint32_t j = 0; j < lNumFaces; ++j) {
        const SmFaceData& fd = pBrepData->m_vFaces[j];
        SmFace* pFace = fd.m_pFace;
        SmSurface* pSurf = pBrepData->m_vSurfaces[fd.m_lSurface];
        if (pFace == NULL || pSurf == NULL) {
            delete out;
            return nullptr;
        }

        int32_t surfCode = SURF_NURB;
        if (pSurf->IsKindOf(SmSphere_TYPE))        surfCode = SURF_SPHERE;
        else if (pSurf->IsKindOf(SmPlane_TYPE))    surfCode = SURF_PLANE;
        else if (pSurf->IsKindOf(SmCylinder_TYPE)) surfCode = SURF_CYLINDER;
        else if (pSurf->IsKindOf(SmCone_TYPE))     surfCode = SURF_CONE;
        else if (pSurf->IsKindOf(SmTorus_TYPE))    surfCode = SURF_TORUS;
        else                                       surfCode = SURF_NURB;

        for (uint32_t k = 0; k < fd.m_lNumLoops; ++k) {
            const uint32_t li = static_cast<uint32_t>(fd.m_lStartLoop + k);
            if (li >= lNumLoops) {
                delete out;
                return nullptr;
            }
            loopExportsUv[li] = (surfCode == SURF_NURB);
        }

        const auto boundedIt = boundedFaceRanges.find(pFace);
        const SmExtent2d faceDom = (boundedIt != boundedFaceRanges.end())
                                       ? boundedIt->second : fd.m_vUVDomain;
        const bool useBounded = (!fd.m_vUVDomain.IsBounded() && faceDom.IsBounded());
        double uMin = faceDom.GetUMin(), vMin = faceDom.GetVMin();
        double uMax = faceDom.GetUMax(), vMax = faceDom.GetVMax();

        if (surfCode != SURF_NURB) {
            SmExtent2d stepDom = pFace->GetSurface()->GetSTEPUVDomain();
            if (useBounded) {
                SmExtent2d stepBounded;
                if (pFace->GetSurface()->ConvertDomainFromNURBSToSTEP(faceDom, stepBounded) == SM_SUCCESS &&
                    stepBounded.IsBounded()) {
                    stepDom = stepBounded;
                }
            }
            const double du0 = stepDom.GetUMin(), dv0 = stepDom.GetVMin();
            const double du1 = stepDom.GetUMax(), dv1 = stepDom.GetVMax();
            if (surfCode == SURF_SPHERE || surfCode == SURF_TORUS) {
                uMin = SM_DEG2RAD(du0); vMin = SM_DEG2RAD(dv0);
                uMax = SM_DEG2RAD(du1); vMax = SM_DEG2RAD(dv1);
            } else if (surfCode == SURF_CYLINDER || surfCode == SURF_CONE) {
                uMin = SM_DEG2RAD(du0); vMin = dv0;
                uMax = SM_DEG2RAD(du1); vMax = dv1;
            } else { // SURF_PLANE
                SmVector2d scale = static_cast<const SmPlane*>(pFace->GetSurface())->GetUVScale();
                stepDom.Scale(scale.x, &scale.y);
                uMin = stepDom.GetUMin(); vMin = stepDom.GetVMin();
                uMax = stepDom.GetUMax(); vMax = stepDom.GetVMax();
            }
        }

        out->faceLoopCount.push_back(static_cast<uint32_t>(fd.m_lNumLoops));
        out->faceSurfaceType.push_back(surfCode);
        out->faceTrimType.push_back((fd.m_bRectangularTrim == TRUE) ? 1 : 0);
        out->faceRange.push_back(uMin);
        out->faceRange.push_back(vMin);
        out->faceRange.push_back(uMax);
        out->faceRange.push_back(vMax);

        if (surfCode == SURF_SPHERE) {
            auto* pSph = SM_REINTERPRET_CAST(SmSphere*, pSurf);
            SmAxis2Placement pl;
            double r = 0.0;
            pSph->GetCanonical(pl, r);
            const SmPoint3d c = pl.GetOrigin();
            const SmVector3d z = pl.GetZAxis();
            const SmVector3d x = pl.GetXAxis();
            xform.pushPoint(out->surfSphCenter, c.x, c.y, c.z);
            xform.pushVector(out->surfSphAxis, z.x, z.y, z.z);
            xform.pushVector(out->surfSphRefDir, x.x, x.y, x.z);
            out->surfSphRadius.push_back(r);
        } else if (surfCode == SURF_PLANE) {
            auto* pPln = SM_REINTERPRET_CAST(SmPlane*, pSurf);
            SmAxis2Placement pl;
            pPln->GetCanonical(pl);
            const SmPoint3d o = pl.GetOrigin();
            const SmVector3d z = pl.GetZAxis();
            const SmVector3d x = pl.GetXAxis();
            xform.pushPoint(out->surfPlaneOrigin, o.x, o.y, o.z);
            xform.pushVector(out->surfPlaneAxis, z.x, z.y, z.z);
            xform.pushVector(out->surfPlaneRefDir, x.x, x.y, x.z);
        } else if (surfCode == SURF_CYLINDER) {
            auto* pCyl = SM_REINTERPRET_CAST(SmCylinder*, pSurf);
            SmAxis2Placement pl;
            double r = 0.0;
            pCyl->GetCanonical(pl, r);
            const SmPoint3d o = pl.GetOrigin();
            const SmVector3d z = pl.GetZAxis();
            const SmVector3d x = pl.GetXAxis();
            xform.pushPoint(out->surfCylOrigin, o.x, o.y, o.z);
            xform.pushVector(out->surfCylAxis, z.x, z.y, z.z);
            xform.pushVector(out->surfCylRefDir, x.x, x.y, x.z);
            out->surfCylRadius.push_back(r);
        } else if (surfCode == SURF_CONE) {
            auto* pCone = SM_REINTERPRET_CAST(SmCone*, pSurf);
            SmAxis2Placement pl;
            double r = 0.0, semiDeg = 0.0;
            pCone->GetCanonical(pl, r, semiDeg);
            const SmPoint3d o = pl.GetOrigin();
            const SmVector3d z = pl.GetZAxis();
            const SmVector3d x = pl.GetXAxis();
            xform.pushPoint(out->surfConeOrigin, o.x, o.y, o.z);
            xform.pushVector(out->surfConeAxis, z.x, z.y, z.z);
            xform.pushVector(out->surfConeRefDir, x.x, x.y, x.z);
            out->surfConeRadius.push_back(r);
            out->surfConeSemiAngle.push_back(SM_DEG2RAD(semiDeg));
        } else if (surfCode == SURF_TORUS) {
            auto* pTor = SM_REINTERPRET_CAST(SmTorus*, pSurf);
            SmAxis2Placement pl;
            double rMaj = 0.0, rMin = 0.0;
            pTor->GetCanonical(pl, rMaj, rMin);
            const SmPoint3d o = pl.GetOrigin();
            const SmVector3d z = pl.GetZAxis();
            const SmVector3d x = pl.GetXAxis();
            xform.pushPoint(out->surfTorOrigin, o.x, o.y, o.z);
            xform.pushVector(out->surfTorAxis, z.x, z.y, z.z);
            xform.pushVector(out->surfTorRefDir, x.x, x.y, x.z);
            out->surfTorMajorRadius.push_back(rMaj);
            out->surfTorMinorRadius.push_back(rMin);
        } else {
            SmBSplineSurface* pBsp = NULL;
            SmObjDelete cleanSurf;
            if (pSurf->IsKindOf(SmBSplineSurface_TYPE)) {
                pBsp = SM_REINTERPRET_CAST(SmBSplineSurface*, pSurf);
            } else {
                double achieved = 0.0;
                pSurf->ApproximateSurface(*pSurf->GetContext(), approxTol3d, achieved, 5, pBsp, TRUE);
                cleanSurf.SetObj(pBsp);
            }
            if (pBsp == NULL || !appendBSplineSurface(*pBsp, xform, *out)) {
                delete out;
                return nullptr;
            }
        }
    }

    // Loops
    for (uint32_t j = 0; j < lNumLoops; ++j) {
        const SmLoopData& ld = pBrepData->m_vLoops[j];
        const uint32_t euCnt = (ld.m_lLoopType == 0) ? static_cast<uint32_t>(ld.m_lNumEU) : 0u;
        const uint32_t vIdx  = (ld.m_lLoopType == 0)
                                   ? kNoObjectIndex
                                   : static_cast<uint32_t>(compactLocalIndex(static_cast<int32_t>(ld.m_lVertex), removedVertexIndices));
        out->loopEdgeuseCount.push_back(euCnt);
        out->loopVertexIndex.push_back(vIdx);
    }

    // Edgeuses (face-connected only; skip wireEdge / vertexLoop edgeuses)
    struct UvLoopRecord { uint32_t loopIdx; size_t euOutIdx; double sU, sV, eU, eV; bool valid; };
    std::vector<UvLoopRecord> uvRecs;
    std::vector<size_t> uvCvStart, uvKnotStart, uvWeightStart;
    for (int32_t j = 0; j < static_cast<int32_t>(lNumEdgeuses); ++j) {
        const SmEUData& eud = pBrepData->m_vEdgeuses[j];
        if (eud.m_lEUType != 0) {
            removedEUIndices.push_back(static_cast<ULONG>(j));
            continue;
        }
        const uint32_t edgeIdx = static_cast<uint32_t>(
            compactLocalIndex(static_cast<int32_t>(eud.m_lEdge), removedEdgeIndices));
        const int32_t orient = (eud.m_bOrientation == TRUE) ? 0 : 1;

        const int32_t nextEU     = static_cast<int32_t>(eud.m_lNextEU);
        const int32_t mateNextEU = static_cast<int32_t>(eud.m_lMateNextEU);
        const int32_t topNext    = (nextEU >= 0)     ? nextEU     : (-nextEU - 1);
        const int32_t botNext    = (mateNextEU >= 0) ? mateNextEU : (-mateNextEU - 1);
        const bool isTopEntry    = (topNext == j);
        const uint32_t nextRad   = static_cast<uint32_t>(isTopEntry ? botNext : topNext);

        out->edgeuseEdgeIndex.push_back(edgeIdx);
        out->edgeuseOrientationType.push_back(orient);
        out->edgeuseNextRadialEUIndex.push_back(nextRad);
        out->edgeuseThisRadialEntry.push_back(isTopEntry ? 0 : 1);

        if (bExportUVCurves) {
            const bool wantUv = (eud.m_lLoop < lNumLoops) && loopExportsUv[eud.m_lLoop];
            SmCurve* pUvCrv = (wantUv && eud.m_lUVCurve != SM_NO_OBJECT)
                                  ? pBrepData->m_vUVCurves[eud.m_lUVCurve]
                                  : NULL;
            SmBSplineCurve* pUvBsp = SM_CAST_PTR(SmBSplineCurve, pUvCrv);
            const size_t cvStart = out->uvNurbCvs.size();
            const size_t kStart  = out->uvNurbKnots.size();
            const size_t wStart  = out->uvNurbWeights.size();
            const size_t euOut   = out->uvNurbVertexCount.size();
            uvCvStart.push_back(cvStart);
            uvKnotStart.push_back(kStart);
            uvWeightStart.push_back(wStart);
            appendBSplineCurve2d(pUvBsp, eud.m_bOrientation, *out);
            const uint32_t vc = out->uvNurbVertexCount.back();
            UvLoopRecord rec{static_cast<uint32_t>(eud.m_lLoop), euOut, 0.0, 0.0, 0.0, 0.0, false};
            if (vc >= 2 && out->uvNurbCvs.size() >= cvStart + 2 * vc) {
                rec.sU = out->uvNurbCvs[cvStart];
                rec.sV = out->uvNurbCvs[cvStart + 1];
                rec.eU = out->uvNurbCvs[cvStart + 2 * (vc - 1)];
                rec.eV = out->uvNurbCvs[cvStart + 2 * (vc - 1) + 1];
                rec.valid = true;
            }
            uvRecs.push_back(rec);
        }
    }

    // Omit UV trim curves on any loop whose 2D UV endpoints have a discontinuity
    // (such as a pole-collapsed periodic NURBS sphere without degenerate pole edges);
    // omniSolid readers reconstruct omitted UV trims cleanly from 3D topology.
    if (bExportUVCurves && out->hasUvCurves && !uvRecs.empty()) {
        std::unordered_map<uint32_t, std::vector<size_t>> loopGroups;
        for (size_t i = 0; i < uvRecs.size(); ++i) {
            loopGroups[uvRecs[i].loopIdx].push_back(i);
        }
        std::vector<bool> dropEu(uvRecs.size(), false);
        bool anyDrop = false;
        for (const auto& kv : loopGroups) {
            const auto& grp = kv.second;
            bool allValid = !grp.empty();
            for (size_t idx : grp) {
                if (!uvRecs[idx].valid) { allValid = false; break; }
            }
            if (!allValid) continue;
            bool closed = true;
            for (size_t k = 0; k < grp.size(); ++k) {
                const auto& cur = uvRecs[grp[k]];
                const auto& nxt = uvRecs[grp[(k + 1) % grp.size()]];
                const double du = cur.eU - nxt.sU;
                const double dv = cur.eV - nxt.sV;
                if (du * du + dv * dv > 1e-8) {
                    closed = false;
                    break;
                }
            }
            if (!closed) {
                anyDrop = true;
                for (size_t idx : grp) dropEu[idx] = true;
            }
        }
        if (anyDrop) {
            std::vector<double> newCvs, newKnots, newWeights;
            std::vector<uint32_t> newOrders, newVCounts;
            bool anyRemaining = false;
            const size_t n = uvRecs.size();
            for (size_t i = 0; i < n; ++i) {
                const size_t cvEnd = (i + 1 < n) ? uvCvStart[i + 1] : out->uvNurbCvs.size();
                const size_t kEnd  = (i + 1 < n) ? uvKnotStart[i + 1] : out->uvNurbKnots.size();
                const size_t wEnd  = (i + 1 < n) ? uvWeightStart[i + 1] : out->uvNurbWeights.size();
                if (dropEu[i] || out->uvNurbVertexCount[i] == 0) {
                    newVCounts.push_back(0);
                    newOrders.push_back(0);
                } else {
                    anyRemaining = true;
                    newVCounts.push_back(out->uvNurbVertexCount[i]);
                    newOrders.push_back(out->uvNurbOrder[i]);
                    newCvs.insert(newCvs.end(), out->uvNurbCvs.begin() + uvCvStart[i], out->uvNurbCvs.begin() + cvEnd);
                    newKnots.insert(newKnots.end(), out->uvNurbKnots.begin() + uvKnotStart[i], out->uvNurbKnots.begin() + kEnd);
                    newWeights.insert(newWeights.end(), out->uvNurbWeights.begin() + uvWeightStart[i], out->uvNurbWeights.begin() + wEnd);
                }
            }
            out->uvNurbCvs.swap(newCvs);
            out->uvNurbKnots.swap(newKnots);
            out->uvNurbWeights.swap(newWeights);
            out->uvNurbOrder.swap(newOrders);
            out->uvNurbVertexCount.swap(newVCounts);
            out->hasUvCurves = anyRemaining;
        }
    }

    // Compact edgeuse nextRadialEUIndex
    if (!out->edgeuseNextRadialEUIndex.empty() && !removedEUIndices.empty()) {
        for (uint32_t& idx : out->edgeuseNextRadialEUIndex) {
            idx = static_cast<uint32_t>(compactLocalIndex(static_cast<int32_t>(idx), removedEUIndices));
        }
    }

    // Edges (non-wire)
    for (uint32_t j = 0; j < lNumEdges; ++j) {
        if (containsIndex(removedEdgeIndices, j)) continue;
        const SmEdgeData& ed = pBrepData->m_vEdges[j];
        SmEdge* pEdge = ed.m_pEdge;
        if (pEdge == NULL || pEdge->GetCurve() == NULL) {
            delete out;
            return nullptr;
        }
        out->edgeCurveType.push_back(0); // BrepCurve3dNurbAPI
        out->edgeRange.push_back(ed.m_vInterval.GetMin());
        out->edgeRange.push_back(ed.m_vInterval.GetMax());
        out->edgeVertexIndices.push_back(compactLocalIndex(static_cast<int32_t>(ed.m_lStartVertex), removedVertexIndices));
        out->edgeVertexIndices.push_back(compactLocalIndex(static_cast<int32_t>(ed.m_lEndVertex), removedVertexIndices));

        SmCurve* pCrv = pEdge->GetCurve();
        SmBSplineCurve* pBsp = NULL;
        SmObjDelete cleanBsp;
        if (pCrv->IsKindOf(SmBSplineCurve_TYPE)) {
            pBsp = SM_REINTERPRET_CAST(SmBSplineCurve*, pCrv);
        } else {
            SmTArray<double> breaks;
            breaks.Add(ed.m_vInterval.GetMin());
            breaks.Add(ed.m_vInterval.GetMax());
            double achieved = 0.0;
            pCrv->ApproximateCurve(*(pCrv->GetContext()), breaks, approxTol3d, achieved, pBsp);
            cleanBsp.SetObj(pBsp);
        }
        if (pBsp == NULL) {
            delete out;
            return nullptr;
        }
        appendBSplineCurve3d(*pBsp, xform,
                             out->edgeNurbCvs, out->edgeNurbWeights,
                             out->edgeNurbKnots, out->edgeNurbOrder,
                             out->edgeNurbVertexCount);
    }

    // Vertices (non-shell)
    for (uint32_t j = 0; j < lNumVertices; ++j) {
        if (containsIndex(removedVertexIndices, j)) continue;
        const SmVertexData& vd = pBrepData->m_vVertices[j];
        out->vertexPointType.push_back(1); // BrepPointAPI
        xform.pushPoint(out->vertexPointPositions, vd.m_vPoint.x, vd.m_vPoint.y, vd.m_vPoint.z);
    }

    return static_cast<void*>(out);
}

SM_EXPORT void GendlUsdBrep_Destroy(void* pHandle) {
    delete static_cast<GendlUsdBrepExport*>(pHandle);
}

SM_EXPORT int GendlUsdBrep_HasUvCurves(void* pHandle) {
    const auto* exp = static_cast<const GendlUsdBrepExport*>(pHandle);
    return (exp != nullptr && exp->hasUvCurves) ? 1 : 0;
}

SM_EXPORT int GendlUsdBrep_ArrayLength(void* pHandle, int arrayId) {
    const auto* exp = static_cast<const GendlUsdBrepExport*>(pHandle);
    if (exp == nullptr) return -1;
    if (const auto* dv = getDoubleVec(exp, arrayId)) return static_cast<int>(dv->size());
    if (const auto* uv = getUInt32Vec(exp, arrayId)) return static_cast<int>(uv->size());
    if (const auto* iv = getInt32Vec(exp, arrayId))  return static_cast<int>(iv->size());
    return -1;
}

SM_EXPORT int GendlUsdBrep_CopyDouble(void* pHandle, int arrayId, double* outBuf, int maxCount) {
    const auto* exp = static_cast<const GendlUsdBrepExport*>(pHandle);
    if (exp == nullptr || maxCount < 0) return -1;
    const auto* dv = getDoubleVec(exp, arrayId);
    if (dv == nullptr) return -1;
    const int n = static_cast<int>(dv->size());
    if (n == 0) return 0;
    if (outBuf == nullptr || maxCount < n) return -1;
    std::memcpy(outBuf, dv->data(), static_cast<size_t>(n) * sizeof(double));
    return n;
}

SM_EXPORT int GendlUsdBrep_CopyUInt32(void* pHandle, int arrayId, uint32_t* outBuf, int maxCount) {
    const auto* exp = static_cast<const GendlUsdBrepExport*>(pHandle);
    if (exp == nullptr || maxCount < 0) return -1;
    const auto* uv = getUInt32Vec(exp, arrayId);
    if (uv == nullptr) return -1;
    const int n = static_cast<int>(uv->size());
    if (n == 0) return 0;
    if (outBuf == nullptr || maxCount < n) return -1;
    std::memcpy(outBuf, uv->data(), static_cast<size_t>(n) * sizeof(uint32_t));
    return n;
}

SM_EXPORT int GendlUsdBrep_CopyInt32(void* pHandle, int arrayId, int32_t* outBuf, int maxCount) {
    const auto* exp = static_cast<const GendlUsdBrepExport*>(pHandle);
    if (exp == nullptr || maxCount < 0) return -1;
    const auto* iv = getInt32Vec(exp, arrayId);
    if (iv == nullptr) return -1;
    const int n = static_cast<int>(iv->size());
    if (n == 0) return 0;
    if (outBuf == nullptr || maxCount < n) return -1;
    std::memcpy(outBuf, iv->data(), static_cast<size_t>(n) * sizeof(int32_t));
    return n;
}

} // extern "C"
