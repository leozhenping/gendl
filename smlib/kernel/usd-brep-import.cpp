/*
 * Copyright © 2026 Genworks International
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.  Distributed WITHOUT
 * ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
 *
 * usd-brep-import.cpp -- construct live SMLib 10 SmBrep* objects directly
 * from flat OpenUSD omniSolid BrepArray topology and geometry arrays via
 * SmBrepData and SmBrep::MakeTopologyFromData(), with zero OpenUSD headers
 * or libraries.
 *
 * Portions of the BrepArray-to-SmBrepData reconstruction logic (multi-brep
 * span accumulation, STEP-to-NURBS analytic face domain conversion, cone
 * negative semi-angle normalization, radial edgeuse list encoding, NURBS
 * clamping/reparameterization, and world-transform application) are adapted
 * from source/BREP_SM_USD/src/SmuConvert.cpp,
 * source/BREP_USD_DATA/src/UsdBrepArrayData.cpp, and
 * source/SM_API_USD/src/SmApiUsd.cpp in NVIDIA's open-source usd-brep
 * (Copyright (c) 2020-2026 NVIDIA CORPORATION & AFFILIATES, Apache License,
 * Version 2.0; see ../NOTICE).
 */

#include <SmSmlibAll.h>
#include <SmBrepData.h>
#include <SmPlane.h>
#include <SmSphere.h>
#include <SmCylinder.h>
#include <SmCone.h>
#include <SmTorus.h>
#include <SmLine.h>
#include <SmCircle.h>
#include <SmEllipse.h>
#include <SmBSplineCurve.h>
#include <SmBSplineSurface.h>
#include <nurbs.h>
#include <SmNurbsSrf.h>

#include <cmath>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <vector>

namespace {

static constexpr uint32_t kUsdNoObjectIndex = 9999999u;
static constexpr uint32_t kSmNoObjectIndex  = static_cast<uint32_t>(SM_NO_OBJECT);

static double usdRadiansToSMLibDegrees(double radians) {
    const double deg = SM_RAD2DEG(radians);
    static constexpr double kSnapTolDeg = 1.0e-7;
    for (int q = -4; q <= 4; ++q) {
        const double boundary = 90.0 * static_cast<double>(q);
        if (std::fabs(deg - boundary) <= kSnapTolDeg) {
            return boundary;
        }
    }
    return deg;
}

enum GendlUsdBrepImportArrayId : int {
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
    ARR_SURF_NURB_VVERTEX_COUNT       = 72,

    ARR_EDGE_LINE_ORIGIN              = 73,
    ARR_EDGE_LINE_DIRECTION           = 74,
    ARR_EDGE_CIRCLE_CENTER            = 75,
    ARR_EDGE_CIRCLE_AXIS              = 76,
    ARR_EDGE_CIRCLE_REFDIR            = 77,
    ARR_EDGE_CIRCLE_RADIUS            = 78,
    ARR_EDGE_ELLIPSE_CENTER           = 79,
    ARR_EDGE_ELLIPSE_AXIS             = 80,
    ARR_EDGE_ELLIPSE_REFDIR           = 81,
    ARR_EDGE_ELLIPSE_XRADIUS          = 82,
    ARR_EDGE_ELLIPSE_YRADIUS          = 83,

    ARR_WIRE_LINE_ORIGIN              = 84,
    ARR_WIRE_LINE_DIRECTION           = 85,
    ARR_WIRE_CIRCLE_CENTER            = 86,
    ARR_WIRE_CIRCLE_AXIS              = 87,
    ARR_WIRE_CIRCLE_REFDIR            = 88,
    ARR_WIRE_CIRCLE_RADIUS            = 89,
    ARR_WIRE_ELLIPSE_CENTER           = 90,
    ARR_WIRE_ELLIPSE_AXIS             = 91,
    ARR_WIRE_ELLIPSE_REFDIR           = 92,
    ARR_WIRE_ELLIPSE_XRADIUS          = 93,
    ARR_WIRE_ELLIPSE_YRADIUS          = 94
};

enum SurfaceTypeCode : int32_t {
    SURF_NURB     = 0,
    SURF_PLANE    = 1,
    SURF_CYLINDER = 2,
    SURF_CONE     = 3,
    SURF_SPHERE   = 4,
    SURF_TORUS    = 5
};

enum CurveTypeCode : int32_t {
    CURVE_NURB    = 0,
    CURVE_LINE    = 1,
    CURVE_CIRCLE  = 2,
    CURVE_ELLIPSE = 3
};

struct ImportBrepArrays {
    std::vector<double>   brepIntersectTol3d;
    std::vector<double>   brepExtent;
    std::vector<uint32_t> brepRegionCount;

    std::vector<uint32_t> regionShellCount;
    std::vector<int32_t>  regionType; // 0=voidRegion, 1=solidRegion

    std::vector<uint32_t> shellFaceuseCount;
    std::vector<uint32_t> shellWireEdgeCount;
    std::vector<int32_t>  shellPointType; // 0=none, 1=BrepPointAPI
    std::vector<double>   shellPointPositions; // 3/pt

    std::vector<uint32_t> faceuseFaceIndex;
    std::vector<int32_t>  faceuseOrientationType; // 0=opposite, 1=same

    std::vector<uint32_t> faceLoopCount;
    std::vector<int32_t>  faceSurfaceType;
    std::vector<int32_t>  faceTrimType; // 0=general, 1=rectangular
    std::vector<double>   faceRange; // 4/face: umin, vmin, umax, vmax

    std::vector<uint32_t> loopEdgeuseCount;
    std::vector<uint32_t> loopVertexIndex;

    std::vector<uint32_t> edgeuseEdgeIndex;
    std::vector<int32_t>  edgeuseOrientationType; // 0=opposite, 1=same
    std::vector<uint32_t> edgeuseNextRadialEUIndex;
    std::vector<int32_t>  edgeuseThisRadialEntry; // 0=bottomEntry, 1=topEntry

    std::vector<int32_t>  edgeCurveType;
    std::vector<double>   edgeRange; // 2/edge
    std::vector<int32_t>  edgeVertexIndices; // 2/edge

    std::vector<int32_t>  wireEdgeCurveType;
    std::vector<double>   wireEdgeRange; // 2/wireEdge
    std::vector<int32_t>  wireEdgeVertexIndices; // 2/wireEdge

    std::vector<int32_t>  vertexPointType; // 0=none, 1=BrepPointAPI
    std::vector<double>   vertexPointPositions; // 3/vertex

    std::vector<double>   edgeNurbCVs; // 3/cv
    std::vector<double>   edgeNurbWeights;
    std::vector<double>   edgeNurbKnots;
    std::vector<uint32_t> edgeNurbOrder;
    std::vector<uint32_t> edgeNurbVertexCount;

    std::vector<double>   wireEdgeNurbCVs;
    std::vector<double>   wireEdgeNurbWeights;
    std::vector<double>   wireEdgeNurbKnots;
    std::vector<uint32_t> wireEdgeNurbOrder;
    std::vector<uint32_t> wireEdgeNurbVertexCount;

    std::vector<double>   uvNurbCVs; // 2/cv
    std::vector<double>   uvNurbWeights;
    std::vector<double>   uvNurbKnots;
    std::vector<uint32_t> uvNurbOrder;
    std::vector<uint32_t> uvNurbVertexCount;

    std::vector<double>   surfPlaneOrigin, surfPlaneAxis, surfPlaneRefDir;
    std::vector<double>   surfCylOrigin, surfCylAxis, surfCylRefDir, surfCylRadius;
    std::vector<double>   surfConeOrigin, surfConeAxis, surfConeRefDir, surfConeRadius, surfConeSemiAngle;
    std::vector<double>   surfSphCenter, surfSphAxis, surfSphRefDir, surfSphRadius;
    std::vector<double>   surfTorOrigin, surfTorAxis, surfTorRefDir, surfTorMajorRadius, surfTorMinorRadius;

    std::vector<double>   surfNurbCVs; // 3/cv
    std::vector<double>   surfNurbWeights;
    std::vector<double>   surfNurbUKnots;
    std::vector<double>   surfNurbVKnots;
    std::vector<uint32_t> surfNurbUOrder;
    std::vector<uint32_t> surfNurbVOrder;
    std::vector<uint32_t> surfNurbUVertexCount;
    std::vector<uint32_t> surfNurbVVertexCount;

    std::vector<double>   edgeLineOrigin, edgeLineDirection;
    std::vector<double>   edgeCircleCenter, edgeCircleAxis, edgeCircleRefDir, edgeCircleRadius;
    std::vector<double>   edgeEllipseCenter, edgeEllipseAxis, edgeEllipseRefDir, edgeEllipseXRadius, edgeEllipseYRadius;

    std::vector<double>   wireLineOrigin, wireLineDirection;
    std::vector<double>   wireCircleCenter, wireCircleAxis, wireCircleRefDir, wireCircleRadius;
    std::vector<double>   wireEllipseCenter, wireEllipseAxis, wireEllipseRefDir, wireEllipseXRadius, wireEllipseYRadius;

    bool isPointShell(size_t iGlobalShell) const {
        if (iGlobalShell >= shellFaceuseCount.size() ||
            iGlobalShell >= shellWireEdgeCount.size() ||
            iGlobalShell >= shellPointType.size()) {
            return false;
        }
        return shellFaceuseCount[iGlobalShell] == 0 &&
               shellWireEdgeCount[iGlobalShell] == 0 &&
               shellPointType[iGlobalShell] == 1;
    }
};

struct BrepSpans {
    uint32_t regionStart = 0, regionCount = 0;
    uint32_t shellStart = 0, shellCount = 0;
    uint32_t shellPointStart = 0, shellPointCount = 0;
    uint32_t shellVertexCount = 0;
    uint32_t faceuseStart = 0, faceuseCount = 0;
    uint32_t faceStart = 0, faceCount = 0;
    uint32_t loopStart = 0, loopCount = 0;
    uint32_t edgeuseStart = 0, edgeuseCount = 0;
    uint32_t edgeStart = 0, edgeCount = 0;
    uint32_t wireEdgeStart = 0, wireEdgeCount = 0;
    uint32_t vertexStart = 0, vertexCount = 0;

    uint32_t planeStart = 0, planeCount = 0;
    uint32_t cylStart = 0, cylCount = 0;
    uint32_t coneStart = 0, coneCount = 0;
    uint32_t sphStart = 0, sphCount = 0;
    uint32_t torStart = 0, torCount = 0;
    uint32_t surfNurbStart = 0, surfNurbCount = 0;
    size_t   surfNurbCVStart = 0, surfNurbCVCount = 0;
    size_t   surfNurbUKnotStart = 0, surfNurbUKnotCount = 0;
    size_t   surfNurbVKnotStart = 0, surfNurbVKnotCount = 0;

    uint32_t edgeNurbStart = 0, edgeNurbCount = 0;
    size_t   edgeNurbCVStart = 0, edgeNurbCVCount = 0;
    size_t   edgeNurbKnotStart = 0, edgeNurbKnotCount = 0;
    uint32_t edgeLineStart = 0, edgeLineCount = 0;
    uint32_t edgeCircleStart = 0, edgeCircleCount = 0;
    uint32_t edgeEllipseStart = 0, edgeEllipseCount = 0;

    uint32_t wireNurbStart = 0, wireNurbCount = 0;
    size_t   wireNurbCVStart = 0, wireNurbCVCount = 0;
    size_t   wireNurbKnotStart = 0, wireNurbKnotCount = 0;
    uint32_t wireLineStart = 0, wireLineCount = 0;
    uint32_t wireCircleStart = 0, wireCircleCount = 0;
    uint32_t wireEllipseStart = 0, wireEllipseCount = 0;

    size_t   uvNurbCVStart = 0, uvNurbCVCount = 0;
    size_t   uvNurbKnotStart = 0, uvNurbKnotCount = 0;

    void advanceStartsAndClearCounts() {
        regionStart += regionCount; regionCount = 0;
        shellStart += shellCount; shellCount = 0;
        shellPointStart += shellPointCount; shellPointCount = 0;
        shellVertexCount = 0;
        faceuseStart += faceuseCount; faceuseCount = 0;
        faceStart += faceCount; faceCount = 0;
        loopStart += loopCount; loopCount = 0;
        edgeuseStart += edgeuseCount; edgeuseCount = 0;
        edgeStart += edgeCount; edgeCount = 0;
        wireEdgeStart += wireEdgeCount; wireEdgeCount = 0;
        vertexStart += vertexCount; vertexCount = 0;

        planeStart += planeCount; planeCount = 0;
        cylStart += cylCount; cylCount = 0;
        coneStart += coneCount; coneCount = 0;
        sphStart += sphCount; sphCount = 0;
        torStart += torCount; torCount = 0;
        surfNurbStart += surfNurbCount; surfNurbCount = 0;
        surfNurbCVStart += surfNurbCVCount; surfNurbCVCount = 0;
        surfNurbUKnotStart += surfNurbUKnotCount; surfNurbUKnotCount = 0;
        surfNurbVKnotStart += surfNurbVKnotCount; surfNurbVKnotCount = 0;

        edgeNurbStart += edgeNurbCount; edgeNurbCount = 0;
        edgeNurbCVStart += edgeNurbCVCount; edgeNurbCVCount = 0;
        edgeNurbKnotStart += edgeNurbKnotCount; edgeNurbKnotCount = 0;
        edgeLineStart += edgeLineCount; edgeLineCount = 0;
        edgeCircleStart += edgeCircleCount; edgeCircleCount = 0;
        edgeEllipseStart += edgeEllipseCount; edgeEllipseCount = 0;

        wireNurbStart += wireNurbCount; wireNurbCount = 0;
        wireNurbCVStart += wireNurbCVCount; wireNurbCVCount = 0;
        wireNurbKnotStart += wireNurbKnotCount; wireNurbKnotCount = 0;
        wireLineStart += wireLineCount; wireLineCount = 0;
        wireCircleStart += wireCircleCount; wireCircleCount = 0;
        wireEllipseStart += wireEllipseCount; wireEllipseCount = 0;

        uvNurbCVStart += uvNurbCVCount; uvNurbCVCount = 0;
        uvNurbKnotStart += uvNurbKnotCount; uvNurbKnotCount = 0;
    }
};

static bool computeSpansForBrep(const ImportBrepArrays& a, uint32_t targetBrepIndex, BrepSpans& sp) {
    if (targetBrepIndex >= a.brepRegionCount.size()) {
        return false;
    }
    sp = BrepSpans{};
    const bool hasUv = (a.uvNurbOrder.size() == a.edgeuseEdgeIndex.size() &&
                        a.uvNurbVertexCount.size() == a.edgeuseEdgeIndex.size());

    for (uint32_t bi = 0; bi <= targetBrepIndex; ++bi) {
        sp.regionCount = a.brepRegionCount[bi];
        if (static_cast<size_t>(sp.regionStart) + sp.regionCount > a.regionShellCount.size()) {
            return false;
        }
        for (uint32_t i = 0; i < sp.regionCount; ++i) {
            sp.shellCount += a.regionShellCount[sp.regionStart + i];
        }
        if (static_cast<size_t>(sp.shellStart) + sp.shellCount > a.shellFaceuseCount.size() ||
            static_cast<size_t>(sp.shellStart) + sp.shellCount > a.shellWireEdgeCount.size()) {
            return false;
        }
        for (uint32_t i = 0; i < sp.shellCount; ++i) {
            const uint32_t gi = sp.shellStart + i;
            sp.faceuseCount += a.shellFaceuseCount[gi];
            sp.wireEdgeCount += a.shellWireEdgeCount[gi];
            if (a.isPointShell(gi)) {
                sp.shellVertexCount++;
                sp.shellPointCount++;
            }
        }
        if (sp.faceuseCount % 2 != 0) {
            return false;
        }
        sp.faceCount = sp.faceuseCount / 2;
        if (static_cast<size_t>(sp.faceStart) + sp.faceCount > a.faceLoopCount.size() ||
            static_cast<size_t>(sp.faceStart) + sp.faceCount > a.faceSurfaceType.size()) {
            return false;
        }
        for (uint32_t i = 0; i < sp.faceCount; ++i) {
            const uint32_t gi = sp.faceStart + i;
            sp.loopCount += a.faceLoopCount[gi];
            switch (a.faceSurfaceType[gi]) {
            case SURF_NURB: {
                const uint32_t ni = sp.surfNurbStart + sp.surfNurbCount;
                if (ni >= a.surfNurbUVertexCount.size() || ni >= a.surfNurbVVertexCount.size() ||
                    ni >= a.surfNurbUOrder.size() || ni >= a.surfNurbVOrder.size()) {
                    return false;
                }
                const size_t uc = a.surfNurbUVertexCount[ni];
                const size_t vc = a.surfNurbVVertexCount[ni];
                const size_t uo = a.surfNurbUOrder[ni];
                const size_t vo = a.surfNurbVOrder[ni];
                sp.surfNurbCount++;
                sp.surfNurbCVCount += uc * vc;
                sp.surfNurbUKnotCount += uc + uo;
                sp.surfNurbVKnotCount += vc + vo;
                break;
            }
            case SURF_PLANE:    sp.planeCount++; break;
            case SURF_CYLINDER: sp.cylCount++;   break;
            case SURF_CONE:     sp.coneCount++;  break;
            case SURF_SPHERE:   sp.sphCount++;   break;
            case SURF_TORUS:    sp.torCount++;   break;
            default: return false;
            }
        }

        if (static_cast<size_t>(sp.loopStart) + sp.loopCount > a.loopEdgeuseCount.size()) {
            return false;
        }
        for (uint32_t i = 0; i < sp.loopCount; ++i) {
            const uint32_t gi = sp.loopStart + i;
            sp.edgeuseCount += a.loopEdgeuseCount[gi];
        }

        if (static_cast<size_t>(sp.edgeuseStart) + sp.edgeuseCount > a.edgeuseEdgeIndex.size()) {
            return false;
        }
        // Determine unique edge count for this brep from edgeuse:edgeIndex
        std::vector<uint8_t> edgeSeen(a.edgeCurveType.size(), 0);
        for (uint32_t i = 0; i < sp.edgeuseCount; ++i) {
            const uint32_t gi = sp.edgeuseStart + i;
            const uint32_t ge = a.edgeuseEdgeIndex[gi];
            if (ge < sp.edgeStart || ge >= a.edgeCurveType.size()) {
                return false;
            }
            if (!edgeSeen[ge]) {
                edgeSeen[ge] = 1;
                sp.edgeCount++;
            }
            if (hasUv) {
                const size_t vc = a.uvNurbVertexCount[gi];
                const size_t ord = a.uvNurbOrder[gi];
                sp.uvNurbCVCount += vc;
                sp.uvNurbKnotCount += vc + ord;
            }
        }

        if (static_cast<size_t>(sp.edgeStart) + sp.edgeCount > a.edgeCurveType.size() ||
            2 * static_cast<size_t>(sp.edgeStart + sp.edgeCount) > a.edgeVertexIndices.size()) {
            return false;
        }
        if (static_cast<size_t>(sp.wireEdgeStart) + sp.wireEdgeCount > a.wireEdgeCurveType.size() ||
            2 * static_cast<size_t>(sp.wireEdgeStart + sp.wireEdgeCount) > a.wireEdgeVertexIndices.size()) {
            return false;
        }

        const size_t totalVerts = a.vertexPointPositions.size() / 3;
        std::vector<uint8_t> vertSeen(totalVerts, 0);
        auto markVert = [&](int32_t gv) -> bool {
            if (gv < 0 || static_cast<uint32_t>(gv) < sp.vertexStart ||
                static_cast<size_t>(gv) >= totalVerts) {
                return false;
            }
            if (!vertSeen[static_cast<size_t>(gv)]) {
                vertSeen[static_cast<size_t>(gv)] = 1;
                sp.vertexCount++;
            }
            return true;
        };

        for (uint32_t i = 0; i < sp.loopCount; ++i) {
            const uint32_t gi = sp.loopStart + i;
            if (a.loopEdgeuseCount[gi] == 0) {
                if (gi >= a.loopVertexIndex.size()) return false;
                const uint32_t lv = a.loopVertexIndex[gi];
                if (lv == kUsdNoObjectIndex || lv == kSmNoObjectIndex) return false;
                if (!markVert(static_cast<int32_t>(lv))) return false;
            }
        }

        for (uint32_t i = 0; i < sp.edgeCount; ++i) {
            const uint32_t gi = sp.edgeStart + i;
            if (!markVert(a.edgeVertexIndices[2 * gi]) ||
                !markVert(a.edgeVertexIndices[2 * gi + 1])) {
                return false;
            }
            switch (a.edgeCurveType[gi]) {
            case CURVE_NURB: {
                const uint32_t ni = sp.edgeNurbStart + sp.edgeNurbCount;
                if (ni >= a.edgeNurbVertexCount.size() || ni >= a.edgeNurbOrder.size()) return false;
                const size_t vc = a.edgeNurbVertexCount[ni];
                const size_t ord = a.edgeNurbOrder[ni];
                sp.edgeNurbCount++;
                sp.edgeNurbCVCount += vc;
                sp.edgeNurbKnotCount += vc + ord;
                break;
            }
            case CURVE_LINE:    sp.edgeLineCount++; break;
            case CURVE_CIRCLE:  sp.edgeCircleCount++; break;
            case CURVE_ELLIPSE: sp.edgeEllipseCount++; break;
            default: return false;
            }
        }

        for (uint32_t i = 0; i < sp.wireEdgeCount; ++i) {
            const uint32_t gi = sp.wireEdgeStart + i;
            if (!markVert(a.wireEdgeVertexIndices[2 * gi]) ||
                !markVert(a.wireEdgeVertexIndices[2 * gi + 1])) {
                return false;
            }
            switch (a.wireEdgeCurveType[gi]) {
            case CURVE_NURB: {
                const uint32_t ni = sp.wireNurbStart + sp.wireNurbCount;
                if (ni >= a.wireEdgeNurbVertexCount.size() || ni >= a.wireEdgeNurbOrder.size()) return false;
                const size_t vc = a.wireEdgeNurbVertexCount[ni];
                const size_t ord = a.wireEdgeNurbOrder[ni];
                sp.wireNurbCount++;
                sp.wireNurbCVCount += vc;
                sp.wireNurbKnotCount += vc + ord;
                break;
            }
            case CURVE_LINE:    sp.wireLineCount++; break;
            case CURVE_CIRCLE:  sp.wireCircleCount++; break;
            case CURVE_ELLIPSE: sp.wireEllipseCount++; break;
            default: return false;
            }
        }

        if (bi < targetBrepIndex) {
            sp.advanceStartsAndClearCounts();
        }
    }
    return true;
}

static bool isFlatKnotVectorClamped(const SmTArray<double>& knots, uint32_t deg) {
    const uint32_t n = knots.GetSize();
    if (n < 2 || deg > (n - 2) / 2) return false;
    for (uint32_t i = 1; i <= deg; ++i) {
        if (knots[i] != knots[0] || knots[n - 1 - i] != knots[n - 1]) return false;
    }
    return true;
}

static void compressFlatKnots(const SmTArray<double>& knots,
                              SmTArray<double>& uniqueKnots,
                              SmTArray<ULONG>& mults) {
    uniqueKnots.SetSize(0);
    mults.SetSize(0);
    for (uint32_t i = 0; i < knots.GetSize(); ++i) {
        const double k = knots[i];
        if (uniqueKnots.GetSize() > 0 && uniqueKnots[uniqueKnots.GetSize() - 1] == k) {
            mults[mults.GetSize() - 1] += 1;
        } else {
            uniqueKnots.Add(k);
            mults.Add(1);
        }
    }
}

static SmBSplineCurve* createCurveFromArrays(const SmContext& ctx,
                                             const SmTArray<SmPoint3d>& cpts,
                                             const SmTArray<double>& weights,
                                             const SmTArray<double>& knots,
                                             uint32_t deg,
                                             uint32_t dim) {
    const uint32_t nKnots = knots.GetSize();
    const uint32_t nCPts = cpts.GetSize();
    if (deg < 1 || deg > NL_MAXDEG || nCPts <= deg || nKnots != nCPts + deg + 1) {
        return nullptr;
    }
    if (!isFlatKnotVectorClamped(knots, deg)) {
        SmTArray<double> uk;
        SmTArray<ULONG> mults;
        compressFlatKnots(knots, uk, mults);
        SmBSplineCurve* clamped = nullptr;
        SmStatus st = SmBSplineCurve::CreateCanonical(
            ctx, dim, deg, cpts, SM_CF_UNSPECIFIED,
            mults, uk, SM_KT_UNSPECIFIED, &weights, nullptr, clamped);
        return (st == SM_SUCCESS) ? clamped : nullptr;
    }

    gw_CURVE* cur = sm_AllocateNurbCurve(nCPts - 1, static_cast<gw_DEGREE>(deg), nKnots - 1);
    if (!cur) return nullptr;

    gw_CPOINT* Pw = nullptr;
    gw_REAL* U = nullptr;
    N_CrvGetCPtsAndKnots(cur, &Pw, &U);

    for (uint32_t i = 0; i < nCPts; ++i) {
        const SmPoint3d p = cpts[i];
        const double w = weights[i];
        if (dim == 3) {
            if (w == 1.0) N_CPtFromWxWyWz(p.x, p.y, p.z, 1.0, &Pw[i]);
            else          N_CPtFromWxWyWz(w * p.x, w * p.y, w * p.z, w, &Pw[i]);
        } else {
            if (w == 1.0) N_CPtFromWxWyWz(p.x, p.y, NL_NOZ, 1.0, &Pw[i]);
            else          N_CPtFromWxWyWz(w * p.x, w * p.y, NL_NOZ, w, &Pw[i]);
        }
    }
    for (uint32_t i = 0; i < nKnots; ++i) {
        U[i] = knots[i];
    }

    SmBSplineCurve* smCrv = new (ctx) SmBSplineCurve(dim);
    const SmStatus st = smCrv->SetFromGwNurb(0, cur);
    smos_Free(cur);
    if (st != SM_SUCCESS) {
        delete smCrv;
        return nullptr;
    }
    return smCrv;
}

static SmBSplineSurface* createSurfaceFromArrays(const SmContext& ctx,
                                                 const SmTArray<SmPoint3d>& cpts,
                                                 const SmTArray<double>& weights,
                                                 const SmTArray<double>& uKnots,
                                                 const SmTArray<double>& vKnots,
                                                 uint32_t uDeg,
                                                 uint32_t vDeg) {
    const uint32_t nUK = uKnots.GetSize();
    const uint32_t nVK = vKnots.GetSize();
    if (uDeg < 1 || uDeg > NL_MAXDEG || vDeg < 1 || vDeg > NL_MAXDEG) return nullptr;
    if (nUK <= uDeg + 1 || nVK <= vDeg + 1) return nullptr;
    const uint32_t nU = nUK - uDeg - 1;
    const uint32_t nV = nVK - vDeg - 1;
    if (nU <= uDeg || nV <= vDeg || cpts.GetSize() != nU * nV) return nullptr;

    if (!isFlatKnotVectorClamped(uKnots, uDeg) || !isFlatKnotVectorClamped(vKnots, vDeg)) {
        SmTArray<double> uuk, vuk;
        SmTArray<ULONG> um, vm;
        compressFlatKnots(uKnots, uuk, um);
        compressFlatKnots(vKnots, vuk, vm);
        SmBSplineSurface* clamped = nullptr;
        SmStatus st = SmBSplineSurface::CreateCanonical(
            ctx, uDeg, vDeg, cpts, SM_SF_UNSPECIFIED,
            um, vm, uuk, vuk, SM_KT_UNSPECIFIED, &weights, nullptr, clamped);
        return (st == SM_SUCCESS) ? clamped : nullptr;
    }

    gw_SURFACE* sur = sm_AllocateNurbSurface(nU - 1, nV - 1, uDeg, vDeg, nUK - 1, nVK - 1);
    if (!sur) return nullptr;

    gw_CPOINT** Pw = nullptr;
    gw_REAL* U = nullptr;
    gw_REAL* V = nullptr;
    N_SrfGetCPtsAndKnots(sur, &Pw, &U, &V);

    for (uint32_t i = 0, idx = 0; i < nU; ++i) {
        for (uint32_t j = 0; j < nV; ++j, ++idx) {
            const SmPoint3d p = cpts[idx];
            const double w = weights[idx];
            N_CPtFromWxWyWz(w * p.x, w * p.y, w * p.z, w, &Pw[i][j]);
        }
    }
    for (uint32_t i = 0; i < nUK; ++i) U[i] = uKnots[i];
    for (uint32_t i = 0; i < nVK; ++i) V[i] = vKnots[i];

    return new (ctx) SmBSplineSurface(sur, FALSE, &ctx);
}

static SmBSplineCurve* create3dNurbCurve(const SmContext& ctx,
                                         const std::vector<double>& cvs,
                                         const std::vector<double>& weights,
                                         const std::vector<double>& knots,
                                         const std::vector<uint32_t>& orders,
                                         const std::vector<uint32_t>& vcounts,
                                         uint32_t& nurbIdx,
                                         size_t& cvStart,
                                         size_t& knotStart) {
    if (nurbIdx >= orders.size() || nurbIdx >= vcounts.size()) return nullptr;
    const uint32_t ord = orders[nurbIdx];
    const uint32_t vc = vcounts[nurbIdx];
    if (ord < 2 || ord > NL_MAXDEG + 1) return nullptr;
    const uint32_t deg = ord - 1;
    if (vc <= deg) return nullptr;
    const size_t kc = static_cast<size_t>(vc) + deg + 1;
    const size_t totalCVs = cvs.size() / 3;
    if (cvStart + vc > totalCVs || knotStart + kc > knots.size()) return nullptr;

    SmTArray<SmPoint3d> sCPts(vc);
    SmTArray<double> sWeights(vc);
    SmTArray<double> sKnots(static_cast<ULONG>(kc));

    const bool hasWeights = (weights.size() == totalCVs);
    for (uint32_t i = 0; i < vc; ++i) {
        const size_t p = (cvStart + i) * 3;
        sCPts.Add(SmPoint3d(cvs[p], cvs[p + 1], cvs[p + 2]));
        sWeights.Add(hasWeights ? weights[cvStart + i] : 1.0);
    }
    for (size_t i = 0; i < kc; ++i) {
        sKnots.Add(knots[knotStart + i]);
    }

    SmBSplineCurve* crv = createCurveFromArrays(ctx, sCPts, sWeights, sKnots, deg, 3);
    nurbIdx++;
    cvStart += vc;
    knotStart += kc;
    return crv;
}

static SmBSplineCurve* create2dUvCurve(const SmContext& ctx,
                                       const ImportBrepArrays& a,
                                       uint32_t iGlobalEU,
                                       int32_t faceSurfaceType,
                                       SmBoolean bSameOrient,
                                       size_t& cvStart,
                                       size_t& knotStart) {
    if (iGlobalEU >= a.uvNurbOrder.size() || iGlobalEU >= a.uvNurbVertexCount.size()) {
        return nullptr;
    }
    const uint64_t ord = a.uvNurbOrder[iGlobalEU];
    const uint64_t vc = a.uvNurbVertexCount[iGlobalEU];
    const size_t totalCVs = a.uvNurbCVs.size() / 2;

    auto advance = [&]() {
        const uint64_t cvEnd = cvStart + vc;
        cvStart = (cvEnd < totalCVs) ? static_cast<size_t>(cvEnd) : totalCVs;
        const uint64_t kEnd = knotStart + vc + ord;
        knotStart = (kEnd < a.uvNurbKnots.size()) ? static_cast<size_t>(kEnd) : a.uvNurbKnots.size();
    };

    if (ord == 0 && vc == 0) return nullptr;
    if (ord < 2 || ord > NL_MAXDEG + 1 || vc == 0) {
        advance();
        return nullptr;
    }
    const uint32_t deg = static_cast<uint32_t>(ord - 1);
    const uint32_t vCount = static_cast<uint32_t>(vc);
    const size_t kCount = static_cast<size_t>(vCount) + deg + 1;

    if (cvStart + vCount > totalCVs || knotStart + kCount > a.uvNurbKnots.size()) {
        advance();
        return nullptr;
    }
    // Only NURBS faces use authored UV trim curves; analytic faces regenerate trims from 3D edges
    if (faceSurfaceType != SURF_NURB) {
        advance();
        return nullptr;
    }

    const uint32_t iGlobalEdge = a.edgeuseEdgeIndex[iGlobalEU];
    if (iGlobalEdge >= a.edgeCurveType.size() ||
        2 * static_cast<size_t>(iGlobalEdge) + 1 >= a.edgeRange.size()) {
        advance();
        return nullptr;
    }
    double tMin = a.edgeRange[2 * static_cast<size_t>(iGlobalEdge)];
    double tMax = a.edgeRange[2 * static_cast<size_t>(iGlobalEdge) + 1];
    if (a.edgeCurveType[iGlobalEdge] == CURVE_CIRCLE ||
        a.edgeCurveType[iGlobalEdge] == CURVE_ELLIPSE) {
        tMin = usdRadiansToSMLibDegrees(tMin);
        tMax = usdRadiansToSMLibDegrees(tMax);
    }
    const double sMin = a.uvNurbKnots[knotStart + deg];
    const double sMax = a.uvNurbKnots[knotStart + vCount];
    if (!std::isfinite(sMin) || !std::isfinite(sMax) || sMax <= sMin ||
        !std::isfinite(tMin) || !std::isfinite(tMax) || tMax <= tMin) {
        advance();
        return nullptr;
    }

    SmTArray<SmPoint3d> sCPts(vCount);
    SmTArray<double> sWeights(vCount);
    SmTArray<double> sKnots(static_cast<ULONG>(kCount));
    const bool hasWeights = (a.uvNurbWeights.size() == totalCVs);
    for (uint32_t i = 0; i < vCount; ++i) {
        const size_t srcIdx = cvStart + (bSameOrient ? i : (vCount - 1 - i));
        sCPts.Add(SmPoint3d(a.uvNurbCVs[2 * srcIdx], a.uvNurbCVs[2 * srcIdx + 1], 0.0));
        sWeights.Add(hasWeights ? a.uvNurbWeights[srcIdx] : 1.0);
    }
    const double scale = (tMax - tMin) / (sMax - sMin);
    for (size_t i = 0; i < kCount; ++i) {
        const double sk = bSameOrient
            ? a.uvNurbKnots[knotStart + i]
            : (sMin + sMax - a.uvNurbKnots[knotStart + kCount - 1 - i]);
        sKnots.Add(tMin + (sk - sMin) * scale);
    }

    SmBSplineCurve* crv = createCurveFromArrays(ctx, sCPts, sWeights, sKnots, deg, 2);
    advance();
    return crv;
}

static SmBSplineSurface* createNurbSurface(const SmContext& ctx,
                                           const ImportBrepArrays& a,
                                           uint32_t& surfIdx,
                                           size_t& cvStart,
                                           size_t& uKnotStart,
                                           size_t& vKnotStart) {
    if (surfIdx >= a.surfNurbUOrder.size() || surfIdx >= a.surfNurbVOrder.size() ||
        surfIdx >= a.surfNurbUVertexCount.size() || surfIdx >= a.surfNurbVVertexCount.size()) {
        return nullptr;
    }
    const uint32_t uOrd = a.surfNurbUOrder[surfIdx];
    const uint32_t vOrd = a.surfNurbVOrder[surfIdx];
    if (uOrd < 2 || uOrd > NL_MAXDEG + 1 || vOrd < 2 || vOrd > NL_MAXDEG + 1) return nullptr;
    const uint32_t uDeg = uOrd - 1;
    const uint32_t vDeg = vOrd - 1;
    const uint32_t nU = a.surfNurbUVertexCount[surfIdx];
    const uint32_t nV = a.surfNurbVVertexCount[surfIdx];
    if (nU <= uDeg || nV <= vDeg) return nullptr;
    const size_t nCPts = static_cast<size_t>(nU) * nV;
    const size_t nUK = static_cast<size_t>(nU) + uDeg + 1;
    const size_t nVK = static_cast<size_t>(nV) + vDeg + 1;
    const size_t totalCVs = a.surfNurbCVs.size() / 3;
    if (cvStart + nCPts > totalCVs ||
        uKnotStart + nUK > a.surfNurbUKnots.size() ||
        vKnotStart + nVK > a.surfNurbVKnots.size()) {
        return nullptr;
    }

    SmTArray<SmPoint3d> sCPts(static_cast<ULONG>(nCPts));
    SmTArray<double> sWeights(static_cast<ULONG>(nCPts));
    SmTArray<double> sUK(static_cast<ULONG>(nUK));
    SmTArray<double> sVK(static_cast<ULONG>(nVK));
    const bool hasWeights = (a.surfNurbWeights.size() == totalCVs);
    for (size_t i = 0; i < nCPts; ++i) {
        const size_t p = (cvStart + i) * 3;
        sCPts.Add(SmPoint3d(a.surfNurbCVs[p], a.surfNurbCVs[p + 1], a.surfNurbCVs[p + 2]));
        sWeights.Add(hasWeights ? a.surfNurbWeights[cvStart + i] : 1.0);
    }
    for (size_t i = 0; i < nUK; ++i) sUK.Add(a.surfNurbUKnots[uKnotStart + i]);
    for (size_t i = 0; i < nVK; ++i) sVK.Add(a.surfNurbVKnots[vKnotStart + i]);

    SmBSplineSurface* srf = createSurfaceFromArrays(ctx, sCPts, sWeights, sUK, sVK, uDeg, vDeg);
    surfIdx++;
    cvStart += nCPts;
    uKnotStart += nUK;
    vKnotStart += nVK;
    return srf;
}

static bool isIdentityMatrix4x4(const double* m) {
    if (!m) return true;
    for (int r = 0; r < 4; ++r) {
        for (int c = 0; c < 4; ++c) {
            const double expected = (r == c) ? 1.0 : 0.0;
            if (std::fabs(m[r * 4 + c] - expected) > 1e-14) return false;
        }
    }
    return true;
}

static SmStatus buildOneBrep(const SmContext& ctx,
                             const ImportBrepArrays& a,
                             uint32_t brepIndex,
                             bool bHeal,
                             const double* xform16,
                             SmBrep*& outBrep) {
    outBrep = nullptr;
    BrepSpans sp;
    if (!computeSpansForBrep(a, brepIndex, sp)) {
        return SM_ERR_INVALID_INPUT;
    }

    const double tolVal = (brepIndex < a.brepIntersectTol3d.size() && a.brepIntersectTol3d[brepIndex] > 0.0)
                              ? a.brepIntersectTol3d[brepIndex]
                              : 2e-5;
    SmXSectTol3d sXSectTol3d(tolVal);
    SmZoneTol3d sZoneTol3d = SmTol::GetZoneTol3d(sXSectTol3d);
    SmApproxTol3d sApproxTol3d = SmTol::GetApproxTol3d(sXSectTol3d);

    SmBrepData* pData = new (ctx) SmBrepData(FALSE, SM_DS_USD);
    SmObjDelete cleanData(pData);

    pData->m_bManifold = UNSURE;
    pData->m_sZoneTol3d = sZoneTol3d;
    pData->m_dThisModelSizeEstimate = SM_MODEL_SIZE_ESTIMATE;
    pData->m_dThisLargeSmallSizeRatio = SM_LARGE_SMALL_SIZE_RATIO;
    pData->m_sApproxTol3d = sApproxTol3d;
    pData->m_lStartRegion = 0;
    pData->m_lNumRegions = sp.regionCount;
    pData->m_vColor.Set(0.0, 0.0, 0.0);
    pData->m_bIsGeomBorrowed = FALSE;

    // 1. Regions
    pData->m_vRegions.SetSize(sp.regionCount);
    uint32_t shellOffset = 0;
    for (uint32_t iLocal = 0; iLocal < sp.regionCount; ++iLocal) {
        const uint32_t iGlobal = sp.regionStart + iLocal;
        SmRegionData& rd = pData->m_vRegions[iLocal];
        rd.ReSet();
        rd.m_lStartShell = shellOffset;
        rd.m_lNumShells = a.regionShellCount[iGlobal];
        rd.m_bIsVoidFlag = (iGlobal < a.regionType.size() && a.regionType[iGlobal] == 0) ? TRUE : FALSE;
        if (rd.m_lFlags == SM_UNDEF_ULONG) rd.m_lFlags = 0;
        if (rd.m_lUserIndex1 == SM_UNDEF_ULONG) rd.m_lUserIndex1 = 0;
        if (rd.m_lUserIndex2 == SM_UNDEF_ULONG) rd.m_lUserIndex2 = 0;
        shellOffset += rd.m_lNumShells;
    }

    // 2. Shells (+ WireEdge edgeuses + ShellVertices)
    pData->m_vShells.SetSize(sp.shellCount);
    pData->m_vEdgeuses.SetSize(sp.wireEdgeCount + sp.edgeuseCount);
    pData->m_vVertices.SetSize(sp.shellVertexCount + sp.vertexCount);

    uint32_t fuOffset = 0;
    uint32_t weOffset = 0;
    uint32_t svOffset = 0;
    for (uint32_t iLocal = 0; iLocal < sp.shellCount; ++iLocal) {
        const uint32_t iGlobal = sp.shellStart + iLocal;
        SmShellData& sd = pData->m_vShells[iLocal];
        sd.ReSet();
        const bool isPtShell = a.isPointShell(iGlobal);
        const uint32_t sType = (a.shellFaceuseCount[iGlobal] > 0) ? 0u
                             : (a.shellWireEdgeCount[iGlobal] > 0) ? 1u
                             : isPtShell ? 2u : 3u;
        sd.m_lShellType = sType;
        sd.m_lNumFaceuses = 0;
        if (sd.m_lFlags == SM_UNDEF_ULONG) sd.m_lFlags = 0;
        if (sd.m_lUserIndex1 == SM_UNDEF_ULONG) sd.m_lUserIndex1 = 0;
        if (sd.m_lUserIndex2 == SM_UNDEF_ULONG) sd.m_lUserIndex2 = 0;

        if (a.shellFaceuseCount[iGlobal] > 0) {
            sd.m_lFaceuseStart = fuOffset;
            sd.m_lNumFaceuses = a.shellFaceuseCount[iGlobal];
            fuOffset += sd.m_lNumFaceuses;
        }
        if (a.shellWireEdgeCount[iGlobal] > 0) {
            sd.m_lEdge = weOffset + sp.edgeCount;
            for (uint32_t w = 0; w < a.shellWireEdgeCount[iGlobal]; ++w) {
                SmEUData& eu = pData->m_vEdgeuses[weOffset];
                eu.ReSet();
                eu.m_lEUType = 2;
                eu.m_lEdge = sp.edgeCount + weOffset;
                eu.m_lShell = iLocal;
                eu.m_bOrientation = TRUE;
                eu.m_lFlags = 0;
                eu.m_lUserIndex1 = 0;
                eu.m_lUserIndex2 = 0;
                eu.m_lMateFlags = 0;
                eu.m_lMateUserIndex1 = 0;
                eu.m_lMateUserIndex2 = 0;
                eu.m_lUVCurve = SM_NO_OBJECT;
                weOffset++;
            }
        }
        if (sType == 2u) {
            const size_t pIdx = static_cast<size_t>(sp.shellPointStart + svOffset) * 3;
            if (pIdx + 2 >= a.shellPointPositions.size()) return SM_ERR_INVALID_INPUT;
            sd.m_lVertex = svOffset;
            SmVertexData& vd = pData->m_vVertices[svOffset];
            vd.ReSet();
            vd.m_sZoneTol3d = sZoneTol3d;
            vd.m_lFlags = 0;
            vd.m_lUserIndex1 = 0;
            vd.m_lUserIndex2 = 0;
            vd.m_vPoint.Set(a.shellPointPositions[pIdx],
                            a.shellPointPositions[pIdx + 1],
                            a.shellPointPositions[pIdx + 2]);
            svOffset++;
        }
    }

    // 3. Faceuses
    if (static_cast<size_t>(sp.faceuseStart) + sp.faceuseCount > a.faceuseFaceIndex.size() ||
        static_cast<size_t>(sp.faceuseStart) + sp.faceuseCount > a.faceuseOrientationType.size()) {
        return SM_ERR_INVALID_INPUT;
    }
    pData->m_vFaceuses.SetSize(sp.faceuseCount);
    for (uint32_t iLocal = 0; iLocal < sp.faceuseCount; ++iLocal) {
        const uint32_t iGlobal = sp.faceuseStart + iLocal;
        SmFaceuseData& fud = pData->m_vFaceuses[iLocal];
        fud.ReSet();
        const uint32_t gf = a.faceuseFaceIndex[iGlobal];
        if (gf < sp.faceStart || gf - sp.faceStart >= sp.faceCount) return SM_ERR_INVALID_INPUT;
        fud.m_lFace = gf - sp.faceStart;
        fud.m_bOrientation = (a.faceuseOrientationType[iGlobal] == 1) ? TRUE : FALSE;
        fud.m_lFlags = 0;
        fud.m_lUserIndex1 = 0;
        fud.m_lUserIndex2 = 0;
    }

    // 4. Faces & Surfaces
    if (static_cast<size_t>(sp.faceStart + sp.faceCount) * 4 > a.faceRange.size()) {
        return SM_ERR_INVALID_INPUT;
    }
    pData->m_vFaces.SetSize(sp.faceCount);
    uint32_t loopOffset = 0;
    uint32_t planeIdx = sp.planeStart;
    uint32_t cylIdx = sp.cylStart;
    uint32_t coneIdx = sp.coneStart;
    uint32_t sphIdx = sp.sphStart;
    uint32_t torIdx = sp.torStart;
    uint32_t nurbSurfIdx = sp.surfNurbStart;
    size_t   nurbSurfCV = sp.surfNurbCVStart;
    size_t   nurbSurfUK = sp.surfNurbUKnotStart;
    size_t   nurbSurfVK = sp.surfNurbVKnotStart;

    for (uint32_t iLocal = 0; iLocal < sp.faceCount; ++iLocal) {
        const uint32_t iGlobal = sp.faceStart + iLocal;
        SmFaceData& fd = pData->m_vFaces[iLocal];
        fd.ReSet();

        const int32_t surfType = a.faceSurfaceType[iGlobal];
        const SmBoolean bRect = (iGlobal < a.faceTrimType.size() && a.faceTrimType[iGlobal] == 1)
                                    ? TRUE : UNSURE;
        const size_t rOff = static_cast<size_t>(iGlobal) * 4;
        SmExtent2d sDomain(a.faceRange[rOff], a.faceRange[rOff + 1],
                           a.faceRange[rOff + 2], a.faceRange[rOff + 3]);

        if (surfType == SURF_SPHERE || surfType == SURF_TORUS) {
            sDomain = SmExtent2d(usdRadiansToSMLibDegrees(sDomain.GetMin().x), usdRadiansToSMLibDegrees(sDomain.GetMin().y),
                                 usdRadiansToSMLibDegrees(sDomain.GetMax().x), usdRadiansToSMLibDegrees(sDomain.GetMax().y));
        } else if (surfType == SURF_CYLINDER || surfType == SURF_CONE) {
            sDomain = SmExtent2d(usdRadiansToSMLibDegrees(sDomain.GetMin().x), sDomain.GetMin().y,
                                 usdRadiansToSMLibDegrees(sDomain.GetMax().x), sDomain.GetMax().y);
        }

#ifdef SM_USE_OLDTOL
        fd.m_sZoneTol3d = sZoneTol3d;
#endif
        fd.m_lSurface = pData->m_vSurfaces.GetSize();
        fd.m_lStartLoop = loopOffset;
        fd.m_lNumLoops = a.faceLoopCount[iGlobal];
        fd.m_vUVDomain.Set(sDomain);
        fd.m_bRectangularTrim = bRect;
        fd.m_lFlags = 0;
        fd.m_lUserIndex1 = 0;
        fd.m_lUserIndex2 = 0;

        SmSurface* pSurf = nullptr;
        bool isAnalytic = false;

        if (surfType == SURF_PLANE) {
            isAnalytic = true;
            const size_t p3 = static_cast<size_t>(planeIdx) * 3;
            if (p3 + 2 >= a.surfPlaneOrigin.size() || p3 + 2 >= a.surfPlaneAxis.size() ||
                p3 + 2 >= a.surfPlaneRefDir.size()) return SM_ERR_INVALID_INPUT;
            SmVector3d xAxis(a.surfPlaneRefDir[p3], a.surfPlaneRefDir[p3 + 1], a.surfPlaneRefDir[p3 + 2]);
            SmVector3d zAxis(a.surfPlaneAxis[p3], a.surfPlaneAxis[p3 + 1], a.surfPlaneAxis[p3 + 2]);
            SmVector3d yAxis = zAxis * xAxis;
            SmAxis2Placement pl;
            pl.SetCanonical(SmPoint3d(a.surfPlaneOrigin[p3], a.surfPlaneOrigin[p3 + 1], a.surfPlaneOrigin[p3 + 2]),
                            xAxis, yAxis);
            SmPlane* pPlane = nullptr;
            SmStatus st = SmPlane::CreateCanonical(ctx, pl, pPlane);
            if (st != SM_SUCCESS || !pPlane) return (st != SM_SUCCESS) ? st : SM_ERR;
            if (sDomain.IsBounded()) {
                st = pPlane->AdjustSTEPUVDomain(sDomain);
                if (st != SM_SUCCESS) { delete pPlane; return st; }
            }
            pSurf = pPlane;
            planeIdx++;
        } else if (surfType == SURF_CYLINDER) {
            isAnalytic = true;
            const size_t p3 = static_cast<size_t>(cylIdx) * 3;
            if (p3 + 2 >= a.surfCylOrigin.size() || p3 + 2 >= a.surfCylAxis.size() ||
                p3 + 2 >= a.surfCylRefDir.size() || cylIdx >= a.surfCylRadius.size()) return SM_ERR_INVALID_INPUT;
            SmVector3d xAxis(a.surfCylRefDir[p3], a.surfCylRefDir[p3 + 1], a.surfCylRefDir[p3 + 2]);
            SmVector3d zAxis(a.surfCylAxis[p3], a.surfCylAxis[p3 + 1], a.surfCylAxis[p3 + 2]);
            SmVector3d yAxis = zAxis * xAxis;
            SmAxis2Placement pl;
            pl.SetCanonical(SmPoint3d(a.surfCylOrigin[p3], a.surfCylOrigin[p3 + 1], a.surfCylOrigin[p3 + 2]),
                            xAxis, yAxis);
            SmCylinder* pCyl = nullptr;
            SmStatus st = SmCylinder::CreateCanonical(ctx, pl, a.surfCylRadius[cylIdx], pCyl);
            if (st != SM_SUCCESS || !pCyl) return (st != SM_SUCCESS) ? st : SM_ERR;
            if (sDomain.IsBounded()) {
                st = pCyl->AdjustSTEPUVDomain(sDomain);
                if (st != SM_SUCCESS) { delete pCyl; return st; }
            }
            pSurf = pCyl;
            cylIdx++;
        } else if (surfType == SURF_CONE) {
            isAnalytic = true;
            const size_t p3 = static_cast<size_t>(coneIdx) * 3;
            if (p3 + 2 >= a.surfConeOrigin.size() || p3 + 2 >= a.surfConeAxis.size() ||
                p3 + 2 >= a.surfConeRefDir.size() || coneIdx >= a.surfConeRadius.size() ||
                coneIdx >= a.surfConeSemiAngle.size()) return SM_ERR_INVALID_INPUT;
            SmPoint3d coneOrigin(a.surfConeOrigin[p3], a.surfConeOrigin[p3 + 1], a.surfConeOrigin[p3 + 2]);
            SmVector3d xAxis(a.surfConeRefDir[p3], a.surfConeRefDir[p3 + 1], a.surfConeRefDir[p3 + 2]);
            SmVector3d zAxis(a.surfConeAxis[p3], a.surfConeAxis[p3 + 1], a.surfConeAxis[p3 + 2]);
            const double radius = a.surfConeRadius[coneIdx];
            double semiDeg = usdRadiansToSMLibDegrees(a.surfConeSemiAngle[coneIdx]);
            if (semiDeg < 0.0) {
                semiDeg = -semiDeg;
                zAxis = -zAxis;
                sDomain.SetMinMax(-sDomain.GetUMax(), -sDomain.GetVMax(),
                                  -sDomain.GetUMin(), -sDomain.GetVMin());
            }
            SmVector3d yAxis = zAxis * xAxis;
            SmCone* pCone = nullptr;
            SmStatus st = SM_ERR;
            if (sDomain.IsBounded()) {
                const double vMin = sDomain.GetVMin();
                const double vMax = sDomain.GetVMax();
                const double height = vMax - vMin;
                const double tanSemi = std::tan(SM_DEG2RAD(semiDeg));
                const double rBot = radius + vMin * tanSemi;
                const double rTop = radius + vMax * tanSemi;
                if (height > SM_EFF_ZERO && rBot >= -SM_EFF_ZERO && rTop >= -SM_EFF_ZERO) {
                    coneOrigin += vMin * zAxis;
                    SmAxis2Placement pl;
                    pl.SetCanonical(coneOrigin, xAxis, yAxis);
                    st = SmCone::CreateCanonical(ctx, pl, smos_Max(0.0, rBot), smos_Max(0.0, rTop), height, pCone);
                    sDomain.SetMinMax(sDomain.GetUMin(), 0.0, sDomain.GetUMax(), height);
                }
            } else {
                SmAxis2Placement pl;
                pl.SetCanonical(coneOrigin, xAxis, yAxis);
                st = SmCone::CreateCanonical(ctx, pl, radius, semiDeg, pCone);
            }
            if (st != SM_SUCCESS || !pCone) return (st != SM_SUCCESS) ? st : SM_ERR;
            if (sDomain.IsBounded()) {
                st = pCone->AdjustSTEPUVDomain(sDomain);
                if (st != SM_SUCCESS) { delete pCone; return st; }
            }
            pSurf = pCone;
            coneIdx++;
        } else if (surfType == SURF_SPHERE) {
            isAnalytic = true;
            const size_t p3 = static_cast<size_t>(sphIdx) * 3;
            if (p3 + 2 >= a.surfSphCenter.size() || p3 + 2 >= a.surfSphAxis.size() ||
                p3 + 2 >= a.surfSphRefDir.size() || sphIdx >= a.surfSphRadius.size()) return SM_ERR_INVALID_INPUT;
            SmVector3d xAxis(a.surfSphRefDir[p3], a.surfSphRefDir[p3 + 1], a.surfSphRefDir[p3 + 2]);
            SmVector3d zAxis(a.surfSphAxis[p3], a.surfSphAxis[p3 + 1], a.surfSphAxis[p3 + 2]);
            SmVector3d yAxis = zAxis * xAxis;
            SmAxis2Placement pl;
            pl.SetCanonical(SmPoint3d(a.surfSphCenter[p3], a.surfSphCenter[p3 + 1], a.surfSphCenter[p3 + 2]),
                            xAxis, yAxis);
            SmSphere* pSph = nullptr;
            SmStatus st = SmSphere::CreateCanonical(ctx, pl, a.surfSphRadius[sphIdx], pSph);
            if (st != SM_SUCCESS || !pSph) return (st != SM_SUCCESS) ? st : SM_ERR;
            if (sDomain.IsBounded()) {
                st = pSph->AdjustSTEPUVDomain(sDomain);
                if (st != SM_SUCCESS) { delete pSph; return st; }
            }
            pSurf = pSph;
            sphIdx++;
        } else if (surfType == SURF_TORUS) {
            isAnalytic = true;
            const size_t p3 = static_cast<size_t>(torIdx) * 3;
            if (p3 + 2 >= a.surfTorOrigin.size() || p3 + 2 >= a.surfTorAxis.size() ||
                p3 + 2 >= a.surfTorRefDir.size() || torIdx >= a.surfTorMajorRadius.size() ||
                torIdx >= a.surfTorMinorRadius.size()) return SM_ERR_INVALID_INPUT;
            SmVector3d xAxis(a.surfTorRefDir[p3], a.surfTorRefDir[p3 + 1], a.surfTorRefDir[p3 + 2]);
            SmVector3d zAxis(a.surfTorAxis[p3], a.surfTorAxis[p3 + 1], a.surfTorAxis[p3 + 2]);
            SmVector3d yAxis = zAxis * xAxis;
            SmAxis2Placement pl;
            pl.SetCanonical(SmPoint3d(a.surfTorOrigin[p3], a.surfTorOrigin[p3 + 1], a.surfTorOrigin[p3 + 2]),
                            xAxis, yAxis);
            SmTorus* pTor = nullptr;
            SmStatus st = SmTorus::CreateCanonical(ctx, pl, a.surfTorMajorRadius[torIdx],
                                                   a.surfTorMinorRadius[torIdx], pTor);
            if (st != SM_SUCCESS || !pTor) return (st != SM_SUCCESS) ? st : SM_ERR;
            if (sDomain.IsBounded()) {
                st = pTor->AdjustSTEPUVDomain(sDomain);
                if (st != SM_SUCCESS) { delete pTor; return st; }
            }
            pSurf = pTor;
            torIdx++;
        } else if (surfType == SURF_NURB) {
            pSurf = createNurbSurface(ctx, a, nurbSurfIdx, nurbSurfCV, nurbSurfUK, nurbSurfVK);
            if (!pSurf) return SM_ERR;
        } else {
            return SM_ERR_INVALID_INPUT;
        }

        pData->m_vSurfaces.Add(pSurf);
        if (isAnalytic && sDomain.IsBounded()) {
            SmExtent2d nurbDom;
            SmStatus domSt = pSurf->ConvertDomainFromSTEPToNURBS(sDomain, nurbDom);
            if (domSt != SM_SUCCESS) return domSt;
            fd.m_vUVDomain.Set(nurbDom);
        }
        loopOffset += fd.m_lNumLoops;
    }

    // 5. Loops
    pData->m_vLoops.SetSize(sp.loopCount);
    uint32_t euOffset = sp.wireEdgeCount;
    for (uint32_t iLocal = 0; iLocal < sp.loopCount; ++iLocal) {
        const uint32_t iGlobal = sp.loopStart + iLocal;
        SmLoopData& ld = pData->m_vLoops[iLocal];
        ld.ReSet();
        const uint32_t nEu = a.loopEdgeuseCount[iGlobal];
        ld.m_lLoopType = (nEu > 0) ? 0u : 1u;
        ld.m_lNumEU = nEu;
        ld.m_lFlags = 0;
        ld.m_lUserIndex1 = 0;
        ld.m_lUserIndex2 = 0;
        if (ld.m_lLoopType == 0u) {
            ld.m_lStartEU = euOffset;
            euOffset += nEu;
        } else {
            const uint32_t lv = a.loopVertexIndex[iGlobal];
            if (lv == kUsdNoObjectIndex || lv == kSmNoObjectIndex || lv < sp.vertexStart) {
                return SM_ERR_INVALID_INPUT;
            }
            ld.m_lVertex = sp.shellVertexCount + (lv - sp.vertexStart);
        }
    }

    // 6. Face Edgeuses
    if (static_cast<size_t>(sp.edgeuseStart) + sp.edgeuseCount > a.edgeuseOrientationType.size() ||
        static_cast<size_t>(sp.edgeuseStart) + sp.edgeuseCount > a.edgeuseNextRadialEUIndex.size() ||
        static_cast<size_t>(sp.edgeuseStart) + sp.edgeuseCount > a.edgeuseThisRadialEntry.size()) {
        return SM_ERR_INVALID_INPUT;
    }
    const bool hasUv = (a.uvNurbOrder.size() == a.edgeuseEdgeIndex.size() &&
                        a.uvNurbVertexCount.size() == a.edgeuseEdgeIndex.size());
    size_t uvCVStart = sp.uvNurbCVStart;
    size_t uvKnotStart = sp.uvNurbKnotStart;

    uint32_t loopIdxForEU = 0;
    uint32_t faceIdxForEU = 0;
    uint32_t euStopForLoop = ((sp.loopCount > 0) ? a.loopEdgeuseCount[sp.loopStart] : 0u) + sp.wireEdgeCount;
    std::vector<int32_t> edgePrimEU(sp.edgeCount, static_cast<int32_t>(SM_NO_OBJECT));

    for (uint32_t iLocal = sp.wireEdgeCount, iGlobal = sp.edgeuseStart;
         iLocal < sp.wireEdgeCount + sp.edgeuseCount; ++iLocal, ++iGlobal) {
        while (iLocal >= euStopForLoop && loopIdxForEU + 1 < sp.loopCount) {
            loopIdxForEU++;
            euStopForLoop += a.loopEdgeuseCount[sp.loopStart + loopIdxForEU];
        }
        while (faceIdxForEU + 1 < sp.faceCount) {
            const SmFaceData& fRef = pData->m_vFaces[faceIdxForEU];
            if (loopIdxForEU < fRef.m_lStartLoop + fRef.m_lNumLoops) break;
            faceIdxForEU++;
        }

        const uint32_t gNextRad = a.edgeuseNextRadialEUIndex[iGlobal];
        if (gNextRad < sp.edgeuseStart || gNextRad >= sp.edgeuseStart + sp.edgeuseCount) {
            return SM_ERR_INVALID_INPUT;
        }
        const int32_t lNextRad = static_cast<int32_t>(gNextRad - sp.edgeuseStart + sp.wireEdgeCount);
        const SmBoolean bThisTop = (a.edgeuseThisRadialEntry[iGlobal] == 1) ? TRUE : FALSE;
        const SmBoolean bNextTop = (a.edgeuseThisRadialEntry[gNextRad] == 1) ? TRUE : FALSE;
        const int32_t lNextRadFlag = bNextTop ? lNextRad : (-lNextRad - 1);
        const SmBoolean bOrient = (a.edgeuseOrientationType[iGlobal] == 1) ? TRUE : FALSE;

        const uint32_t gEdge = a.edgeuseEdgeIndex[iGlobal];
        if (gEdge < sp.edgeStart || gEdge - sp.edgeStart >= sp.edgeCount) {
            return SM_ERR_INVALID_INPUT;
        }
        const uint32_t lEdge = gEdge - sp.edgeStart;

        SmEUData& eud = pData->m_vEdgeuses[iLocal];
        eud.ReSet();
        eud.m_lEUType = 0;
        eud.m_lEdge = lEdge;
        eud.m_lLoop = loopIdxForEU;
        eud.m_bOrientation = bOrient;
        eud.m_bDownwardLU = FALSE;
        eud.m_lFlags = 0;
        eud.m_lUserIndex1 = 0;
        eud.m_lUserIndex2 = 0;

        if (bThisTop) {
            eud.m_lNextEU = -static_cast<int32_t>(iLocal) - 1;
            eud.m_lMateNextEU = lNextRadFlag;
        } else {
            eud.m_lNextEU = lNextRadFlag;
            eud.m_lMateNextEU = static_cast<int32_t>(iLocal);
        }

        if (hasUv && faceIdxForEU < sp.faceCount) {
            SmBSplineCurve* uvCrv = create2dUvCurve(
                ctx, a, iGlobal, a.faceSurfaceType[sp.faceStart + faceIdxForEU],
                bOrient, uvCVStart, uvKnotStart);
            if (uvCrv) {
                eud.m_lUVCurve = pData->m_vUVCurves.GetSize();
                pData->m_vUVCurves.Add(uvCrv);
            } else {
                eud.m_lUVCurve = SM_NO_OBJECT;
            }
        } else {
            eud.m_lUVCurve = SM_NO_OBJECT;
        }

        if (edgePrimEU[lEdge] == static_cast<int32_t>(SM_NO_OBJECT)) {
            edgePrimEU[lEdge] = bThisTop ? static_cast<int32_t>(iLocal)
                                         : (-static_cast<int32_t>(iLocal) - 1);
        }
    }

    // 7. Edges & WireEdges
    pData->m_vEdges.SetSize(sp.edgeCount + sp.wireEdgeCount);

    auto appendCurveForEdge = [&](int32_t curveType, double dMin, double dMax,
                                  const std::vector<double>& nurbCVs,
                                  const std::vector<double>& nurbWeights,
                                  const std::vector<double>& nurbKnots,
                                  const std::vector<uint32_t>& nurbOrder,
                                  const std::vector<uint32_t>& nurbVC,
                                  uint32_t& nurbIdx, size_t& nurbCV, size_t& nurbKnot,
                                  const std::vector<double>& lineOrig, const std::vector<double>& lineDir, uint32_t& lineIdx,
                                  const std::vector<double>& circCtr, const std::vector<double>& circAxis,
                                  const std::vector<double>& circRef, const std::vector<double>& circRad, uint32_t& circIdx,
                                  const std::vector<double>& ellCtr, const std::vector<double>& ellAxis,
                                  const std::vector<double>& ellRef, const std::vector<double>& ellXRad,
                                  const std::vector<double>& ellYRad, uint32_t& ellIdx) -> SmStatus {
        if (curveType == CURVE_NURB) {
            SmBSplineCurve* c = create3dNurbCurve(ctx, nurbCVs, nurbWeights, nurbKnots,
                                                  nurbOrder, nurbVC, nurbIdx, nurbCV, nurbKnot);
            if (!c) return SM_ERR;
            pData->m_v3DCurves.Add(c);
            return SM_SUCCESS;
        } else if (curveType == CURVE_LINE) {
            const size_t p3 = static_cast<size_t>(lineIdx) * 3;
            if (p3 + 2 >= lineOrig.size() || p3 + 2 >= lineDir.size()) return SM_ERR_INVALID_INPUT;
            SmLine* pLine = nullptr;
            SmStatus st = SmLine::CreateCanonical(
                ctx,
                SmPoint3d(lineOrig[p3], lineOrig[p3 + 1], lineOrig[p3 + 2]),
                SmVector3d(lineDir[p3], lineDir[p3 + 1], lineDir[p3 + 2]),
                pLine);
            if (st != SM_SUCCESS || !pLine) return (st != SM_SUCCESS) ? st : SM_ERR;
            pData->m_v3DCurves.Add(pLine);
            lineIdx++;
            return SM_SUCCESS;
        } else if (curveType == CURVE_CIRCLE) {
            const size_t p3 = static_cast<size_t>(circIdx) * 3;
            if (p3 + 2 >= circCtr.size() || p3 + 2 >= circAxis.size() ||
                p3 + 2 >= circRef.size() || circIdx >= circRad.size()) return SM_ERR_INVALID_INPUT;
            SmVector3d xA(circRef[p3], circRef[p3 + 1], circRef[p3 + 2]);
            SmVector3d zA(circAxis[p3], circAxis[p3 + 1], circAxis[p3 + 2]);
            SmVector3d yA = zA * xA;
            SmAxis2Placement pl;
            pl.SetCanonical(SmPoint3d(circCtr[p3], circCtr[p3 + 1], circCtr[p3 + 2]), xA, yA);
            SmCircle* pCirc = nullptr;
            SmExtent1d iv(dMin, dMax);
            SmStatus st = SmCircle::CreateCanonical(ctx, pl, circRad[circIdx], pCirc, &iv);
            if (st != SM_SUCCESS || !pCirc) return (st != SM_SUCCESS) ? st : SM_ERR;
            pCirc->EditParameterization(iv, FALSE);
            pData->m_v3DCurves.Add(pCirc);
            circIdx++;
            return SM_SUCCESS;
        } else if (curveType == CURVE_ELLIPSE) {
            const size_t p3 = static_cast<size_t>(ellIdx) * 3;
            if (p3 + 2 >= ellCtr.size() || p3 + 2 >= ellAxis.size() ||
                p3 + 2 >= ellRef.size() || ellIdx >= ellXRad.size() ||
                ellIdx >= ellYRad.size()) return SM_ERR_INVALID_INPUT;
            SmVector3d xA(ellRef[p3], ellRef[p3 + 1], ellRef[p3 + 2]);
            SmVector3d zA(ellAxis[p3], ellAxis[p3 + 1], ellAxis[p3 + 2]);
            SmVector3d yA = zA * xA;
            SmAxis2Placement pl;
            pl.SetCanonical(SmPoint3d(ellCtr[p3], ellCtr[p3 + 1], ellCtr[p3 + 2]), xA, yA);
            SmEllipse* pEll = nullptr;
            SmExtent1d iv(dMin, dMax);
            SmStatus st = SmEllipse::CreateCanonical(ctx, pl, ellXRad[ellIdx], ellYRad[ellIdx], pEll, &iv);
            if (st != SM_SUCCESS || !pEll) return (st != SM_SUCCESS) ? st : SM_ERR;
            pEll->EditParameterization(iv, FALSE);
            pData->m_v3DCurves.Add(pEll);
            ellIdx++;
            return SM_SUCCESS;
        }
        return SM_ERR_INVALID_INPUT;
    };

    uint32_t eNurbIdx = sp.edgeNurbStart, eLineIdx = sp.edgeLineStart,
             eCircIdx = sp.edgeCircleStart, eEllIdx = sp.edgeEllipseStart;
    size_t   eNurbCV = sp.edgeNurbCVStart, eNurbKnot = sp.edgeNurbKnotStart;

    if (2 * static_cast<size_t>(sp.edgeStart + sp.edgeCount) > a.edgeRange.size()) {
        return SM_ERR_INVALID_INPUT;
    }
    for (uint32_t iLocal = 0; iLocal < sp.edgeCount; ++iLocal) {
        const uint32_t iGlobal = sp.edgeStart + iLocal;
        SmEdgeData& ed = pData->m_vEdges[iLocal];
        ed.ReSet();
        ed.m_sZoneTol3d = sZoneTol3d;
        double dMin = a.edgeRange[2 * static_cast<size_t>(iGlobal)];
        double dMax = a.edgeRange[2 * static_cast<size_t>(iGlobal) + 1];
        const int32_t cType = a.edgeCurveType[iGlobal];
        if (cType == CURVE_CIRCLE || cType == CURVE_ELLIPSE) {
            dMin = usdRadiansToSMLibDegrees(dMin);
            dMax = usdRadiansToSMLibDegrees(dMax);
        }
        ed.m_vInterval.SetMinMax(dMin, dMax);
        ed.m_lCurve = pData->m_v3DCurves.GetSize();
        const int32_t v0 = a.edgeVertexIndices[2 * static_cast<size_t>(iGlobal)];
        const int32_t v1 = a.edgeVertexIndices[2 * static_cast<size_t>(iGlobal) + 1];
        if (v0 < 0 || v1 < 0 ||
            static_cast<uint32_t>(v0) < sp.vertexStart ||
            static_cast<uint32_t>(v1) < sp.vertexStart) return SM_ERR_INVALID_INPUT;
        ed.m_lStartVertex = sp.shellVertexCount + (static_cast<uint32_t>(v0) - sp.vertexStart);
        ed.m_lEndVertex   = sp.shellVertexCount + (static_cast<uint32_t>(v1) - sp.vertexStart);
        ed.m_lPrimEU = edgePrimEU[iLocal];
        ed.m_lFlags = 0;
        ed.m_lUserIndex1 = 0;
        ed.m_lUserIndex2 = 0;

        SmStatus st = appendCurveForEdge(
            cType, dMin, dMax,
            a.edgeNurbCVs, a.edgeNurbWeights, a.edgeNurbKnots, a.edgeNurbOrder, a.edgeNurbVertexCount,
            eNurbIdx, eNurbCV, eNurbKnot,
            a.edgeLineOrigin, a.edgeLineDirection, eLineIdx,
            a.edgeCircleCenter, a.edgeCircleAxis, a.edgeCircleRefDir, a.edgeCircleRadius, eCircIdx,
            a.edgeEllipseCenter, a.edgeEllipseAxis, a.edgeEllipseRefDir, a.edgeEllipseXRadius, a.edgeEllipseYRadius, eEllIdx);
        if (st != SM_SUCCESS) return st;
    }

    uint32_t wNurbIdx = sp.wireNurbStart, wLineIdx = sp.wireLineStart,
             wCircIdx = sp.wireCircleStart, wEllIdx = sp.wireEllipseStart;
    size_t   wNurbCV = sp.wireNurbCVStart, wNurbKnot = sp.wireNurbKnotStart;

    if (2 * static_cast<size_t>(sp.wireEdgeStart + sp.wireEdgeCount) > a.wireEdgeRange.size()) {
        return SM_ERR_INVALID_INPUT;
    }
    for (uint32_t iWire = 0; iWire < sp.wireEdgeCount; ++iWire) {
        const uint32_t iGlobal = sp.wireEdgeStart + iWire;
        const uint32_t iLocal = sp.edgeCount + iWire;
        SmEdgeData& wd = pData->m_vEdges[iLocal];
        wd.ReSet();
        wd.m_sZoneTol3d = sZoneTol3d;
        double dMin = a.wireEdgeRange[2 * static_cast<size_t>(iGlobal)];
        double dMax = a.wireEdgeRange[2 * static_cast<size_t>(iGlobal) + 1];
        const int32_t cType = a.wireEdgeCurveType[iGlobal];
        if (cType == CURVE_CIRCLE || cType == CURVE_ELLIPSE) {
            dMin = usdRadiansToSMLibDegrees(dMin);
            dMax = usdRadiansToSMLibDegrees(dMax);
        }
        wd.m_vInterval.SetMinMax(dMin, dMax);
        wd.m_lCurve = pData->m_v3DCurves.GetSize();
        const int32_t v0 = a.wireEdgeVertexIndices[2 * static_cast<size_t>(iGlobal)];
        const int32_t v1 = a.wireEdgeVertexIndices[2 * static_cast<size_t>(iGlobal) + 1];
        if (v0 < 0 || v1 < 0 ||
            static_cast<uint32_t>(v0) < sp.vertexStart ||
            static_cast<uint32_t>(v1) < sp.vertexStart) return SM_ERR_INVALID_INPUT;
        wd.m_lStartVertex = sp.shellVertexCount + (static_cast<uint32_t>(v0) - sp.vertexStart);
        wd.m_lEndVertex   = sp.shellVertexCount + (static_cast<uint32_t>(v1) - sp.vertexStart);
        wd.m_lPrimEU = iWire;
        wd.m_lFlags = 0;
        wd.m_lUserIndex1 = 0;
        wd.m_lUserIndex2 = 0;

        SmStatus st = appendCurveForEdge(
            cType, dMin, dMax,
            a.wireEdgeNurbCVs, a.wireEdgeNurbWeights, a.wireEdgeNurbKnots, a.wireEdgeNurbOrder, a.wireEdgeNurbVertexCount,
            wNurbIdx, wNurbCV, wNurbKnot,
            a.wireLineOrigin, a.wireLineDirection, wLineIdx,
            a.wireCircleCenter, a.wireCircleAxis, a.wireCircleRefDir, a.wireCircleRadius, wCircIdx,
            a.wireEllipseCenter, a.wireEllipseAxis, a.wireEllipseRefDir, a.wireEllipseXRadius, a.wireEllipseYRadius, wEllIdx);
        if (st != SM_SUCCESS) return st;
    }

    // 8. Vertices
    if (3 * static_cast<size_t>(sp.vertexStart + sp.vertexCount) > a.vertexPointPositions.size()) {
        return SM_ERR_INVALID_INPUT;
    }
    for (uint32_t i = 0; i < sp.vertexCount; ++i) {
        const uint32_t iGlobal = sp.vertexStart + i;
        const uint32_t iLocal = sp.shellVertexCount + i;
        SmVertexData& vd = pData->m_vVertices[iLocal];
        vd.ReSet();
        vd.m_sZoneTol3d = sZoneTol3d;
        vd.m_lFlags = 0;
        vd.m_lUserIndex1 = 0;
        vd.m_lUserIndex2 = 0;
        const size_t p3 = static_cast<size_t>(iGlobal) * 3;
        vd.m_vPoint.Set(a.vertexPointPositions[p3],
                        a.vertexPointPositions[p3 + 1],
                        a.vertexPointPositions[p3 + 2]);
    }

    // 9. Build SmBrep via MakeTopologyFromData
    SmBrep* pBrep = new (ctx) SmBrep();
    SmObjDelete cleanBrep(pBrep);
    pData->SetHealerVersion(bHeal ? (SM_HEALER_VERSION - 2) : SM_HEALER_VERSION);
    pData->m_sZoneTol3d = sZoneTol3d;

    SmTArray<SmAttribute*> sAttributes;
    SmStatus st = pBrep->MakeTopologyFromData(
        pData,
        sAttributes,
        FALSE,                     // bCreateUVTrimCurves (ad hoc)
        FALSE,                     // bConvertToAnalytics
        TRUE,                      // bKeepOriginalTol
        FALSE,                     // bCheckUVTrimCurves
        FALSE,                     // bAlwaysHeal
        bHeal ? TRUE : FALSE);     // bHealerIsEnabled
    if (st != SM_SUCCESS) {
        return st;
    }

    // 10. Optional world transform (USD row-major GfMatrix4d == SmBrep::Transform double[4][4])
    if (xform16 && !isIdentityMatrix4x4(xform16)) {
        double mat[4][4];
        for (int r = 0; r < 4; ++r) {
            for (int c = 0; c < 4; ++c) {
                mat[r][c] = xform16[r * 4 + c];
            }
        }
        st = pBrep->Transform(mat);
        if (st != SM_SUCCESS) {
            return st;
        }
    }

    outBrep = pBrep;
    cleanBrep.Clear();
    return SM_SUCCESS;
}

static std::vector<double>* doubleSlot(ImportBrepArrays* a, int id) {
    switch (id) {
    case ARR_BREP_INTERSECT_TOL3D:   return &a->brepIntersectTol3d;
    case ARR_BREP_EXTENT:            return &a->brepExtent;
    case ARR_SHELL_POINT_POSITIONS:  return &a->shellPointPositions;
    case ARR_FACE_RANGE:             return &a->faceRange;
    case ARR_EDGE_RANGE:             return &a->edgeRange;
    case ARR_WIREEDGE_RANGE:         return &a->wireEdgeRange;
    case ARR_VERTEX_POINT_POSITIONS: return &a->vertexPointPositions;
    case ARR_EDGE_NURB_CVS:          return &a->edgeNurbCVs;
    case ARR_EDGE_NURB_WEIGHTS:      return &a->edgeNurbWeights;
    case ARR_EDGE_NURB_KNOTS:        return &a->edgeNurbKnots;
    case ARR_WIREEDGE_NURB_CVS:      return &a->wireEdgeNurbCVs;
    case ARR_WIREEDGE_NURB_WEIGHTS:  return &a->wireEdgeNurbWeights;
    case ARR_WIREEDGE_NURB_KNOTS:    return &a->wireEdgeNurbKnots;
    case ARR_UV_NURB_CVS:            return &a->uvNurbCVs;
    case ARR_UV_NURB_WEIGHTS:        return &a->uvNurbWeights;
    case ARR_UV_NURB_KNOTS:          return &a->uvNurbKnots;
    case ARR_SURF_PLANE_ORIGIN:      return &a->surfPlaneOrigin;
    case ARR_SURF_PLANE_AXIS:        return &a->surfPlaneAxis;
    case ARR_SURF_PLANE_REFDIR:      return &a->surfPlaneRefDir;
    case ARR_SURF_CYL_ORIGIN:        return &a->surfCylOrigin;
    case ARR_SURF_CYL_AXIS:          return &a->surfCylAxis;
    case ARR_SURF_CYL_REFDIR:        return &a->surfCylRefDir;
    case ARR_SURF_CYL_RADIUS:        return &a->surfCylRadius;
    case ARR_SURF_CONE_ORIGIN:       return &a->surfConeOrigin;
    case ARR_SURF_CONE_AXIS:         return &a->surfConeAxis;
    case ARR_SURF_CONE_REFDIR:       return &a->surfConeRefDir;
    case ARR_SURF_CONE_RADIUS:       return &a->surfConeRadius;
    case ARR_SURF_CONE_SEMIANGLE:    return &a->surfConeSemiAngle;
    case ARR_SURF_SPH_CENTER:        return &a->surfSphCenter;
    case ARR_SURF_SPH_AXIS:          return &a->surfSphAxis;
    case ARR_SURF_SPH_REFDIR:        return &a->surfSphRefDir;
    case ARR_SURF_SPH_RADIUS:        return &a->surfSphRadius;
    case ARR_SURF_TOR_ORIGIN:        return &a->surfTorOrigin;
    case ARR_SURF_TOR_AXIS:          return &a->surfTorAxis;
    case ARR_SURF_TOR_REFDIR:        return &a->surfTorRefDir;
    case ARR_SURF_TOR_MAJOR_RADIUS:  return &a->surfTorMajorRadius;
    case ARR_SURF_TOR_MINOR_RADIUS:  return &a->surfTorMinorRadius;
    case ARR_SURF_NURB_CVS:          return &a->surfNurbCVs;
    case ARR_SURF_NURB_WEIGHTS:      return &a->surfNurbWeights;
    case ARR_SURF_NURB_UKNOTS:       return &a->surfNurbUKnots;
    case ARR_SURF_NURB_VKNOTS:       return &a->surfNurbVKnots;
    case ARR_EDGE_LINE_ORIGIN:       return &a->edgeLineOrigin;
    case ARR_EDGE_LINE_DIRECTION:    return &a->edgeLineDirection;
    case ARR_EDGE_CIRCLE_CENTER:     return &a->edgeCircleCenter;
    case ARR_EDGE_CIRCLE_AXIS:       return &a->edgeCircleAxis;
    case ARR_EDGE_CIRCLE_REFDIR:     return &a->edgeCircleRefDir;
    case ARR_EDGE_CIRCLE_RADIUS:     return &a->edgeCircleRadius;
    case ARR_EDGE_ELLIPSE_CENTER:    return &a->edgeEllipseCenter;
    case ARR_EDGE_ELLIPSE_AXIS:      return &a->edgeEllipseAxis;
    case ARR_EDGE_ELLIPSE_REFDIR:    return &a->edgeEllipseRefDir;
    case ARR_EDGE_ELLIPSE_XRADIUS:   return &a->edgeEllipseXRadius;
    case ARR_EDGE_ELLIPSE_YRADIUS:   return &a->edgeEllipseYRadius;
    case ARR_WIRE_LINE_ORIGIN:       return &a->wireLineOrigin;
    case ARR_WIRE_LINE_DIRECTION:    return &a->wireLineDirection;
    case ARR_WIRE_CIRCLE_CENTER:     return &a->wireCircleCenter;
    case ARR_WIRE_CIRCLE_AXIS:       return &a->wireCircleAxis;
    case ARR_WIRE_CIRCLE_REFDIR:     return &a->wireCircleRefDir;
    case ARR_WIRE_CIRCLE_RADIUS:     return &a->wireCircleRadius;
    case ARR_WIRE_ELLIPSE_CENTER:    return &a->wireEllipseCenter;
    case ARR_WIRE_ELLIPSE_AXIS:      return &a->wireEllipseAxis;
    case ARR_WIRE_ELLIPSE_REFDIR:    return &a->wireEllipseRefDir;
    case ARR_WIRE_ELLIPSE_XRADIUS:   return &a->wireEllipseXRadius;
    case ARR_WIRE_ELLIPSE_YRADIUS:   return &a->wireEllipseYRadius;
    default:                         return nullptr;
    }
}

static std::vector<uint32_t>* uint32Slot(ImportBrepArrays* a, int id) {
    switch (id) {
    case ARR_BREP_REGION_COUNT:           return &a->brepRegionCount;
    case ARR_REGION_SHELL_COUNT:          return &a->regionShellCount;
    case ARR_SHELL_FACEUSE_COUNT:         return &a->shellFaceuseCount;
    case ARR_SHELL_WIREEDGE_COUNT:        return &a->shellWireEdgeCount;
    case ARR_FACEUSE_FACE_INDEX:          return &a->faceuseFaceIndex;
    case ARR_FACE_LOOP_COUNT:             return &a->faceLoopCount;
    case ARR_LOOP_EDGEUSE_COUNT:          return &a->loopEdgeuseCount;
    case ARR_LOOP_VERTEX_INDEX:           return &a->loopVertexIndex;
    case ARR_EDGEUSE_EDGE_INDEX:          return &a->edgeuseEdgeIndex;
    case ARR_EDGEUSE_NEXT_RADIAL_EU_INDEX:return &a->edgeuseNextRadialEUIndex;
    case ARR_EDGE_NURB_ORDER:             return &a->edgeNurbOrder;
    case ARR_EDGE_NURB_VERTEX_COUNT:      return &a->edgeNurbVertexCount;
    case ARR_WIREEDGE_NURB_ORDER:         return &a->wireEdgeNurbOrder;
    case ARR_WIREEDGE_NURB_VERTEX_COUNT:  return &a->wireEdgeNurbVertexCount;
    case ARR_UV_NURB_ORDER:               return &a->uvNurbOrder;
    case ARR_UV_NURB_VERTEX_COUNT:        return &a->uvNurbVertexCount;
    case ARR_SURF_NURB_UORDER:            return &a->surfNurbUOrder;
    case ARR_SURF_NURB_VORDER:            return &a->surfNurbVOrder;
    case ARR_SURF_NURB_UVERTEX_COUNT:     return &a->surfNurbUVertexCount;
    case ARR_SURF_NURB_VVERTEX_COUNT:     return &a->surfNurbVVertexCount;
    default:                              return nullptr;
    }
}

static std::vector<int32_t>* int32Slot(ImportBrepArrays* a, int id) {
    switch (id) {
    case ARR_REGION_TYPE:              return &a->regionType;
    case ARR_SHELL_POINT_TYPE:         return &a->shellPointType;
    case ARR_FACEUSE_ORIENTATION_TYPE: return &a->faceuseOrientationType;
    case ARR_FACE_SURFACE_TYPE:        return &a->faceSurfaceType;
    case ARR_FACE_TRIM_TYPE:           return &a->faceTrimType;
    case ARR_EDGEUSE_ORIENTATION_TYPE: return &a->edgeuseOrientationType;
    case ARR_EDGEUSE_THIS_RADIAL_ENTRY:return &a->edgeuseThisRadialEntry;
    case ARR_EDGE_CURVE_TYPE:          return &a->edgeCurveType;
    case ARR_EDGE_VERTEX_INDICES:      return &a->edgeVertexIndices;
    case ARR_WIREEDGE_CURVE_TYPE:      return &a->wireEdgeCurveType;
    case ARR_WIREEDGE_VERTEX_INDICES:  return &a->wireEdgeVertexIndices;
    case ARR_VERTEX_POINT_TYPE:        return &a->vertexPointType;
    default:                           return nullptr;
    }
}

} // anonymous namespace

extern "C" {

SM_EXPORT void* GendlUsdBrepImport_Create() {
    try {
        return new ImportBrepArrays();
    } catch (...) {
        return nullptr;
    }
}

SM_EXPORT void GendlUsdBrepImport_Destroy(void* handle) {
    delete static_cast<ImportBrepArrays*>(handle);
}

SM_EXPORT int GendlUsdBrepImport_SetDoubleArray(void* handle, int arrayId, const double* data, int len) {
    auto* a = static_cast<ImportBrepArrays*>(handle);
    if (!a || len < 0) return -1;
    auto* slot = doubleSlot(a, arrayId);
    if (!slot) return -2;
    if (len == 0) {
        slot->clear();
        return 0;
    }
    if (!data) return -1;
    slot->assign(data, data + len);
    return 0;
}

SM_EXPORT int GendlUsdBrepImport_SetUInt32Array(void* handle, int arrayId, const uint32_t* data, int len) {
    auto* a = static_cast<ImportBrepArrays*>(handle);
    if (!a || len < 0) return -1;
    auto* slot = uint32Slot(a, arrayId);
    if (!slot) return -2;
    if (len == 0) {
        slot->clear();
        return 0;
    }
    if (!data) return -1;
    slot->assign(data, data + len);
    return 0;
}

SM_EXPORT int GendlUsdBrepImport_SetInt32Array(void* handle, int arrayId, const int32_t* data, int len) {
    auto* a = static_cast<ImportBrepArrays*>(handle);
    if (!a || len < 0) return -1;
    auto* slot = int32Slot(a, arrayId);
    if (!slot) return -2;
    if (len == 0) {
        slot->clear();
        return 0;
    }
    if (!data) return -1;
    slot->assign(data, data + len);
    return 0;
}

SM_EXPORT int GendlUsdBrepImport_BrepCount(void* handle) {
    auto* a = static_cast<ImportBrepArrays*>(handle);
    if (!a) return 0;
    return static_cast<int>(a->brepRegionCount.size());
}

SM_EXPORT int GendlUsdBrepImport_Build(void* handle,
                                       const void* smContext,
                                       int brepIndex,
                                       int heal,
                                       const double* xform16,
                                       void** outBrep) {
    if (outBrep) *outBrep = nullptr;
    auto* a = static_cast<ImportBrepArrays*>(handle);
    const auto* ctx = static_cast<const SmContext*>(smContext);
    if (!a || !ctx || !outBrep || brepIndex < 0) {
        return -1;
    }
    try {
        SmBrep* pBrep = nullptr;
        SmStatus st = buildOneBrep(*ctx, *a, static_cast<uint32_t>(brepIndex),
                                   heal != 0, xform16, pBrep);
        if (st != SM_SUCCESS || !pBrep) {
            return (st != SM_SUCCESS) ? static_cast<int>(st) : -3;
        }
        *outBrep = pBrep;
        return 0;
    } catch (...) {
        return -4;
    }
}

} // extern "C"
