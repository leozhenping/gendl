/*
 * Copyright © 2026 Genworks International
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.  Distributed WITHOUT
 * ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
 *
 * c++-wrappers.cpp -- the kernel's C++ classes behind extern-C functions,
 * for Gendl's smlib system to bind (smlib/source/iw-calls.lisp).  The
 * kernel is SMLib 10 from NVIDIA's open-source usd-brep, Apache License
 * 2.0; see ../NOTICE.  The exported names keep the Iw prefix the kernel's
 * classes carried before SMLib 10 renamed them Sm, so the Lisp side binds
 * the same names whatever the kernel's release.
 *
 * Two functions are adapted from the kernel's own source, as noted at
 * each: IwBrep_BrepIntersect_or_not and MergeBreps.
 */

 #include <SmTypes.h>
 #include <SmBSplineCurve.h>
 #include <SmOffsetCurve.h>
 #include <SmSmlibAll.h>
 #include <SmMerge.h>
 #include <SmOffsetGeometryCreation.h>
 #include <SmOffsetExecutive.h>

 /* #include <SmThreadLocalStorage.h> */

 #include <SmFilletSolver.h>
 #include <SmFilletExecutive.h>
 #include <SmFilletStandardSolver.h>
 #include <SmFilletGeom.h>


 /*
 // SM_ASSERT_VALID(pObject) = when !pObject->AssertValid(), Signal error with message
 #define Gendl_DUMP_ASSERT_ARRAY(ptr_name)				\
   if((ptr_name) && (ptr_name)->GetSize() > 0 ) { (ptr_name)->Dump() ; }

 // SmAssertArray SM_DEBUB_CODE only-mode macros to manage allocate, delete, and dump
 #define SM_TMP_ASSERT_ARRAY(ptr_name) SmAssertArray (s##ptr_name) ;  \
				       SmAssertArray *(ptr_name) = &s##ptr_name ;

 #define Gendl_ASSERT_VALID(a) \
 {SM_TMP_ASSERT_ARRAY(pAList) ; \
  SmBoolean bBool = (a) != NULL ? (a)->AssertValid(pAList, SM_LEVEL_2) : TRUE ; \
  if (!bBool) { TCHAR sBuff[SM_TBLOCK_SIZE], sBuffForFile[SM_TBLOCK_SIZE] ; \
		SM_SPRINTF(sBuff       , _T("Object [%s=0x%p] Failed AssertValid Check "), #a, a); \
		SM_SPRINTF(sBuffForFile, _T("Object [%s] Failed AssertValid Check "), #a); \
		smos_AssertErrorMessage(SM_ERR_ASSERT_FAILURE,FILE_NAME,LINE_NUMBER,sBuff,sBuffForFile); \
	      } Gendl_DUMP_ASSERT_ARRAY(pAList) ; \
 }

 */


 //typedef int SmBoolean
 //typedef unsigned long ULONG
 //typedef long SmStatus








 extern "C" {

   //SmObject
   SM_EXPORT void IwObject_Dump (SmObject * object)
   {
     object->Dump();
   }

   //SmAObject
   SM_EXPORT void IwAObject_GetAttributes (SmAObject * object, SmTArray<SmAttribute *> & attributes)
   {
     object->GetAttributes(attributes);
   }


   SM_EXPORT void IwAObject_AddLong (SmAObject * object, SmContext * context, long value)
   {
     SmLongAttribute * attribute = new(context) SmLongAttribute(SM_AI_USER_1, value);
     object->AddAttribute(attribute);
   }

   SM_EXPORT void IwAObject_AddColor (SmAObject * object, SmContext * context, double r, double g, double b)
   {
     // Add color to an SmAObject *object
     SmVector3dAttribute *iw_color = new (context) SmVector3dAttribute (SM_AI_COLOR, SmVector3d (r, g, b));
     object->AddAttribute (iw_color);
   }

   SM_EXPORT SmAttribute * IwAObject_FindAttribute (SmAObject * object, ULONG attribute_type)
   {
     return object->FindAttribute(attribute_type);
   }

   SM_EXPORT void IwAObject_RemoveAttribute (SmAObject * object, SmAttribute * attribute)
   {
     object->RemoveAttribute(attribute, 0);
   }


   //SmAttribute
   SM_EXPORT void IwAttribute_Dump (SmAttribute * attribute)
   {
     attribute->Dump();
   }

   //SmVector3dAttribute
   SM_EXPORT SmVector3d * IwVector3dAttribute_GetValue(SmVector3dAttribute * attribute)
   {
     return new SmVector3d(attribute->GetValue());
   }

   //SmLongAttribute
   SM_EXPORT long IwLongAttribute_GetValue(SmLongAttribute * attribute)
   {
     return attribute->GetValue();
   }


   //SmContext
   //SM_EXPORT SmContext *IwContext_IwContext() {return new SmContext();}
   SM_EXPORT SmContext *IwContext_IwContext() {
     /* SmThreadLocalStorage::SetupTLS(SM_TLS_PROCESS_ATTACH); */
       return new SmContext();
   }

   SM_EXPORT void IwContext_finalize(SmContext* context) {delete context;}

   //SmExtent1d
   SM_EXPORT SmExtent1d *IwExtent1d_IwExtent1d(double dMin, double dMax) {return new SmExtent1d(dMin, dMax);}
   SM_EXPORT void IwExtent1d_finalize(SmExtent1d *extent) {delete extent;}

   //SmExtent2d
   SM_EXPORT SmExtent2d *IwExtent2d_IwExtent2d(const SmPoint2d &rMin, const SmPoint2d &rMax) 
   {return new SmExtent2d(rMin, rMax);}

   SM_EXPORT void IwExtent2d_finalize(SmExtent2d *extent) {delete extent;}

   SM_EXPORT SmVector2d *IwExtent2d_Evaluate(SmExtent2d * extent, double u, double v) 
   {return new SmVector2d (extent->Evaluate(u, v));}

   //SmExtent3d
   SM_EXPORT SmExtent3d *IwExtent3d_IwExtent3d(const SmPoint3d &rMin, const SmPoint3d &rMax) 
   {return new SmExtent3d(rMin, rMax);}

   SM_EXPORT void IwExtent3d_finalize(SmExtent3d *extent) {delete extent;}

   SM_EXPORT SmVector3d *IwExtent3d_Evaluate(SmExtent3d * extent, double x, double y, double z) 
   {return new SmVector3d (extent->Evaluate(x, y, z));}

   SM_EXPORT SmPoint3d * IwExtent3d_getMax (SmExtent3d * extent)
   {return new SmPoint3d(extent->GetMax());}

   SM_EXPORT SmPoint3d * IwExtent3d_getMin (SmExtent3d * extent)
   {return new SmPoint3d(extent->GetMin());}



   //SmPoint2d
   SM_EXPORT SmPoint2d *IwPoint2d_IwPoint2d(double x, double y) {return new SmPoint2d(x, y);}
   SM_EXPORT void IwPoint2d_finalize(SmPoint2d *p) {delete p;}
   SM_EXPORT double IwPoint2d_index(SmPoint2d *p, ULONG i) { return (*p)[i]; }

   //SmPoint3d
   SM_EXPORT SmPoint3d *IwPoint3d_IwPoint3d(double x, double y, double z) {return new SmPoint3d(x, y, z);}
   SM_EXPORT void IwPoint3d_finalize(SmPoint3d *p) {delete p;}
   SM_EXPORT double IwPoint3d_index(SmPoint3d *p, ULONG i) { return (*p)[i]; }

   //SmBSplineCurve
   SM_EXPORT SmBSplineCurve *IwBSplineCurve_IwBSplineCurve(SmContext* context, ULONG lDim, const gw_CURVE* cpGwNurb) {
     return new(context) SmBSplineCurve(lDim, cpGwNurb);}
   SM_EXPORT SmBSplineCurve *IwBSplineCurve_IwBSplineCurve_1(SmContext* context, ULONG lDim) {
     return new(context) SmBSplineCurve(lDim);}
   SM_EXPORT void IwBSplineCurve_finalize(SmBSplineCurve* bsplinecurve) {delete bsplinecurve;}
   SM_EXPORT SmStatus IwBSplineCurve_ConvertTo2D(SmBSplineCurve* bsc) { return bsc->ConvertTo2D(); }
   SM_EXPORT SmStatus IwBSplineCurve_GetControlPolygon(SmBSplineCurve* bsc, SmTArray<SmPoint3d>& rControlPointsList, SmTArray<double>& rWeights) {
     return bsc->GetControlPolygon(rControlPointsList, rWeights);}
   SM_EXPORT ULONG IwBSplineCurve_GetDegree(SmBSplineCurve* bsc) { return bsc->GetDegree(); }
   SM_EXPORT SmStatus IwBSplineCurve_GetKnots(SmBSplineCurve* bsc, SmTArray<double> & rKnots, SmTArray<ULONG> * pKnotMultiplicities) {
     return bsc->GetKnots(rKnots, pKnotMultiplicities);}



   SM_EXPORT SmStatus IwBSplineCurve_CreateCardinalSpline (const SmContext & context,
							   SmTArray<SmPoint3d> & points,
							   SmTArray<double> & tensionParams,
							   //double alpha,
							   SmBoolean isPeriodic,
							   SmBSplineCurve *& bspline,
							   SmCurveParameterizationType ePz)
  {

    return (SmBSplineCurve::CreateCardinalSpline (context, points, tensionParams, // alpha,
						  isPeriodic, bspline, ePz));

  }



   SM_EXPORT SmStatus IwBSplineCurve_CreateDegenerateCurve (const SmContext & context,
						   ULONG dimension,
						   const SmPoint3d & point,
						   SmBSplineCurve *& bspline)
   {
     return (SmBSplineCurve::CreateDegenerateCurve (context, dimension, point, bspline));
   }


   SM_EXPORT gw_CURVE * IwCurve_GetGwNurbPointer(SmBSplineCurve * curve) 
   {return (curve -> GetGwNurbPointer());}


  //SmCurve

  SM_EXPORT void IwCurve_finalize(SmCurve* curve) {delete curve;}


  SM_EXPORT SmStatus IwBSplineCurve_SubdivideAtDiscontinuity 
  (SmBSplineCurve * curve,
   const SmContext & crContext,
   SmContinuityType eContinuityToSplit,
   SmTArray<SmBSplineCurve*> & rResultingCurves,
   double dContinuityAngle)
  {
    return curve->SubdivideAtDiscontinuity(crContext, eContinuityToSplit, 
					   rResultingCurves, dContinuityAngle);
  }

  //SmOffsetCurve


  SM_EXPORT SmBSplineCurve * IwOffsetCurve_IwOffsetCurve(SmContext* context, 
							 ULONG lDimension, 
							 const SmCurve & crCurve,
							 const SmExtent1d & crCurveInterval,
							 const SmVector3d & crOffsetPlaneNorm, 
							 double dOffsetDistance,
							 double tolerance) {

    //    SmOffsetCurve oCurve (lDimension, (SmCurve&) crCurve, crCurveInterval, crOffsetPlaneNorm, dOffsetDistance);
    SmOffsetCurve oCurve (lDimension, crCurve, crCurveInterval, crOffsetPlaneNorm, dOffsetDistance);
    double dTol = tolerance;
    double dAchievedTol;
    SmTArray<double> sBreaks;
    sBreaks.Add(crCurveInterval.GetMin());
    sBreaks.Add(crCurveInterval.GetMax());
    SmBSplineCurve * pOffsetApprox;
    oCurve.ApproximateCurve(*context, sBreaks, dTol, dAchievedTol, pOffsetApprox);
    return (pOffsetApprox);
;}



  SM_EXPORT SmBSplineCurve * IwCurve_ApproximateCurve (const SmContext& context,
						       SmCurve* curve,
						       SmTArray<double> & breakParams,
						       double tolerance,
						       double & achievedTolerance,
						       SmBoolean createAnalytics,
						       SmBoolean matchParameterization)
  {

    SmBSplineCurve * newCurve;


    SmTArray<double> sBreaks;
    SmExtent1d  crCurveInterval = curve->GetNaturalInterval();
    sBreaks.Add(crCurveInterval.GetMin());
    sBreaks.Append(breakParams);
    sBreaks.Add(crCurveInterval.GetMax());

    //breakParams.Add(crCurveInterval.GetMin());
    //breakParams.Add(crCurveInterval.GetMax());      

    SmStatus result =
      curve->ApproximateCurve(context, 
			      sBreaks,
      			      tolerance, 
                              achievedTolerance,
      			      newCurve
			      );

    if (result != SM_SUCCESS)
      {
	return NULL;
      }
    {
      return newCurve;
    }
  }



  //SmCurve
  SM_EXPORT SmStatus IwCurve_Length(SmCurve* curve, const SmExtent1d &crInterval, double dDesiredAccuracy, double & rdLength) {
    return curve->Length(crInterval, dDesiredAccuracy, rdLength);}

  SM_EXPORT SmStatus IwCurve_FindEndParameterByLength (SmCurve* curve,
						       double parameter,
						       double distance,
						       double & end_parameter){
    return (curve->FindParameterAtArcLength (parameter, distance, end_parameter));}

  SM_EXPORT SmStatus IwCurve_GlobalPropertyAnalysis (SmCurve* curve, 
						     const SmExtent1d & crInterval,
						     SmCurvePropertyType eCurveProperty,
						     const double * cpdPropertyValue,
						     const SmVector3d * cpOptVector, 
						     double dDistanceTolerance,
						     SmSolutionArray & rSolutions) {

    SmVector3d cpOptVectors[1];
    cpOptVectors[0] = *cpOptVector;
    NER(curve);
    SmExtent1d  sIvl = curve->GetNaturalInterval();
    SmStatus result = ((SmCurve*)curve)->GlobalPropertyAnalysis (sIvl, eCurveProperty, cpdPropertyValue, cpOptVectors, 
								 dDistanceTolerance, rSolutions);
    return(result);}
  

  SM_EXPORT SmStatus IwCurve_IsOnPlane (SmCurve* curve,
					SmPoint3d & point,
					SmVector3d & normal,
					double distanceTolerance,
					SmBoolean & result,
					double & maxDistanceFromPlane) {
    return (curve->IsOnPlane (point, normal, distanceTolerance, result, maxDistanceFromPlane));}
    


  SM_EXPORT SmStatus IwCurve_DropPoint (SmCurve* curve,
					SmPoint3d & point,
					double distanceTolerance,
					double & droppedParameter,
					SmBoolean & success,
					double & distanceToCurve) {
    SmExtent1d extent = curve->GetNaturalInterval();
    SmStatus result = curve->DropPoint(extent, point, NULL, distanceTolerance, NULL, success, droppedParameter, distanceToCurve);
    return (result);}


  SM_EXPORT SmStatus IwCurve_GlobalCurveSolve (SmCurve* curve, 
					       const SmCurve & otherCurve,
					       SmSolverOperationType operation,
					       double distanceTolerance,
					       SmSolutionArray & solutions)
  {
    SmExtent1d  extent = curve->GetNaturalInterval();
    SmExtent1d  otherExtent = otherCurve.GetNaturalInterval();
    return(curve->GlobalCurveSolve(extent, otherCurve, otherExtent, operation, 
				   distanceTolerance, NULL, NULL, SM_SR_ALL, solutions));
  }


  SM_EXPORT SmStatus IwCurve_GlobalPointSolve (SmCurve* curve, 
					       const SmPoint3d & point,
					       SmSolverOperationType operation,
					       double distanceTolerance,
					       SmSolutionArray & solutions) {

    SmExtent1d  extent = curve->GetNaturalInterval();
    return(curve->GlobalPointSolve(extent, operation, point, distanceTolerance, NULL, NULL, SM_SR_SINGLE, solutions));}




  SM_EXPORT SmStatus IwCurve_GlobalCurveIntersect(SmCurve* curve, 
						  const SmCurve & crOtherCurve,
						  double dDistanceTolerance, //
						  // Finds all points where the curves are within this
						  // given 3D distance.
						  SmSolutionArray & rSolutions)  {

    SmExtent1d  extent = curve->GetNaturalInterval();
    SmExtent1d  otherExtent = crOtherCurve.GetNaturalInterval();
    SmStatus result = curve->GlobalCurveIntersect(extent, crOtherCurve, otherExtent, dDistanceTolerance, rSolutions);
    return(result);}


  SM_EXPORT SmStatus IwCurve_Copy (SmCurve* curve, SmContext & context, SmCurve*& new_curve) {
    return curve->Copy(context, new_curve);}

  SM_EXPORT SmStatus IwSurface_Copy (SmSurface* surface, SmContext & context, SmSurface*& new_surface) {
    return surface->Copy(context, new_surface);}
  


  /*
  SM_EXPORT SmStatus IwCurve_Copy (SmCurve* curve, SmContext & context, SmCurve*& new_curve) {
    return curve->Copy(context, new_curve);}
  */

  SM_EXPORT SmStatus IwCurve_Trim (SmCurve* curve, SmExtent1d & extent) 
  {
    return curve->Trim(extent);
  }






  //SmBSplineSurface
  SM_EXPORT SmBSplineSurface *IwBSplineSurface_IwBSplineSurface(SmContext* context, gw_SURFACE* cpGwNurb) {
    return new(context) SmBSplineSurface(cpGwNurb);}
  SM_EXPORT void IwBSplineSurface_finalize(SmBSplineSurface* bsplinesurface) {delete bsplinesurface;}

  SM_EXPORT void IwSurface_finalize(SmSurface* surface) {delete surface;}
  //SM_EXPORT void IwFace_finalize(SmFace* face) {delete face;}

  SM_EXPORT SmBSplineSurface * IwBSplineSurface_CreateSkinnedSurface (SmContext& context, SmTArray<SmBSplineCurve *> & curves,
								      SmBoolean synchronized,
								      SmBSplineCurve* pRail1,
								      ULONG v_degree, double tolerance)

  {
    SmBSplineSurface * result_surface;
    SmBSplineSurface * deriv_surface [2];

    deriv_surface[0] = NULL;
    deriv_surface[1] = NULL;

    SmStatus result = SmBSplineSurface::CreateSkinnedSurface
    (context, curves, synchronized, SM_SP_U, tolerance, pRail1, NULL, FALSE, NULL, deriv_surface, result_surface, v_degree);


    if (result != SM_SUCCESS) 
      return NULL;
    return result_surface;

  }


  //
  //  SM_EXPORT SmBSplineSurface * IwBSplineSurface_CreateSkinnedSurface2 (SmContext& context, SmTArray<SmBSplineCurve *> & curves,
  //								      SmBoolean synchronized,
  //								      SmBSplineCurve* pRail1,
  //								      SmBSplineCurve* pRail2,
  //								      ULONG v_degree, double tolerance)
  //  {
  //    SmBSplineSurface * result_surface;
  //    SmBSplineSurface * deriv_surface [2];
  //
  //    deriv_surface[0] = NULL;
  //    deriv_surface[1] = NULL;
  //
  //    SmStatus result = SmBSplineSurface::CreateSkinnedSurface
  //    (context, curves, synchronized, SM_SP_U, tolerance, pRail1, pRail2, FALSE, NULL, deriv_surface, result_surface, v_degree);
  //
  //
  //    if (result != SM_SUCCESS) 
  //      return NULL;
  //    return result_surface;
  //
  //  }
  //


  SM_EXPORT SmBSplineSurface * IwBSplineSurface_CreateSkinnedSurface3 
  (SmContext& context, 
   SmTArray<SmBSplineCurve *> & curves,
   SmBoolean synchronized,
   SmBSplineCurve* pRail1,
   SmBSplineCurve* pRail2,
   ULONG v_degree, 
   double tolerance,
   SmTArray<double> * rail_params,
   SmBoolean Rail1IsSpine
   )

  {

    SmBSplineSurface * result_surface = NULL;
    SmBSplineSurface * deriv_surface [2];

    deriv_surface[0] = NULL;
    deriv_surface[1] = NULL;

    SmStatus result = SmBSplineSurface::CreateSkinnedSurface
    (context, curves, synchronized, SM_SP_U, tolerance, 
     pRail1, 
     pRail2, 
     //FALSE, 
     //TRUE,
     Rail1IsSpine,
     rail_params, 
     deriv_surface, result_surface, v_degree);


    if ((result != SM_SUCCESS) ||
	(! (result_surface->AssertValid())))
      return NULL;
    return result_surface;

  }




  //SmSurface



  /*
  SM_EXPORT SmTArray<SmCurve *> * IwBSplineSurface_CreateSilhouetteCurves 
  //SM_EXPORT SmStatus IwBSplineSurface_CreateSilhouetteCurves 

  (SmSurface * surface,
   const SmContext & crContext, 
   const SmExtent2d & crUVDomain,
   const SmPoint3d & crEyePointOrViewVector,
   SmBoolean bPerspective,
   const double * cpdOpt3DApproximationTol,
   const double * cpdOptAngleTolRadians,
   SmTArray<SmCurve*> *& pOpt3DSilhouetteCurves,
   SmTArray<SmCurve*> *& pOptUVSilhouetteCurves)
    
  {

    printf("At 1 in CreateSilhouetteCurves \n");

    SmTArray<SmCurve*> * rOpt3DSilhouetteCurves = new(crContext) SmTArray<SmCurve*>();
    SmTArray<SmCurve*> rOptUVSilhouetteCurves;
    
    //SmPoint3d crViewVector(0.0, 0.0, 1.0);
    double tcpdOpt3DApproximationTol = 0.01;
    double tcpdOptAngleTolRadians = 0.1;

    SmStatus status = surface->CreateSilhouetteCurves (crContext,
						       surface->GetNaturalUVDomain(),//
						       //crUVDomain,
						       crEyePointOrViewVector,
						       bPerspective,
						       &tcpdOpt3DApproximationTol,
						       &tcpdOptAngleTolRadians,
						       rOpt3DSilhouetteCurves, 
						       //pOpt3DSilhouetteCurves,
						       NULL //&rOptUVSilhouetteCurves
						       );
    
    printf("Status is %ld \n", status);


    return rOpt3DSilhouetteCurves;
    

    //return status;
    
  }


  */



  SM_EXPORT SmStatus IwSurface_DropCurve (SmBSplineSurface * a, SmContext & b, SmExtent2d & c, SmBSplineCurve & d,
					  SmExtent1d & e, double f, double & g, double & h, SmTArray<SmBSplineCurve *> & i) {
    // DropCurve makes a curve only for a curve that drops wholly within
    // the surface's parameter domain; one that crosses the seam of a
    // closed surface, or runs off an edge, comes back as success with no
    // curves.  DropAndTrimCurve makes one curve for each stretch that
    // lies within the domain, so such a curve is asked for that way.
    SmStatus status = a->DropCurve(b, c, d, e, f, g, h, i);
    if (status == SM_SUCCESS && i.GetSize() == 0)
      status = a->DropAndTrimCurve(b, c, d, e, f, g, h, i);
    return status;}


  SM_EXPORT SmStatus IwSurface_CreateParallelProjectionCurves 
  (SmBSplineSurface * a, SmContext & b, SmExtent2d & c, SmBSplineCurve & d, SmPoint3d & e, 
   double * f, double * g, double * h, SmTArray<SmCurve *> * i, SmTArray<SmCurve *> * j) {
    return a->CreateParallelProjectionCurves(b, c, d, e, f, (SmApproxTol3d *) g, h, i, j);}
  SM_EXPORT SmStatus IwSurface_Area (SmSurface * surface, SmExtent2d & crUVDomain, double dDesiredAccuracy, double & rdArea) {
    return surface->Area(crUVDomain, dDesiredAccuracy, rdArea);}


  SM_EXPORT gw_SURFACE * IwSurface_GetGwNurbPointer(SmBSplineSurface * surface) 
  {
    return surface->GetGwNurbPointer();
  }


  //  SM_EXPORT void * IwSurface_GetGwNurbPointer(SmBSplineSurface * surface) 
  //  {
  //    return ((SmBSplineSurface *)surface)->GetGwNurbPointer();
  //  }

  SM_EXPORT SmExtent2d * IWSurface_GetNaturalUVDomain (SmSurface * surface) 
  {return new SmExtent2d(surface->GetNaturalUVDomain());}


  SM_EXPORT SmStatus IwSurface_CreateSilhouetteCurves (SmSurface * surface,
						       const SmContext & crContext, 
						       const SmExtent2d & crUVDomain,
						       const SmPoint3d & crEyePointOrViewVector,
						       SmBoolean bPerspective,
						       const double * tolerance,
						       const double * angle_tolerance,
						       SmTArray<SmCurve*> * pOpt3DSilhouetteCurves,
						       SmTArray<SmCurve*> * pOptUVSilhouetteCurves)
  {
    return (surface->CreateSilhouetteCurves (crContext,
					     //surface->GetNaturalUVDomain(),
					     crUVDomain,
					     crEyePointOrViewVector,
					     bPerspective,
					     (SmApproxTol3d *) tolerance,
					     angle_tolerance,
					     pOpt3DSilhouetteCurves, 
					     pOptUVSilhouetteCurves));
  }

	    


  
  SM_EXPORT SmStatus IWSurface_CreatePlanarSectionCurves (SmSurface * surface,
							  const SmContext & crContext, 
							  const SmExtent2d & crUVDomain,
							  const SmPoint3d & crPlanePoint,
							  const SmVector3d & crPlaneNormal,
							  const double * cpdOpt3DApproximationTol,
							  const double * cpdOptAngleTolRadians,
							  SmTArray<SmCurve*> * pOpt3DSectionCurves,
							  SmTArray<SmCurve*> * pOptUVSectionCurves) 
  {
    return surface->CreatePlanarSectionCurves (crContext, 
					       crUVDomain, 
					       crPlanePoint, 
					       crPlaneNormal,
					       (SmApproxTol3d *) cpdOpt3DApproximationTol, 
					       cpdOptAngleTolRadians,
					       pOpt3DSectionCurves, 
					       pOptUVSectionCurves);
  }


  SM_EXPORT SmStatus IwSurface_GlobalCurveSolve (SmSurface* surface, 
						 const SmCurve & curve,
						 SmSolverOperationType operation,
						 double distanceTolerance,
						 SmSolutionArray & solutions) {

    SmExtent1d  curve_extent = curve.GetNaturalInterval();
    SmExtent2d  surface_extent = surface->GetNaturalUVDomain();
    return(surface->GlobalCurveSolve(surface_extent, curve, curve_extent, operation, distanceTolerance, NULL, NULL, SM_SR_ALL, solutions));}


  SM_EXPORT SmStatus IwSurface_GlobalSurfaceSolve (SmSurface* surface, 
						   const SmSurface & other_surface,
						   SmSolverOperationType operation,
						   double distanceTolerance,
						   SmSolutionArray & solutions) {

    SmExtent2d  surface_extent = surface->GetNaturalUVDomain();
    SmExtent2d  other_surface_extent = other_surface.GetNaturalUVDomain();
    return(surface->GlobalSurfaceSolve(surface_extent, other_surface, other_surface_extent, operation, distanceTolerance, NULL, NULL, SM_SR_ALL, solutions));}


  SM_EXPORT SmStatus IwSurface_EvaluateGeometric (SmSurface* surface,
						  SmPoint2d & point2d,
						  SmBoolean u_from_left,
						  SmBoolean v_from_left,
						  double & gaussian_curvature,
						  double & normal_curvature,
						  double & principle_curvature_1,
						  double & principle_curvature_2,
						  SmPoint3d & first_fund_form,
						  SmPoint3d & second_fund_form,
						  SmPoint3d & principle_curvature_vector_1,
						  SmPoint3d & principle_curvature_vector_2) {
    return (surface->EvaluateGeometric(point2d, u_from_left, v_from_left, gaussian_curvature, normal_curvature, principle_curvature_1, principle_curvature_2,
				       first_fund_form, second_fund_form, principle_curvature_vector_1, principle_curvature_vector_2));}
			       

  SM_EXPORT SmStatus IwSurface_GlobalLineIntersect (SmSurface * surface,
						    SmPoint3d point,
						    SmPoint3d vector,
						    double distanceTolerance,
						    SmSolutionArray solutions) {
    SmExtent2d  extent = surface->GetNaturalUVDomain();
    return(surface->GlobalLineIntersect(extent, point, vector, NULL, 0, distanceTolerance, solutions));}


  SM_EXPORT SmStatus IwSurface_GlobalCurveIntersect (SmSurface * surface,
						     const SmCurve & curve,
						     double tolerance,
						     SmSolutionArray & solutions) {
    SmExtent1d curve_extent = curve.GetNaturalInterval();
    SmExtent2d surface_extent = surface->GetNaturalUVDomain();
    return (surface->GlobalCurveIntersect(surface_extent, curve, curve_extent, tolerance, solutions));}


  SM_EXPORT SmStatus IwSurface_GlobalPointSolve (SmSurface* surface, 
						 const SmPoint3d & point,
						 SmSolverOperationType operation,
						 double distanceTolerance,
						 SmSolutionArray & solutions) {

    SmExtent2d  extent = surface->GetNaturalUVDomain();
    return(surface->GlobalPointSolve(extent, operation, point, distanceTolerance, NULL, SM_SR_ALL, solutions));}

    

  SM_EXPORT void IwSurface_GetDomainComponents (SmSurface* surface, double & umin, double & vmin, double & umax, double & vmax) {
    SmExtent2d extent = surface->GetNaturalUVDomain();
    SmPoint2d min = extent.GetMin();
    SmPoint2d max = extent.GetMax();
    umin = min[0];
    vmin = min[1];
    umax = max[0];
    vmax = max[1];}

  
  //SmMerge



  SM_EXPORT SmBrep * Closed_Boolean (SmContext &c,
				     SmBooleanOperationType operation,
				     SmBrep * brep,
				     SmBrep * other_brep,
				     double approximation_tolerance,
				     double angle_tolerance)
  {

    SmMerge merge(c, brep, other_brep, approximation_tolerance, angle_tolerance);
    SmBrep  * new_brep;
    SmStatus status = merge.ManifoldBoolean(operation, new_brep);

    if (status != SM_SUCCESS)
      {
	return (SmBrep *)NULL;
      }
    return new_brep;
  }



  // After an extract-separate operation the merge holds, beside the breps
  // that are answered here, one new brep for each connected set of the
  // other brep's faces.  Nothing answers those and the merge does not
  // delete them: until 2026-12-05 they were left at every such operation.
  static void delete_other_separate_breps (SmMerge & merge)
  {
    SmTArray<SmBrep*> & others = merge.m_vOneBrepPer_OtherBrepConnectedFaceSet;
    for (ULONG i = 0; i < others.GetSize(); i++) delete others[i];
    others.ReSet();
  }

  SM_EXPORT SmTArray<SmBrep*> * Closed_Boolean_Separate (SmContext &c,
							 SmBrep * brep,
							 SmBrep * other_brep,
							 double approximation_tolerance,
							 double angle_tolerance)
  {

    SmMerge merge(c, brep, other_brep, approximation_tolerance, angle_tolerance);
    //SmMerge * merge = new(c) SmMerge(c, brep, other_brep, approximation_tolerance, angle_tolerance);

    SmBrep * new_brep;
    SmStatus status = merge.ManifoldBoolean(SM_BO_EXTRACT_SEPARATE,new_brep);
    
    if (status != SM_SUCCESS)
      {
	return NULL;
      }

    delete_other_separate_breps(merge);
 
    SmTArray<SmBrep*> * new_array = new(c) SmTArray<SmBrep*>;
    new_array->Copy(merge.m_vOneBrepPer_OrigBrepConnectedFaceSet);
    return new_array;

  }



  SM_EXPORT SmMerge * IwMerge_IwMerge(SmContext &c, SmBrep * brep1, SmBrep * brep2, 
				      double approximation_tolerance, double angle_tolerance) {
    SmBrep *brepc1 = new (c) SmBrep(*brep1);
    SmBrep *brepc2 = new (c) SmBrep(*brep2);
    return new(c) SmMerge(c, brepc1, brepc2, approximation_tolerance, angle_tolerance);

    //return new(c) SmMerge(c, brep1, brep2, approximation_tolerance, angle_tolerance);
  }


  // Until 2026-12-05 this ran the destructor and left the block, which
  // IwMerge_IwMerge takes from the context's allocator, allocated.
  SM_EXPORT void IwMerge_finalize(SmMerge *b) {delete b;}

  SM_EXPORT SmStatus IwMerge_ManifoldBoolean (SmMerge * merge, SmBooleanOperationType operation, SmBrep *& brep) {
    return merge->ManifoldBoolean(operation, brep);}

  SM_EXPORT SmBrep * IwMerge_ManifoldBoolean2 
  (SmMerge * merge, SmBooleanOperationType operation, SmBoolean IsManifold = TRUE) 
  {
    SmBrep * brep;

    SmStatus sErr = (IsManifold == TRUE) ? (merge->ManifoldBoolean(operation, brep)) : 
      (merge->NonManifoldBoolean(operation, brep));
    
    if (sErr != SM_SUCCESS) { 
      smos_ErrorMessage(sErr,FILE_NAME,LINE_NUMBER,NULL); 
      return NULL;}
    return (brep);}


  SM_EXPORT SmTArray<SmBrep*> * IwMerge_ManifoldSeparate (SmMerge * merge, SmBoolean IsManifold = TRUE) {
    SmBrep * brep;

    SmStatus sErr = (IsManifold == TRUE) ? (merge->ManifoldBoolean(SM_BO_EXTRACT_SEPARATE, brep)) : 
      (merge->NonManifoldBoolean(SM_BO_EXTRACT_SEPARATE, brep));

    if (sErr != SM_SUCCESS) { 
      smos_ErrorMessage(sErr,FILE_NAME,LINE_NUMBER,NULL); 
      return NULL;}
    delete_other_separate_breps(*merge);
    return &(merge->m_vOneBrepPer_OrigBrepConnectedFaceSet);}



  //SmBrep


  /* Do two breps intersect at all?  Adapted from SmBrep::BrepIntersect in
     usd-brep's source/SMLib/src/SmBrep.cpp (Apache License 2.0, Copyright
     (c) 2026 NVIDIA CORPORATION & AFFILIATES): the same walk over the two
     breps' faces, changed to answer TRUE at the first pair of faces that
     yields a curve or a point instead of collecting them all. */
  SM_EXPORT SmBoolean IwBrep_BrepIntersect_or_not
  (const SmBrep * thisBrep,
   const SmContext & crContext,         // in : context for new object construction
   const SmBrep * cpOtherBrep,          // in : Other Brep to intersect with this
   double dThisApproxTol3d,             // in : How closely should we approximation the resulting curves
   double dCrvAngleToleranceDeg,        // in : What is the maximum angle for a span of the resulting curve
                                        //      in degrees - 20.0 degrees - is usually good.
   SmTArray<SmCurve*> & r3DCurves,      // out: 3D curves produced
   SmTArray<SmPoint3d> * pOpt3DPoints)  // out: Optional 3D points produced.
  {
    // init output
    r3DCurves.ReSet();
    if (pOpt3DPoints) pOpt3DPoints->ReSet();

    // locals
    SmTArray<SmFace*> sThisFaces, sOtherFaces;
    SmTArray<SmCurve*> s3DCurves;
    SmTArray<SmPoint3d> sPoints;
    ULONG ii, jj;

    // get all thisBrep and otherBrep Faces
    thisBrep->GetFaces(sThisFaces);
    cpOtherBrep->GetFaces(sOtherFaces);

    // for every thisBrep Face
    for ( ii=0; ii<sThisFaces.GetSize(); ii++ )
      {
        SmFace *pThisFace = sThisFaces[ii];
        NER(pThisFace) ;

        // for every otherBrep Face
        for ( jj=0; jj<sOtherFaces.GetSize(); jj++ )
          {
            SmFace *pOtherFace = sOtherFaces[jj];
            NER(pOtherFace) ;

            // intersect the faces
            SER(pThisFace->FaceIntersect(crContext,pOtherFace,
                                        dThisApproxTol3d,dCrvAngleToleranceDeg,
                                        s3DCurves,NULL,NULL,&sPoints));

            // accumulate the outputs
            r3DCurves.Append(s3DCurves);
            if (pOpt3DPoints) { pOpt3DPoints->Append(sPoints); }

            // the change: one curve or point is answer enough
            if ((r3DCurves.GetSize() > 0) || ((pOpt3DPoints) && (pOpt3DPoints->GetSize() > 0)))
              {
                return TRUE;
              }

          } // end iter every otherBrep Face
      } // end iter every thisBrep face

    SmCurve::RemoveDuplicateCurves(r3DCurves);

    return FALSE;

  } // end IwBrep_BrepIntersect_or_not


  SM_EXPORT SmStatus IwBrep_GlobalBrepSolve (SmBrep * brep,
					     SmBrep * other_brep,
					     SmSolverOperationType operation,
					     double distance_tolerance,
					     // by reference: the caller passes the address of
					     // the array it reads the solutions from.  Declared
					     // by value until 2026-12-05, as IwBrep_Fillet's
					     // edge indices were.
					     SmSolutionArray & solutions)

  {
    double dBestAnswer = SM_BIG_DOUBLE;
    if (operation == SM_SO_MAXIMIZE ||
        operation == SM_SO_PROJECTED_MAXIMIZE) dBestAnswer = 0.0;

    SmVector3d sVectors[3];
    sVectors[0] = SmVector3d(0,0,1);
    sVectors[1] = SmVector3d(1,0,0);

    //if (cpOptVectors) {
    //sVectors[0] = cpOptVectors[0];
    //}


    SmStatus result = SmTopologySolver::BrepBrepSolve(brep, other_brep, operation,
						      SM_SR_ALL, distance_tolerance,
						      dBestAnswer, sVectors, solutions);

    return result;
				    

  }


  /* Several breps under one boolean operation.  The building of the
     inputs to SmMerge::BooleanTrees follows my_many_prim_test in usd-brep's
     tests/prog_test/src/smMergeTest.cpp (Apache License 2.0, Copyright (c)
     2026 NVIDIA CORPORATION & AFFILIATES); the tolerance validation before
     the call and the tolerance reset after it are added here.

     The breps are combined from the last of the caller's array to the
     first, op( ... op( op(last, next to last), ...), first), which is the
     order of the kernel's own SmMerge::merge_breps (usd-brep, SmMerge.cpp).

     Every brep handed in is consumed, whatever is answered, and the
     caller's array comes back empty.  The kernel makes each operation's
     result out of its first operand and deletes the second.  When an
     operation fails it has deleted neither (SmMerge::ManifoldBoolean
     deletes the second operand as the last thing it does before it answers
     success), so both are deleted here, with the breps no operation had
     reached yet.  Until 2026-12-05 a failure left all of them allocated.
     For that the operations go to SmMerge::BooleanTrees one at a time:
     handed the whole tree, it holds the two operands of a failed operation
     on a stack of its own, and nothing can reach them once it has
     returned. */
  SM_EXPORT SmBrep * MergeBreps (SmTArray<SmBrep*> & rBreps,
				 ULONG lOperation,  // 0 - union, 1 - intersection, 2 - difference, 3 - merge
				 SmBrep *& old_rpResult)
  {

    SmBrep * rpResult;
    SmTArray<SmBrep*> sOrderedBreps;
    ULONG lCount = rBreps.GetSize();
    ULONG i, j;

    // Nothing to combine.  Until 2026-12-05 this went on to read the last
    // element of the empty array, a memory fault.
    if (lCount == 0) return (SmBrep *) NULL;

    for (i=0; i<lCount; i++) {
      sOrderedBreps.Add(rBreps.GetLast());
      rBreps.RemoveLast();
    }

    // Each brep's tolerances are validated, and widened where its own gaps
    // exceed them, before the boolean.  The call works on the one brep it
    // is made on, and the kernel's own merge makes it on each of its two
    // operands in turn (SmMerge::ManifoldBoolean in usd-brep's SmMerge.cpp,
    // under SM_DEBUG_CODE).  Until 2026-12-05 this loop made it once for
    // every brep, but each time on the same one, the first of the caller's
    // array, and on no other.
    for (i=0; i< lCount; i++)
      {
	SmBoolean updated_p;
	double maxedgegap, maxvertexgap, maxvertexfacegap;
	sOrderedBreps[i]->ValidateAndUpdateTolerances(FALSE, updated_p, maxedgegap, maxvertexgap, maxvertexfacegap);
      }


    rpResult = sOrderedBreps[0];

    for (i=1; i<lCount; i++)
      {
	SmBrep * pOther = sOrderedBreps[i];
	SmTArray<SmBrep*> sPair;
	SmTArray<long> sBoolTree;

	sPair.Add(rpResult);
	sPair.Add(pOther);
	sBoolTree.Add(0);
	sBoolTree.Add(1);
	sBoolTree.Add(0-(lOperation+1)); // Convert to different form of Boolean numbering

	SmStatus status = SmMerge::BooleanTrees(sPair, sBoolTree);

	if (status == SM_SUCCESS && sPair.GetSize() == 1 && sPair[0] != NULL)
	  {
	    rpResult = sPair[0];
	    continue;
	  }

	if (status != SM_SUCCESS)
	  {
	    // the kernel has deleted neither operand
	    delete rpResult;
	    delete pOther;
	  }
	else
	  {
	    // success, but not the one result: what it answered is all there is
	    for (j=0; j<sPair.GetSize(); j++) if (sPair[j] != NULL) delete sPair[j];
	  }

	for (j=i+1; j<lCount; j++) delete sOrderedBreps[j];

	return (SmBrep *) NULL;
      }

    rpResult-> SetTolerance(0.0);

    return rpResult;
  }


  // Adds a copy of all of crBrepToMerge to brep, which is changed and
  // crBrepToMerge is not.  Nothing is intersected and nothing that
  // coincides is joined: that is the kernel's SmBrep::MergeBrep, which no
  // longer takes a kind of merge.  Until 2026-12-06 this was commented out
  // for want of that argument's replacement, and the Lisp that calls it
  // found no such function in the library.
  SM_EXPORT SmStatus IwBrep_MergeBrep (SmBrep & brep,
				       const SmBrep & crBrepToMerge,
				       SmCopyBrepMap * pOptCopyBrepMap)
  {
    return brep.MergeBrep(crBrepToMerge, pOptCopyBrepMap);
  }


  SM_EXPORT SmStatus  IwBrep_CopyFaces (SmBrep * brep,
					 SmBrep * new_brep,
					 const SmTArray<SmFace*> & faces,
					 SmTArray<SmFace*> * new_faces)
  {
    return (brep->CopyFaces(faces, new_brep, new_faces));
  }


  SM_EXPORT SmBrep * IwBrep_Copy (SmContext &c, SmBrep * source) {
    SmBrep * brep = new (c) SmBrep (*source);
    return brep;}


  SM_EXPORT SmBrep *IwBrep_IwBrep(SmContext &c, double tolerance=0.0) 
  {
    SmBrep * brep = new(c)SmBrep();
    if (tolerance != 0.0)
      {
	brep->SetTolerance(tolerance);
      }
    return brep;}


  SM_EXPORT SmStatus IwBrep_BrepIntersect (const SmBrep* brep,
					   const SmContext & context,
					   const SmBrep * otherBrep, 
					   double tolerance,
					   double angleTolerance, 
					   SmTArray<SmCurve*> & curves,
					   SmTArray<SmPoint3d> * points)
  {

    //SmBrep *pCopy = new (context) SmBrep(*brep);
    //SmBrep *pCopy2 = new (context) SmBrep(*otherBrep);
    //return pCopy->BrepIntersect(context, pCopy2, tolerance, angleTolerance, curves, points);

    return brep->BrepIntersect(context, otherBrep, tolerance, angleTolerance, curves, points);
  }



  
  SM_EXPORT SmStatus IwBrep_MakeManifold (SmBrep * brep,
					  SmTArray<SmRegion*> * regions_to_keep, 
					  SmBoolean keep_internal_faces) 
  {
    return brep->MakeManifold(regions_to_keep, keep_internal_faces);
  }

  SM_EXPORT SmBoolean IwBrep_AssertValid (SmBrep * brep) 
  {
    SM_ASSERT_VALID(brep);
    SmBoolean result = brep->AssertValid();
    return (result);
  }

  /*
  SM_EXPORT SmBoolean IwBrep_AssertValid2 (SmBrep * brep, SmAssertArray * ass_array)
  {
    printf ("in assertvalid2: At 1\n");
    //SmBoolean result = brep->AssertValid(ass);
    SmBoolean result = brep->AssertValid();
    printf ("in assertvalid2: At 2\n");
    return (result);
  }
  */


  SM_EXPORT SmStatus IwBrep_ValidateAndUpdateTolerances (SmBrep * brep, SmBoolean bValidateOnly,
                			                 SmBoolean & rbTolerancesViolatedOrUpdated,
                                                         double & rdMaxEdgeUVTrimCurveGap, 
							 double & rdMaxVertexEdgeGap,
                                                         double & rdMaxVertexFaceGap) {
    return brep->ValidateAndUpdateTolerances(bValidateOnly, 
					     rbTolerancesViolatedOrUpdated, 
					     rdMaxEdgeUVTrimCurveGap, 
					     rdMaxVertexEdgeGap, 
					     rdMaxVertexFaceGap);}

  SM_EXPORT void IwBrep_finalize(SmBrep *b) {delete b;}
  SM_EXPORT SmRegion *IwBrep_GetInfiniteRegion(SmBrep *b) {return b->GetInfiniteRegion();}
  SM_EXPORT SmStatus IwBrep_MakeFaceWithCurves(SmBrep *b, SmRegion *pRegion, const SmTArray<ULONG> & crCurveLoops,
					       const SmTArray<SmCurve*> * cpOpt3DCurves, const SmTArray<SmBSplineCurve*> * cpOptUVCurves,
					       const SmTArray<SmOrientType> & crCurveOrientations,
					       const SmTArray<SmPoint3d> & crLoopPoints, SmSurface * pSurface,
					       const SmExtent2d & crUVDomain, SmOrientType eSurfaceOrientation,
					       SmRegion *& rpNewRegion, SmShell *& rpNewShell, 
					       SmFace *& rpNewFace) 
  {
    return b->MakeFaceWithCurves(pRegion, crCurveLoops, cpOpt3DCurves, cpOptUVCurves, 
				 crCurveOrientations, crLoopPoints, pSurface, crUVDomain,
				 eSurfaceOrientation, rpNewRegion, rpNewShell, rpNewFace);}

  // A new face of brep in pRegion, bounded by planar curves in three
  // dimensions that close a loop (the kernel's
  // SmBrep::CreatePlanarFaceWith3DCurves).  The kernel makes the new
  // face's edges of the curves themselves, which are the brep's from then
  // on.  *ppNewFace is the new face, or NULL when the status is not
  // success.  The Lisp side has declared and called this all along; until
  // 2026-12-06 there was no such function in the library.
  SM_EXPORT SmStatus IwBrep_CreatePlanarFaceWith3DCurves (SmBrep * brep, SmRegion * pRegion,
							  const SmTArray<SmCurve*> & cr3DCurves,
							  double d3DTolerance, SmFace ** ppNewFace)
  {
    SmFace * pNewFace = NULL;
    SmStatus status = brep->CreatePlanarFaceWith3DCurves(pRegion, cr3DCurves, d3DTolerance, pNewFace);
    *ppNewFace = (status == SM_SUCCESS) ? pNewFace : NULL;
    return status;
  }

  // Whether the kernel will take these curves for a planar face, asked
  // without making the face.  SmBrep::CreatePlanarFaceWith3DCurves begins
  // by ordering the curves into loops and finding their plane
  // (SmSurface::CreatePlaneWith3DCurves) and answers SM_ERR when that
  // fails: a loop is open, a curve is degenerate, or the curves are not in
  // one plane.  That is the one failure of it that is known to leave every
  // curve as it was given, and its status does not say that it was this
  // one.  This runs the same first step with the same curves and tolerance
  // and answers SM_SUCCESS or SM_ERR as the planar face would there.  The
  // curves are only read; the plane made on success is deleted here.
  // After SM_ERR the curves are still the caller's to delete.  New on
  // 2026-12-06.
  SM_EXPORT SmStatus IwBrep_PlanarFaceCurvesStatus (SmBrep * brep, const SmTArray<SmCurve*> & cr3DCurves,
						    double d3DTolerance)
  {
    SmSurface * pPlane = NULL;
    SmTArray<ULONG> sCurveLoops;
    SmTArray<SmCurve*> sOrderedCurves;
    SmTArray<SmOrientType> sOrients;
    SmTArray<ULONG> sOuterLoops;
    if (SM_SUCCESS != SmSurface::CreatePlaneWith3DCurves(*(brep->GetContext()), cr3DCurves, d3DTolerance,
							  pPlane, sCurveLoops, sOrderedCurves, sOrients,
							  &sOuterLoops))
      { return SM_ERR; }
    delete pPlane;
    return SM_SUCCESS;
  }

  SM_EXPORT void IwBrep_GetFaces (SmBrep * brep, SmTArray<SmFace*> & faces) {brep->GetFaces(faces);}
  SM_EXPORT void IwBrep_GetEdges (SmBrep * brep, SmTArray<SmEdge*> & edges) {brep->GetEdges(edges);}
  SM_EXPORT void IwBrep_GetVertices (SmBrep * brep, SmTArray<SmVertex*> & vertices) {brep->GetVertices(vertices);}
  SM_EXPORT void IwBrep_GetShells (SmBrep * brep, SmTArray<SmShell*> & shells) {brep->GetShells(shells);}
  SM_EXPORT void IwBrep_GetRegions (SmBrep * brep, SmTArray<SmRegion*> & regions) {brep->GetRegions(regions);}


  
  SM_EXPORT SmStatus IwBrep_SewAndOrient (SmBrep * brep) {return brep->StitchAndOrient();}

  SM_EXPORT SmStatus IwBrep_SewAndOrientWithTolerance (SmBrep * brep, double tolerance)
  {return brep->StitchAndOrient(tolerance);}

  // Makes REGION the infinite region of BREP, and the region that was
  // infinite an ordinary one: the two change places.  For a sewn solid
  // that came out inside out, its inside taken for the outside (the Lisp
  // side, iw-methods.lisp, correct-inside-out-brep, says when).
  SM_EXPORT SmStatus IwBrep_ResetInfiniteRegion (SmBrep * brep, SmRegion * region)
  {return brep->ResetInfiniteRegion(region, SM_VS_INFINITEREGION_SWAP);}

  SM_EXPORT SmStatus IwBrep_ShrinkGeometry (SmBrep * brep) {return brep->ShrinkGeometry();}
  

  SM_EXPORT double IwBrep_GetTolerance (SmBrep * brep)
  {
    return brep -> GetTolerance();
  }


  SM_EXPORT void IwBrep_ReSetTolerance (SmBrep * brep)
  {
    brep->SetTolerance(0.0);
  }


  SM_EXPORT void IwBrep_SetTolerance (SmBrep * brep, double tolerance)
  {
    if (tolerance != 0.0)
      {
	brep->SetTolerance(tolerance);
      }
    else 
      {
	brep->SetTolerance(0.0);
      }
  }


  // The edge indices come by reference: the caller passes the address of an
  // array that stays its own to delete.  Until 2026-12-05 the parameter was
  // declared as an array by value, and the call worked only where the
  // calling convention passes such an object by its address.
  SM_EXPORT SmBrep * IwBrep_Fillet (SmContext & crContext, SmBrep * brep_in, double dBallRadius, const SmTArray<ULONG> & sEdge_indices) {

    SmBrep * pBrep = new (crContext) SmBrep(*brep_in);
    // Deletes the copy when the filleting fails; until 2026-12-05 a failure
    // left it.  Declared before the executive's guard, so that the
    // executive, which works on the copy, is deleted first.
    SmObjDelete sCleanBrep(pBrep);
    
    double tol1 = 30.0*SM_PI/180.0;
    double tol2 = 2.0*SM_PI/180.0;
    double dApproximationTol = pBrep->GetTolerance();


    SmTArray<SmEdge*> sEdges;
    pBrep->GetEdges(sEdges);
    

    // A fillet of circular cross section; the usage follows
    // SmApiCircularFillet in usd-brep's SM_API/src/SmApiFillets.cpp.
    
    double dTolPercentRadius = 0.05; // Default value
    SmCircularCrossSectionFSG sFSG(TRUE, dTolPercentRadius);


    // Define self-intersection handler for edge fillets
    SmMakeSurfaceBlendSIH sSIH(1.0);
    

    // The executive runs the whole of the filleting.

    SmFilletExecutive * pFilExec = new (crContext) SmFilletExecutive(crContext, pBrep);
    pFilExec->SetSelfIntersectionHandler(&sSIH);
    SmObjDelete sClean(pFilExec);

    ULONG i;
    
    for (i=0; i<sEdge_indices.GetSize(); i++) 
      {
	// The kernel's own test of whether an edge can be filleted, and
	// from which side: nil for a lamina edge or one between tangent faces.
	SmEdgeuse *pEU = sEdges[sEdge_indices[i]]->GetBlendEdgeuse();

      if (pEU == NULL) continue;

      // a constant-radius solver for this edge
      SmConstantRadiusFS * pFS = new(crContext) SmConstantRadiusFS(crContext,
								   dApproximationTol, tol1, tol2, dBallRadius, pEU);

      // one surface generator serves every solver
      pFS->SetFilletSurfaceGenerator(&sFSG);

      pFilExec->LoadFilletSolver(pFS);
    }


    if (SM_SUCCESS != pFilExec->CreateFilletCorners())
      {
	return (0);
      }

    if (SM_SUCCESS != pFilExec->DoFilleting())
      {
	return (0);
      }

    pBrep->ShrinkGeometry();

    // face normals outward, if the result is closed
    SmBoolean bNormalsOutward = TRUE;
    SmBoolean rbMaybeNotClosedSolid = TRUE;         
    pBrep->OrientTrimmedSurfaces(bNormalsOutward, rbMaybeNotClosedSolid, FALSE);

    // the result is the caller's
    sCleanBrep.Clear();
    return (pBrep);
  }
  

  SM_EXPORT SmStatus IwBrep_CreatePlanarSectionCurves (SmBrep * brep,
						       const SmContext & context,
						       const SmPoint3d & planePoint,
						       const SmVector3d & planeNormal,
						       const double approximationTolerance,
						       const double angleToleranceRadians,
						       SmTArray<SmCurve*> * sectionCurves3D,
						       SmTArray<SmCurve*> * sectionCurvesUV,
						       SmTArray<SmFace*> * facesOfUVCurves,
						       SmBoolean forceUVClassify)
  {
    return brep->CreatePlanarSectionCurves (context, planePoint, planeNormal,
					    (SmApproxTol3d *) &approximationTolerance,
					    &angleToleranceRadians,
					    sectionCurves3D,
					    sectionCurvesUV,
					    facesOfUVCurves,
					    forceUVClassify);
  }
  

  // Answers the brep read from the file, or NULL when the kernel did not
  // read one: there is no such file, it is not a brep file, or it is cut
  // short.  The brep made for the read is deleted then.  Until 2026-12-05
  // the kernel's status was not looked at, and the brep was answered as
  // the failed read left it, most often empty.
  //
  // The file is read as the format named, text (SM_ASCII) or binary
  // (SM_BINARY).  Until 2026-12-06 every file was read as text here.
  SM_EXPORT SmBrep * IwBrep_ReadFromFile (const SmContext & context,
					  const char * InputFilename,
					  SmFileType eType)
  {
    SmBrep * brep = new(context) SmBrep();
    if (brep == NULL) return NULL;
    if (brep -> ReadFromFile(context, InputFilename, eType) != SM_SUCCESS)
      {
	delete brep;
	return NULL;
      }
    return(brep);
  }


  SM_EXPORT SmBrep * IwBrep_MakeOffsetBrep (const SmContext & context,  
					    SmBrep * brep, 
					    double distance,
					    SmBoolean extended_offset_p,
					    SmBoolean self_intersect_p) 
  {
    
    // The kernel's entry sets this to the brep it makes.  Until 2026-12-05
    // an empty brep was allocated for it first, which that entry dropped
    // unseen at every call.  The input brep is neither kept nor deleted.
    SmBrep * return_brep = NULL;

    SmStatus result = SmOffsetExecutive::OffsetBrep
      (context, brep, distance, extended_offset_p, self_intersect_p, return_brep);
      
    if (result != SM_SUCCESS) return NULL;

    return_brep->ValidatePointers();

    return return_brep;
  }



  //
  // The input brep is consumed: pass in a copy.  The kernel's entry deletes
  // it or hands it back as the result, and reports when it has done neither
  // (a thickness under twice the brep's tolerance, for one, fails before
  // any work is done); it is deleted here then.  Until 2026-12-05 it was
  // left in that case, and an empty brep was allocated for the result
  // first, which the kernel's entry dropped unseen at every call.
  //

  SM_EXPORT SmBrep * IwBrep_MakeShelledBrep (const SmContext & context,  
					     SmBrep * brep, 
					     double distance,
					     double tolerance)
  {

    SmBrep *  return_brep = NULL;
    SmBoolean input_taken = FALSE;
    SmStatus result;

    {
      SmOffsetGeometryCreation sOGC( distance, tolerance);

      SmOffsetExecutive sExec(context,SM_OO_SOLID_OFFSET,sOGC,brep);
    
      //brep->SewAndOrient();
      //brep->ShrinkGeometry();

      result = sExec.ShellBrep(context, brep, distance, TRUE, FALSE, TRUE, 0,  return_brep, input_taken);

      //result = sExec.ReplaceImplicitOffsets (return_brep, tolerance);

      if (result == SM_SUCCESS)
	{
	  result = sExec.ReplaceImplicitOffsets (return_brep, 1.0);
	  // the shell was made and is ours, and is no use without this step
	  if (result != SM_SUCCESS) delete return_brep;
	}
    }

    // after the executive above, which was made on this brep, is gone
    if (!input_taken) delete brep;

    if (result != SM_SUCCESS)
      return NULL;

    return_brep->ValidatePointers();

    return return_brep;
  }



  //SmBrepData

  SM_EXPORT SmStatus IwBrepData_WritePartToFile (const char * OutputFilename,
						 const SmTArray<SmCurve*> & cr3DCurves,
						 const SmTArray<SmSurface*> & crSurfaces,
						 const SmTArray<long> & crBooleanTrees,
						 const SmTArray<SmBrep*> & crBreps,
						 SmFileType eType) {

    // The file is written in the format asked for, text (SM_ASCII) or
    // binary (SM_BINARY).  Until 2026-12-06 eType was ignored here and
    // every file was written as text.
    //
    // The file is a new one (bNewFile TRUE): what a file of that name held
    // is gone.  Until 2026-12-06 the kernel's default was taken, which adds
    // to the end of a file that is there, and a read gave back only what
    // the first write had put in it.
    //
    // A write the system did not take is a failure.  The kernel's
    // SmBrepData::WritePartToFile writes through a C++ stream and never
    // looks at the stream's state: what is written sits in the stream's
    // buffer, a write that fails only marks the stream, and the buffer's
    // last part is written when the stream is closed, by the destructor of
    // the kernel's local SmDatabaseIOFile, after the status has been
    // decided.  So it answered success for a file on a device with no
    // room (/dev/full) and for any write the system refused part way.
    // Here the same steps are taken (open, then SmBrepData::WritePartToDB),
    // and then the stream is closed and its state looked at.  A file the
    // failed write leaves is left as it is.  A file that cannot be opened
    // answers SM_ERR, as the kernel's own function does.
    SmDatabaseIOFile sDB;
    if (sDB.OpenFileForWrite (OutputFilename, eType, TRUE) != SM_SUCCESS) return SM_ERR;
    SmStatus status = SmBrepData::WritePartToDB (cr3DCurves, crSurfaces, crBooleanTrees, crBreps, sDB);
    if (status != SM_SUCCESS) return status;
    std::ofstream * out = (std::ofstream *) sDB.GetOutStreamPtr();
    if (out == NULL) return SM_ERR;
    out -> close();
    if (out -> fail()) return SM_ERR;
    return SM_SUCCESS;}




  SM_EXPORT SmStatus IwBrepData_ReadPartFromFile (const SmContext &crContext, 
						  const char *InputFileName,
						  SmTArray<SmCurve*> & r3DCurves,
						  SmTArray<SmSurface*> & rSurfaces,
						  SmTArray<long> & rBooleanTrees, 
						  SmTArray<SmBrep*> & rBreps,
						  SmFileType eType) {
    // The file is read as the format named, text (SM_ASCII) or binary
    // (SM_BINARY): the kernel does not find out for itself which of them a
    // file is.  Until 2026-12-06 eType was ignored here and every file was
    // read as text.

    // Until 2026-12-05 the name of the file was printed on the C standard
    // output here at every read ("Input file is: ..."), where the caller
    // could not stop it; the Lisp side says what it read unless it is asked
    // to be quiet.

    return SmBrepData::ReadPartFromFile (crContext, InputFileName, r3DCurves, rSurfaces, rBooleanTrees, rBreps, 
					 eType);}


  //SmEdge
  SM_EXPORT SmBSplineCurve * IwEdge_CreateBsplineCurve (SmContext * context, SmEdge * edge) {
    return(edge->CreateTrimmedNURBSCurve(*context));}

  SM_EXPORT SmBSplineCurve * IwEdge_CreateUVCurve (SmEdge * edge, const SmSurface * surface) {
    return(edge->GetUVTrimCurveOfSurface(surface));}


  SM_EXPORT void IwEdge_GetFaces (SmEdge * edge, SmTArray<SmFace*> & faces)
  {edge->GetFaces(faces);}

  //SmVertex
  SM_EXPORT void IwVertex_GetPoint (SmVertex * vertex, double * x, double * y, double * z) {
    
    SmPoint3d point = vertex->GetPoint();
    *x = point[0];
    *y = point[1];
    *z = point[2];}


  SM_EXPORT SmStatus IwBrep_CreateFacesFromSurface(SmBrep * brep, SmSurface *pSurface, SmContinuityType eOptContinuityToSplit, 
						   SmTArray<SmFace*> & rNewFaces) {

    SmExtent2d  extent2d = pSurface->GetNaturalUVDomain();
    return (brep->CreateFacesFromSurface(pSurface, extent2d, eOptContinuityToSplit, rNewFaces));}


  SM_EXPORT SmStatus IwBrep_CreateEndCapsFromSurface (SmBrep * brep, SmSurface * pSurface)
  {
    return (brep->CreateEndCapsFromSurface (pSurface, 3));
  }


  SM_EXPORT SmStatus IwBrep_CreateWireEdgeFromCurve(SmBrep * brep, SmCurve * curve)
  {
    SmEdge * edge;
    SmExtent1d  extent = curve->GetNaturalInterval();
    return (brep->CreateWireEdgeFromCurve(curve, extent, edge));}


  SM_EXPORT void IwBrep_AddBoxPrimitive(SmBrep * brep, double length, double width, double height,
					double x, double y, double z, double xx, double xy, double xz, 
					double yx, double yy, double yz)
  {
    SmPrimitiveCreation sPC(brep->GetInfiniteRegion());
    SmAxis2Placement sRef;
    sRef.SetCanonical(SmVector3d(x, y, z), SmVector3d(xx, xy, xz), SmVector3d(yx, yy, yz));
    sPC.CreateBox(length, width, height, sRef);
  }

   SM_EXPORT void IwBrep_AddTorusPrimitive(SmBrep * brep,
					   double major_radius,
					   double minor_radius,
					   double start_angle,
					   double end_angle,
					   double x, double y, double z,
					   double xx, double xy, double xz,
					   double yx, double yy, double yz)
   {
     SmPrimitiveCreation sPC(brep->GetInfiniteRegion());
     SmAxis2Placement sRef;
     sRef.SetCanonical(SmVector3d(x, y, z), SmVector3d(xx, xy, xz), SmVector3d(yx, yy, yz));
     sPC.CreateTorus(major_radius, minor_radius, start_angle, end_angle, sRef);
   }


  /*

  SM_EXPORT void IwBrep_AddBoxPrimitive(SmBrep * brep, SmContext * context, double length, double width, double height,
					double x, double y, double z, double xx, double xy, double xz, 
					double yx, double yy, double yz)
  {
    SmPrimitiveCreation sPC(brep->GetInfiniteRegion());
    SmAxis2Placement sRef;
    sRef.SetCanonical(SmVector3d(x, y, z), SmVector3d(xx, xy, xz), SmVector3d(yx, yy, yz));
    sPC.CreateBox(length, width, height, sRef);
  }

  */

  SM_EXPORT void IwBrep_AddConePrimitive(SmBrep * brep, SmContext * context, double height, double base_radius, double top_radius,
					 double start_angle, double end_angle, double x, double y, double z,
					 double xx, double xy, double xz, double yx, double yy, double yz)
  {

    SmPrimitiveCreation sPC(brep->GetInfiniteRegion());
    SmAxis2Placement sRef;
    sRef.SetCanonical(SmVector3d(x, y, z), SmVector3d(xx, xy, xz), SmVector3d(yx, yy, yz));
    sPC.CreateCone(height, base_radius, top_radius, start_angle, end_angle, sRef);
  }


  SM_EXPORT SmBrep * IwBrepMakeTransformedCopy (SmContext * context, SmBrep * brep_in, double x, double y, double z,
					      double xx, double xy, double xz,
					      double yx, double yy, double yz)
  {
    SmBrep *brep = new (*context) SmBrep(*brep_in);
    SmAxis2Placement sRef;
    sRef.SetCanonical(SmVector3d(x, y, z), SmVector3d(xx, xy, xz), SmVector3d(yx, yy, yz));

    if (SM_SUCCESS != brep->Transform(sRef))
     {
       delete brep;  // the copy made above, until 2026-12-05 left behind
       return(0);
     }
    return(brep);
  }


  SM_EXPORT SmBrep * IwBrepMakeScaledTransformedCopy (SmContext * context, SmBrep * brep_in, double x, double y, double z,
						      double xx, double xy, double xz,
						      double yx, double yy, double yz,
						      double sx, double sy, double sz)

  {
    SmBrep *brep = new (*context) SmBrep(*brep_in);
    SmAxis2Placement sRef;
    sRef.SetCanonical(SmVector3d(x, y, z), SmVector3d(xx, xy, xz), SmVector3d(yx, yy, yz));
    SmVector3d scale(sx, sy, sz);
    
    // a failure deletes the copy made above, until 2026-12-05 left behind
    if (SM_SUCCESS != brep->TurnToNURBS())
      {
	delete brep;
	return(0);
      }
    
    if (SM_SUCCESS != brep->Transform(sRef, &scale))
     {
       delete brep;
       return(0);
     }
    return(brep);
  }




  SM_EXPORT void IwBrep_AddLinearSweepPrimitive (SmBrep* brep, SmTArray<SmCurve*> & curves, double x, double y, double z, double distance)
  {
    SmPrimitiveCreation sPC(brep->GetInfiniteRegion());
    SmVector3d axis (x, y, z);
    SE(sPC.CreateLinearSweep(curves, axis, distance, 1, TRUE));
  }


  SM_EXPORT SmStatus IwBrep_CreateFaceFromSurface (SmBrep * brep, SmSurface * surface) {
    SmFace * face;
    return (brep->CreateFaceFromSurface(surface, surface->GetNaturalUVDomain(), face));
  }


  SM_EXPORT SmStatus IwBrep_SewFaces (SmBrep * brep, double d3DSewingTolerance, ULONG & rlSewnEdges,
				      ULONG & rlLaminaEdges, double & rdMaxVertexGap,
				      double & rdMaxEdgeGap) {
    return (brep->StitchFaces (d3DSewingTolerance, rlSewnEdges, rlLaminaEdges, rdMaxVertexGap, rdMaxEdgeGap));
  }


  /*
  SM_EXPORT void IwBrep_GetWireEdges (SmBrep * brep, SmTArray<SmEdge*> & edges) {
    brep->GetWireEdges(edges);}
  SM_EXPORT void IwBrep_GetEdges (SmBrep * brep, SmTArray<SmEdge*> & edges) {
    brep->GetEdges(edges);}
  SM_EXPORT SmCurve * IwEdge_GetCurve (SmEdge * edge) {
    return edge->GetCurve();}
  SM_EXPORT void IwBrep_GetCurves (SmBrep * brep, SmTArray<SmCurve*> & curves) {
    brep->GetCurves(curves);}
  */
    

  //iwface
  SM_EXPORT SmStatus IwFace_CreateCurvesByTrimming(SmFace* face, const SmContext & crContext, const double * cpdOpt3DCurveTolerance,
						   const SmTArray<SmCurve*> * cpOpt3DCurvesToTrim, const SmTArray<SmCurve*> * cpOptUVCurvesToTrim,
						   SmTArray<SmCurve*> * pOptNew3DCurves, SmTArray<SmCurve*> * pOptNewUVCurves,
						   SmBoolean bForceUVClassify) {
    return face->CreateCurvesByTrimming(crContext, (SmApproxTol3d *) cpdOpt3DCurveTolerance, cpOpt3DCurvesToTrim, cpOptUVCurvesToTrim,
					pOptNew3DCurves, pOptNewUVCurves, bForceUVClassify);}
  SM_EXPORT SmStatus IwFace_CreateOrientedTrimBoundary(SmFace* face, const SmContext & crContext, SmBoolean bCreateParameterSpaceCurves,
						       SmBoolean bMakeExtraParameterCurvesForSingularities, SmTArray<ULONG> & rLoops,
						       SmTArray<SmBSplineCurve*> & rTrimBoundary) {
    return face->CreateOrientedTrimBoundary(crContext, bCreateParameterSpaceCurves, bMakeExtraParameterCurvesForSingularities, rLoops, rTrimBoundary);}

  SM_EXPORT SmStatus IwFace_ComputePreciseProperties 
  (SmFace* face, 
   SmOrientType eOrientation, 
   double dDesiredAccuracy,
   const SmPoint3d & crOriginOfComputation, 
   double dEstimatedArea,
   double dFaceThickness, 
   double & rdDeltaArea, 
   double & rdDeltaVolume,
   SmTArray<SmVector3d> & rDeltaMoments) 
  {
    return face->ComputePreciseProperties
      (eOrientation, dDesiredAccuracy, crOriginOfComputation, dEstimatedArea, dFaceThickness,
       rdDeltaArea, rdDeltaVolume, rDeltaMoments);}

  //  SM_EXPORT SmSurface * IwFace_GetSurface(SmFace * face) {return face->GetSurface();}


  SM_EXPORT SmBSplineSurface * IwFace_GetSurface(SmFace * face) 
  {
    
    SmSurface * surface = face->GetSurface();
    return SM_CAST_PTR(SmBSplineSurface, surface);
    
  }


  SM_EXPORT void IwFace_GetEdges (SmFace * face, SmTArray<SmEdge*> & edges) {face->GetEdges(edges);}


  //SmRegion
  SM_EXPORT void IwRegion_GetShells (SmRegion * region, SmTArray<SmShell*> & shells) {region->GetShells(shells);}
  SM_EXPORT SmBoolean IwRegion_IsVoid (SmRegion * region) {return region->IsVoid();}

  //SmCompositeCurve
  SM_EXPORT SmStatus BuildCompositesFromCurves (const SmContext & crContext,
						const SmTArray<SmBSplineCurve*> & crCurves,
						double dSamePointTolerance,
						double dDistanceToCreateLine, 
						SmTArray<SmCompositeCurve*> & rComposites) {
    return SmCompositeCurve::BuildCompositesFromCurves (crContext, crCurves, 0,
							0.0, dSamePointTolerance,
							0.0, 0.0, dDistanceToCreateLine, 0.0, rComposites);}

  SM_EXPORT SmBSplineCurve * IwCompositeCurve_IwCompositeCurve (const SmContext & crContext,
								const SmTArray<SmCurve*> & crCurves) {

    ULONG dimension=3;
    SmCompositeCurve cCurve (dimension, crCurves, 1, NULL, NULL);
    SmBSplineCurve  * nurb = NULL;
    // nurb stays NULL when the composite cannot be made
    (void) cCurve.MakeCompositeNurb(crContext,nurb);
    return (nurb);

}

  SM_EXPORT SmStatus MakeCompositeNurb (SmCompositeCurve * composite,
 					const SmContext & context,
					SmBSplineCurve *& nurb) {
    return composite->MakeCompositeNurb(context, nurb);}
    
  SM_EXPORT void IwCompositeCurve_Dump (SmCompositeCurve * object)
  {
    object->Dump();
  }


  SM_EXPORT void IwCompositeCurve_finalize(SmCompositeCurve* curve) {delete curve;}



  // SmSolution

  // Extract 3D point from SmSolution
  SM_EXPORT SmStatus IwSolution_GetPoint (SmSolution * solution, 
					  SmPoint3d & solution_point,
					  SmPoint3d * solution_param)

  {
    SmStatus status = solution->GetPoint(0, solution_point, solution_param);
    return status;
  }




  //TArray<ULONG>
  SM_EXPORT SmTArray<ULONG> *IwTArrayULong_IwTArrayULong(SmContext* c) { return new (c)SmTArray<ULONG>(); }
  SM_EXPORT void IwTArrayULong_finalize(SmTArray<ULONG>* a) { delete a; }
  SM_EXPORT ULONG IwTArrayULong_GetSize(SmTArray<ULONG> *a) { return a->GetSize(); }
  SM_EXPORT ULONG IwTArrayULong_GetAt(SmTArray<ULONG> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayULong_Add(SmTArray<ULONG> *a, ULONG d) { return a->Add(d); }


  //TArray<long>
  SM_EXPORT SmTArray<long> *IwTArrayLong_IwTArrayLong(SmContext* c) { return new (c)SmTArray<long>(); }
  SM_EXPORT void IwTArrayLong_finalize(SmTArray<long>* a) { delete a; }
  SM_EXPORT long IwTArrayLong_GetSize(SmTArray<long> *a) { return a->GetSize(); }
  SM_EXPORT long IwTArrayLong_GetAt(SmTArray<long> *a, long i) { return (*a)[i]; }
  SM_EXPORT long IwTArrayLong_Add(SmTArray<long> *a, long d) { return a->Add(d); }


  //TArray<double>
  SM_EXPORT SmTArray<double> *IwTArrayDouble_IwTArrayDouble(SmContext* c) { return new (c)SmTArray<double>(); }
  SM_EXPORT void IwTArrayDouble_finalize(SmTArray<double> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayDouble_GetSize(SmTArray<double> *a) { return a->GetSize(); }
  SM_EXPORT double IwTArrayDouble_GetAt(SmTArray<double> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayDouble_Add(SmTArray<double> *a, double d) { return a->Add(d); }

  //TArray<SmOrientType>
  SM_EXPORT SmTArray<SmOrientType> *IwTArrayIwOrientationType_IwTArrayIwOrientationType(SmContext* c) { return new (c)SmTArray<SmOrientType>(); }
  SM_EXPORT void IwTArrayIwOrientationType_finalize(SmTArray<SmOrientType> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwOrientationType_GetSize(SmTArray<SmOrientType> *a) { return a->GetSize(); }
  SM_EXPORT SmOrientType IwTArrayIwOrientationType_GetAt(SmTArray<SmOrientType> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwOrientationType_Add(SmTArray<SmOrientType> *a, SmOrientType d) { return a->Add(d); }

  //TArray<SmPoint3d> //XXX: Notice that Point3d is not a pointer, to implement this, copying must be done
  SM_EXPORT SmTArray<SmPoint3d> *IwTArrayIwPoint3d_IwTArrayIwPoint3d(SmContext* c) { return new (c)SmTArray<SmPoint3d>(); }
  SM_EXPORT void IwTArrayIwPoint3d_finalize(SmTArray<SmPoint3d> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwPoint3d_GetSize(SmTArray<SmPoint3d> *a) { return a->GetSize(); }
  SM_EXPORT SmPoint3d *IwTArrayIwPoint3d_GetAt(SmTArray<SmPoint3d> *a, ULONG i) { return &((*a)[i]); } //XXX we may want another method which allocates copies
  SM_EXPORT ULONG IwTArrayIwPoint3d_Add(SmTArray<SmPoint3d> *a, SmPoint3d* d) { return a->Add(*d); }



  //TArray<SmPoint2d> //XXX: Notice that Point2d is not a pointer, to implement this, copying must be done
  SM_EXPORT SmTArray<SmPoint2d> *IwTArrayIwPoint2d_IwTArrayIwPoint2d(SmContext* c) { return new (c)SmTArray<SmPoint2d>(); }
  SM_EXPORT void IwTArrayIwPoint2d_finalize(SmTArray<SmPoint2d> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwPoint2d_GetSize(SmTArray<SmPoint2d> *a) { return a->GetSize(); }
  SM_EXPORT SmPoint2d *IwTArrayIwPoint2d_GetAt(SmTArray<SmPoint2d> *a, ULONG i) { return &((*a)[i]); } //XXX we may want another method which allocates copies
  SM_EXPORT ULONG IwTArrayIwPoint2d_Add(SmTArray<SmPoint2d> *a, SmPoint2d* d) { return a->Add(*d); }


  //TArray<SmBSplineCurve*>
  SM_EXPORT SmTArray<SmBSplineCurve *> *IwTArrayIwBSplineCurveP_IwTArrayIwBSplineCurveP(SmContext* c) { return new (c)SmTArray<SmBSplineCurve *>(); }
  SM_EXPORT void IwTArrayIwBSplineCurveP_finalize(SmTArray<SmBSplineCurve*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwBSplineCurveP_GetSize(SmTArray<SmBSplineCurve*> *a) { return a->GetSize(); }
  SM_EXPORT SmBSplineCurve * IwTArrayIwBSplineCurveP_GetAt(SmTArray<SmBSplineCurve *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwBSplineCurveP_Add(SmTArray<SmBSplineCurve *> *a, SmBSplineCurve *d) { return a->Add(d); }


  //TArray<SmEdge*>
  SM_EXPORT SmTArray<SmEdge *> *IwTArrayIwEdgeP_IwTArrayIwEdgeP(SmContext* c) { return new (c)SmTArray<SmEdge *>(); }
  SM_EXPORT void IwTArrayIwEdgeP_finalize(SmTArray<SmEdge*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwEdgeP_GetSize(SmTArray<SmEdge*> *a) { return a->GetSize(); }
  SM_EXPORT SmEdge * IwTArrayIwEdgeP_GetAt(SmTArray<SmEdge *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwEdgeP_Add(SmTArray<SmEdge *> *a, SmEdge *d) { return a->Add(d); }


  //TArray<SmCompositeCurve*>
  SM_EXPORT SmTArray<SmCompositeCurve *> *IwTArrayIwCompositeCurveP_IwTArrayIwCompositeCurveP(SmContext* c) { return new (c)SmTArray<SmCompositeCurve *>(); }
  SM_EXPORT void IwTArrayIwCompositeCurveP_finalize(SmTArray<SmCompositeCurve*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwCompositeCurveP_GetSize(SmTArray<SmCompositeCurve*> *a) { return a->GetSize(); }
  SM_EXPORT SmCompositeCurve * IwTArrayIwCompositeCurveP_GetAt(SmTArray<SmCompositeCurve *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwCompositeCurveP_Add(SmTArray<SmCompositeCurve *> *a, SmCompositeCurve *d) { return a->Add(d); }


  //TArray<SmCurve*>
  SM_EXPORT SmTArray<SmCurve *> *IwTArrayIwCurveP_IwTArrayIwCurveP(SmContext* c) { return new (c)SmTArray<SmCurve *>(); }
  SM_EXPORT void IwTArrayIwCurveP_finalize(SmTArray<SmCurve*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwCurveP_GetSize(SmTArray<SmCurve*> *a) { return a->GetSize(); }
  SM_EXPORT SmCurve * IwTArrayIwCurveP_GetAt(SmTArray<SmCurve *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwCurveP_Add(SmTArray<SmCurve *> *a, SmCurve *d) { return a->Add(d); }

  //TArray<SmSurface*>
  SM_EXPORT SmTArray<SmSurface *> *IwTArrayIwSurfaceP_IwTArrayIwSurfaceP(SmContext* c) { return new (c)SmTArray<SmSurface *>(); }
  SM_EXPORT void IwTArrayIwSurfaceP_finalize(SmTArray<SmSurface*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwSurfaceP_GetSize(SmTArray<SmSurface*> *a) { return a->GetSize(); }
  SM_EXPORT SmSurface * IwTArrayIwSurfaceP_GetAt(SmTArray<SmSurface *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwSurfaceP_Add(SmTArray<SmSurface *> *a, SmSurface *d) { return a->Add(d); }


  //TArray<SmBrep*>
  SM_EXPORT SmTArray<SmBrep *> *IwTArrayIwBrepP_IwTArrayIwBrepP(SmContext* c) { return new (c)SmTArray<SmBrep *>(); }
  SM_EXPORT void IwTArrayIwBrepP_finalize(SmTArray<SmBrep*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwBrepP_GetSize(SmTArray<SmBrep*> *a) { return a->GetSize(); }
  SM_EXPORT SmBrep * IwTArrayIwBrepP_GetAt(SmTArray<SmBrep *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwBrepP_Add(SmTArray<SmBrep *> *a, SmBrep *d) { return a->Add(d); }

  //TArray<SmFace*>
  SM_EXPORT SmTArray<SmFace *> *IwTArrayIwFaceP_IwTArrayIwFaceP(SmContext* c) { return new (c)SmTArray<SmFace *>(); }
  SM_EXPORT void IwTArrayIwFaceP_finalize(SmTArray<SmFace*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwFaceP_GetSize(SmTArray<SmFace*> *a) { return a->GetSize(); }
  SM_EXPORT SmFace * IwTArrayIwFaceP_GetAt(SmTArray<SmFace *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwFaceP_Add(SmTArray<SmFace *> *a, SmFace *d) { return a->Add(d); }

  //TArray<SmAssemblyInstance*>
  SM_EXPORT SmTArray<SmAssemblyInstance *> *IwTArrayIwAssemblyInstanceP_IwTArrayIwAssemblyInstanceP(SmContext* c) { return new (c)SmTArray<SmAssemblyInstance *>(); }
  SM_EXPORT void IwTArrayIwAssemblyInstanceP_finalize(SmTArray<SmAssemblyInstance*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwAssemblyInstanceP_GetSize(SmTArray<SmAssemblyInstance*> *a) { return a->GetSize(); }
  SM_EXPORT SmAssemblyInstance * IwTArrayIwAssemblyInstanceP_GetAt(SmTArray<SmAssemblyInstance *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwAssemblyInstanceP_Add(SmTArray<SmAssemblyInstance *> *a, SmAssemblyInstance *d) { return a->Add(d); }


  //TArray<SmVertex*>
  SM_EXPORT SmTArray<SmVertex *> *IwTArrayIwVertexP_IwTArrayIwVertexP(SmContext* c) { return new (c)SmTArray<SmVertex *>(); }
  SM_EXPORT void IwTArrayIwVertexP_finalize(SmTArray<SmVertex*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwVertexP_GetSize(SmTArray<SmVertex*> *a) { return a->GetSize(); }
  SM_EXPORT SmVertex * IwTArrayIwVertexP_GetAt(SmTArray<SmVertex *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwVertexP_Add(SmTArray<SmVertex *> *a, SmVertex *d) { return a->Add(d); }


  //TArray<SmRegion*>
  SM_EXPORT SmTArray<SmRegion *> *IwTArrayIwRegionP_IwTArrayIwRegionP(SmContext* c) { return new (c)SmTArray<SmRegion *>(); }
  SM_EXPORT void IwTArrayIwRegionP_finalize(SmTArray<SmRegion*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwRegionP_GetSize(SmTArray<SmRegion*> *a) { return a->GetSize(); }
  SM_EXPORT SmRegion * IwTArrayIwRegionP_GetAt(SmTArray<SmRegion *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwRegionP_Add(SmTArray<SmRegion *> *a, SmRegion *d) { return a->Add(d); }


  //TArray<SmShell*>
  SM_EXPORT SmTArray<SmShell *> *IwTArrayIwShellP_IwTArrayIwShellP(SmContext* c) { return new (c)SmTArray<SmShell *>(); }
  SM_EXPORT void IwTArrayIwShellP_finalize(SmTArray<SmShell*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwShellP_GetSize(SmTArray<SmShell*> *a) { return a->GetSize(); }
  SM_EXPORT SmShell * IwTArrayIwShellP_GetAt(SmTArray<SmShell *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwShellP_Add(SmTArray<SmShell *> *a, SmShell *d) { return a->Add(d); }




  //TArray<SmAttribute*>
  SM_EXPORT SmTArray<SmAttribute *> *IwTArrayIwAttributeP_IwTArrayIwAttributeP(SmContext* c) { return new (c)SmTArray<SmAttribute *>(); }
  SM_EXPORT void IwTArrayIwAttributeP_finalize(SmTArray<SmAttribute*> *a) { delete a; }
  SM_EXPORT ULONG IwTArrayIwAttributeP_GetSize(SmTArray<SmAttribute*> *a) { return a->GetSize(); }
  SM_EXPORT SmAttribute * IwTArrayIwAttributeP_GetAt(SmTArray<SmAttribute *> *a, ULONG i) { return (*a)[i]; }
  SM_EXPORT ULONG IwTArrayIwAttributeP_Add(SmTArray<SmAttribute *> *a, SmAttribute *d) { return a->Add(d); }


  //SmSolutionArray
  
  SM_EXPORT SmSolutionArray * IwSolutionArray_IwSolutionArray(SmContext* context, ULONG size){
    return new(context) SmSolutionArray(size);}
  
  SM_EXPORT void IwSolutionArray_finalize(SmSolutionArray * sarray) {delete sarray;}
  
  SM_EXPORT ULONG IwSolutionArray_GetSize(SmSolutionArray * a) {return a->GetSize();}
  //
  // FLAG -- look at just directly returning the solution result
  //
  SM_EXPORT SmSolution * IwSolutionArray_GetAt(SmSolutionArray * a, ULONG i) {return new SmSolution((*a)[i]);}
  SM_EXPORT double IwSolutionArray_GetvStartAt(SmSolutionArray * a, ULONG i, ULONG j) {return (*a)[i].m_vStart[j];}
  SM_EXPORT double IwSolutionArray_GetvEndAt(SmSolutionArray * a, ULONG i, ULONG j) {return (*a)[i].m_vEnd[j];}

  SM_EXPORT void IwSolution_finalize(SmSolution * solution) {delete solution;}





#include <SmTopologySweep.h>
#include <SmSweepGeometryCreation.h>
#include <SmTransSweepGeometry.h>



  SM_EXPORT SmBrep * IwLinearSweep (SmContext * context, SmBrep * brep_in, double x, double y, double z) {

    SmBrep *brep = new (*context) SmBrep(*brep_in);
    
    SmTArray<SmFace*> sBrepFaces;
    brep->GetFaces(sBrepFaces);

    SmTArray<SmEdge*> sBrepEdges;
    brep->GetEdges(sBrepEdges);


    SmVector3d sAxis(x, y, z);

    SmTranslationalSweepGeometry sXTSG(sAxis);
    SmTopologySweep sXSweep(sXTSG);

    //sXSweep.DoSweep(brep, brep->GetInfiniteRegion(), &sBrepFaces, NULL, NULL, NULL, NULL, NULL);

    sXSweep.DoSweep(brep, brep->GetInfiniteRegion(), &sBrepFaces, &sBrepEdges, NULL, NULL, NULL, NULL);

    // sXSweep.DoSweep(brep, brep->GetInfiniteRegion(), NULL, &sBrepEdges, NULL, NULL, NULL, NULL);
    
    return (brep);

  }



  SM_EXPORT SmStatus IwBrep_ComputeProperties(SmBrep * brep, 
					      double edge_tess_tolerance, 
					      double face_tess_tolerance,
					      SmPoint3d & origin,
					      double & area, 
					      double & volume, 
					      SmPoint3d & barycenter)

  {
    
    SmVector3d moments[8];
    SmRegion * pRegion = brep->GetInfiniteRegion();

    SmStatus result = pRegion->ComputeProperties(edge_tess_tolerance,
						 face_tess_tolerance,
						 origin,
						 area,
						 volume,
						 barycenter,
						 moments);
    return result;
  }



  
  SM_EXPORT SmStatus IwBrep_ComputePreciseProperties(SmBrep * brep, 
						     double accuracy,
						     double & area,
						     double & volume,
						     double & mass,
						     SmTArray<SmVector3d> & moments)
  {
    // ACCURACY is the kernel's own: relative, a fraction of the answer,
    // the same for a model of any size.  It is handed on as given.  Until
    // 2026-12-04 this function was given the brep's tolerance, a length,
    // and handed the kernel a hundredth of it as if it were a fraction:
    // a large model was then measured loosely and a small one more
    // tightly than the kernel is meant to be asked for.
    // The kernel's own defaults: density 1, and no thickness for a face
    // and no radius for a wire edge.  A thickness here makes the kernel
    // treat every face that bounds no solid as a thin solid: its area is
    // then counted on both sides and it is given a volume of area times
    // thickness.  A radius does the same for a wire edge, as a tube.
    SmMassPropertyBehavior behavior;
    SmPoint3d origin(0,0,0);

    SmStatus result = brep->ComputePreciseProperties(accuracy,
						     origin,
						     behavior,
						     area,
						     volume,
						     mass,
						     moments);
    if (result != SM_SUCCESS) return result;
    // The kernel answers eight moment vectors, of which the first four are
    // added to below.  An answer with fewer is not one to index into.
    if (moments.GetSize() < 4) return SM_ERR;

    // With those defaults the kernel measures the faces between a solid
    // and the space outside it, and nothing of a face with the same
    // region on both sides: an open sheet, or a face hanging off a solid.
    // Such a face has an area, counted here once, with its area moments;
    // it encloses nothing, so it adds no volume and no mass.
    SmExtent3d box;
    result = brep->CalculateBoundingBox(box);
    if (result != SM_SUCCESS) return result;
    SmVector3d size = box.GetSize();
    double side = size.x > size.y ? size.x : size.y;
    if (size.z > side) side = size.z;
    double estimated_area = side * side / 100.0;

    SmTArray<SmFace*> faces;
    brep->GetFaces(faces);
    for (ULONG i = 0; i < faces.GetSize(); i++)
      {
	SmFaceuse * use = faces[i]->GetUpwardFaceuse();
	if (use->GetShell()->GetRegion() != use->GetMate()->GetShell()->GetRegion()) continue;

	double face_area = 0.0, face_volume = 0.0;
	SmTArray<SmVector3d> face_moments;
	result = faces[i]->ComputePreciseProperties(use->GetOrientation(), accuracy, origin,
						    estimated_area, 0.0,
						    face_area, face_volume, face_moments);
	if (result != SM_SUCCESS) return result;
	if (face_moments.GetSize() < 4) return SM_ERR;
	area += face_area;
	for (ULONG k = 0; k < 4; k++) moments[k] = moments[k] + face_moments[k];
      }

    // The kernel's own dump of each moment vector, as before, for as many
    // as there are (eight from the kernel).
    for (ULONG k = 0; k < moments.GetSize() && k < 8; k++) moments[k].Dump();


    return result;
  }


  // Where a point is with respect to a brep: 1 when it is on a face, an
  // edge or a vertex of the brep or in a region of it that is filled, 0
  // when it is in the region around the brep or in a void inside it, and
  // -1 when the kernel could not say.  The kernel is asked to look at the
  // boundary first (SmBrep::Point3DClassify with bDoBoundaryIntersections
  // TRUE), so that a point on a face is not given to one of the two
  // regions the face lies between.
  //
  // Until 2026-12-06 this was commented out and the Lisp that calls it
  // found no such function in the library.  As it stood it answered a
  // boolean, did not look at the boundary, took a failed classification
  // for a point outside and a void for the inside.
  SM_EXPORT int IwBrep_Point_Classify (SmBrep * brep, const SmPoint3d & point)
  {
    SmPointClassification sPC;

    if (brep->Point3DClassify(point, SM_EFF_ZERO, TRUE, sPC) != SM_SUCCESS)
      {
	return -1;
      }

    switch (sPC.GetPointClass())
      {
      case SM_PC_VERTEX:
      case SM_PC_EDGE:
      case SM_PC_FACE:
	return 1;
      case SM_PC_REGION:
	{
	  SmRegion * pRegion = (SmRegion *) sPC.GetObject();
	  if (pRegion == NULL)
	    {
	      return -1;
	    }
	  return (pRegion == brep->GetInfiniteRegion() || pRegion->IsVoid()) ? 0 : 1;
	}
      default:
	return -1;
      }
  }


  SM_EXPORT SmStatus IwBrep_CalculateTightBoundingBox(SmBrep * brep, SmExtent3d extent)
  {
    return brep -> CalculateTightBoundingBox(extent);
  }


  //
  // SmAssertReport and SmTarray<SmAssertReport> functions
  //

  /*
  SM_EXPORT SmAssertArray * IwAssertArray_IwAssertArray ()
  {
    return SmAssertArray();
  }
  
  SM_EXPORT SmTArray<SmAssertReport *> & IwAssertArray_GetReports (SmAssertArray * assertarray)
  {
    return assertarray -> GetReports();
  }

  SM_EXPORT ULONG IwTArrayIwAssertReport_GetSize (SmTArray<SmAssertReport *> * reportarray)
  {
    return reportarray->GetSize();
  }

  SM_EXPORT SmAssertReport * IwTArrayIwAssertReport_GetAt (SmTArray<SmAssertReport *> * reportarray, ULONG i)
  {
    return reportarray->GetAt(i);
  }

  SM_EXPORT void IwAssertReport_Dump (SmAssertReport * report)
  {
    report->Dump();
  }
  */


   /*******************************************************************
PURPOSE: Elevate the degree of an SmBSplineCurve to the specified target degree.
RETURNS: Pointer to new elevated curve on success, NULL on error
   ***********************************************************************/
   SM_EXPORT SmStatus IwBSplineCurve_CreateDegreeElevatedCurve(const SmContext& context, 
						  SmBSplineCurve* curve, 
						  int targetDegree)
   {
     return (curve->DegreeElevate(targetDegree));

   }


 }









/*
 * Hidden-line curves of a Brep through the kernel's SmHCR, the machinery
 * SmBrep::OutputGraphics runs under SM_DM_HIDDENLINE, but returning the
 * curves instead of drawing them.  The Lisp side binds this only under
 * the feature smlib-hcr.
 *
 * View vector: SmHCR's crViewVector is the direction of looking (rays are
 * cast from the geometry toward the eye, i.e. against it); Gendl's
 * projection-vector points from the model toward the eye, so the Lisp caller
 * passes the reversed projection-vector.  Confirm with a box on first link:
 * exactly nine edges must come back visible.
 */
#include <SmHCR.h>

extern "C" {

  SM_EXPORT SmStatus IwBrep_HiddenLineCurves
  (SmBrep              * brep,               // in : the brep (never modified; SmHCR works on its own copy)
   SmContext           * context,            // in : context for the copies returned
   SmPoint3d           * viewVector,         // in : direction of looking, see the note above
   double                tolerance,          // in : 3D approximation tolerance (0.0 -> from the brep, as OutputGraphics does)
   double                angleTolRad,        // in : angular tolerance for walking silhouettes (OutputGraphics uses m_dCrvTessAngle)
   SmBoolean             displaySeams,       // in : TRUE = seams count as visible edges
   SmBoolean             displaySmoothEdges, // in : TRUE = G1 manifold edges count as visible edges
   SmTArray<SmCurve*>  * visibleCurves)      // out: copies of the visible curve intervals, model orientation
  {
    if (tolerance < SM_EFF_ZERO)
      {
        SmExtent3d bbox;
        brep->CalculateBoundingBox(bbox);
        tolerance = smos_Min(10.0 * brep->GetTolerance(),
                             SM_ZONE_TOL_3D * bbox.GetSize().Length());
      }

    SmVector3d view(*viewVector);
    SmHCR hcr(*context, brep, view, tolerance, angleTolRad, displaySeams, displaySmoothEdges);

    SmStatus status = hcr.ComputeGlobalVisibility();
    if (status != SM_SUCCESS) return status;

    hcr.GetVisibleCurves(*visibleCurves);
    return SM_SUCCESS;
  }

  /*
   * The hidden intervals live in SmHCR::m_pInvisibleCurves, which has no
   * accessor.  Options, in order of preference: ask upstream for a
   * GetInvisibleCurves() beside GetVisibleCurves(); or compile this file
   * with -DGENDL_HCR_INVISIBLE and the `#define private public' trick on
   * SmHCR.h (layout-safe, ugly); or leave dashed hidden curves to the
   * mesh pass in geom-base (hidden-line.lisp), which already has them.
   */
#ifdef GENDL_HCR_INVISIBLE
  SM_EXPORT SmStatus IwBrep_HiddenLineCurvesWithHidden
  (SmBrep * brep, SmContext * context, SmPoint3d * viewVector,
   double tolerance, double angleTolRad, SmBoolean displaySeams, SmBoolean displaySmoothEdges,
   SmTArray<SmCurve*> * visibleCurves, SmTArray<SmCurve*> * hiddenCurves)
  {
    // requires SmHCR.h included under `#define private public'
    return SM_ERROR_NOT_IMPLEMENTED;
  }
#endif

}
