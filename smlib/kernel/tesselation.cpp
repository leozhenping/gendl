/*
 * Copyright © 2026 Genworks International
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.  Distributed WITHOUT
 * ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
 *
 * tesselation.cpp -- a brep's tessellation as arrays the Lisp side can
 * read, and as a polygonal brep, for Gendl's smlib system.  The kernel is
 * SMLib 10 from NVIDIA's open-source usd-brep; see ../NOTICE.
 */


#include <fstream>

#include <SmTypes.h>
#include <SmSmlibAll.h>
#include <nurbs.h>
#include <SmTess.h>




class SM_EXPORT SmPolygonOutputInMem : public SmPolygonOutputCallback
{
public:
  ULONG s_lPolygonType;
  ULONG s_lNumberTriangles;

  SmTArray<ULONG>  sPolygonVertexCounts;
  SmTArray<ULONG>  sPolygonVertexIndices;
  SmTArray<SmPoint3d>  sPolygon3DPoints;
  SmTArray<SmVector3d>  sSurfaceNormals;
  SmTArray<SmVector2d>  sPolygonUVPoints;
  SmTArray<ULONG>  sFaceVertexCountCounts;
  SmTArray<ULONG>  sFaceVertexIndexCounts;
  SmTArray<ULONG>  sFaceVertexCounts;

  SmPolygonOutputInMem() {};
  virtual ~SmPolygonOutputInMem() {};

  virtual SmStatus OutputMesh(SmTArray<ULONG> & rPolygonVertexCounts,
			      SmTArray<ULONG> & rPolygonVertexIndices,
			      SmTArray<SmPoint3d> & rPolygon3DPoints,
			      SmTArray<SmVector3d> & rSurfaceNormals,
			      SmTArray<SmPoint2d> & rPolygonUVPoints,
			      SmSurface * pSurface, SmFace * pFace,
			      SmGfxArraySet *pArraySet=NULL);


  virtual SmStatus OutputPolygon (ULONG polygon_type,
				  ULONG num_points,
				  SmPoint3d * spoints,
				  SmVector3d * snormals,
				  SmPoint2d * uvpoints,
				  SmSurface * surface,
				  SmFace * face,
				  SmGfxArraySet *pArraySet=NULL);


};


SmStatus SmPolygonOutputInMem::OutputMesh (SmTArray<ULONG> & rPolygonVertexCounts,
					   SmTArray<ULONG> & rPolygonVertexIndices,
					   SmTArray<SmPoint3d> & rPolygon3DPoints,
					   SmTArray<SmVector3d> & rSurfaceNormals,
					   SmTArray<SmPoint2d> & rPolygonUVPoints,
					   SmSurface * pSurface, SmFace * pFace,
					   SmGfxArraySet *pArraySet)
{

  //printf (";; Vertex Counts\n");
  //printf( "(");
  //for ( ULONG i = 0; i < rPolygonVertexCounts.GetSize(); i++) {
  //printf ("%lu\n", rPolygonVertexCounts[i]);}
  //printf (")\n");


  sPolygonVertexCounts.Append(rPolygonVertexCounts);
  sPolygonVertexIndices.Append(rPolygonVertexIndices);
  sPolygon3DPoints.Append(rPolygon3DPoints);
  sSurfaceNormals.Append(rSurfaceNormals);
  sPolygonUVPoints.Append(rPolygonUVPoints);
  sFaceVertexCounts.Add(rPolygon3DPoints.GetSize());
  sFaceVertexCountCounts.Add(rPolygonVertexCounts.GetSize());
  sFaceVertexIndexCounts.Add(rPolygonVertexIndices.GetSize());

  return SM_SUCCESS;
}


SmStatus SmPolygonOutputInMem::OutputPolygon (ULONG polygon_type,
					      ULONG num_points,
					      SmPoint3d * spoints,
					      SmVector3d * snormals,
					      SmPoint2d * uvpoints,
					      SmSurface * surface,
					      SmFace * face,
					      SmGfxArraySet *pArraySet)

{
  //printf (";;  Vertex count\n");
  //printf ("%lu\n", num_points);
  
  sPolygonVertexCounts.Add(num_points);

  for (ULONG i = 0; i < num_points; i++)
    { 
      sPolygon3DPoints.Add(spoints[i]);
    }

  for (ULONG i = 0; i < num_points; i++)
    { 
      sPolygonUVPoints.Add(uvpoints[i]);
    }

  for (ULONG i = 0; i < num_points; i++)
    { 
      sSurfaceNormals.Add(snormals[i]);
    }

  return SM_SUCCESS;
}



extern "C" {

  SM_EXPORT int writeTrianglesInMem(SmBrep * brep, 
				    SmContext * context, 
				    ULONG min_number_of_segments, 
				    double min_3d_edge,
				    double min_parametric_ratio, 
				    double min_edge_ratio_uv, 
				    double max_3d_edge,
				    double max_chord_height, 
				    double max_angle_degrees, 
				    double max_aspect_ratio,
				    SmTArray<ULONG> & sPolygonVertexCounts,
				    SmTArray<ULONG> & sPolygonVertexIndices,
				    SmTArray<SmPoint3d> & sPolygon3DPoints,
				    SmTArray<SmPoint2d> & sPolygonUVPoints,
				    SmTArray<SmVector3d> & sSurfaceNormals,
				    SmTArray<ULONG> & sFaceVertexCountCounts,
				    SmTArray<ULONG> & sFaceVertexIndexCounts,
				    SmTArray<ULONG> & sFaceVertexCounts)
  {

    SmCurveTessDriver sCrvTess(min_number_of_segments, max_chord_height, max_angle_degrees, 
			       max_3d_edge, min_parametric_ratio);
    SmSurfaceTessDriver sSrfTess(max_chord_height, max_angle_degrees, max_3d_edge, min_3d_edge, 
				 min_edge_ratio_uv, max_aspect_ratio);

    // The copy is not deleted here, and must not be: the tessellator keeps
    // the brep it is handed, splits its edges and deletes it when it is
    // itself destroyed, at the end of this function.  A delete here would
    // be a second one.
    SmBrep *pCopy = new (*context) SmBrep(*brep);
    SmBoolean rbFailedFaces = FALSE;
    SmTess sTess(*context, sCrvTess, sSrfTess);
    sTess.DoTessellation(pCopy, rbFailedFaces);
    SM_ASSERT(rbFailedFaces == FALSE);
    SmPolygonOutputInMem sPolyOutput;
    sPolyOutput.s_lNumberTriangles = 0;
    sPolyOutput.SetOutputType(SM_PO_TRIANGLE_MESH);	
    //sPolyOutput.SetOutputType(SM_PO_QUADRALATERALS);
    SmStatus result = sTess.OutputPolygons (sPolyOutput);
    if (result != SM_SUCCESS)
      {
	smos_ErrorMessage(result,FILE_NAME,LINE_NUMBER,NULL); 
      }
    
    SM_ASSERT(result == SM_SUCCESS);

    sPolygonVertexCounts = sPolyOutput.sPolygonVertexCounts;
    sPolygonVertexIndices = sPolyOutput.sPolygonVertexIndices;
    sPolygon3DPoints = sPolyOutput.sPolygon3DPoints;
    sPolygonUVPoints = sPolyOutput.sPolygonUVPoints;
    sSurfaceNormals = sPolyOutput.sSurfaceNormals;
    sFaceVertexCountCounts = sPolyOutput.sFaceVertexCountCounts;
    sFaceVertexIndexCounts = sPolyOutput.sFaceVertexIndexCounts;
    sFaceVertexCounts = sPolyOutput.sFaceVertexCounts;
    return(0);
  }




  SM_EXPORT SmPolyBrep * Brep_Brep_to_PolyBrep_Conversion (SmBrep * pBrep,
							   double dCHTol,
							   double dCrvTessAngle, 
							   double dSrfTessAngle, 
							   double dMax3DEdge,
							   double dMaxAspect, 
							   SmBoolean bSmoothResults, 
							   SmBoolean * rbFailedFaces,
							   ULONG * rlNumLamina
							   )

  {
    // The kernel can answer success with no poly brep (it takes every face
    // to be hidden then) before it has counted the lamina edges, so the
    // count starts out as an answer.
    SmBoolean xrbFailedFaces = FALSE;
    ULONG xrlNumLamina = 0;
    
    // SmPolyBrep *polybrep = pBrep->new(crContext) SmPolyBrep(SM_EFF_ZERO);
    SmPolyBrep *polybrep = NULL;

    SmStatus result = pBrep->ConvertToPolyBrep
      (polybrep, xrbFailedFaces, xrlNumLamina, dCHTol, dCrvTessAngle, dSrfTessAngle, dMax3DEdge,
       dMaxAspect, FALSE, bSmoothResults);

    // Nothing is left to delete when the conversion fails: the kernel sets
    // the pointer it is handed to null first and to the poly brep last, when
    // nothing can fail any more, and until then the poly brep belongs to its
    // tessellator, which deletes it when the conversion returns
    // (SmBrep::ConvertToPolyBrep in usd-brep's SmBrep.cpp, SmTess::~SmTess in
    // SmTess.cpp).
    if (result != SM_SUCCESS)
      return NULL;

    // The two counts go back through the variables the caller passes for
    // them.  Until 2026-12-05 those were never written, and the counts were
    // printed on the C standard output at every conversion instead.
    if (rbFailedFaces != NULL) *rbFailedFaces = xrbFailedFaces;
    if (rlNumLamina != NULL) *rlNumLamina = xrlNumLamina;

    return polybrep;
  }

  // Gives back a poly brep that Brep_Brep_to_PolyBrep_Conversion answered.
  // It is the caller's own: the conversion makes it and keeps nothing of it.
  SM_EXPORT void IwPolyBrep_finalize (SmPolyBrep * polybrep) {delete polybrep;}

  

  //
  // FLAG -- put this back after we figure out Brep_to_PolyBrep_Conversion replacement.
  //
  /*

  SM_EXPORT SmPolyBrep * Brep_Brep_to_PolyBrep_Conversion (SmContext & crContext, 
							   SmBrep * pBrep,
							   double dCHTol,
							   double dCrvTessAngle, 
							   double dSrfTessAngle, 
							   double dMax3DEdge,
							   double dMaxAspect, 
							   SmBoolean bSmoothResults, 
							   SmBoolean * rbFailedFaces,
							   ULONG * rlNumLamina
							   )

  {
    //pBrep->ShrinkGeometry(); // THIS is recommended
    SmPolyBrep *polybrep = new(crContext) SmPolyBrep(SM_EFF_ZERO);
    SmBoolean xrbFailedFaces;
    ULONG xrlNumLamina;

    SmStatus result = // Brep_to_PolyBrep_Conversion 
      (crContext, pBrep, dCHTol, dCrvTessAngle, dSrfTessAngle, dMax3DEdge,
       dMaxAspect, FALSE, bSmoothResults, xrbFailedFaces,
       polybrep, xrlNumLamina);
    if (result != SM_SUCCESS)
      return NULL;
    {
      printf("%ld Lamina Edges, %d Failed Faces.\n", xrlNumLamina, xrbFailedFaces);
      return polybrep;
    }
  }
  */

  
  /* The kernel's entry that takes a file name (usd-brep,
     SmPolyBrep::WriteToSTLFile in src/SmPoly.cpp, and the SmPolygonSLAOutput
     it writes through in src/SmGraphicsExtern.cpp) opens the file and never
     asks whether it opened, or whether anything it wrote arrived: for a
     file it cannot open it answers SM_SUCCESS and writes nothing.  So the
     file is opened here, the way that entry opens it, and handed to the
     kernel's entry that takes a stream; SM_ERR is answered for a file that
     does not open and for a stream that has failed by the time it is
     closed.  Until 2026-12-05 this called the entry that takes the name,
     and such a write was a success. */
  SM_EXPORT SmStatus IwPolyBrep_WriteToSTLFile (SmPolyBrep * polybrep, char const * filename, SmFileType format)
  {
    std::ofstream out;
    if (format == SM_ASCII)
      {
        out.open(filename, std::ios::out);
        out.setf(std::ios::fixed);
        out.precision(14);
      }
    else
      {
        out.open(filename, std::ios::out | std::ios::binary);
      }
    if (!out.is_open()) return SM_ERR;

    SmStatus status = polybrep->WriteToSTLFile(out, format);

    // The kernel closes the stream when it has written all of it, and
    // leaves it open when it gives up part way.
    if (out.is_open()) out.close();
    if (status == SM_SUCCESS && out.fail()) status = SM_ERR;
    return status;
  }

  SM_EXPORT SmStatus IwPolyBrep_OutputBrepMesh (SmPolyBrep * polybrep, 
						SmTArray<ULONG> & vertexCounts,
						SmTArray<ULONG> & vertexIndices,
						SmTArray<ULONG> & normalIndices,
						SmTArray<SmPoint3d> & polygon3DPoints,
						SmTArray<SmVector3d> & surfaceNormals,
						SmTArray<SmFace*> & polygonUVPoints)

  {
    return (polybrep->OutputBrepMesh(vertexCounts, vertexIndices, normalIndices,
				     polygon3DPoints, surfaceNormals, polygonUVPoints));
  }







}




/*

class SM_EXPORT SmPolygonOutputWithFile : public SmPolygonOutputCallback
{
public:
  ULONG s_lPolygonType;
  ULONG s_lNumberTriangles;
  FILE * f;
  SmPolygonOutputWithFile() {};
  virtual ~SmPolygonOutputWithFile() {};
  virtual SmStatus OutputMesh(SmTArray<ULONG> & rPolygonVertexCounts,
			      SmTArray<ULONG> & rPolygonVertexIndices,
			      SmTArray<SmPoint3d> & rPolygon3DPoints,
			      SmTArray<SmVector3d> & rSurfaceNormals,
			      SmTArray<SmPoint2d> & rPolygonUVPoints,
			      SmSurface * pSurface, SmFace * pFace);
};


SmStatus SmPolygonOutputWithFile::OutputMesh (SmTArray<ULONG> & rPolygonVertexCounts,
					      SmTArray<ULONG> & rPolygonVertexIndices,
					      SmTArray<SmPoint3d> & rPolygon3DPoints,
					      SmTArray<SmVector3d> & rSurfaceNormals,
					      SmTArray<SmPoint2d> & rPolygonUVPoints,
					      SmSurface * pSurface, SmFace * pFace) {


  fprintf (f,";; Vertex Counts\n");
  fprintf(f, "(");
  for ( ULONG i = 0; i < rPolygonVertexCounts.GetSize(); i++) {
    fprintf (f, "%ld\n", rPolygonVertexCounts[i]);}
  fprintf (f, ")\n");

  fprintf (f,";; Vertex Indices\n");
  fprintf(f, "(");
  for ( ULONG i = 0; i < rPolygonVertexIndices.GetSize(); i++) {
    fprintf (f, "%ld\n", rPolygonVertexIndices[i]);}
  fprintf (f, ")\n");

  fprintf (f,";; 3D Points\n");
  fprintf(f, "(");
  for ( ULONG i = 0; i < rPolygon3DPoints.GetSize(); i++) {
    fprintf (f, "(%lf %lf %lf)\n", rPolygon3DPoints[i].x, rPolygon3DPoints[i].y, rPolygon3DPoints[i].z);}
  fprintf (f, ")\n");

  fprintf (f,";; Surface Normals\n");
  fprintf(f, "(");
  for ( ULONG i = 0; i < rSurfaceNormals.GetSize(); i++) {
    fprintf (f, "(%lf %lf %lf)\n", rSurfaceNormals[i].x, rSurfaceNormals[i].y, rSurfaceNormals[i].z);}
  fprintf (f, ")\n");

  return SM_SUCCESS;
}





  SM_EXPORT int writeTriangles(char const * filename,
			       SmBrep * brep, SmContext * context, 
			       long minimum_number_of_segments, double maximum_3d_distance_between_points, 
			       double minimum_parametric_ratio, double chord_height, 
			       double angle_tolerance_degrees, double max_edge_length, 
			       double min_edge_length, double min_edge_length_ratio_uv, 
			       double max_aspect_ratio)

  {
    SmCurveTessDriver sCrvTess(minimum_number_of_segments, chord_height, angle_tolerance_degrees, 
			       maximum_3d_distance_between_points, minimum_parametric_ratio);
    SmSurfaceTessDriver sSrfTess(chord_height, angle_tolerance_degrees, max_edge_length, min_edge_length, 
				 min_edge_length_ratio_uv, max_aspect_ratio);
    SmBrep *pCopy = new (*context) SmBrep(*brep);
    SmBoolean rbFailedFaces = FALSE;
    SmTess sTess(*context, sCrvTess, sSrfTess);
    sTess.DoTessellation(pCopy, rbFailedFaces);
    SM_ASSERT(rbFailedFaces == FALSE);
    SmPolygonOutputWithFile sPolyOutput;
    sPolyOutput.f = fopen ( filename, "wo" );
    sPolyOutput.s_lNumberTriangles = 0;
    sPolyOutput.SetOutputType(SM_PO_TRIANGLE_MESH);	
    sTess.OutputPolygons ( sPolyOutput );
    fclose ( sPolyOutput.f );
    //delete pCopy; FLAG -- why not delete this?
    return(0);
  }

*/
