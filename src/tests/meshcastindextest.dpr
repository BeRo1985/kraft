program meshcastindextest;

{$ifdef fpc}
 {$mode delphi}
{$endif}
{$apptype console}

uses {$ifdef unix}cthreads,{$endif} SysUtils,Classes,Math,kraft;

// Validation harness for the mesh and triangle index which TKraft.RayCast and TKraft.SphereCast report with
// a hit on a TKraftShapeMesh. One static shape carries two meshes side by side (mesh 0 left of x=0, mesh 1
// right of it), each a flat grid at y=0, and a static sphere stands apart. Checks the indices inside the
// triangles, exactly on the inner diagonal edges, on the cell edges, on the seam between the two meshes and
// on a vertex, that misses and other shapes give -1, that the new overloads report exactly the same hit as
// the old ones, that the mesh filter skips triangles of one mesh for what lies behind them, that the index is the one AddTriangle returned although the BVH build reorders the
// triangles, that the pieces of split too large triangles report the triangle which they came from, and
// that the index survives a stream round trip.

const GridCountX=4;
      GridCountZ=8;
      CellSize=2.0;

type TTriangleIndices=array[0..1,0..GridCountX-1,0..GridCountZ-1,0..1] of longint;

var CountPassed,CountFailed:longint;
    TriangleIndices:TTriangleIndices;

procedure Check(const aName:string;const aCondition:boolean);
begin
 if aCondition then begin
  inc(CountPassed);
  WriteLn(' PASS ',aName);
 end else begin
  inc(CountFailed);
  WriteLn(' FAIL ',aName);
 end;
end;

// Grid of GridCountX by GridCountZ cells starting at x=aOffsetX, z=-8, top faces at y=0. Per cell the first
// triangle covers the corner at the cell origin (dx+dz<1 in cell units) and the second one the far corner,
// with the diagonal from (x+1,z) to (x,z+1) between them. The triangles are added in an order which differs
// from the spatial order, so that the BVH build has to reorder them.
function BuildGridMesh(const aMeshIndex:longint;const aOffsetX:TKraftScalar):TKraftMesh;
var IndexX,IndexZ,Pass:longint;
    VertexIndices:array[0..GridCountX,0..GridCountZ] of longint;
begin
 result:=TKraftMesh.Create;
 for IndexZ:=0 to GridCountZ do begin
  for IndexX:=0 to GridCountX do begin
   VertexIndices[IndexX,IndexZ]:=result.AddVertex(Vector3(aOffsetX+(IndexX*CellSize),0.0,(IndexZ*CellSize)-8.0));
  end;
 end;
 for Pass:=0 to 1 do begin
  for IndexZ:=GridCountZ-1 downto 0 do begin
   for IndexX:=0 to GridCountX-1 do begin
    if Pass=0 then begin
     TriangleIndices[aMeshIndex,IndexX,IndexZ,1]:=result.AddTriangle(VertexIndices[IndexX+1,IndexZ],VertexIndices[IndexX,IndexZ+1],VertexIndices[IndexX+1,IndexZ+1]);
    end else begin
     TriangleIndices[aMeshIndex,IndexX,IndexZ,0]:=result.AddTriangle(VertexIndices[IndexX,IndexZ],VertexIndices[IndexX,IndexZ+1],VertexIndices[IndexX+1,IndexZ]);
    end;
   end;
  end;
 end;
 result.Finish;
end;

function CellTriangle(const aMeshIndex,aCellX,aCellZ,aHalf:longint):longint;
begin
 if (aCellX>=0) and (aCellX<GridCountX) and (aCellZ>=0) and (aCellZ<GridCountZ) then begin
  result:=TriangleIndices[aMeshIndex,aCellX,aCellZ,aHalf];
 end else begin
  result:=-2;
 end;
end;

// Whether triangle aTriangleIndex of mesh aMeshIndex touches the point (aX,aZ), with a small tolerance
function TriangleTouches(const aMeshIndex,aTriangleIndex:longint;const aX,aZ:TKraftScalar):boolean;
const Tolerance=1e-4;
var CellX,CellZ,Half:longint;
    OffsetX,LocalX,LocalZ:TKraftScalar;
begin
 result:=false;
 if aMeshIndex=0 then begin
  OffsetX:=-8.0;
 end else begin
  OffsetX:=0.0;
 end;
 for CellZ:=0 to GridCountZ-1 do begin
  for CellX:=0 to GridCountX-1 do begin
   for Half:=0 to 1 do begin
    if TriangleIndices[aMeshIndex,CellX,CellZ,Half]=aTriangleIndex then begin
     LocalX:=((aX-OffsetX)/CellSize)-CellX;
     LocalZ:=((aZ+8.0)/CellSize)-CellZ;
     if (LocalX>=-Tolerance) and (LocalX<=(1.0+Tolerance)) and (LocalZ>=-Tolerance) and (LocalZ<=(1.0+Tolerance)) then begin
      if Half=0 then begin
       result:=(LocalX+LocalZ)<=(1.0+Tolerance);
      end else begin
       result:=(LocalX+LocalZ)>=(1.0-Tolerance);
      end;
     end;
     exit;
    end;
   end;
  end;
 end;
end;

function RayDown(const aPhysics:TKraft;const aX,aZ:TKraftScalar;out aShape:TKraftShape;out aMeshIndex,aTriangleIndex:longint):boolean;
var Time:TKraftScalar;
    Point:TKraftVector3;
    Normal,SurfaceNormal:TKraftVector3;
begin
 result:=aPhysics.RayCast(Vector3(aX,5.0,aZ),Vector3(0.0,-1.0,0.0),10.0,aShape,Time,Point,Normal,SurfaceNormal,aMeshIndex,aTriangleIndex);
end;

function SphereDown(const aPhysics:TKraft;const aX,aZ,aRadius:TKraftScalar;out aShape:TKraftShape;out aMeshIndex,aTriangleIndex:longint):boolean;
var Time:TKraftScalar;
    Point:TKraftVector3;
    Normal,SurfaceNormal:TKraftVector3;
begin
 result:=aPhysics.SphereCast(Vector3(aX,5.0,aZ),aRadius,Vector3(0.0,-1.0,0.0),10.0,aShape,Time,Point,Normal,SurfaceNormal,aMeshIndex,aTriangleIndex);
end;

function SameVector(const a,b:TKraftVector3):boolean;
begin
 result:=(a.x=b.x) and (a.y=b.y) and (a.z=b.z);
end;

procedure TestTwoMeshes;
var Physics:TKraft;
    MeshA,MeshB:TKraftMesh;
    GroundBody,SphereBody:TKraftRigidBody;
    GroundShape:TKraftShapeMesh;
    SphereShape:TKraftShapeSphere;
    Shape,OldShape:TKraftShape;
    MeshIndex,TriangleIndex,CellX,CellZ,CountOk,CountTotal,CountSame,Index:longint;
    X,Z,Time,OldTime:TKraftScalar;
    Point,OldPoint,Normal,OldNormal,SurfaceNormal,OldSurfaceNormal:TKraftVector3;
    Hit,OldHit:boolean;
    Reordered:boolean;
begin

 // Standalone meshes, which the world does not free
 MeshA:=BuildGridMesh(0,-8.0);
 MeshB:=BuildGridMesh(1,0.0);

 Physics:=TKraft.Create(-1);
 try

  // The BVH build reorders the triangles, so their array positions are not what AddTriangle returned
  Reordered:=false;
  for Index:=0 to MeshA.CountTriangles-1 do begin
   if MeshA.Triangles[Index].SourceIndex<>Index then begin
    Reordered:=true;
   end;
  end;
  Check('the BVH build has reordered the triangles of mesh 0',Reordered);

  GroundBody:=TKraftRigidBody.Create(Physics);
  GroundBody.SetRigidBodyType(krbtSTATIC);
  GroundShape:=TKraftShapeMesh.Create(Physics,GroundBody,[MeshA,MeshB]);
  GroundShape.Finish;
  GroundBody.Finish;

  SphereBody:=TKraftRigidBody.Create(Physics);
  SphereBody.SetRigidBodyType(krbtSTATIC);
  SphereShape:=TKraftShapeSphere.Create(Physics,SphereBody,1.0);
  SphereShape.Finish;
  SphereBody.Finish;
  SphereBody.SetWorldTransformation(Matrix4x4Translate(20.0,0.0,0.0));

  Physics.Step(1.0/60.0);

  // Inside the triangles of both meshes
  CountOk:=0;
  CountTotal:=0;
  for Index:=0 to 1 do begin
   for CellZ:=0 to GridCountZ-1 do begin
    for CellX:=0 to GridCountX-1 do begin
     Z:=((CellZ+0.25)*CellSize)-8.0;
     X:=((CellX+0.25)*CellSize)+((Index-1)*8.0);
     inc(CountTotal);
     if RayDown(Physics,X,Z,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
        (MeshIndex=Index) and (TriangleIndex=CellTriangle(Index,CellX,CellZ,0)) then begin
      inc(CountOk);
     end;
     Z:=((CellZ+0.75)*CellSize)-8.0;
     X:=((CellX+0.75)*CellSize)+((Index-1)*8.0);
     inc(CountTotal);
     if RayDown(Physics,X,Z,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
        (MeshIndex=Index) and (TriangleIndex=CellTriangle(Index,CellX,CellZ,1)) then begin
      inc(CountOk);
     end;
    end;
   end;
  end;
  WriteLn('  inside triangles: ',CountOk,' of ',CountTotal);
  Check('rays inside the triangles report the exact mesh and triangle index',CountOk=CountTotal);

  // Exactly on the inner diagonal of each cell (the cell center), on the cell edges and on the vertices
  CountOk:=0;
  CountTotal:=0;
  for Index:=0 to 1 do begin
   for CellZ:=0 to GridCountZ-1 do begin
    for CellX:=0 to GridCountX-1 do begin
     // Cell center, on the diagonal
     X:=((CellX+0.5)*CellSize)+((Index-1)*8.0);
     Z:=((CellZ+0.5)*CellSize)-8.0;
     inc(CountTotal);
     if RayDown(Physics,X,Z,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
        (MeshIndex=Index) and TriangleTouches(MeshIndex,TriangleIndex,X,Z) then begin
      inc(CountOk);
     end;
     // Middle of the lower cell edge, between this cell and the one below
     X:=((CellX+0.5)*CellSize)+((Index-1)*8.0);
     Z:=(CellZ*CellSize)-8.0;
     inc(CountTotal);
     if RayDown(Physics,X,Z,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
        (MeshIndex=Index) and TriangleTouches(MeshIndex,TriangleIndex,X,Z) then begin
      inc(CountOk);
     end;
     // Vertex at the cell origin
     X:=(CellX*CellSize)+((Index-1)*8.0);
     Z:=(CellZ*CellSize)-8.0;
     inc(CountTotal);
     if RayDown(Physics,X,Z,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
        ((MeshIndex=0) or (MeshIndex=1)) and TriangleTouches(MeshIndex,TriangleIndex,X,Z) then begin
      inc(CountOk);
     end;
    end;
   end;
  end;
  WriteLn('  on edges and vertices: ',CountOk,' of ',CountTotal);
  Check('rays exactly on edges and vertices report a triangle which touches the hit point',CountOk=CountTotal);

  // Exactly on the seam between the two meshes at x=0
  CountOk:=0;
  CountTotal:=0;
  for CellZ:=0 to (GridCountZ*4)-1 do begin
   Z:=((CellZ*CellSize)*0.25)-8.0+0.125;
   inc(CountTotal);
   if RayDown(Physics,0.0,Z,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
      ((MeshIndex=0) or (MeshIndex=1)) and TriangleTouches(MeshIndex,TriangleIndex,0.0,Z) then begin
    inc(CountOk);
   end;
  end;
  WriteLn('  on the seam: ',CountOk,' of ',CountTotal);
  Check('rays exactly on the seam between the meshes report a touching triangle of one of them',CountOk=CountTotal);

  // Sphere casts inside the triangles, away from all edges by more than the radius
  CountOk:=0;
  CountTotal:=0;
  for Index:=0 to 1 do begin
   for CellZ:=0 to GridCountZ-1 do begin
    for CellX:=0 to GridCountX-1 do begin
     X:=((CellX+0.2)*CellSize)+((Index-1)*8.0);
     Z:=((CellZ+0.2)*CellSize)-8.0;
     inc(CountTotal);
     if SphereDown(Physics,X,Z,0.1,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
        (MeshIndex=Index) and (TriangleIndex=CellTriangle(Index,CellX,CellZ,0)) then begin
      inc(CountOk);
     end;
    end;
   end;
  end;
  WriteLn('  sphere casts inside triangles: ',CountOk,' of ',CountTotal);
  Check('sphere casts report the exact mesh and triangle index',CountOk=CountTotal);

  // Sphere casts centered on the seam and on cell edges, where the sphere touches several triangles at once
  CountOk:=0;
  CountTotal:=0;
  for CellZ:=0 to GridCountZ-1 do begin
   Z:=((CellZ+0.3)*CellSize)-8.0;
   inc(CountTotal);
   if SphereDown(Physics,0.0,Z,0.25,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
      ((MeshIndex=0) or (MeshIndex=1)) and TriangleTouches(MeshIndex,TriangleIndex,0.0,Z) then begin
    inc(CountOk);
   end;
   X:=-3.0;
   Z:=(CellZ*CellSize)-8.0;
   inc(CountTotal);
   if SphereDown(Physics,X,Z,0.25,Shape,MeshIndex,TriangleIndex) and (Shape=GroundShape) and
      (MeshIndex=0) and TriangleTouches(MeshIndex,TriangleIndex,X,Z) then begin
    inc(CountOk);
   end;
  end;
  WriteLn('  sphere casts on seam and edges: ',CountOk,' of ',CountTotal);
  Check('sphere casts on the seam and on edges report a touching triangle',CountOk=CountTotal);

  // Misses and other shapes
  Hit:=RayDown(Physics,50.0,0.0,Shape,MeshIndex,TriangleIndex);
  Check('a missing ray reports -1 for both indices',(not Hit) and (MeshIndex=-1) and (TriangleIndex=-1));
  Hit:=RayDown(Physics,20.0,0.0,Shape,MeshIndex,TriangleIndex);
  Check('a ray onto the sphere shape reports -1 for both indices',Hit and (Shape=SphereShape) and (MeshIndex=-1) and (TriangleIndex=-1));
  Hit:=SphereDown(Physics,20.0,0.0,0.5,Shape,MeshIndex,TriangleIndex);
  Check('a sphere cast onto the sphere shape reports -1 for both indices',Hit and (Shape=SphereShape) and (MeshIndex=-1) and (TriangleIndex=-1));
  Hit:=SphereDown(Physics,50.0,0.0,0.5,Shape,MeshIndex,TriangleIndex);
  Check('a missing sphere cast reports -1 for both indices',(not Hit) and (MeshIndex=-1) and (TriangleIndex=-1));

  // The new overloads report bit for bit the same hits as the old ones
  CountSame:=0;
  CountTotal:=0;
  for CellZ:=0 to 63 do begin
   for CellX:=0 to 63 do begin
    X:=(CellX*0.37)-9.5+(CellZ*0.011);
    Z:=(CellZ*0.29)-9.0;
    inc(CountTotal);
    OldHit:=Physics.RayCast(Vector3(X,5.0,Z),Vector3Norm(Vector3(0.1,-1.0,0.05)),10.0,OldShape,OldTime,OldPoint,OldNormal,OldSurfaceNormal);
    Hit:=Physics.RayCast(Vector3(X,5.0,Z),Vector3Norm(Vector3(0.1,-1.0,0.05)),10.0,Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex);
    if (Hit=OldHit) and ((not Hit) or ((Shape=OldShape) and (Time=OldTime) and SameVector(Point,OldPoint) and SameVector(Normal,OldNormal) and SameVector(SurfaceNormal,OldSurfaceNormal))) then begin
     inc(CountSame);
    end;
    inc(CountTotal);
    OldHit:=Physics.SphereCast(Vector3(X,5.0,Z),0.3,Vector3Norm(Vector3(0.1,-1.0,0.05)),10.0,OldShape,OldTime,OldPoint,OldNormal,OldSurfaceNormal);
    Hit:=Physics.SphereCast(Vector3(X,5.0,Z),0.3,Vector3Norm(Vector3(0.1,-1.0,0.05)),10.0,Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex);
    if (Hit=OldHit) and ((not Hit) or ((Shape=OldShape) and (Time=OldTime) and SameVector(Point,OldPoint) and SameVector(Normal,OldNormal) and SameVector(SurfaceNormal,OldSurfaceNormal))) then begin
     inc(CountSame);
    end;
   end;
  end;
  WriteLn('  identical to the old overloads: ',CountSame,' of ',CountTotal);
  Check('the new overloads report exactly the hits of the old ones',CountSame=CountTotal);

  // Source/target variants
  Hit:=Physics.RayCast(Vector3(-7.5,5.0,-7.5),Vector3(-7.5,-5.0,-7.5),Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex);
  Check('the source/target ray cast reports the indices',Hit and (MeshIndex=0) and (TriangleIndex=CellTriangle(0,0,0,0)) and (abs(Time-0.5)<1e-5));
  Hit:=Physics.SphereCast(Vector3(7.5,5.0,7.5),0.1,Vector3(7.5,-5.0,7.5),Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex);
  Check('the source/target sphere cast reports the indices',Hit and (MeshIndex=1) and (TriangleIndex=CellTriangle(1,GridCountX-1,GridCountZ-1,1)));

 finally
  FreeAndNil(Physics);
  FreeAndNil(MeshA);
  FreeAndNil(MeshB);
 end;

end;

type TMeshFilter=class
      public
       SkippedMeshIndex:longint;
       CountAsked:longint;
       function Filter(const aShape:TKraftShape;const aMeshIndex,aTriangleIndex:TKraftInt32):boolean;
     end;

function TMeshFilter.Filter(const aShape:TKraftShape;const aMeshIndex,aTriangleIndex:TKraftInt32):boolean;
begin
 inc(CountAsked);
 result:=aMeshIndex<>SkippedMeshIndex;
end;

// A floor (mesh 0) under a roof (mesh 1) in one shape: the mesh filter skips the roof and the cast finds the floor
// behind it in the same shape, which a filter on the hit of the whole shape could not
procedure TestMeshFilterHook;
var Physics:TKraft;
    Floor,Roof:TKraftMesh;
    Body:TKraftRigidBody;
    ShapeMesh:TKraftShapeMesh;
    Shape:TKraftShape;
    Filter:TMeshFilter;
    MeshIndex,TriangleIndex:longint;
    Time:TKraftScalar;
    Point,Normal,SurfaceNormal:TKraftVector3;
    Hit:boolean;
 function BuildQuad(const aHeight:TKraftScalar):TKraftMesh;
 var v0,v1,v2,v3:longint;
 begin
  result:=TKraftMesh.Create(nil);
  result.DoubleSided:=false;
  v0:=result.AddVertex(Vector3(-4.0,aHeight,-4.0));
  v1:=result.AddVertex(Vector3(-4.0,aHeight,4.0));
  v2:=result.AddVertex(Vector3(4.0,aHeight,-4.0));
  v3:=result.AddVertex(Vector3(4.0,aHeight,4.0));
  result.AddTriangle(v0,v1,v2);
  result.AddTriangle(v2,v1,v3);
  result.Finish;
 end;
begin
 Floor:=BuildQuad(0.0);
 Roof:=BuildQuad(2.0);
 Filter:=TMeshFilter.Create;
 Physics:=TKraft.Create(-1);
 try
  Body:=TKraftRigidBody.Create(Physics);
  Body.SetRigidBodyType(krbtSTATIC);
  ShapeMesh:=TKraftShapeMesh.Create(Physics,Body,[Floor,Roof]);
  ShapeMesh.Finish;
  Body.Finish;
  Physics.Step(1.0/60.0);

  Filter.SkippedMeshIndex:=-1;
  Hit:=Physics.RayCast(Vector3(1.0,5.0,1.0),Vector3(0.0,-1.0,0.0),10.0,Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex);
  Check('without a filter the ray hits the roof',Hit and (MeshIndex=1) and (abs(Time-3.0)<1e-5));
  Hit:=Physics.RayCast(Vector3(1.0,5.0,1.0),Vector3(0.0,-1.0,0.0),10.0,Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex,
                       [low(TKraftRigidBodyCollisionGroup)..high(TKraftRigidBodyCollisionGroup)],nil,nil,Filter.Filter);
  Check('a filter which takes everything changes nothing',Hit and (MeshIndex=1) and (abs(Time-3.0)<1e-5) and (Filter.CountAsked>0));
  Filter.SkippedMeshIndex:=1;
  Hit:=Physics.RayCast(Vector3(1.0,5.0,1.0),Vector3(0.0,-1.0,0.0),10.0,Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex,
                       [low(TKraftRigidBodyCollisionGroup)..high(TKraftRigidBodyCollisionGroup)],nil,nil,Filter.Filter);
  Check('a ray which skips the roof hits the floor behind it in the same shape',Hit and (Shape=ShapeMesh) and (MeshIndex=0) and (abs(Time-5.0)<1e-5));
  Hit:=Physics.SphereCast(Vector3(1.0,5.0,1.0),0.25,Vector3(0.0,-1.0,0.0),10.0,Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex,
                          [low(TKraftRigidBodyCollisionGroup)..high(TKraftRigidBodyCollisionGroup)],nil,nil,Filter.Filter);
  Check('a sphere cast which skips the roof hits the floor behind it',Hit and (MeshIndex=0) and (abs(Time-4.75)<1e-4));
  Filter.SkippedMeshIndex:=0;
  Hit:=Physics.RayCast(Vector3(1.0,1.0,1.0),Vector3(0.0,-1.0,0.0),10.0,Shape,Time,Point,Normal,SurfaceNormal,MeshIndex,TriangleIndex,
                       [low(TKraftRigidBodyCollisionGroup)..high(TKraftRigidBodyCollisionGroup)],nil,nil,Filter.Filter);
  Check('a ray under the roof which skips the floor hits nothing',(not Hit) and (MeshIndex=-1) and (TriangleIndex=-1));
 finally
  FreeAndNil(Physics);
  FreeAndNil(Filter);
  FreeAndNil(Floor);
  FreeAndNil(Roof);
 end;
end;

// A shape with empty meshes between its filled ones (empty ones are left out of the tree over the meshes) hits
// exactly what the shape of the filled ones alone hits, with the mesh indices of their places; a mesh which
// becomes filled and empty again in place is found and left out after each rebuild of that tree
procedure TestEmptyMeshes;
var PhysicsA,PhysicsB:TKraft;
    Floor,Roof,Top,EmptyA,EmptyB,EmptyC,EmptyD:TKraftMesh;
    BodyA,BodyB:TKraftRigidBody;
    ShapeA,ShapeB:TKraftShapeMesh;
    Shape:TKraftShape;
    MeshIndexA,TriangleIndexA,MeshIndexB,TriangleIndexB,CellX,CellZ,CountSame,CountTotal,Pass:longint;
    X,Z,TimeA,TimeB:TKraftScalar;
    PointA,PointB,NormalA,NormalB,SurfaceNormalA,SurfaceNormalB:TKraftVector3;
    HitA,HitB:boolean;
    Meshes:TKraftMeshArray;
 function BuildQuad(const aHeight,aSize:TKraftScalar):TKraftMesh;
 var v0,v1,v2,v3:longint;
 begin
  result:=TKraftMesh.Create(nil);
  result.DoubleSided:=false;
  v0:=result.AddVertex(Vector3(-aSize,aHeight,-aSize));
  v1:=result.AddVertex(Vector3(-aSize,aHeight,aSize));
  v2:=result.AddVertex(Vector3(aSize,aHeight,-aSize));
  v3:=result.AddVertex(Vector3(aSize,aHeight,aSize));
  result.AddTriangle(v0,v1,v2);
  result.AddTriangle(v2,v1,v3);
  result.Finish;
 end;
 function BuildEmpty:TKraftMesh;
 begin
  result:=TKraftMesh.Create(nil);
  result.Finish;
 end;
 // The mesh index of shape A at its place in shape B
 function MappedMeshIndex(const aMeshIndex:longint):longint;
 begin
  case aMeshIndex of
   0:begin
    result:=1;
   end;
   1:begin
    result:=3;
   end;
   else begin
    result:=aMeshIndex;
   end;
  end;
 end;
 procedure Exchange(const aIndex:TKraftInt32;const aMesh:TKraftMesh);
 begin
  aMesh.RegisterUser(PhysicsB);
  Meshes[aIndex].UnregisterUser(PhysicsB);
  Meshes[aIndex]:=aMesh;
 end;
 procedure Rebuild;
 begin
  ShapeB.MarkAsDirty;
  ShapeB.UpdateShapeAABB;
  BodyB.Finish;
  PhysicsB.InvalidateShapes;
  PhysicsB.Step(1.0/60.0);
 end;
begin
 Floor:=BuildQuad(0.0,4.0);
 Roof:=BuildQuad(2.0,2.0);
 Top:=BuildQuad(3.0,1.0);
 EmptyA:=BuildEmpty;
 EmptyB:=BuildEmpty;
 EmptyC:=BuildEmpty;
 EmptyD:=BuildEmpty;
 PhysicsA:=TKraft.Create(-1);
 PhysicsB:=TKraft.Create(-1);
 try
  BodyA:=TKraftRigidBody.Create(PhysicsA);
  BodyA.SetRigidBodyType(krbtSTATIC);
  ShapeA:=TKraftShapeMesh.Create(PhysicsA,BodyA,[Floor,Roof]);
  ShapeA.Finish;
  BodyA.Finish;
  PhysicsA.Step(1.0/60.0);

  BodyB:=TKraftRigidBody.Create(PhysicsB);
  BodyB.SetRigidBodyType(krbtSTATIC);
  ShapeB:=TKraftShapeMesh.Create(PhysicsB,BodyB,[EmptyA,Floor,EmptyB,Roof,EmptyC]);
  ShapeB.Finish;
  BodyB.Finish;
  PhysicsB.Step(1.0/60.0);

  // Rays and sphere casts over a grid across the edges of both quads and beyond them
  for Pass:=0 to 1 do begin
   CountSame:=0;
   CountTotal:=0;
   for CellZ:=-10 to 10 do begin
    for CellX:=-10 to 10 do begin
     X:=CellX*0.5;
     Z:=CellZ*0.5;
     if Pass=0 then begin
      HitA:=PhysicsA.RayCast(Vector3(X,5.0,Z),Vector3(0.0,-1.0,0.0),10.0,Shape,TimeA,PointA,NormalA,SurfaceNormalA,MeshIndexA,TriangleIndexA);
      HitB:=PhysicsB.RayCast(Vector3(X,5.0,Z),Vector3(0.0,-1.0,0.0),10.0,Shape,TimeB,PointB,NormalB,SurfaceNormalB,MeshIndexB,TriangleIndexB);
     end else begin
      HitA:=PhysicsA.SphereCast(Vector3(X,5.0,Z),0.25,Vector3(0.0,-1.0,0.0),10.0,Shape,TimeA,PointA,NormalA,SurfaceNormalA,MeshIndexA,TriangleIndexA);
      HitB:=PhysicsB.SphereCast(Vector3(X,5.0,Z),0.25,Vector3(0.0,-1.0,0.0),10.0,Shape,TimeB,PointB,NormalB,SurfaceNormalB,MeshIndexB,TriangleIndexB);
     end;
     inc(CountTotal);
     if (HitA=HitB) and
        ((not HitA) or
         ((TimeA=TimeB) and SameVector(PointA,PointB) and SameVector(NormalA,NormalB) and
          SameVector(SurfaceNormalA,SurfaceNormalB) and
          (MappedMeshIndex(MeshIndexA)=MeshIndexB) and (TriangleIndexA=TriangleIndexB))) then begin
      inc(CountSame);
     end;
    end;
   end;
   if Pass=0 then begin
    WriteLn('  rays with empty meshes beside: ',CountSame,' of ',CountTotal,' the same');
    Check('rays over a shape with empty meshes hit the same as without them, at the places of the meshes',CountSame=CountTotal);
   end else begin
    WriteLn('  sphere casts with empty meshes beside: ',CountSame,' of ',CountTotal,' the same');
    Check('sphere casts over a shape with empty meshes hit the same as without them, at the places of the meshes',CountSame=CountTotal);
   end;
  end;

  // An empty place filled: found after the rebuild of the tree over the meshes
  // (the array of the meshes is shared with the shape, as a host application exchanges its meshes in place)
  Meshes:=ShapeB.Meshes;
  Exchange(2,Top);
  Rebuild;
  HitB:=PhysicsB.RayCast(Vector3(0.5,5.0,0.5),Vector3(0.0,-1.0,0.0),10.0,Shape,TimeB,PointB,NormalB,SurfaceNormalB,MeshIndexB,TriangleIndexB);
  Check('a mesh filled in place of an empty one is hit',HitB and (Shape=ShapeB) and (MeshIndexB=2) and (abs(TimeB-2.0)<1e-5));
  HitB:=PhysicsB.SphereCast(Vector3(0.5,5.0,0.5),0.25,Vector3(0.0,-1.0,0.0),10.0,Shape,TimeB,PointB,NormalB,SurfaceNormalB,MeshIndexB,TriangleIndexB);
  Check('a sphere cast hits the mesh filled in place of an empty one',HitB and (MeshIndexB=2) and (abs(TimeB-1.75)<1e-4));

  // And empty again: left out, the roof below hit as before
  Exchange(2,EmptyD);
  Rebuild;
  HitB:=PhysicsB.RayCast(Vector3(0.5,5.0,0.5),Vector3(0.0,-1.0,0.0),10.0,Shape,TimeB,PointB,NormalB,SurfaceNormalB,MeshIndexB,TriangleIndexB);
  Check('the place emptied again is left out, the roof below it is hit',HitB and (MeshIndexB=3) and (abs(TimeB-3.0)<1e-5));

  // All of them empty: nothing hit, without a fault
  Exchange(1,EmptyA);
  Exchange(3,EmptyC);
  Meshes:=nil;
  Rebuild;
  HitB:=PhysicsB.RayCast(Vector3(0.5,5.0,0.5),Vector3(0.0,-1.0,0.0),10.0,Shape,TimeB,PointB,NormalB,SurfaceNormalB,MeshIndexB,TriangleIndexB);
  Check('a shape of empty meshes alone is not hit',(not HitB) and (MeshIndexB=-1) and (TriangleIndexB=-1));
  HitB:=PhysicsB.SphereCast(Vector3(0.5,5.0,0.5),0.25,Vector3(0.0,-1.0,0.0),10.0,Shape,TimeB,PointB,NormalB,SurfaceNormalB,MeshIndexB,TriangleIndexB);
  Check('a sphere cast misses a shape of empty meshes alone',(not HitB) and (MeshIndexB=-1) and (TriangleIndexB=-1));

  // Body.Finish updates the shape bounds. It must also restore a missing leaf.
  Meshes:=ShapeB.Meshes;
  Exchange(2,Top);
  Meshes:=nil;
  BodyB.Finish;
  PhysicsB.InvalidateShapes;
  PhysicsB.Step(1.0/60.0);
  HitB:=PhysicsB.RayCast(Vector3(0.5,5.0,0.5),Vector3(0.0,-1.0,0.0),10.0,Shape,TimeB,PointB,NormalB,SurfaceNormalB,MeshIndexB,TriangleIndexB);
  Check('body finish restores a slot after all meshes were empty',HitB and (Shape=ShapeB) and (MeshIndexB=2) and (abs(TimeB-2.0)<1e-5));

 finally
  FreeAndNil(PhysicsB);
  FreeAndNil(PhysicsA);
  FreeAndNil(Floor);
  FreeAndNil(Roof);
  FreeAndNil(Top);
  FreeAndNil(EmptyA);
  FreeAndNil(EmptyB);
  FreeAndNil(EmptyC);
  FreeAndNil(EmptyD);
 end;
end;

// Two large triangles which the build splits into many pieces, every piece must report its source triangle
procedure TestSplitTriangles;
var Physics:TKraft;
    Mesh,LoadedMesh:TKraftMesh;
    Body:TKraftRigidBody;
    ShapeMesh:TKraftShapeMesh;
    Shape:TKraftShape;
    MeshIndex,TriangleIndex,TriangleIndex0,TriangleIndex1,IndexX,IndexZ,CountOk,CountTotal:longint;
    X,Z:TKraftScalar;
    Stream:TMemoryStream;
begin

 Physics:=TKraft.Create(-1);
 try

  Mesh:=TKraftMesh.Create(Physics);
  Mesh.TriangleAreaSplitThreshold:=0.5;
  // Two dummy triangles first, so that the source indices of the large ones are not 0 and 1
  Mesh.AddTriangle(Mesh.AddVertex(Vector3(100.0,0.0,100.0)),Mesh.AddVertex(Vector3(100.0,0.0,101.0)),Mesh.AddVertex(Vector3(101.0,0.0,100.0)));
  Mesh.AddTriangle(Mesh.AddVertex(Vector3(102.0,0.0,100.0)),Mesh.AddVertex(Vector3(102.0,0.0,101.0)),Mesh.AddVertex(Vector3(103.0,0.0,100.0)));
  // The square from (-4,-4) to (4,4) as two triangles with the diagonal from (4,-4) to (-4,4)
  TriangleIndex0:=Mesh.AddTriangle(Mesh.AddVertex(Vector3(-4.0,0.0,-4.0)),Mesh.AddVertex(Vector3(-4.0,0.0,4.0)),Mesh.AddVertex(Vector3(4.0,0.0,-4.0)));
  TriangleIndex1:=Mesh.AddTriangle(Mesh.AddVertex(Vector3(4.0,0.0,-4.0)),Mesh.AddVertex(Vector3(-4.0,0.0,4.0)),Mesh.AddVertex(Vector3(4.0,0.0,4.0)));
  Mesh.Finish;
  WriteLn('  split into ',Mesh.CountTriangles,' triangles');
  Check('the large triangles were split',Mesh.CountTriangles>16);

  Body:=TKraftRigidBody.Create(Physics);
  Body.SetRigidBodyType(krbtSTATIC);
  ShapeMesh:=TKraftShapeMesh.Create(Physics,Body,Mesh);
  ShapeMesh.Finish;
  Body.Finish;

  Stream:=TMemoryStream.Create;
  try
   Mesh.SaveToStream(Stream);
   Stream.Seek(0,soBeginning);
   LoadedMesh:=TKraftMesh.Create(Physics);
   LoadedMesh.LoadFromStream(Stream);
  finally
   FreeAndNil(Stream);
  end;
  Body:=TKraftRigidBody.Create(Physics);
  Body.SetRigidBodyType(krbtSTATIC);
  ShapeMesh:=TKraftShapeMesh.Create(Physics,Body,LoadedMesh);
  ShapeMesh.Finish;
  Body.Finish;
  Body.SetWorldTransformation(Matrix4x4Translate(0.0,0.0,50.0));

  Physics.Step(1.0/60.0);

  CountOk:=0;
  CountTotal:=0;
  for IndexZ:=0 to 30 do begin
   for IndexX:=0 to 30 do begin
    X:=(IndexX*0.25)-3.75;
    Z:=(IndexZ*0.25)-3.75;
    if abs(X+Z)>1e-3 then begin
     inc(CountTotal);
     if RayDown(Physics,X,Z,Shape,MeshIndex,TriangleIndex) and (MeshIndex=0) then begin
      if ((X+Z)<0.0) and (TriangleIndex=TriangleIndex0) then begin
       inc(CountOk);
      end else if ((X+Z)>0.0) and (TriangleIndex=TriangleIndex1) then begin
       inc(CountOk);
      end;
     end;
     inc(CountTotal);
     if RayDown(Physics,X,Z+50.0,Shape,MeshIndex,TriangleIndex) and (MeshIndex=0) then begin
      if ((X+Z)<0.0) and (TriangleIndex=TriangleIndex0) then begin
       inc(CountOk);
      end else if ((X+Z)>0.0) and (TriangleIndex=TriangleIndex1) then begin
       inc(CountOk);
      end;
     end;
    end;
   end;
  end;
  WriteLn('  split pieces and streamed copy: ',CountOk,' of ',CountTotal);
  Check('split pieces report their source triangle, also after a stream round trip',CountOk=CountTotal);

 finally
  FreeAndNil(Physics);
 end;

end;

// The short side is one representable step in single precision at x=8192.
procedure TestRoundedMidpoint;
var Mesh:TKraftMesh;
    Index:TKraftInt32;
    A,B,C:TKraftVector3;
    Area:TKraftDouble;
    SameSource:boolean;
begin
 Mesh:=TKraftMesh.Create;
 try
  Mesh.TriangleAreaSplitThreshold:=0.005;
  Mesh.AddTriangle(Mesh.AddVertex(Vector3(8192,0,0)),
                   Mesh.AddVertex(Vector3(8192,0,16)),
                   Mesh.AddVertex(Vector3(8192.0009765625,0,0)));
  Mesh.Finish;
  Area:=0.0;
  SameSource:=true;
  for Index:=0 to Mesh.CountTriangles-1 do begin
   A:=Mesh.Vertices[Mesh.Triangles[Index].Vertices[0]];
   B:=Mesh.Vertices[Mesh.Triangles[Index].Vertices[1]];
   C:=Mesh.Vertices[Mesh.Triangles[Index].Vertices[2]];
   Area:=Area+(Vector3Length(Vector3Cross(Vector3Sub(B,A),Vector3Sub(C,A)))*0.5);
   SameSource:=SameSource and (Mesh.Triangles[Index].SourceIndex=0);
  end;
  Check('a midpoint rounded onto a corner keeps the area and source index',SameSource and (abs(Area-0.0078125)<1e-8));
 finally
  FreeAndNil(Mesh);
 end;
end;

begin
 // Axis aligned cast directions divide by zero for their inverse direction, as in any host application
 SetExceptionMask([exInvalidOp,exDenormalized,exZeroDivide,exOverflow,exUnderflow,exPrecision]);
 CountPassed:=0;
 CountFailed:=0;
 TestTwoMeshes;
 TestMeshFilterHook;
 TestEmptyMeshes;
 TestSplitTriangles;
 TestRoundedMidpoint;
 WriteLn;
 WriteLn('=== ',CountPassed,' passed, ',CountFailed,' failed ===');
 if CountFailed>0 then begin
  Halt(1);
 end;
end.
