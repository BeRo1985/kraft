program meshseamtest;

{$ifdef fpc}
 {$mode delphi}
{$endif}
{$apptype console}

uses {$ifdef unix}cthreads,{$endif} SysUtils,Classes,Math,kraft;

// A flat floor made of two meshes side by side (left of x=0 and right of it) instead of one. The internal edge
// handling of the narrow phase knows the neighbour of a triangle edge only within one mesh, so the edges along
// the seam are free edges, which a box sliding across it can catch on (it hops, tilts or loses speed), while
// within one mesh it glides. TKraftMesh.LinkBoundaryEdges links the seam edges of the two meshes, as if they
// were one. The test slides a box across the seam, flat and on a crest where the right floor falls away, and rolls
// a sphere across the flat seam, on one mesh, on
// two meshes of one shape and on two shapes of two bodies, each unlinked and linked, and checks that the linked
// floors behave like the single mesh, and that linking again after a rebuild and a reset works.

const CellSize=0.5;
      CountCells=16; // per mesh along x, and twice along z

type TFloorKind=(fkSingle,fkTwoMeshesOneShape,fkTwoShapes);

     TRunResult=record
      MaxUpVelocity:TKraftScalar;
      MaxHeightDeviation:TKraftScalar;
      MaxAngularVelocity:TKraftScalar;
      EndSpeed:TKraftScalar;
      EndPosition:TKraftVector3;
     end;

const EdgeHandlingModeNames:array[TKraftInternalEdgeHandlingMode] of string=('none','clamping','feature ownership');

var CountPassed,CountFailed:longint;
    EdgeHandlingMode:TKraftInternalEdgeHandlingMode;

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

// Grid of cells from x=aMinX to x=aMaxX and z=-8 to z=8 at y=aSlope*x, with alternating diagonals
procedure AddGrid(const aMesh:TKraftMesh;const aMinX,aMaxX,aSlope:TKraftScalar);
var IndexX,IndexZ,CountX,CountZ:longint;
    X:TKraftScalar;
    VertexIndices:array of array of longint;
begin
 CountX:=round((aMaxX-aMinX)/CellSize);
 CountZ:=CountCells*2;
 VertexIndices:=nil;
 SetLength(VertexIndices,CountX+1,CountZ+1);
 for IndexZ:=0 to CountZ do begin
  for IndexX:=0 to CountX do begin
   X:=aMinX+(IndexX*CellSize);
   VertexIndices[IndexX,IndexZ]:=aMesh.AddVertex(Vector3(X,X*aSlope,(IndexZ*CellSize)-8.0));
  end;
 end;
 for IndexZ:=0 to CountZ-1 do begin
  for IndexX:=0 to CountX-1 do begin
   if ((IndexX+IndexZ) and 1)=0 then begin
    aMesh.AddTriangle(VertexIndices[IndexX,IndexZ],VertexIndices[IndexX,IndexZ+1],VertexIndices[IndexX+1,IndexZ]);
    aMesh.AddTriangle(VertexIndices[IndexX+1,IndexZ],VertexIndices[IndexX,IndexZ+1],VertexIndices[IndexX+1,IndexZ+1]);
   end else begin
    aMesh.AddTriangle(VertexIndices[IndexX,IndexZ],VertexIndices[IndexX+1,IndexZ+1],VertexIndices[IndexX+1,IndexZ]);
    aMesh.AddTriangle(VertexIndices[IndexX,IndexZ],VertexIndices[IndexX,IndexZ+1],VertexIndices[IndexX+1,IndexZ+1]);
   end;
  end;
 end;
end;

procedure AddStaticMeshBody(const aPhysics:TKraft;const aMeshes:array of TKraftMesh);
var Body:TKraftRigidBody;
    Shape:TKraftShapeMesh;
begin
 Body:=TKraftRigidBody.Create(aPhysics);
 Body.SetRigidBodyType(krbtSTATIC);
 Shape:=TKraftShapeMesh.Create(aPhysics,Body,aMeshes);
 Shape.Friction:=0.6;
 Shape.Restitution:=0.0;
 Shape.Finish;
 Body.Finish;
end;

// aMotion 0: a box slides across the flat seam, 1: a box slides across the seam on a crest, 2: a sphere rolls across
function Run(const aKind:TFloorKind;const aLinked:boolean;const aMotion:longint;out aLinkedEdges:longint):TRunResult;
var Physics:TKraft;
    MeshA,MeshB:TKraftMesh;
    Body:TKraftRigidBody;
    Shape:TKraftShape;
    Step:longint;
    Position,Velocity,AngularVelocity:TKraftVector3;
    RestHeight,Slope:TKraftScalar;
begin
 FillChar(result,SizeOf(TRunResult),#0);
 if aMotion=1 then begin
  Slope:=-0.2;
 end else begin
  Slope:=0.0;
 end;
 aLinkedEdges:=0;
 MeshA:=nil;
 MeshB:=nil;
 Physics:=TKraft.Create(-1);
 try

  Physics.InternalEdgeHandlingMode:=EdgeHandlingMode;

  case aKind of
   fkSingle:begin
    MeshA:=TKraftMesh.Create(nil);
    MeshA.DoubleSided:=false;
    AddGrid(MeshA,-CountCells*CellSize,0.0,0.0);
    AddGrid(MeshA,0.0,CountCells*CellSize,Slope);
    MeshA.Finish;
    AddStaticMeshBody(Physics,[MeshA]);
   end;
   else begin
    MeshA:=TKraftMesh.Create(nil);
    MeshA.DoubleSided:=false;
    AddGrid(MeshA,-CountCells*CellSize,0.0,0.0);
    MeshA.Finish;
    MeshB:=TKraftMesh.Create(nil);
    MeshB.DoubleSided:=false;
    AddGrid(MeshB,0.0,CountCells*CellSize,Slope);
    MeshB.Finish;
    if aLinked then begin
     MeshA.ResetBoundaryEdges;
     MeshB.ResetBoundaryEdges;
     aLinkedEdges:=MeshA.LinkBoundaryEdges(MeshB);
    end;
    if aKind=fkTwoMeshesOneShape then begin
     AddStaticMeshBody(Physics,[MeshA,MeshB]);
    end else begin
     AddStaticMeshBody(Physics,[MeshA]);
     AddStaticMeshBody(Physics,[MeshB]);
    end;
   end;
  end;

  Body:=TKraftRigidBody.Create(Physics);
  Body.SetRigidBodyType(krbtDYNAMIC);
  if aMotion=2 then begin
   Shape:=TKraftShapeSphere.Create(Physics,Body,0.25);
   Shape.Friction:=0.6;
   RestHeight:=0.25;
  end else begin
   Shape:=TKraftShapeBox.Create(Physics,Body,Vector3(0.25,0.1,0.25));
   Shape.Friction:=0.0;
   RestHeight:=0.1;
  end;
  Shape.Restitution:=0.0;
  Shape.Density:=1.0;
  Shape.Finish;
  Body.Finish;
  Body.SetWorldTransformation(Matrix4x4Translate(-3.3,RestHeight,0.13));

  // Settle
  for Step:=1 to 30 do begin
   Physics.Step(1.0/60.0);
  end;
  case aMotion of
   0,1:begin
    Body.LinearVelocity:=Vector3(4.0,0.0,0.0);
   end;
   else begin
    Body.LinearVelocity:=Vector3(4.0,0.0,0.0);
    Body.AngularVelocity:=Vector3(0.0,0.0,-4.0/0.25);
   end;
  end;
  Body.SetToAwake;

  for Step:=1 to 120 do begin
   Physics.Step(1.0/60.0);
   Position:=Vector3(Body.WorldTransform[3,0],Body.WorldTransform[3,1],Body.WorldTransform[3,2]);
   Velocity:=Body.LinearVelocity;
   AngularVelocity:=Body.AngularVelocity;
   result.MaxUpVelocity:=Max(result.MaxUpVelocity,Velocity.y);
   result.MaxHeightDeviation:=Max(result.MaxHeightDeviation,abs(Position.y-RestHeight));
   if aMotion<>2 then begin
    result.MaxAngularVelocity:=Max(result.MaxAngularVelocity,Vector3Length(AngularVelocity));
   end;
  end;
  result.EndSpeed:=Vector3Length(Body.LinearVelocity);
  result.EndPosition:=Vector3(Body.WorldTransform[3,0],Body.WorldTransform[3,1],Body.WorldTransform[3,2]);

 finally
  FreeAndNil(Physics);
  FreeAndNil(MeshA);
  FreeAndNil(MeshB);
 end;
end;

procedure PrintResult(const aName:string;const aResult:TRunResult);
begin
 WriteLn('  ',aName,': up ',aResult.MaxUpVelocity:8:5,' height ',aResult.MaxHeightDeviation:8:5,
         ' spin ',aResult.MaxAngularVelocity:8:5,' end speed ',aResult.EndSpeed:7:4,' end x ',aResult.EndPosition.x:7:3,' z ',aResult.EndPosition.z:7:3);
end;

procedure TestMotion(const aMotion:longint;const aMotionName:string);
const Kinds:array[TFloorKind] of string=('one mesh','two meshes of one shape','two shapes');
var Kind:TFloorKind;
    Linked:boolean;
    Reference,Current:TRunResult;
    LinkedEdges:longint;
    Name:string;
begin
 WriteLn(aMotionName);
 Reference:=Run(fkSingle,false,aMotion,LinkedEdges);
 PrintResult('one mesh',Reference);
 for Kind:=fkTwoMeshesOneShape to fkTwoShapes do begin
  for Linked:=false to true do begin
   Current:=Run(Kind,Linked,aMotion,LinkedEdges);
   if Linked then begin
    Name:=Kinds[Kind]+', linked ('+IntToStr(LinkedEdges)+' edges)';
   end else begin
    Name:=Kinds[Kind]+', unlinked';
   end;
   PrintResult(Name,Current);
   if Linked then begin
    Check(aMotionName+': '+Kinds[Kind]+' linked links every seam edge',LinkedEdges=(CountCells*2));
    Check(aMotionName+': '+Kinds[Kind]+' linked hops no more than one mesh',Current.MaxUpVelocity<=(Reference.MaxUpVelocity+0.02));
    Check(aMotionName+': '+Kinds[Kind]+' linked lifts no more than one mesh',Current.MaxHeightDeviation<=(Reference.MaxHeightDeviation+0.005));
    Check(aMotionName+': '+Kinds[Kind]+' linked keeps its speed like one mesh',abs(Current.EndSpeed-Reference.EndSpeed)<=0.05);
   end;
  end;
 end;
end;

// Linking, resetting and linking a rebuilt mesh again
procedure TestRelink;
var MeshA,MeshB:TKraftMesh;
    Count,FreeBefore,CountFree,CountFlat,CountConvex:longint;
 procedure CountEdges(const aMesh:TKraftMesh);
 var TriangleIndex,EdgeIndex:longint;
     Triangle:PKraftMeshTriangle;
 begin
  CountFree:=0;
  CountFlat:=0;
  CountConvex:=0;
  for TriangleIndex:=0 to aMesh.CountTriangles-1 do begin
   Triangle:=@aMesh.Triangles[TriangleIndex];
   for EdgeIndex:=0 to 2 do begin
    case Triangle^.EdgeConvexity[EdgeIndex] of
     0:begin
      inc(CountFree);
     end;
     1:begin
      inc(CountConvex);
     end;
     3:begin
      inc(CountFlat);
     end;
     else begin
     end;
    end;
   end;
  end;
 end;
begin
 MeshA:=TKraftMesh.Create(nil);
 MeshB:=TKraftMesh.Create(nil);
 try
  AddGrid(MeshA,-2.0,0.0,0.0);
  MeshA.Finish;
  AddGrid(MeshB,0.0,2.0,0.0);
  MeshB.Finish;
  CountEdges(MeshA);
  FreeBefore:=CountFree;
  Count:=MeshA.LinkBoundaryEdges(MeshB);
  CountEdges(MeshA);
  Check('linking takes as many edges of mesh A off the free ones as it links',(FreeBefore-CountFree)=Count);
  Check('every seam edge is linked',Count=(CountCells*2));
  Count:=MeshA.LinkBoundaryEdges(MeshB);
  Check('linking again links the same edges again',Count=(CountCells*2));
  MeshA.ResetBoundaryEdges;
  CountEdges(MeshA);
  Check('resetting makes the edges free again',CountFree=FreeBefore);
  // Mesh B rebuilt falling away from the seam: the seam stays, its edges become convex
  MeshB.Clear(false);
  AddGrid(MeshB,0.0,2.0,-0.5);
  MeshB.Finish;
  MeshA.ResetBoundaryEdges;
  MeshB.ResetBoundaryEdges;
  Count:=MeshA.LinkBoundaryEdges(MeshB);
  Check('a rebuilt neighbour mesh links again',Count=(CountCells*2));
  CountEdges(MeshA);
  Check('a kink downwards links as convex edges',CountConvex=(CountCells*2));
 finally
  FreeAndNil(MeshA);
  FreeAndNil(MeshB);
 end;
end;

// The middle point of the seam has two vertex indices in B, as in triangle soup.
procedure TestRepeatedPosition;
var MeshA,MeshB:TKraftMesh;
    Index:TKraftInt32;
begin
 MeshA:=TKraftMesh.Create;
 MeshB:=TKraftMesh.Create;
 try
  for Index:=0 to 1 do begin
   MeshA.AddTriangle(MeshA.AddVertex(Vector3(Index,0,0)),
                     MeshA.AddVertex(Vector3(Index,0,1)),
                     MeshA.AddVertex(Vector3(Index+1,0,0)));
   MeshB.AddTriangle(MeshB.AddVertex(Vector3(Index,0,0),true),
                     MeshB.AddVertex(Vector3(Index+1,0,0),true),
                     MeshB.AddVertex(Vector3(Index,0,-1),true));
  end;
  MeshA.Finish;
  MeshB.Finish;
  Check('a repeated position in the other mesh links both edges',MeshA.LinkBoundaryEdges(MeshB)=2);
  MeshA.ResetBoundaryEdges;
  MeshB.ResetBoundaryEdges;
  Check('a repeated position in this mesh links both edges',MeshB.LinkBoundaryEdges(MeshA)=2);
 finally
  FreeAndNil(MeshB);
  FreeAndNil(MeshA);
 end;
end;

begin
 SetExceptionMask([exInvalidOp,exDenormalized,exZeroDivide,exOverflow,exUnderflow,exPrecision]);
 CountPassed:=0;
 CountFailed:=0;
 TestRelink;
 TestRepeatedPosition;
 for EdgeHandlingMode:=low(TKraftInternalEdgeHandlingMode) to high(TKraftInternalEdgeHandlingMode) do begin
  TestMotion(0,EdgeHandlingModeNames[EdgeHandlingMode]+', box across the seam');
  TestMotion(1,EdgeHandlingModeNames[EdgeHandlingMode]+', box across a seam on a crest');
  TestMotion(2,EdgeHandlingModeNames[EdgeHandlingMode]+', sphere across the seam');
 end;
 WriteLn;
 WriteLn('=== ',CountPassed,' passed, ',CountFailed,' failed ===');
 if CountFailed>0 then begin
  Halt(1);
 end;
end.
