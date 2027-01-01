(*
  OsMap components for offline rendering and routing functionalities
  based on OpenStreetMap data

  Earcut polygon triangulation

  Ported from mapbox/earcut (https://github.com/mapbox/earcut),
  src/earcut.js. Original algorithm and implementation:
  (c) 2016, Mapbox, ISC License.

  Permission to use, copy, modify, and/or distribute this software for any
  purpose with or without fee is hereby granted, provided that the above
  copyright notice and this permission notice appear in all copies.

  THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
  WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
  MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
  ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
  WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
  ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
  OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
*)
unit OsMapEarCut;

{$ifdef FPC}
{$mode objfpc}{$H+}
{$endif}

interface

uses
  SysUtils, Math;

type
  TEarCutIntArray = array of Integer;

{ Triangulate a polygon with holes.

  AData is a flat array of vertex coordinates, ADim values per vertex.
  AHoleIndices contains vertex indices (not coordinate indices) at which
  each hole ring starts.

  Returns triangle vertex indices into AData, three per triangle. }
function EarCut(const AData: array of Double;
  const AHoleIndices: array of Integer;
  ADim: Integer = 2): TEarCutIntArray;

{ Relative difference between polygon area and triangulation area.
  A value near 0 means a valid triangulation. }
function EarCutDeviation(const AData: array of Double;
  const AHoleIndices: array of Integer; ADim: Integer;
  const ATriangles: array of Integer): Double;

{ EarCutDeviation of the last EarCut call in the current thread. }
function EarCutLastDeviation: Double;

implementation

const
  NilNode = -1;
  BlockK = 16;
  Eps = 2.220446049250313e-16;

type
  TEarCutNode = record
    I: Integer;             // vertex index in coordinates array
    X, Y: Double;
    Prev, Next: Integer;    // neighbours in polygon ring
    Z: UInt32;              // z-order value or block index during hole merge
    PrevZ, NextZ: Integer;  // neighbours in z-order
    IsSteiner: Boolean;     // single-vertex hole, preserved by filterPoints
  end;

  TEarCutNodeArray = array of TEarCutNode;
  TEarCutDoubleArray = array of Double;
  TEarCutUInt32Array = array of UInt32;

threadvar
  EarCutRingsArea: Double;
  EarCutEarsArea: Double;

function EarCutSignedArea(const AData: array of Double;
  AStart, AEnd, ADim: Integer): Double;
var
  Y0, Sum: Double;
  I, J: Integer;
begin
  if AEnd <= AStart then
    Exit(0);

  Y0 := AData[AStart + 1];
  Sum := 0;
  J := AEnd - ADim;
  I := AStart;
  while I < AEnd do
  begin
    Sum := Sum + (AData[J] - AData[I]) *
      ((AData[I + 1] - Y0) + (AData[J + 1] - Y0));
    J := I;
    Inc(I, ADim);
  end;
  Result := Sum;
end;

type
  TEarCutContext = class
  private
    FNodes: TEarCutNodeArray;
    FNodeCount: Integer;
    FTriangles: TEarCutIntArray;
    FTriangleCount: Integer;
    FSplitStack: TEarCutIntArray;
    FSplitTop: Integer;
    FFilteredOut: Boolean;
    FRingsArea: Double;
    FEarsArea: Double;

    FIndexActive: Boolean;
    FBlockBBox: TEarCutDoubleArray;
    FBlockHead: TEarCutIntArray;
    FBlockStop: TEarCutIntArray;
    FNumBlocks: Integer;

    FSortArr: TEarCutIntArray;
    FSortBuf: TEarCutIntArray;
    FZArr: TEarCutUInt32Array;
    FZBuf: TEarCutUInt32Array;
    FCounts: array[0..255] of Integer;

    procedure EnsureNodeCapacity(AExtra: Integer);
    function NewNode(AIndex: Integer; AX, AY: Double): Integer;
    function InsertNode(AIndex: Integer; AX, AY: Double; ALast: Integer): Integer;
    procedure RemoveNode(ANode: Integer);
    procedure AppendTriangle(A, B, C: Integer);
    procedure PushSplit(ANode: Integer);

    function EqualsNodes(A, B: Integer): Boolean; inline;
    function TriArea(A, B, C: Integer): Double; inline;
    function PointInTriangle(AX, AY, BX, BY, CX, CY, PX, PY: Double): Boolean; inline;

    function LinkedList(const AData: array of Double;
      AStart, AEnd, ADim: Integer; AClockwise: Boolean): Integer;
    function FilterPoints(AStart, AEndNode: Integer): Integer;
    function GetLeftmost(AStart: Integer): Integer;
    function IsConvex(AStart: Integer): Boolean;
    function IsEar(AEar: Integer): Boolean;
    function IsEarHashed(AEar: Integer; AMinX, AMinY, AInvSize: Double): Boolean;
    procedure EarcutLinked(AEar: Integer; AMinX, AMinY, AInvSize: Double);

    function CureLocalIntersections(AStart: Integer): Integer;
    procedure TrySplitEarcut(AStart: Integer);
    function SplitPolygon(A, B: Integer): Integer;

    function IsValidDiagonal(A, B: Integer): Boolean;
    function Intersects(P1, Q1, P2, Q2: Integer; AIncludeBoundary: Boolean): Boolean;
    function OnSegment(P, Q, R: Integer): Boolean;
    function IntersectsPolygon(A, B: Integer): Boolean;
    function LocallyInside(A, B: Integer): Boolean;
    function MiddleInside(A, B: Integer): Boolean;
    function SectorContainsSector(M, P: Integer): Boolean;

    procedure EnsureBlockCapacity(ARequired: Integer);
    procedure BuildBlockIndex(AMaxNodes, ANumHoles: Integer);
    procedure IndexSegment(AHead, AStop: Integer);
    procedure GrowBlock(AHead, ATail: Integer);
    function LiveBlockStop(ABlock: Integer): Integer;
    function LiveBlockHead(ABlock: Integer): Integer;
    function FindHoleBridge(AHole, AOuterNode: Integer): Integer;
    function EliminateHole(AHole, AOuterNode: Integer): Integer;
    function SlopeNext(ANode: Integer): Double;
    function CompareHoles(A, B: Integer): Integer;
    procedure SortHoleQueue(var AQueue, ATemp: TEarCutIntArray;
      ALeft, ARight: Integer);
    function EliminateHoles(const AData: array of Double;
      const AHoleIndices: array of Integer;
      AOuterNode, ADim: Integer): Integer;

    function ZOrder(AX, AY, AMinX, AMinY, AInvSize: Double): UInt32;
    procedure IndexCurve(AStart: Integer; AMinX, AMinY, AInvSize: Double);
    procedure SortNodes(AN: Integer);
    procedure RadixPass(AN, AShift: Integer; ASrcInSort: Boolean);
  public
    function Execute(const AData: array of Double;
      const AHoleIndices: array of Integer; ADim: Integer): TEarCutIntArray;
  end;

procedure TEarCutContext.EnsureNodeCapacity(AExtra: Integer);
var
  NewCap: Integer;
begin
  if FNodeCount + AExtra > Length(FNodes) then
  begin
    NewCap := Length(FNodes) * 2;
    if NewCap < 64 then
      NewCap := 64;
    while NewCap < FNodeCount + AExtra do
      NewCap := NewCap * 2;
    SetLength(FNodes, NewCap);
  end;
end;

function TEarCutContext.NewNode(AIndex: Integer; AX, AY: Double): Integer;
begin
  EnsureNodeCapacity(1);
  Result := FNodeCount;
  Inc(FNodeCount);
  FNodes[Result].I := AIndex;
  FNodes[Result].X := AX;
  FNodes[Result].Y := AY;
  FNodes[Result].Prev := NilNode;
  FNodes[Result].Next := NilNode;
  FNodes[Result].Z := 0;
  FNodes[Result].PrevZ := NilNode;
  FNodes[Result].NextZ := NilNode;
  FNodes[Result].IsSteiner := False;
end;

function TEarCutContext.InsertNode(AIndex: Integer; AX, AY: Double;
  ALast: Integer): Integer;
var
  P: Integer;
begin
  P := NewNode(AIndex, AX, AY);
  if ALast = NilNode then
  begin
    FNodes[P].Prev := P;
    FNodes[P].Next := P;
  end
  else
  begin
    FNodes[P].Next := FNodes[ALast].Next;
    FNodes[P].Prev := ALast;
    FNodes[FNodes[ALast].Next].Prev := P;
    FNodes[ALast].Next := P;
  end;
  Result := P;
end;

procedure TEarCutContext.RemoveNode(ANode: Integer);
var
  PrevNode, NextNode: Integer;
begin
  PrevNode := FNodes[ANode].Prev;
  NextNode := FNodes[ANode].Next;
  FNodes[NextNode].Prev := PrevNode;
  FNodes[PrevNode].Next := NextNode;

  if FNodes[ANode].PrevZ <> NilNode then
    FNodes[FNodes[ANode].PrevZ].NextZ := FNodes[ANode].NextZ;
  if FNodes[ANode].NextZ <> NilNode then
    FNodes[FNodes[ANode].NextZ].PrevZ := FNodes[ANode].PrevZ;

  if FIndexActive then
    GrowBlock(PrevNode, NextNode);
end;

procedure TEarCutContext.AppendTriangle(A, B, C: Integer);
var
  NewCap: Integer;
begin
  if FTriangleCount + 3 > Length(FTriangles) then
  begin
    NewCap := Length(FTriangles) * 2;
    if NewCap < 64 then
      NewCap := 64;
    while NewCap < FTriangleCount + 3 do
      NewCap := NewCap * 2;
    SetLength(FTriangles, NewCap);
  end;
  FTriangles[FTriangleCount] := A;
  FTriangles[FTriangleCount + 1] := B;
  FTriangles[FTriangleCount + 2] := C;
  Inc(FTriangleCount, 3);
end;

procedure TEarCutContext.PushSplit(ANode: Integer);
var
  NewCap: Integer;
begin
  if FSplitTop >= Length(FSplitStack) then
  begin
    NewCap := Length(FSplitStack) * 2;
    if NewCap < 16 then
      NewCap := 16;
    SetLength(FSplitStack, NewCap);
  end;
  FSplitStack[FSplitTop] := ANode;
  Inc(FSplitTop);
end;

function TEarCutContext.EqualsNodes(A, B: Integer): Boolean;
begin
  Result := (FNodes[A].X = FNodes[B].X) and (FNodes[A].Y = FNodes[B].Y);
end;

function TEarCutContext.TriArea(A, B, C: Integer): Double;
begin
  Result := (FNodes[B].Y - FNodes[A].Y) * (FNodes[C].X - FNodes[B].X) -
    (FNodes[B].X - FNodes[A].X) * (FNodes[C].Y - FNodes[B].Y);
end;

function TEarCutContext.PointInTriangle(AX, AY, BX, BY, CX, CY,
  PX, PY: Double): Boolean;
begin
  Result :=
    ((CX - PX) * (AY - PY) >= (AX - PX) * (CY - PY)) and
    ((AX - PX) * (BY - PY) >= (BX - PX) * (AY - PY)) and
    ((BX - PX) * (CY - PY) >= (CX - PX) * (BY - PY));
end;

function TEarCutContext.LinkedList(const AData: array of Double;
  AStart, AEnd, ADim: Integer; AClockwise: Boolean): Integer;
var
  Sum: Double;
  Last, I: Integer;
begin
  Result := NilNode;
  if AEnd <= AStart then
    Exit;

  Sum := EarCutSignedArea(AData, AStart, AEnd, ADim);
  if AClockwise then
    FRingsArea := FRingsArea + Abs(Sum)
  else
    FRingsArea := FRingsArea - Abs(Sum);

  Last := NilNode;
  if AClockwise = (Sum > 0) then
  begin
    I := AStart;
    while I < AEnd do
    begin
      Last := InsertNode(I div ADim, AData[I], AData[I + 1], Last);
      Inc(I, ADim);
    end;
  end
  else
  begin
    I := AEnd - ADim;
    while I >= AStart do
    begin
      Last := InsertNode(I div ADim, AData[I], AData[I + 1], Last);
      Dec(I, ADim);
    end;
  end;

  if (Last <> NilNode) and EqualsNodes(Last, FNodes[Last].Next) then
  begin
    RemoveNode(Last);
    Last := FNodes[Last].Next;
  end;

  Result := Last;
end;

function TEarCutContext.FilterPoints(AStart, AEndNode: Integer): Integer;
var
  Full, Again: Boolean;
  P: Integer;
begin
  Full := AEndNode = AStart;
  P := AStart;
  repeat
    Again := False;
    if (P <> FNodes[P].Next) and
       (not FNodes[P].IsSteiner) and
       (EqualsNodes(P, FNodes[P].Next) or
        (TriArea(FNodes[P].Prev, P, FNodes[P].Next) = 0)) then
    begin
      if Full or (P = AEndNode) then
        AEndNode := FNodes[P].Prev;
      FFilteredOut := True;
      RemoveNode(P);
      P := FNodes[P].Prev;
      Again := True;
    end
    else if Full or (P <> AEndNode) then
    begin
      P := FNodes[P].Next;
      Again := not Full;
    end;
  until (not Again) and (P = AEndNode);

  Result := AEndNode;
end;

function TEarCutContext.GetLeftmost(AStart: Integer): Integer;
var
  P: Integer;
begin
  P := AStart;
  Result := AStart;
  repeat
    if (FNodes[P].X < FNodes[Result].X) or
       ((FNodes[P].X = FNodes[Result].X) and
        (FNodes[P].Y < FNodes[Result].Y)) then
      Result := P;
    P := FNodes[P].Next;
  until P = AStart;
end;

function TEarCutContext.IsConvex(AStart: Integer): Boolean;
var
  P: Integer;
begin
  P := AStart;
  repeat
    if TriArea(FNodes[P].Prev, P, FNodes[P].Next) >= 0 then
      Exit(False);
    P := FNodes[P].Next;
  until P = AStart;
  Result := True;
end;

function TEarCutContext.IsEar(AEar: Integer): Boolean;
var
  NA, NB, NC, P: Integer;
  AX, AY, BX, BY, CX, CY: Double;
  X0, Y0, X1, Y1: Double;
begin
  NA := FNodes[AEar].Prev;
  NB := AEar;
  NC := FNodes[AEar].Next;
  AX := FNodes[NA].X;
  BX := FNodes[NB].X;
  CX := FNodes[NC].X;
  AY := FNodes[NA].Y;
  BY := FNodes[NB].Y;
  CY := FNodes[NC].Y;
  X0 := Min(AX, Min(BX, CX));
  Y0 := Min(AY, Min(BY, CY));
  X1 := Max(AX, Max(BX, CX));
  Y1 := Max(AY, Max(BY, CY));

  P := FNodes[NC].Next;
  while P <> NA do
  begin
    if (FNodes[P].X >= X0) and (FNodes[P].X <= X1) and
       (FNodes[P].Y >= Y0) and (FNodes[P].Y <= Y1) and
       (not ((AX = FNodes[P].X) and (AY = FNodes[P].Y))) and
       PointInTriangle(AX, AY, BX, BY, CX, CY, FNodes[P].X, FNodes[P].Y) and
       (TriArea(FNodes[P].Prev, P, FNodes[P].Next) >= 0) then
      Exit(False);
    P := FNodes[P].Next;
  end;
  Result := True;
end;

function TEarCutContext.IsEarHashed(AEar: Integer;
  AMinX, AMinY, AInvSize: Double): Boolean;
var
  NA, NB, NC, P: Integer;
  AX, AY, BX, BY, CX, CY, X0, Y0, X1, Y1: Double;
  MinZ, MaxZ: UInt32;
begin
  NA := FNodes[AEar].Prev;
  NB := AEar;
  NC := FNodes[AEar].Next;
  AX := FNodes[NA].X;
  BX := FNodes[NB].X;
  CX := FNodes[NC].X;
  AY := FNodes[NA].Y;
  BY := FNodes[NB].Y;
  CY := FNodes[NC].Y;
  X0 := Min(AX, Min(BX, CX));
  Y0 := Min(AY, Min(BY, CY));
  X1 := Max(AX, Max(BX, CX));
  Y1 := Max(AY, Max(BY, CY));
  MinZ := ZOrder(X0, Y0, AMinX, AMinY, AInvSize);
  MaxZ := ZOrder(X1, Y1, AMinX, AMinY, AInvSize);

  P := FNodes[AEar].PrevZ;
  while (P <> NilNode) and (FNodes[P].Z >= MinZ) do
  begin
    if (FNodes[P].X >= X0) and (FNodes[P].X <= X1) and
       (FNodes[P].Y >= Y0) and (FNodes[P].Y <= Y1) and
       (P <> NC) and
       (not ((AX = FNodes[P].X) and (AY = FNodes[P].Y))) and
       PointInTriangle(AX, AY, BX, BY, CX, CY, FNodes[P].X, FNodes[P].Y) and
       (TriArea(FNodes[P].Prev, P, FNodes[P].Next) >= 0) then
      Exit(False);
    P := FNodes[P].PrevZ;
  end;

  P := FNodes[AEar].NextZ;
  while (P <> NilNode) and (FNodes[P].Z <= MaxZ) do
  begin
    if (FNodes[P].X >= X0) and (FNodes[P].X <= X1) and
       (FNodes[P].Y >= Y0) and (FNodes[P].Y <= Y1) and
       (P <> NC) and
       (not ((AX = FNodes[P].X) and (AY = FNodes[P].Y))) and
       PointInTriangle(AX, AY, BX, BY, CX, CY, FNodes[P].X, FNodes[P].Y) and
       (TriArea(FNodes[P].Prev, P, FNodes[P].Next) >= 0) then
      Exit(False);
    P := FNodes[P].NextZ;
  end;
  Result := True;
end;

procedure TEarCutContext.EarcutLinked(AEar: Integer;
  AMinX, AMinY, AInvSize: Double);
var
  Ear, Stop, PrevNode, NextNode: Integer;
  Cured, Convex, IsEarOK: Boolean;
  Sum, EarArea: Double;
begin
  if AInvSize <> 0 then
    IndexCurve(AEar, AMinX, AMinY, AInvSize);

  Ear := AEar;
  Stop := Ear;
  Cured := False;
  Convex := (AInvSize <> 0) and IsConvex(Ear);
  Sum := 0;

  while FNodes[Ear].Prev <> FNodes[Ear].Next do
  begin
    PrevNode := FNodes[Ear].Prev;
    NextNode := FNodes[Ear].Next;

    EarArea := TriArea(PrevNode, Ear, NextNode);
    IsEarOK := False;
    if EarArea < 0 then
    begin
      if Convex then
        IsEarOK := True
      else if AInvSize <> 0 then
        IsEarOK := IsEarHashed(Ear, AMinX, AMinY, AInvSize)
      else
        IsEarOK := IsEar(Ear);
    end;

    if IsEarOK then
    begin
      AppendTriangle(FNodes[PrevNode].I, FNodes[Ear].I,
        FNodes[NextNode].I);
      Sum := Sum - EarArea;

      RemoveNode(Ear);
      Ear := NextNode;
      Stop := NextNode;
      Continue;
    end;

    Convex := False;
    Ear := NextNode;

    if Ear = Stop then
    begin
      FFilteredOut := False;
      Ear := FilterPoints(Ear, Ear);
      if FFilteredOut then
      begin
        Stop := Ear;
        Continue;
      end;

      if not Cured then
      begin
        Ear := CureLocalIntersections(Ear);
        Stop := Ear;
        Cured := True;
        Continue;
      end;

      TrySplitEarcut(Ear);
      Break;
    end;
  end;

  FEarsArea := FEarsArea + Sum;
end;

function TEarCutContext.CureLocalIntersections(AStart: Integer): Integer;
var
  P, NA, NB, NextNode: Integer;
  Cured: Boolean;
begin
  P := AStart;
  Cured := False;
  repeat
    NA := FNodes[P].Prev;
    NextNode := FNodes[P].Next;
    NB := FNodes[NextNode].Next;

    if Intersects(NA, P, NextNode, NB, False) and
       LocallyInside(NA, NB) and LocallyInside(NB, NA) then
    begin
      AppendTriangle(FNodes[NA].I, FNodes[P].I, FNodes[NB].I);
      FEarsArea := FEarsArea + Abs(TriArea(NA, P, NB));

      RemoveNode(P);
      RemoveNode(NextNode);

      P := NB;
      AStart := NB;
      Cured := True;
    end;
    P := FNodes[P].Next;
  until P = AStart;

  if Cured then
    Result := FilterPoints(P, P)
  else
    Result := P;
end;

function TEarCutContext.SplitPolygon(A, B: Integer): Integer;
var
  A2, B2, AN, BP: Integer;
begin
  A2 := NewNode(FNodes[A].I, FNodes[A].X, FNodes[A].Y);
  B2 := NewNode(FNodes[B].I, FNodes[B].X, FNodes[B].Y);
  AN := FNodes[A].Next;
  BP := FNodes[B].Prev;

  FNodes[A].Next := B;
  FNodes[B].Prev := A;

  FNodes[A2].Next := AN;
  FNodes[AN].Prev := A2;

  FNodes[B2].Next := A2;
  FNodes[A2].Prev := B2;

  FNodes[BP].Next := B2;
  FNodes[B2].Prev := BP;

  Result := B2;
end;

procedure TEarCutContext.TrySplitEarcut(AStart: Integer);
var
  A, B, C: Integer;
begin
  A := AStart;
  repeat
    B := FNodes[FNodes[A].Next].Next;
    while B <> FNodes[A].Prev do
    begin
      if (FNodes[A].I <> FNodes[B].I) and IsValidDiagonal(A, B) then
      begin
        C := SplitPolygon(A, B);

        A := FilterPoints(A, FNodes[A].Next);
        C := FilterPoints(C, FNodes[C].Next);

        PushSplit(C);
        PushSplit(A);
        Exit;
      end;
      B := FNodes[B].Next;
    end;
    A := FNodes[A].Next;
  until A = AStart;
end;

function TEarCutContext.OnSegment(P, Q, R: Integer): Boolean;
begin
  Result :=
    (FNodes[Q].X <= Max(FNodes[P].X, FNodes[R].X)) and
    (FNodes[Q].X >= Min(FNodes[P].X, FNodes[R].X)) and
    (FNodes[Q].Y <= Max(FNodes[P].Y, FNodes[R].Y)) and
    (FNodes[Q].Y >= Min(FNodes[P].Y, FNodes[R].Y));
end;

function TEarCutContext.Intersects(P1, Q1, P2, Q2: Integer;
  AIncludeBoundary: Boolean): Boolean;
var
  O1, O2, O3, O4: Double;
begin
  O1 := TriArea(P1, Q1, P2);
  O2 := TriArea(P1, Q1, Q2);
  O3 := TriArea(P2, Q2, P1);
  O4 := TriArea(P2, Q2, Q1);

  if (((O1 > 0) and (O2 < 0)) or ((O1 < 0) and (O2 > 0))) and
     (((O3 > 0) and (O4 < 0)) or ((O3 < 0) and (O4 > 0))) then
    Exit(True);

  if not AIncludeBoundary then
    Exit(False);

  if (O1 = 0) and OnSegment(P1, P2, Q1) then
    Exit(True);
  if (O2 = 0) and OnSegment(P1, Q2, Q1) then
    Exit(True);
  if (O3 = 0) and OnSegment(P2, P1, Q2) then
    Exit(True);
  if (O4 = 0) and OnSegment(P2, Q1, Q2) then
    Exit(True);

  Result := False;
end;

function TEarCutContext.IntersectsPolygon(A, B: Integer): Boolean;
var
  P, N: Integer;
  MinX, MaxX, MinY, MaxY: Double;
begin
  MinX := Min(FNodes[A].X, FNodes[B].X);
  MaxX := Max(FNodes[A].X, FNodes[B].X);
  MinY := Min(FNodes[A].Y, FNodes[B].Y);
  MaxY := Max(FNodes[A].Y, FNodes[B].Y);

  P := A;
  repeat
    N := FNodes[P].Next;
    if ((FNodes[P].X > MaxX) and (FNodes[N].X > MaxX)) or
       ((FNodes[P].X < MinX) and (FNodes[N].X < MinX)) or
       ((FNodes[P].Y > MaxY) and (FNodes[N].Y > MaxY)) or
       ((FNodes[P].Y < MinY) and (FNodes[N].Y < MinY)) then
    begin
      P := N;
      Continue;
    end;
    if (FNodes[P].I <> FNodes[A].I) and (FNodes[N].I <> FNodes[A].I) and
       (FNodes[P].I <> FNodes[B].I) and (FNodes[N].I <> FNodes[B].I) and
       Intersects(P, N, A, B, True) then
      Exit(True);
    P := N;
  until P = A;
  Result := False;
end;

function TEarCutContext.LocallyInside(A, B: Integer): Boolean;
begin
  if TriArea(FNodes[A].Prev, A, FNodes[A].Next) < 0 then
    Result := (TriArea(A, B, FNodes[A].Next) >= 0) and
      (TriArea(A, FNodes[A].Prev, B) >= 0)
  else
    Result := (TriArea(A, B, FNodes[A].Prev) < 0) or
      (TriArea(A, FNodes[A].Next, B) < 0);
end;

function TEarCutContext.MiddleInside(A, B: Integer): Boolean;
var
  P, N: Integer;
  Inside: Boolean;
  PX, PY: Double;
begin
  P := A;
  Inside := False;
  PX := (FNodes[A].X + FNodes[B].X) / 2;
  PY := (FNodes[A].Y + FNodes[B].Y) / 2;
  repeat
    N := FNodes[P].Next;
    if ((FNodes[P].Y > PY) <> (FNodes[N].Y > PY)) and
       (PX < (FNodes[N].X - FNodes[P].X) * (PY - FNodes[P].Y) /
        (FNodes[N].Y - FNodes[P].Y) + FNodes[P].X) then
      Inside := not Inside;
    P := N;
  until P = A;
  Result := Inside;
end;

function TEarCutContext.IsValidDiagonal(A, B: Integer): Boolean;
var
  ZeroLength: Boolean;
begin
  ZeroLength := EqualsNodes(A, B) and
    (TriArea(FNodes[A].Prev, A, FNodes[A].Next) > 0) and
    (TriArea(FNodes[B].Prev, B, FNodes[B].Next) > 0);

  Result :=
    (FNodes[FNodes[A].Next].I <> FNodes[B].I) and
    (ZeroLength or
      (LocallyInside(A, B) and LocallyInside(B, A) and
       ((TriArea(FNodes[A].Prev, A, FNodes[B].Prev) <> 0) or
        (TriArea(A, FNodes[B].Prev, B) <> 0)))) and
    (not IntersectsPolygon(A, B)) and
    (ZeroLength or MiddleInside(A, B));
end;

function TEarCutContext.SectorContainsSector(M, P: Integer): Boolean;
begin
  Result :=
    (TriArea(FNodes[M].Prev, M, FNodes[P].Prev) < 0) and
    (TriArea(FNodes[P].Next, M, FNodes[M].Next) < 0);
end;

procedure TEarCutContext.EnsureBlockCapacity(ARequired: Integer);
var
  NewCap: Integer;
begin
  if Length(FBlockHead) < ARequired then
  begin
    NewCap := Length(FBlockHead) * 2;
    if NewCap < 16 then
      NewCap := 16;
    while NewCap < ARequired do
      NewCap := NewCap * 2;
    SetLength(FBlockHead, NewCap);
    SetLength(FBlockStop, NewCap);
  end;
  if Length(FBlockBBox) < ARequired * 4 then
  begin
    NewCap := Length(FBlockBBox) * 2;
    if NewCap < 64 then
      NewCap := 64;
    while NewCap < ARequired * 4 do
      NewCap := NewCap * 2;
    SetLength(FBlockBBox, NewCap);
  end;
end;

procedure TEarCutContext.BuildBlockIndex(AMaxNodes, ANumHoles: Integer);
var
  MaxBlocks: Integer;
begin
  MaxBlocks := (AMaxNodes + 2 * ANumHoles + BlockK - 1) div BlockK +
    ANumHoles + 2;
  EnsureBlockCapacity(MaxBlocks);
  FNumBlocks := 0;
end;

procedure TEarCutContext.IndexSegment(AHead, AStop: Integer);
var
  P, C, B, G, K: Integer;
  MinX, MinY, MaxX, MaxY: Double;
begin
  P := AHead;
  repeat
    B := FNumBlocks;
    Inc(FNumBlocks);
    EnsureBlockCapacity(FNumBlocks);

    FBlockHead[B] := P;
    MinX := FNodes[P].X;
    MinY := FNodes[P].Y;
    MaxX := FNodes[P].X;
    MaxY := FNodes[P].Y;
    K := 0;
    repeat
      C := FNodes[P].Next;
      FNodes[P].Z := UInt32(B);
      if FNodes[C].X < MinX then MinX := FNodes[C].X;
      if FNodes[C].X > MaxX then MaxX := FNodes[C].X;
      if FNodes[C].Y < MinY then MinY := FNodes[C].Y;
      if FNodes[C].Y > MaxY then MaxY := FNodes[C].Y;
      P := C;
      Inc(K);
    until not ((K < BlockK) and (P <> AStop));

    FBlockStop[B] := P;
    G := B * 4;
    FBlockBBox[G] := MinX;
    FBlockBBox[G + 1] := MinY;
    FBlockBBox[G + 2] := MaxX;
    FBlockBBox[G + 3] := MaxY;
  until P = AStop;
end;

procedure TEarCutContext.GrowBlock(AHead, ATail: Integer);
var
  G: Integer;
begin
  G := Integer(FNodes[AHead].Z) * 4;
  if FNodes[ATail].X < FBlockBBox[G] then
    FBlockBBox[G] := FNodes[ATail].X;
  if FNodes[ATail].Y < FBlockBBox[G + 1] then
    FBlockBBox[G + 1] := FNodes[ATail].Y;
  if FNodes[ATail].X > FBlockBBox[G + 2] then
    FBlockBBox[G + 2] := FNodes[ATail].X;
  if FNodes[ATail].Y > FBlockBBox[G + 3] then
    FBlockBBox[G + 3] := FNodes[ATail].Y;
end;

function TEarCutContext.LiveBlockStop(ABlock: Integer): Integer;
begin
  Result := FBlockStop[ABlock];
  while FNodes[FNodes[Result].Prev].Next <> Result do
    Result := FNodes[Result].Next;
  FBlockStop[ABlock] := Result;
end;

function TEarCutContext.LiveBlockHead(ABlock: Integer): Integer;
begin
  Result := FBlockHead[ABlock];
  while FNodes[FNodes[Result].Prev].Next <> Result do
    Result := FNodes[Result].Next;
  FBlockHead[ABlock] := Result;
end;

function TEarCutContext.FindHoleBridge(AHole, AOuterNode: Integer): Integer;
var
  P, Stop, B, G, M, NextP: Integer;
  HX, HY, QX, MX, MY, TMinY, TMaxY, TanMin, X, Tan: Double;
  FirstX, ThirdX: Double;
begin
  P := AOuterNode;
  HX := FNodes[AHole].X;
  HY := FNodes[AHole].Y;
  QX := NegInfinity;
  M := NilNode;

  if EqualsNodes(AHole, P) then
    Exit(P);

  for B := 0 to FNumBlocks - 1 do
  begin
    G := B * 4;
    if (HY < FBlockBBox[G + 1]) or (HY > FBlockBBox[G + 3]) or
       (FBlockBBox[G] > HX) or (FBlockBBox[G + 2] <= QX) then
      Continue;

    Stop := LiveBlockStop(B);
    P := LiveBlockHead(B);
    repeat
      NextP := FNodes[P].Next;
      if EqualsNodes(AHole, NextP) then
        Exit(NextP)
      else if (HY <= FNodes[P].Y) and (HY >= FNodes[NextP].Y) and
              (FNodes[NextP].Y <> FNodes[P].Y) then
      begin
        X := FNodes[P].X + (HY - FNodes[P].Y) *
          (FNodes[NextP].X - FNodes[P].X) /
          (FNodes[NextP].Y - FNodes[P].Y);
        if (X <= HX) and (X > QX) then
        begin
          QX := X;
          if FNodes[P].X < FNodes[NextP].X then
            M := P
          else
            M := NextP;
          if X = HX then
            Exit(M);
        end;
      end;
      P := NextP;
    until P = Stop;
  end;

  if M = NilNode then
    Exit(NilNode);

  MX := FNodes[M].X;
  MY := FNodes[M].Y;
  TMinY := Min(HY, MY);
  TMaxY := Max(HY, MY);
  TanMin := Infinity;
  if HY < MY then
  begin
    FirstX := HX;
    ThirdX := QX;
  end
  else
  begin
    FirstX := QX;
    ThirdX := HX;
  end;

  for B := 0 to FNumBlocks - 1 do
  begin
    G := B * 4;
    if (FBlockBBox[G + 2] < MX) or (FBlockBBox[G] > HX) or
       (FBlockBBox[G + 3] < TMinY) or (FBlockBBox[G + 1] > TMaxY) then
      Continue;

    Stop := LiveBlockStop(B);
    P := LiveBlockHead(B);
    repeat
      NextP := FNodes[P].Next;
      if (HX >= FNodes[P].X) and (FNodes[P].X >= MX) and
         (HX <> FNodes[P].X) and
         PointInTriangle(FirstX, HY, MX, MY, ThirdX, HY,
           FNodes[P].X, FNodes[P].Y) then
      begin
        Tan := Abs(HY - FNodes[P].Y) / (HX - FNodes[P].X);
        if (LocallyInside(P, AHole) or
            ((FNodes[P].Y = HY) and (FNodes[NextP].Y = HY) and
             (FNodes[NextP].X > HX))) and
           ((Tan < TanMin) or
            ((Tan = TanMin) and
             ((FNodes[P].X > FNodes[M].X) or
              ((FNodes[P].X = FNodes[M].X) and
               SectorContainsSector(M, P))))) then
        begin
          M := P;
          TanMin := Tan;
        end;
      end;
      P := NextP;
    until P = Stop;
  end;

  Result := M;
end;

function TEarCutContext.EliminateHole(AHole, AOuterNode: Integer): Integer;
var
  Bridge, BridgeReverse, Bridge2, A: Integer;
begin
  Bridge := FindHoleBridge(AHole, AOuterNode);
  if Bridge = NilNode then
    Exit(AOuterNode);

  BridgeReverse := SplitPolygon(Bridge, AHole);
  Bridge2 := FNodes[BridgeReverse].Next;
  IndexSegment(Bridge, FNodes[Bridge2].Next);

  FilterPoints(FNodes[BridgeReverse].Prev, BridgeReverse);

  A := FNodes[Bridge].Prev;
  if (TriArea(A, Bridge, AHole) = 0) and
     ((FNodes[A].X - FNodes[Bridge].X) *
      (FNodes[AHole].X - FNodes[Bridge].X) +
      (FNodes[A].Y - FNodes[Bridge].Y) *
      (FNodes[AHole].Y - FNodes[Bridge].Y) < 0) then
    Exit(Bridge);

  Result := FilterPoints(Bridge, FNodes[Bridge].Next);
end;

function TEarCutContext.SlopeNext(ANode: Integer): Double;
var
  NextNode: Integer;
  DX, DY: Double;
begin
  NextNode := FNodes[ANode].Next;
  DX := FNodes[NextNode].X - FNodes[ANode].X;
  DY := FNodes[NextNode].Y - FNodes[ANode].Y;
  if DX = 0 then
  begin
    if DY > 0 then
      Result := Infinity
    else if DY < 0 then
      Result := NegInfinity
    else
      Result := NaN;
  end
  else
    Result := DY / DX;
end;

function TEarCutContext.CompareHoles(A, B: Integer): Integer;
var
  AX, AY, BX, BY, S1, S2: Double;
begin
  AX := FNodes[A].X;
  BX := FNodes[B].X;
  if AX < BX then
    Exit(-1);
  if AX > BX then
    Exit(1);

  AY := FNodes[A].Y;
  BY := FNodes[B].Y;
  if AY < BY then
    Exit(-1);
  if AY > BY then
    Exit(1);

  S1 := SlopeNext(A);
  S2 := SlopeNext(B);
  if S1 < S2 then
    Result := -1
  else if S1 > S2 then
    Result := 1
  else
    Result := 0;
end;

procedure TEarCutContext.SortHoleQueue(var AQueue, ATemp: TEarCutIntArray;
  ALeft, ARight: Integer);
var
  Mid, I, J, K: Integer;
begin
  if ALeft >= ARight then
    Exit;
  Mid := (ALeft + ARight) div 2;
  SortHoleQueue(AQueue, ATemp, ALeft, Mid);
  SortHoleQueue(AQueue, ATemp, Mid + 1, ARight);

  I := ALeft;
  J := Mid + 1;
  K := ALeft;
  while (I <= Mid) and (J <= ARight) do
  begin
    if CompareHoles(AQueue[I], AQueue[J]) <= 0 then
    begin
      ATemp[K] := AQueue[I];
      Inc(I);
    end
    else
    begin
      ATemp[K] := AQueue[J];
      Inc(J);
    end;
    Inc(K);
  end;
  while I <= Mid do
  begin
    ATemp[K] := AQueue[I];
    Inc(I);
    Inc(K);
  end;
  while J <= ARight do
  begin
    ATemp[K] := AQueue[J];
    Inc(J);
    Inc(K);
  end;
  for K := ALeft to ARight do
    AQueue[K] := ATemp[K];
end;

function TEarCutContext.EliminateHoles(const AData: array of Double;
  const AHoleIndices: array of Integer;
  AOuterNode, ADim: Integer): Integer;
var
  Queue, Temp: TEarCutIntArray;
  HoleLen, QCount, I, StartPos, EndPos, List: Integer;
begin
  HoleLen := Length(AHoleIndices);
  SetLength(Queue, HoleLen);
  QCount := 0;
  for I := 0 to HoleLen - 1 do
  begin
    StartPos := AHoleIndices[I] * ADim;
    if I < HoleLen - 1 then
      EndPos := AHoleIndices[I + 1] * ADim
    else
      EndPos := Length(AData);

    List := LinkedList(AData, StartPos, EndPos, ADim, False);
    if List <> NilNode then
    begin
      if FNodes[List].Next = List then
        FNodes[List].IsSteiner := True;
      Queue[QCount] := GetLeftmost(List);
      Inc(QCount);
    end;
  end;

  if QCount > 1 then
  begin
    SetLength(Temp, QCount);
    SortHoleQueue(Queue, Temp, 0, QCount - 1);
  end;

  BuildBlockIndex(Length(AData) div ADim, QCount);
  IndexSegment(AOuterNode, AOuterNode);

  FIndexActive := True;
  try
    for I := 0 to QCount - 1 do
      AOuterNode := EliminateHole(Queue[I], AOuterNode);
  finally
    FIndexActive := False;
  end;

  Result := FilterPoints(AOuterNode, AOuterNode);
end;

function TEarCutContext.ZOrder(AX, AY, AMinX, AMinY,
  AInvSize: Double): UInt32;
var
  X, Y: UInt32;
  IX, IY: Int64;
begin
  IX := Trunc((AX - AMinX) * AInvSize);
  IY := Trunc((AY - AMinY) * AInvSize);
  X := UInt32(IX and Int64($FFFFFFFF));
  Y := UInt32(IY and Int64($FFFFFFFF));

  X := (X or (X shl 8)) and UInt32($00FF00FF);
  X := (X or (X shl 4)) and UInt32($0F0F0F0F);
  X := (X or (X shl 2)) and UInt32($33333333);
  X := (X or (X shl 1)) and UInt32($55555555);

  Y := (Y or (Y shl 8)) and UInt32($00FF00FF);
  Y := (Y or (Y shl 4)) and UInt32($0F0F0F0F);
  Y := (Y or (Y shl 2)) and UInt32($33333333);
  Y := (Y or (Y shl 1)) and UInt32($55555555);

  Result := X or (Y shl 1);
end;

procedure TEarCutContext.IndexCurve(AStart: Integer;
  AMinX, AMinY, AInvSize: Double);
var
  P, N, I, Node, PrevNode: Integer;
begin
  if Length(FSortArr) < FNodeCount then
    SetLength(FSortArr, FNodeCount);

  P := AStart;
  N := 0;
  repeat
    FNodes[P].Z := ZOrder(FNodes[P].X, FNodes[P].Y,
      AMinX, AMinY, AInvSize);
    FSortArr[N] := P;
    Inc(N);
    P := FNodes[P].Next;
  until P = AStart;

  SortNodes(N);

  PrevNode := NilNode;
  for I := 0 to N - 1 do
  begin
    Node := FSortArr[I];
    FNodes[Node].PrevZ := PrevNode;
    if PrevNode <> NilNode then
      FNodes[PrevNode].NextZ := Node;
    PrevNode := Node;
  end;
  FNodes[PrevNode].NextZ := NilNode;
end;

procedure TEarCutContext.RadixPass(AN, AShift: Integer;
  ASrcInSort: Boolean);
var
  I, B, Pos, Sum, C: Integer;
  Z: UInt32;
begin
  for I := 0 to 255 do
    FCounts[I] := 0;

  if ASrcInSort then
  begin
    for I := 0 to AN - 1 do
    begin
      B := Integer((FZArr[I] shr AShift) and UInt32($FF));
      Inc(FCounts[B]);
    end;
  end
  else
  begin
    for I := 0 to AN - 1 do
    begin
      B := Integer((FZBuf[I] shr AShift) and UInt32($FF));
      Inc(FCounts[B]);
    end;
  end;

  Sum := 0;
  for I := 0 to 255 do
  begin
    C := FCounts[I];
    FCounts[I] := Sum;
    Inc(Sum, C);
  end;

  if ASrcInSort then
  begin
    for I := 0 to AN - 1 do
    begin
      Z := FZArr[I];
      B := Integer((Z shr AShift) and UInt32($FF));
      Pos := FCounts[B];
      Inc(FCounts[B]);
      FSortBuf[Pos] := FSortArr[I];
      FZBuf[Pos] := Z;
    end;
  end
  else
  begin
    for I := 0 to AN - 1 do
    begin
      Z := FZBuf[I];
      B := Integer((Z shr AShift) and UInt32($FF));
      Pos := FCounts[B];
      Inc(FCounts[B]);
      FSortArr[Pos] := FSortBuf[I];
      FZArr[Pos] := Z;
    end;
  end;
end;

procedure TEarCutContext.SortNodes(AN: Integer);
var
  I, J, Node: Integer;
  Z: UInt32;
begin
  if AN <= 32 then
  begin
    for I := 1 to AN - 1 do
    begin
      Node := FSortArr[I];
      Z := FNodes[Node].Z;
      J := I - 1;
      while (J >= 0) and (FNodes[FSortArr[J]].Z > Z) do
      begin
        FSortArr[J + 1] := FSortArr[J];
        Dec(J);
      end;
      FSortArr[J + 1] := Node;
    end;
    Exit;
  end;

  if Length(FSortBuf) < AN then
    SetLength(FSortBuf, AN);
  if Length(FZArr) < AN then
  begin
    SetLength(FZArr, AN);
    SetLength(FZBuf, AN);
  end;

  for I := 0 to AN - 1 do
    FZArr[I] := FNodes[FSortArr[I]].Z;

  RadixPass(AN, 0, True);
  RadixPass(AN, 8, False);
  RadixPass(AN, 16, True);
  RadixPass(AN, 24, False);
end;

function TEarCutContext.Execute(const AData: array of Double;
  const AHoleIndices: array of Integer; ADim: Integer): TEarCutIntArray;
var
  HasHoles: Boolean;
  OuterLen, OuterNode, I: Integer;
  MinX, MinY, MaxX, MaxY, InvSize, X, Y, Size: Double;
begin
  HasHoles := Length(AHoleIndices) > 0;
  if HasHoles then
    OuterLen := AHoleIndices[0] * ADim
  else
    OuterLen := Length(AData);
  if OuterLen > Length(AData) then
    OuterLen := Length(AData);

  FRingsArea := 0;
  FEarsArea := 0;

  OuterNode := LinkedList(AData, 0, OuterLen, ADim, True);
  if (OuterNode = NilNode) or
     (FNodes[OuterNode].Next = FNodes[OuterNode].Prev) then
  begin
    EarCutRingsArea := FRingsArea;
    EarCutEarsArea := FEarsArea;
    Result := nil;
    Exit;
  end;

  MinX := 0;
  MinY := 0;
  InvSize := 0;

  if HasHoles then
    OuterNode := EliminateHoles(AData, AHoleIndices, OuterNode, ADim);

  if Length(AData) > 80 * ADim then
  begin
    MinX := AData[0];
    MinY := AData[1];
    MaxX := MinX;
    MaxY := MinY;

    I := ADim;
    while I < OuterLen do
    begin
      X := AData[I];
      Y := AData[I + 1];
      if X < MinX then MinX := X;
      if Y < MinY then MinY := Y;
      if X > MaxX then MaxX := X;
      if Y > MaxY then MaxY := Y;
      Inc(I, ADim);
    end;

    Size := Max(MaxX - MinX, MaxY - MinY);
    if Size <> 0 then
      InvSize := 32767 / Size
    else
      InvSize := 0;
  end;

  EarcutLinked(OuterNode, MinX, MinY, InvSize);
  while FSplitTop > 0 do
  begin
    Dec(FSplitTop);
    EarcutLinked(FSplitStack[FSplitTop], MinX, MinY, InvSize);
  end;

  SetLength(FTriangles, FTriangleCount);
  Result := FTriangles;
  EarCutRingsArea := FRingsArea;
  EarCutEarsArea := FEarsArea;
end;

function EarCut(const AData: array of Double;
  const AHoleIndices: array of Integer;
  ADim: Integer = 2): TEarCutIntArray;
var
  Context: TEarCutContext;
begin
  if ADim < 2 then
    ADim := 2;
  Context := TEarCutContext.Create;
  try
    Result := Context.Execute(AData, AHoleIndices, ADim);
  finally
    Context.Free;
  end;
end;

function EarCutDeviation(const AData: array of Double;
  const AHoleIndices: array of Integer; ADim: Integer;
  const ATriangles: array of Integer): Double;
var
  HasHoles: Boolean;
  OuterLen, I, StartPos, EndPos, IA, IB, IC: Integer;
  PolygonArea, TrianglesArea, MaxVal, V: Double;
begin
  HasHoles := Length(AHoleIndices) > 0;
  if HasHoles then
    OuterLen := AHoleIndices[0] * ADim
  else
    OuterLen := Length(AData);

  PolygonArea := Abs(EarCutSignedArea(AData, 0, OuterLen, ADim));
  if HasHoles then
  begin
    for I := 0 to High(AHoleIndices) do
    begin
      StartPos := AHoleIndices[I] * ADim;
      if I < High(AHoleIndices) then
        EndPos := AHoleIndices[I + 1] * ADim
      else
        EndPos := Length(AData);
      PolygonArea := PolygonArea -
        Abs(EarCutSignedArea(AData, StartPos, EndPos, ADim));
    end;
  end;

  TrianglesArea := 0;
  I := 0;
  while I + 2 < Length(ATriangles) do
  begin
    IA := ATriangles[I] * ADim;
    IB := ATriangles[I + 1] * ADim;
    IC := ATriangles[I + 2] * ADim;
    TrianglesArea := TrianglesArea + Abs(
      (AData[IA] - AData[IC]) * (AData[IB + 1] - AData[IA + 1]) -
      (AData[IA] - AData[IB]) * (AData[IC + 1] - AData[IA + 1]));
    Inc(I, 3);
  end;

  if TrianglesArea = 0 then
  begin
    MaxVal := 0;
    I := 0;
    while I + 1 < Length(AData) do
    begin
      V := Max(Abs(AData[I]), Abs(AData[I + 1]));
      if V > MaxVal then
        MaxVal := V;
      Inc(I, ADim);
    end;
    if Abs(PolygonArea) <= Length(AData) * MaxVal * MaxVal * Eps then
      Result := 0
    else
      Result := 1;
    Exit;
  end;

  if PolygonArea = 0 then
    Result := Infinity
  else
    Result := Abs((TrianglesArea - PolygonArea) / PolygonArea);
end;

function EarCutLastDeviation: Double;
begin
  if EarCutEarsArea = EarCutRingsArea then
    Result := 0
  else if EarCutRingsArea = 0 then
    Result := Infinity
  else
    Result := Abs((EarCutEarsArea - EarCutRingsArea) / EarCutRingsArea);
end;

end.
