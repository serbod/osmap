(*
  OsMap single-pass profiler.

  Measures one pass: LOAD PBF -> BUILD SCENE -> RENDER READY SCENE -> TOTAL.
*)
unit OsMapProfile;

{$ifdef FPC}
{$mode objfpc}{$H+}
{$endif}

interface

uses
  Classes, SysUtils, Math
  {$ifdef MSWINDOWS}, Windows, jwapsapi{$endif}
  ;

type
  TProfStage = (psNone, psLoadPbf, psBuildScene, psRenderReady, psTotal);

  TProfNodeId = (
    pnNone,
    // LOAD PBF stage
    pnImport, pnReadParseBlocks, pnNextBlock, pnParsePrimitiveBlock,
    pnProcessPrimitiveBlock, pnProcessNodes, pnProcessWays, pnProcessRelations,
    pnEmitPendingRelations, pnEmitPendingRelationsStitch, pnEmitPendingWays,
    pnDone, pnSortAreas, pnSortAreasRings,
    // BUILD SCENE stage
    pnWorkerActive, pnWorkerInitLevel, pnWorkerScan,
    pnWorkerProcessArea, pnWorkerProcessWay, pnWorkerProcessNode,
    pnWorkerPrepareArea, pnWorkerPrepareWay, pnWorkerPrepareNode,
    pnPrepareAreaObject, pnPrepareWayObject, pnPrepareNodeObject,
    pnPrepareArea, pnCalculatePaths, pnPrepareNode,
    pnDrawWay, pnDrawPath, pnDrawArea, pnDrawAreaInit, pnDrawAreaItem,
    pnDrawAreaTessellate, pnDrawAreaLayer, pnDrawSymbol,
    pnWorkerDeliver,
    pnProcessResults, pnCommitObject, pnRemoveCommitted, pnSceneRemoveObject,
    pnRunLabelPass, pnApplyObjectLabels, pnLayoutLists, pnDrawLabelLists,
    pnDrawLabel, pnDrawGlyphs,
    // RENDER READY SCENE stage
    pnRendererRender, pnRenderPolygon, pnRenderLine, pnRenderSymbol,
    pnRenderText, pnRenderGlyph, pnFlush, pnGetTexture, pnSwapBuffers
  );

  TProfObjKind = (
    okMapArea, okMapWay, okMapNode, okPreparedObject,
    okScenePolygonItem, okSceneLineItem, okSceneSymbolItem,
    okSceneTextItem, okSceneGlyphItem, okSceneTextTexture
  );

  TProfGeomKind = (
    gkLoadAreaRings, gkLoadAreaPoints, gkLoadWayPoints,
    gkPolyOuterRings, gkPolyHoleRings, gkPolyOuterPoints,
    gkPolyHolePoints, gkPolyTriangles, gkLinePoints,
    gkSymbolShapes, gkSymbolOutlinePoints, gkSymbolTriangles
  );

  TProfArrayTag = (
    atNone,
    // LOAD PBF stage
    atLoadFNodesUsed, atLoadFNodesCap, atLoadNodeIndexCount, atLoadNodeIndexCap,
    atLoadFWaysUsed, atLoadFWaysCap, atLoadWayIndexCount, atLoadWayIndexCap,
    atLoadFRelationsUsed, atLoadFRelationsCap,
    atLoadFTagPoolUsed, atLoadFTagPoolCap,
    atLoadWayRefPoolUsed, atLoadWayRefPoolCap,
    atLoadStringCount, atLoadStringCap,
    atLoadAreaList, atLoadWayList, atLoadNodeList,
    atLoadSegRefCap, atLoadRingCoordsCap,
    // BUILD SCENE stage
    atBuildSceneBackground, atBuildSceneAreas, atBuildSceneWays,
    atBuildSceneDecorations, atBuildSceneSymbols, atBuildSceneLabels,
    atBuildSceneOverlays, atBuildSceneTotal,
    atBuildBuilderCommitted, atBuildBuilderCommandsUsed,
    atBuildBuilderCommandsCap, atBuildWorkerPreparedKeys,
    atBuildWorkerSkippedKeys, atBuildPassTextLabels, atBuildPassContourLabels,
    // RENDER READY SCENE stage
    atRenderVertsCap, atRenderScreenPtsCap, atRenderTextureEntries
  );

procedure ProfStart;
procedure ProfCancel;
function ProfGetStage: TProfStage;

procedure ProfBeginLoadPbf;
procedure ProfEndLoadPbf;
procedure ProfBeginBuild;
procedure ProfBeginRenderIfReady(AReady: Boolean; out AStarted: Boolean);
procedure ProfEndRender;

procedure ProfEnter(ANode: TProfNodeId);
procedure ProfLeave(ANode: TProfNodeId);
procedure ProfIter(ANode: TProfNodeId; ACount: Int64 = 1);

procedure ProfObjCreated(AKind: TProfObjKind);
procedure ProfObjDestroyed(AKind: TProfObjKind);
procedure ProfGeomAdd(AKind: TProfGeomKind; ACount: Int64 = 1);
procedure ProfSample(ATag: TProfArrayTag; AValue: Int64);

implementation

type
  TProfNodeInfo = record
    Parent: TProfNodeId;
    Name: string;
    Stage: TProfStage;
  end;

  TProfNodeStat = record
    Calls: Int64;
    Iterations: Int64;
    TimeNs: Int64;
    CpuNs: Int64;
  end;

  TProfObjStat = record
    Created: Int64;
    Destroyed: Int64;
  end;

  TProfGeomStat = record
    Added: Int64;
  end;

  TProfArrayStat = record
    Before: Int64;
    Peak: Int64;
    After: Int64;
    Samples: Integer;
  end;

  TProfMemSample = record
    HeapUsed: Int64;
    HeapMaxUsed: Int64;
    WorkingSet: Int64;
    PeakWorkingSet: Int64;
    PagefileUsage: Int64;
    PeakPagefileUsage: Int64;
  end;

  TProfStageStat = record
    WallNs: Int64;
    CpuMainNs: Int64;
    CpuWorkerNs: Int64;
    StartWall: Double;
    StartCpu: QWord;
    MemStart: TProfMemSample;
    HeapStart: Int64;
    HeapEnd: Int64;
    HeapMaxAtEnd: Int64;
    WorkingStart: Int64;
    WorkingEnd: Int64;
    PageStart: Int64;
    PageEnd: Int64;
    PeakWorking: Int64;
    Completed: Boolean;
  end;

  TProfStackEntry = record
    Node: TProfNodeId;
    StartWall: Double;
    StartCpu: QWord;
  end;

  TProfArrayInfo = record
    Name: string;
    Stage: TProfStage;
  end;

const
  PROF_STACK_SIZE = 64;
  PROC_NAME_WIDTH = 56;

var
  ProfStage: TProfStage = psNone;
  NodeInfo: array[TProfNodeId] of TProfNodeInfo;
  NodeStat: array[TProfNodeId] of TProfNodeStat;
  ObjStat: array[TProfStage, TProfObjKind] of TProfObjStat;
  GeomStat: array[TProfStage, TProfGeomKind] of TProfGeomStat;
  ArrayInfo: array[TProfArrayTag] of TProfArrayInfo;
  ArrayStat: array[TProfArrayTag] of TProfArrayStat;
  StageStat: array[TProfStage] of TProfStageStat;
  ObjNames: array[TProfObjKind] of string;
  GeomNames: array[TProfGeomKind] of string;

  FLogFileName: string;
  FStartTimeText: string;
  FPassArmed: Boolean = False;
  FPassFinished: Boolean = False;
  FTotalStarted: Boolean = False;
  FQPFreq: Int64 = 1;
  FQPFreqD: Double = 1.0;

threadvar
  ProfStack: array[0..PROF_STACK_SIZE - 1] of TProfStackEntry;
  ProfStackTop: Integer;

procedure WriteReport; forward;

procedure DefNode(ANode: TProfNodeId; AParent: TProfNodeId;
  const AName: string; AStage: TProfStage);
begin
  NodeInfo[ANode].Parent := AParent;
  NodeInfo[ANode].Name := AName;
  NodeInfo[ANode].Stage := AStage;
end;

procedure DefArray(ATag: TProfArrayTag; AStage: TProfStage; const AName: string);
begin
  ArrayInfo[ATag].Stage := AStage;
  ArrayInfo[ATag].Name := AName;
end;

procedure InitTables;
begin
  DefNode(pnNone, pnNone, '', psNone);

  DefNode(pnImport, pnNone, 'Import (ImportFromPbfFile)', psLoadPbf);
  DefNode(pnReadParseBlocks, pnImport, 'read/parse blocks', psLoadPbf);
  DefNode(pnNextBlock, pnReadParseBlocks, 'NextBlock (read + decompress)', psLoadPbf);
  DefNode(pnParsePrimitiveBlock, pnReadParseBlocks, 'ParsePrimitiveBlock', psLoadPbf);
  DefNode(pnProcessPrimitiveBlock, pnReadParseBlocks, 'ProcessPrimitiveBlock', psLoadPbf);
  DefNode(pnProcessNodes, pnProcessPrimitiveBlock, 'ProcessNodes', psLoadPbf);
  DefNode(pnProcessWays, pnProcessPrimitiveBlock, 'ProcessWays', psLoadPbf);
  DefNode(pnProcessRelations, pnProcessPrimitiveBlock, 'ProcessRelations', psLoadPbf);
  DefNode(pnEmitPendingRelations, pnImport, 'EmitPendingRelations', psLoadPbf);
  DefNode(pnEmitPendingRelationsStitch, pnEmitPendingRelations,
    'ring stitching loop', psLoadPbf);
  DefNode(pnEmitPendingWays, pnImport, 'EmitPendingWays', psLoadPbf);
  DefNode(pnDone, pnImport, 'Done (release importer arrays)', psLoadPbf);
  DefNode(pnSortAreas, pnNone, 'SortAreas', psLoadPbf);
  DefNode(pnSortAreasRings, pnSortAreas, 'sort rings (bubble)', psLoadPbf);

  DefNode(pnWorkerActive, pnNone, 'worker_scan_and_prepare', psBuildScene);
  DefNode(pnWorkerInitLevel, pnWorkerActive, 'WorkerInitLevel', psBuildScene);
  DefNode(pnWorkerScan, pnWorkerActive, 'WorkerScan', psBuildScene);
  DefNode(pnWorkerProcessArea, pnWorkerScan, 'WorkerProcessArea', psBuildScene);
  DefNode(pnWorkerProcessWay, pnWorkerScan, 'WorkerProcessWay', psBuildScene);
  DefNode(pnWorkerProcessNode, pnWorkerScan, 'WorkerProcessNode', psBuildScene);
  DefNode(pnWorkerPrepareArea, pnWorkerProcessArea, 'WorkerPrepareArea', psBuildScene);
  DefNode(pnWorkerPrepareWay, pnWorkerProcessWay, 'WorkerPrepareWay', psBuildScene);
  DefNode(pnWorkerPrepareNode, pnWorkerProcessNode, 'WorkerPrepareNode', psBuildScene);
  DefNode(pnPrepareAreaObject, pnWorkerPrepareArea, 'PrepareAreaObject', psBuildScene);
  DefNode(pnPrepareWayObject, pnWorkerPrepareWay, 'PrepareWayObject', psBuildScene);
  DefNode(pnPrepareNodeObject, pnWorkerPrepareNode, 'PrepareNodeObject', psBuildScene);
  DefNode(pnPrepareArea, pnPrepareAreaObject, 'PrepareArea', psBuildScene);
  DefNode(pnDrawArea, pnPrepareAreaObject, 'DrawArea', psBuildScene);
  DefNode(pnDrawAreaInit, pnDrawArea, 'DrawArea.Init', psBuildScene);
  DefNode(pnDrawAreaItem, pnDrawArea, 'DrawArea.Item', psBuildScene);
  DefNode(pnDrawAreaTessellate, pnDrawArea, 'DrawArea.Tessellate', psBuildScene);
  DefNode(pnDrawAreaLayer, pnDrawArea, 'DrawArea.Layer', psBuildScene);
  DefNode(pnCalculatePaths, pnPrepareWayObject, 'CalculatePaths', psBuildScene);
  DefNode(pnDrawWay, pnPrepareWayObject, 'DrawWay', psBuildScene);
  DefNode(pnDrawPath, pnDrawWay, 'DrawPath', psBuildScene);
  DefNode(pnPrepareNode, pnPrepareNodeObject, 'PrepareNode', psBuildScene);
  DefNode(pnDrawSymbol, pnDrawLabelLists, 'DrawSymbol', psBuildScene);
  DefNode(pnWorkerDeliver, pnWorkerScan, 'WorkerDeliver', psBuildScene);
  DefNode(pnProcessResults, pnNone, 'ProcessResults', psBuildScene);
  DefNode(pnCommitObject, pnProcessResults, 'CommitObject', psBuildScene);
  DefNode(pnRemoveCommitted, pnProcessResults, 'RemoveCommitted', psBuildScene);
  DefNode(pnSceneRemoveObject, pnProcessResults, 'SweepScene', psBuildScene);
  DefNode(pnRunLabelPass, pnNone, 'RunLabelPass', psBuildScene);
  DefNode(pnApplyObjectLabels, pnRunLabelPass, 'ApplyObjectLabels', psBuildScene);
  DefNode(pnLayoutLists, pnApplyObjectLabels, 'LabelLayouter.LayoutLists', psBuildScene);
  DefNode(pnDrawLabelLists, pnApplyObjectLabels, 'DrawLabelLists', psBuildScene);
  DefNode(pnDrawLabel, pnDrawLabelLists, 'DrawLabel', psBuildScene);
  DefNode(pnDrawGlyphs, pnDrawLabelLists, 'DrawGlyphs', psBuildScene);

  DefNode(pnRendererRender, pnNone, 'TSceneRenderer.Render', psRenderReady);
  DefNode(pnRenderPolygon, pnRendererRender, 'RenderPolygon', psRenderReady);
  DefNode(pnRenderLine, pnRendererRender, 'RenderLine', psRenderReady);
  DefNode(pnRenderSymbol, pnRendererRender, 'RenderSymbol', psRenderReady);
  DefNode(pnRenderText, pnRendererRender, 'RenderText', psRenderReady);
  DefNode(pnRenderGlyph, pnRendererRender, 'RenderGlyph', psRenderReady);
  DefNode(pnFlush, pnRendererRender, 'Flush', psRenderReady);
  DefNode(pnGetTexture, pnRendererRender, 'TSceneTextureCache.GetTexture', psRenderReady);
  DefNode(pnSwapBuffers, pnNone, 'SwapBuffers', psRenderReady);

  ObjNames[okMapArea] := 'TMapArea';
  ObjNames[okMapWay] := 'TMapWay';
  ObjNames[okMapNode] := 'TMapNode';
  ObjNames[okPreparedObject] := 'TPreparedObject';
  ObjNames[okScenePolygonItem] := 'TScenePolygonItem';
  ObjNames[okSceneLineItem] := 'TSceneLineItem';
  ObjNames[okSceneSymbolItem] := 'TSceneSymbolItem';
  ObjNames[okSceneTextItem] := 'TSceneTextItem';
  ObjNames[okSceneGlyphItem] := 'TSceneGlyphItem';
  ObjNames[okSceneTextTexture] := 'TSceneTextTexture';

  GeomNames[gkLoadAreaRings] := 'Area rings (emitted)';
  GeomNames[gkLoadAreaPoints] := 'Area points (emitted)';
  GeomNames[gkLoadWayPoints] := 'Way points (emitted)';
  GeomNames[gkPolyOuterRings] := 'Polygon outer rings';
  GeomNames[gkPolyHoleRings] := 'Polygon holes';
  GeomNames[gkPolyOuterPoints] := 'Polygon outer points';
  GeomNames[gkPolyHolePoints] := 'Polygon hole points';
  GeomNames[gkPolyTriangles] := 'Polygon triangles';
  GeomNames[gkLinePoints] := 'Line points';
  GeomNames[gkSymbolShapes] := 'Symbol shapes';
  GeomNames[gkSymbolOutlinePoints] := 'Symbol outline points';
  GeomNames[gkSymbolTriangles] := 'Symbol triangles';

  DefArray(atLoadFNodesUsed, psLoadPbf, 'PBF FNodes (used items)');
  DefArray(atLoadFNodesCap, psLoadPbf, 'PBF FNodes (capacity)');
  DefArray(atLoadNodeIndexCount, psLoadPbf, 'PBF FNodeIndex (entries)');
  DefArray(atLoadNodeIndexCap, psLoadPbf, 'PBF FNodeIndex (capacity)');
  DefArray(atLoadFWaysUsed, psLoadPbf, 'PBF FWays (used items)');
  DefArray(atLoadFWaysCap, psLoadPbf, 'PBF FWays (capacity)');
  DefArray(atLoadWayIndexCount, psLoadPbf, 'PBF FWayIndex (entries)');
  DefArray(atLoadWayIndexCap, psLoadPbf, 'PBF FWayIndex (capacity)');
  DefArray(atLoadFRelationsUsed, psLoadPbf, 'PBF FRelations (used items)');
  DefArray(atLoadFRelationsCap, psLoadPbf, 'PBF FRelations (capacity)');
  DefArray(atLoadFTagPoolUsed, psLoadPbf, 'PBF FTagPool (used items)');
  DefArray(atLoadFTagPoolCap, psLoadPbf, 'PBF FTagPool (capacity)');
  DefArray(atLoadWayRefPoolUsed, psLoadPbf, 'PBF FWayRefNodeIdxPool (used items)');
  DefArray(atLoadWayRefPoolCap, psLoadPbf, 'PBF FWayRefNodeIdxPool (capacity)');
  DefArray(atLoadStringCount, psLoadPbf, 'PBF string interner (strings)');
  DefArray(atLoadStringCap, psLoadPbf, 'PBF string interner (hash slots)');
  DefArray(atLoadAreaList, psLoadPbf, 'MapData.AreaList (count)');
  DefArray(atLoadWayList, psLoadPbf, 'MapData.WayList (count)');
  DefArray(atLoadNodeList, psLoadPbf, 'MapData.NodeList (count)');
  DefArray(atLoadSegRefCap, psLoadPbf, 'EmitPendingRelations Seg* (capacity)');
  DefArray(atLoadRingCoordsCap, psLoadPbf, 'EmitPendingRelations RingCoords (max length)');

  DefArray(atBuildSceneBackground, psBuildScene, 'Scene layer background (items)');
  DefArray(atBuildSceneAreas, psBuildScene, 'Scene layer areas (items)');
  DefArray(atBuildSceneWays, psBuildScene, 'Scene layer ways (items)');
  DefArray(atBuildSceneDecorations, psBuildScene, 'Scene layer decorations (items)');
  DefArray(atBuildSceneSymbols, psBuildScene, 'Scene layer symbols (items)');
  DefArray(atBuildSceneLabels, psBuildScene, 'Scene layer labels (items)');
  DefArray(atBuildSceneOverlays, psBuildScene, 'Scene layer overlays (items)');
  DefArray(atBuildSceneTotal, psBuildScene, 'Scene total items');
  DefArray(atBuildBuilderCommitted, psBuildScene, 'Builder committed objects');
  DefArray(atBuildBuilderCommandsUsed, psBuildScene, 'Builder FCommands (used items)');
  DefArray(atBuildBuilderCommandsCap, psBuildScene, 'Builder FCommands (capacity)');
  DefArray(atBuildWorkerPreparedKeys, psBuildScene, 'Worker prepared objects');
  DefArray(atBuildWorkerSkippedKeys, psBuildScene, 'Worker skipped objects');
  DefArray(atBuildPassTextLabels, psBuildScene, 'Label pass text labels (scratch)');
  DefArray(atBuildPassContourLabels, psBuildScene, 'Label pass contour labels (scratch)');

  DefArray(atRenderVertsCap, psRenderReady, 'Renderer FVerts (capacity)');
  DefArray(atRenderScreenPtsCap, psRenderReady, 'Renderer FScreenPts (capacity)');
  DefArray(atRenderTextureEntries, psRenderReady, 'Texture cache entries');
end;

function ProfNowSec: Double;
var
  Counter: Int64;
begin
  if QueryPerformanceCounter(Counter) then
    Result := Double(Counter) / FQPFreqD
  else
    Result := GetTickCount64 / 1000.0;
end;

function GetThreadCpu100ns: QWord;
{$ifdef MSWINDOWS}
var
  C, E, K, U: TFileTime;
  function FTToQWord(const AFT: TFileTime): QWord; inline;
  begin
    Result := (QWord(AFT.dwHighDateTime) shl 32) or QWord(AFT.dwLowDateTime);
  end;
begin
  if GetThreadTimes(GetCurrentThread(), @C, @E, @K, @U) then
    Result := FTToQWord(K) + FTToQWord(U)
  else
    Result := 0;
end;
{$else}
begin
  Result := 0;
end;
{$endif}

function TakeMemSample: TProfMemSample;
var
  HS: TFPCHeapStatus;
  {$ifdef MSWINDOWS}
  PMC: PROCESS_MEMORY_COUNTERS;
  {$endif}
begin
  FillChar(Result, SizeOf(Result), 0);
  HS := GetFPCHeapStatus;
  Result.HeapUsed := HS.CurrHeapUsed;
  Result.HeapMaxUsed := HS.MaxHeapUsed;
  {$ifdef MSWINDOWS}
  FillChar(PMC, SizeOf(PMC), 0);
  PMC.cb := SizeOf(PMC);
  if GetProcessMemoryInfo(GetCurrentProcess(), PMC, SizeOf(PMC)) then
  begin
    Result.WorkingSet := PMC.WorkingSetSize;
    Result.PeakWorkingSet := PMC.PeakWorkingSetSize;
    Result.PagefileUsage := PMC.PagefileUsage;
    Result.PeakPagefileUsage := PMC.PeakPagefileUsage;
  end;
  {$endif}
end;

procedure BeginStageMetrics(AStage: TProfStage);
var
  M: TProfMemSample;
begin
  FillChar(StageStat[AStage], SizeOf(StageStat[AStage]), 0);
  M := TakeMemSample;
  StageStat[AStage].MemStart := M;
  StageStat[AStage].StartWall := ProfNowSec;
  StageStat[AStage].StartCpu := GetThreadCpu100ns;
  StageStat[AStage].HeapStart := M.HeapUsed;
  StageStat[AStage].WorkingStart := M.WorkingSet;
  StageStat[AStage].PageStart := M.PagefileUsage;
end;

procedure EndStageMetrics(AStage: TProfStage);
var
  M: TProfMemSample;
  NowWall: Double;
  NowCpu: QWord;
  WallNs, CpuNs: Int64;
begin
  NowWall := ProfNowSec;
  NowCpu := GetThreadCpu100ns;
  M := TakeMemSample;
  WallNs := Round((NowWall - StageStat[AStage].StartWall) * 1e9);
  if WallNs < 0 then WallNs := 0;
  if NowCpu >= StageStat[AStage].StartCpu then
    CpuNs := Int64(NowCpu - StageStat[AStage].StartCpu) * 100
  else
    CpuNs := 0;
  StageStat[AStage].WallNs := WallNs;
  StageStat[AStage].CpuMainNs := CpuNs;
  StageStat[AStage].HeapEnd := M.HeapUsed;
  StageStat[AStage].HeapMaxAtEnd := M.HeapMaxUsed;
  StageStat[AStage].WorkingEnd := M.WorkingSet;
  StageStat[AStage].PageEnd := M.PagefileUsage;
  StageStat[AStage].PeakWorking := M.PeakWorkingSet;
  StageStat[AStage].Completed := True;
end;

procedure StartTotalMetrics;
begin
  if FTotalStarted then
    Exit;
  FTotalStarted := True;
  FStartTimeText := FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now);
  BeginStageMetrics(psTotal);
end;

procedure FinishPass;
begin
  if FPassFinished or (not FPassArmed) then
    Exit;
  if not FTotalStarted then
    StartTotalMetrics;
  {$ifdef PROFILE_BUILD_SCENE}
  StageStat[psTotal].CpuWorkerNs := StageStat[psBuildScene].CpuWorkerNs;
  {$endif}
  EndStageMetrics(psTotal);
  ProfStage := psNone;
  FPassArmed := False;
  FPassFinished := True;
  WriteReport;
end;

procedure ProfStart;
var
  QFreq: Int64;
begin
  FillChar(NodeStat, SizeOf(NodeStat), 0);
  FillChar(ObjStat, SizeOf(ObjStat), 0);
  FillChar(GeomStat, SizeOf(GeomStat), 0);
  FillChar(ArrayStat, SizeOf(ArrayStat), 0);
  FillChar(StageStat, SizeOf(StageStat), 0);

  FLogFileName := 'profile.log';
  FQPFreq := 1;
  QFreq := 1;
  if QueryPerformanceFrequency(QFreq) and (QFreq > 0) then
    FQPFreq := QFreq;
  FQPFreqD := FQPFreq;
  FStartTimeText := '';
  ProfStackTop := 0;
  ProfStage := psNone;
  FPassArmed := True;
  FPassFinished := False;
  FTotalStarted := False;
end;

procedure ProfCancel;
begin
  ProfStage := psNone;
  FPassArmed := False;
  FPassFinished := True;
end;

function ProfGetStage: TProfStage;
begin
  Result := ProfStage;
end;

procedure ProfBeginLoadPbf;
begin
  if FPassFinished or (not FPassArmed) then
    Exit;
  if ProfStage <> psNone then
    Exit;
  StartTotalMetrics;
  BeginStageMetrics(psLoadPbf);
  ProfStage := psLoadPbf;
end;

procedure ProfEndLoadPbf;
begin
  if FPassFinished or (not FPassArmed) then
    Exit;
  if ProfStage <> psLoadPbf then
    Exit;
  EndStageMetrics(psLoadPbf);
  {$if defined(PROFILE_BUILD_SCENE) or defined(PROFILE_RENDER_SCENE)}
  ProfStage := psNone;
  {$else}
  FinishPass;
  {$endif}
end;

procedure ProfBeginBuild;
begin
  if FPassFinished or (not FPassArmed) then
    Exit;
  if ProfStage <> psNone then
    Exit;
  StartTotalMetrics;
  BeginStageMetrics(psBuildScene);
  ProfStage := psBuildScene;
end;

procedure ProfBeginRenderIfReady(AReady: Boolean; out AStarted: Boolean);
begin
  AStarted := False;
  if FPassFinished or (not FPassArmed) then
    Exit;
  {$ifdef PROFILE_BUILD_SCENE}
  if ProfStage <> psBuildScene then
    Exit;
  if not AReady then
    Exit;
  EndStageMetrics(psBuildScene);
  {$else}
  if ProfStage <> psNone then
    Exit;
  if not AReady then
    Exit;
  {$endif}
  {$ifdef PROFILE_RENDER_SCENE}
  StartTotalMetrics;
  BeginStageMetrics(psRenderReady);
  ProfStage := psRenderReady;
  AStarted := True;
  {$else}
  FinishPass;
  {$endif}
end;

procedure ProfEndRender;
begin
  if FPassFinished or (not FPassArmed) then
    Exit;
  if ProfStage <> psRenderReady then
    Exit;
  EndStageMetrics(psRenderReady);
  FinishPass;
end;

procedure ProfEnter(ANode: TProfNodeId);
var
  Idx: Integer;
begin
  Idx := ProfStackTop;
  if Idx >= PROF_STACK_SIZE then
    Exit;
  if (ANode = pnNone) or (NodeInfo[ANode].Stage <> ProfStage) then
  begin
    ProfStack[Idx].Node := pnNone;
    ProfStack[Idx].StartWall := 0;
    ProfStack[Idx].StartCpu := 0;
    ProfStackTop := Idx + 1;
    Exit;
  end;
  ProfStack[Idx].Node := ANode;
  ProfStack[Idx].StartWall := ProfNowSec;
  ProfStack[Idx].StartCpu := GetThreadCpu100ns;
  ProfStackTop := Idx + 1;
  InterlockedIncrement64(NodeStat[ANode].Calls);
end;

procedure ProfLeave(ANode: TProfNodeId);
var
  Idx: Integer;
  Entry: TProfStackEntry;
  N: TProfNodeId;
  WallNs, CpuNs: Int64;
  NowWall: Double;
  NowCpu: QWord;
begin
  Idx := ProfStackTop - 1;
  if Idx < 0 then
    Exit;
  Entry := ProfStack[Idx];
  ProfStackTop := Idx;
  N := Entry.Node;
  if N = pnNone then
    Exit;
  NowWall := ProfNowSec;
  NowCpu := GetThreadCpu100ns;
  WallNs := Round((NowWall - Entry.StartWall) * 1e9);
  if WallNs < 0 then
    WallNs := 0;
  if NowCpu >= Entry.StartCpu then
    CpuNs := Int64(NowCpu - Entry.StartCpu) * 100
  else
    CpuNs := 0;
  InterlockedExchangeAdd64(NodeStat[N].TimeNs, WallNs);
  InterlockedExchangeAdd64(NodeStat[N].CpuNs, CpuNs);
  if (N = pnWorkerActive) and (ProfStage = psBuildScene) then
    InterlockedExchangeAdd64(StageStat[psBuildScene].CpuWorkerNs, CpuNs);
end;

procedure ProfIter(ANode: TProfNodeId; ACount: Int64);
begin
  if ACount = 0 then
    Exit;
  if (ANode = pnNone) or (NodeInfo[ANode].Stage <> ProfStage) then
    Exit;
  InterlockedExchangeAdd64(NodeStat[ANode].Iterations, ACount);
end;

procedure ProfObjCreated(AKind: TProfObjKind);
var
  S: TProfStage;
begin
  S := ProfStage;
  if S = psNone then
    Exit;
  InterlockedIncrement64(ObjStat[S, AKind].Created);
end;

procedure ProfObjDestroyed(AKind: TProfObjKind);
var
  S: TProfStage;
begin
  S := ProfStage;
  if S = psNone then
    Exit;
  InterlockedIncrement64(ObjStat[S, AKind].Destroyed);
end;

procedure ProfGeomAdd(AKind: TProfGeomKind; ACount: Int64);
var
  S: TProfStage;
begin
  if ACount = 0 then
    Exit;
  S := ProfStage;
  if S = psNone then
    Exit;
  InterlockedExchangeAdd64(GeomStat[S, AKind].Added, ACount);
end;

procedure ProfSample(ATag: TProfArrayTag; AValue: Int64);
var
  St: TProfArrayStat;
begin
  if ATag = atNone then
    Exit;
  St := ArrayStat[ATag];
  if St.Samples = 0 then
  begin
    St.Before := AValue;
    St.Peak := AValue;
  end
  else if AValue > St.Peak then
    St.Peak := AValue;
  St.After := AValue;
  Inc(St.Samples);
  ArrayStat[ATag] := St;
end;

function MsStr(const ANs: Int64): string;
begin
  Result := FormatFloat('0.000', ANs / 1000000.0);
end;

function MbStr(const ABytes: Int64): string;
begin
  Result := FormatFloat('0.00', ABytes / 1048576.0);
end;

function DeltaMbStr(const ANow, AStart: Int64): string;
begin
  Result := FormatFloat('+0.00;-0.00;0.00', (ANow - AStart) / 1048576.0);
end;

procedure EmitNode(ALines: TStringList; ANode: TProfNodeId; AStage: TProfStage;
  AIndent: Integer);
var
  i: TProfNodeId;
  NS: TProfNodeStat;
  NameCell: string;
begin
  NS := NodeStat[ANode];
  if (NS.Calls = 0) and (NS.Iterations = 0) then
    Exit;
  NameCell := StringOfChar(' ', AIndent * 2) + NodeInfo[ANode].Name;
  if Length(NameCell) > PROC_NAME_WIDTH then
    NameCell := Copy(NameCell, 1, PROC_NAME_WIDTH);
  ALines.Add(Format('%-56s %10s %14s %14s %12s',
    [NameCell, IntToStr(NS.Calls), MsStr(NS.TimeNs),
     MsStr(NS.CpuNs), IntToStr(NS.Iterations)]));
  for i := Low(TProfNodeId) to High(TProfNodeId) do
    if (i <> pnNone) and (i <> ANode) and
       (NodeInfo[i].Parent = ANode) and (NodeInfo[i].Stage = AStage) then
      EmitNode(ALines, i, AStage, AIndent + 1);
end;

procedure EmitStage(ALines: TStringList; AStage: TProfStage; const ATitle: string;
  AWithDetails: Boolean);
var
  ST: TProfStageStat;
  i: TProfNodeId;
  k: TProfObjKind;
  g: TProfGeomKind;
  t: TProfArrayTag;
  CpuTotalNs: Int64;
  HasRow: Boolean;
begin
  ST := StageStat[AStage];
  ALines.Add('');
  ALines.Add('STAGE: ' + ATitle);
  if not ST.Completed then
  begin
    ALines.Add('  Status                 : not completed');
    Exit;
  end;
  ALines.Add(Format('  Wall time              : %s ms', [MsStr(ST.WallNs)]));
  if (AStage = psBuildScene) or (AStage = psTotal) then
  begin
    ALines.Add(Format('  CPU time (main thread) : %s ms', [MsStr(ST.CpuMainNs)]));
    ALines.Add(Format('  CPU time (worker thread): %s ms', [MsStr(ST.CpuWorkerNs)]));
    CpuTotalNs := ST.CpuMainNs + ST.CpuWorkerNs;
    ALines.Add(Format('  CPU time (total)       : %s ms', [MsStr(CpuTotalNs)]));
  end
  else
    ALines.Add(Format('  CPU time (thread)      : %s ms', [MsStr(ST.CpuMainNs)]));

  ALines.Add(Format('  Heap used (FPC)        : %s -> %s MB (%s MB)',
    [MbStr(ST.HeapStart), MbStr(ST.HeapEnd), DeltaMbStr(ST.HeapEnd, ST.HeapStart)]));
  ALines.Add(Format('  Heap peak used (FPC, process lifetime): %s MB',
    [MbStr(ST.HeapMaxAtEnd)]));
  ALines.Add(Format('  Process working set    : %s -> %s MB (%s MB)',
    [MbStr(ST.WorkingStart), MbStr(ST.WorkingEnd),
     DeltaMbStr(ST.WorkingEnd, ST.WorkingStart)]));
  ALines.Add(Format('  Process commit         : %s -> %s MB (%s MB)',
    [MbStr(ST.PageStart), MbStr(ST.PageEnd),
     DeltaMbStr(ST.PageEnd, ST.PageStart)]));
  ALines.Add(Format('  Process peak working set: %s MB', [MbStr(ST.PeakWorking)]));
  if AStage = psBuildScene then
    ALines.Add('  Memory scope           : process-wide (background worker thread + main thread)')
  else if AStage = psTotal then
    ALines.Add('  Memory scope           : process-wide')
  else
    ALines.Add('  Memory scope           : process-wide (FPC heap and process counters)');

  if not AWithDetails then
    Exit;

  ALines.Add('  Procedures:');
  ALines.Add(Format('%-56s %10s %14s %14s %12s',
    ['    Procedure', 'Calls', 'Time ms', 'CPU ms', 'Iterations']));
  for i := Low(TProfNodeId) to High(TProfNodeId) do
    if (i <> pnNone) and (NodeInfo[i].Parent = pnNone) and
       (NodeInfo[i].Stage = AStage) then
      EmitNode(ALines, i, AStage, 2);

  ALines.Add('  Objects:');
  ALines.Add(Format('    %-28s %14s %14s %14s',
    ['Class', 'Created', 'Destroyed', 'Net']));
  for k := Low(TProfObjKind) to High(TProfObjKind) do
    ALines.Add(Format('    %-28s %14d %14d %14d',
      [ObjNames[k], ObjStat[AStage, k].Created, ObjStat[AStage, k].Destroyed,
       ObjStat[AStage, k].Created - ObjStat[AStage, k].Destroyed]));

  ALines.Add('  Geometry:');
  ALines.Add(Format('    %-34s %16s', ['Metric', 'Count']));
  for g := Low(TProfGeomKind) to High(TProfGeomKind) do
    ALines.Add(Format('    %-34s %16d', [GeomNames[g], GeomStat[AStage, g].Added]));

  HasRow := False;
  for t := Low(TProfArrayTag) to High(TProfArrayTag) do
    if (t <> atNone) and (ArrayInfo[t].Stage = AStage) and
       (ArrayStat[t].Samples > 0) then
      HasRow := True;
  ALines.Add('  Arrays:');
  if not HasRow then
    ALines.Add('    (none)')
  else
  begin
    ALines.Add(Format('    %-44s %14s %14s %14s',
      ['Array', 'Before', 'Peak', 'After']));
    for t := Low(TProfArrayTag) to High(TProfArrayTag) do
      if (t <> atNone) and (ArrayInfo[t].Stage = AStage) and
         (ArrayStat[t].Samples > 0) then
        ALines.Add(Format('    %-44s %14d %14d %14d',
          [ArrayInfo[t].Name, ArrayStat[t].Before, ArrayStat[t].Peak,
           ArrayStat[t].After]));
  end;
end;

procedure WriteReport;
var
  L: TStringList;
  SumWall: Int64;
  GapNs: Int64;
  StageTitleSum: string;
begin
  StageTitleSum := '';
  {$ifdef PROFILE_LOAD_PBF}
  if StageTitleSum <> '' then StageTitleSum := StageTitleSum + ' + ';
  StageTitleSum := StageTitleSum + 'LOAD';
  {$endif}
  {$ifdef PROFILE_BUILD_SCENE}
  if StageTitleSum <> '' then StageTitleSum := StageTitleSum + ' + ';
  StageTitleSum := StageTitleSum + 'BUILD';
  {$endif}
  {$ifdef PROFILE_RENDER_SCENE}
  if StageTitleSum <> '' then StageTitleSum := StageTitleSum + ' + ';
  StageTitleSum := StageTitleSum + 'RENDER';
  {$endif}
  L := TStringList.Create;
  L.Add('OsMap single-pass profiler');
  L.Add('==========================');
  L.Add('Log file               : ' + FLogFileName);
  L.Add('Pass started           : ' + FStartTimeText);
  L.Add('Pass                   : LOAD PBF -> BUILD SCENE -> RENDER READY SCENE');
  L.Add('Notes                  : Nested procedure rows are included in the parent time.');
  L.Add('                         TOTAL is measured independently from the stage timers');
  L.Add('                         and is not a simple sum of overlapping stages.');
  L.Add('                         Object counters are attributed to the stage in which');
  L.Add('                         the object was created or destroyed (worker-created');
  L.Add('                         objects belong to BUILD SCENE).');

  {$ifdef PROFILE_LOAD_PBF}
  EmitStage(L, psLoadPbf, 'LOAD PBF', True);
  {$endif}
  {$ifdef PROFILE_BUILD_SCENE}
  EmitStage(L, psBuildScene, 'BUILD SCENE', True);
  {$endif}
  {$ifdef PROFILE_RENDER_SCENE}
  EmitStage(L, psRenderReady, 'RENDER READY SCENE', True);
  {$endif}
  EmitStage(L, psTotal, 'TOTAL', False);

  if StageStat[psTotal].Completed then
  begin
    SumWall := 0;
    {$ifdef PROFILE_LOAD_PBF}
    if StageStat[psLoadPbf].Completed then Inc(SumWall, StageStat[psLoadPbf].WallNs);
    {$endif}
    {$ifdef PROFILE_BUILD_SCENE}
    if StageStat[psBuildScene].Completed then Inc(SumWall, StageStat[psBuildScene].WallNs);
    {$endif}
    {$ifdef PROFILE_RENDER_SCENE}
    if StageStat[psRenderReady].Completed then Inc(SumWall, StageStat[psRenderReady].WallNs);
    {$endif}
    GapNs := StageStat[psTotal].WallNs - SumWall;
    L.Add('');
    L.Add(Format('Stage wall sum         : %s ms (%s)', [MsStr(SumWall), StageTitleSum]));
    L.Add(Format('TOTAL minus stage sum  : %s ms (gaps between stages)', [MsStr(GapNs)]));
  end;
  L.Add('');
  L.Add('End of report');

  L.SaveToFile(FLogFileName);
  L.Free;
end;

initialization
  InitTables;
end.
