(*
  OsMap components for offline rendering and routing functionalities
  based on OpenStreetMap data

  Copyright (C) 2026  Sergey Bodrov

*)
unit OsMapObjectBuilder;

{ Background object builder for OpenGL scene.

  Prepares map objects (areas, ways, nodes) one by one in a worker thread,
  selecting candidates by their precomputed BoundingBox against the visible
  world rectangle expanded by a margin. Prepared geometry items and label
  candidates are delivered to the main thread and committed to the main
  TScene. Objects outside the keep rectangle are evicted.

  The unit of caching is the map object itself (keyed by TObjectFileRef within
  an epoch). Level changes start a new epoch and discard all prepared data. }

{$ifdef FPC}
{$mode objfpc}{$H+}
{$endif}

interface

uses
  Classes, SysUtils, Math, SyncObjs,
  OsMapTypes, OsMapGeometry, OsMapObjects, OsMapParameters, OsMapProjection,
  OsMapStyles, OsMapStyleConfig, OsMapPainter, OsMapPainterOpenGL, OsMapLabels,
  OsMapSceneOpenGL;

type
  { Visible world rectangle (world pixels of current level) }
  TViewRect = record
    X, Y, Width, Height: TReal;
  end;

  TBuilderRequest = record
    Epoch: Integer;
    Active: Boolean;
    Level: Integer;
    Dpi: TReal;
    View: TViewRect;
    Version: Integer;
  end;

  TBuilderCommandKind = (bckAddObject, bckRemoveObject);

  TBuilderCommand = record
    Kind: TBuilderCommandKind;
    Epoch: Integer;
    Obj: TPreparedObject;
    Ref: TObjectFileRef;
  end;

  TObjectBuilder = class;

  TBuilderWorker = class(TThread)
  private
    FOwner: TObjectBuilder;
  protected
    procedure Execute; override;
  public
    constructor Create(AOwner: TObjectBuilder);
  end;

  TObjectBuilder = class
  private
    FData: TMapData;
    FStyleConfig: TStyleConfig;
    FBaseParameters: TMapParameter;
    FLock: TCriticalSection;
    FWakeEvent: TEvent;
    FIdleEvent: TEvent;

    // request (guarded by FLock)
    FRequest: TBuilderRequest;
    FWorkerAckEpoch: Integer;
    // commands worker -> main (guarded by FLock)
    FCommands: array of TBuilderCommand;
    FCommandCount: Integer;

    // main-thread state
    FEpoch: Integer;
    FActive: Boolean;
    FView: TViewRect;
    FViewValid: Boolean;
    FCommitted: TStringList; // sorted, key -> TPreparedObject
    FLabelsDirty: Boolean;
    FLastLabelPassTime: QWord;
    FPassTextLabels: TTextLabelList;   // non-owning scratch list
    FPassContourLabels: TContourLabelList; // non-owning scratch list

    // worker-thread state
    FWorker: TBuilderWorker;
    FWorkerPainter: TMapPainterOpenGL;
    FWorkerProjection: TMercatorProjection;
    FWorkerParams: TMapParameter;
    FPreparedKeys: TStringList; // sorted set of delivered object keys (worker)
    FSkippedKeys: TStringList;  // sorted set of examined keys with no content (worker)
    FWorkerStatus: string;
    FWorkerError: string;

    procedure AddCommand(const ACmd: TBuilderCommand);
    function IsStale(AVersion, AEpoch: Integer): Boolean;
    function GetRequest(out AReq: TBuilderRequest): Boolean;
    procedure SignalIdle(AEpoch: Integer);
    procedure SetWorkerStatus(const AValue: string);
    procedure SetWorkerError(const AValue: string);
    procedure ClearCommitted;
    procedure DiscardCommands;
    procedure CommitObject(APainter: TMapPainterOpenGL; AObj: TPreparedObject);
    procedure RemoveCommitted(APainter: TMapPainterOpenGL;
      const ARef: TObjectFileRef);

    procedure WorkerResetEpoch;
    procedure WorkerInitLevel(ALevel: Integer; ADpi: TReal);
    function WorkerScan(const AReq: TBuilderRequest): Boolean;
    procedure WorkerProcessArea(AArea: TMapArea; AOrderIndex: Integer;
      const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
    procedure WorkerProcessWay(AWay: TMapWay;
      const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
    procedure WorkerProcessNode(ANode: TMapNode;
      const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
    function WorkerPrepareArea(AArea: TMapArea;
      AOrderIndex: Integer): TPreparedObject;
    function WorkerPrepareWay(AWay: TMapWay): TPreparedObject;
    function WorkerPrepareNode(ANode: TMapNode): TPreparedObject;
    function WorkerDeliver(AObj: TPreparedObject;
      const AReq: TBuilderRequest): Boolean;
    procedure WorkerEvict(const ARef: TObjectFileRef; AEpoch: Integer);
  public
    constructor Create(AData: TMapData; AStyleConfig: TStyleConfig;
      ABaseParameters: TMapParameter);
    destructor Destroy; override;

    { Start new build epoch for the given level and visible world rectangle.
      Worker must be idle (call Suspend before). }
    procedure StartBuild(ALevel: Integer; ADpi: TReal; const AView: TViewRect);
    { Stop background work and release all committed objects. When AWaitIdle
      is True, waits until worker confirms it has dropped its current work
      (after this no shared style config access happens in worker). }
    procedure Suspend(AWaitIdle: Boolean = True);
    { Update visible world rectangle. Returns True if view changed enough
      to require label relayout. }
    function UpdateView(const AView: TViewRect): Boolean;
    { Apply worker results to the painter scene. Returns True if anything
      was added or removed. }
    function ProcessResults(APainter: TMapPainterOpenGL): Boolean;
    { Run label pass for visible committed objects. Returns True if label
      layers were rebuilt. }
    function RunLabelPass(APainter: TMapPainterOpenGL;
      AProjection: TProjection; AParameter: TMapParameter): Boolean;
    function GetStatusStr: string;

    property Active: Boolean read FActive;
    property Epoch: Integer read FEpoch;
  end;

function RefKey(ARefType: TRefType; AOffset: TFileOffset): string; inline;
function ViewRectToBox(AProjection: TProjection; AX, AY, AW, AH: TReal): TGeoBox;

implementation

function RefKey(ARefType: TRefType; AOffset: TFileOffset): string;
begin
  Result := IntToStr(Ord(ARefType)) + ':' + IntToStr(AOffset);
end;

function ViewRectToBox(AProjection: TProjection; AX, AY, AW, AH: TReal): TGeoBox;
var
  X1, Y1, X2, Y2: TReal;
  P1, P2: TGeoPoint;
begin
  Result.Invalidate();
  if (not Assigned(AProjection)) or (not AProjection.IsValid) then
    Exit;
  X1 := Max(0.0, AX);
  Y1 := Max(0.0, AY);
  X2 := Min(AProjection.Width, AX + AW);
  Y2 := Min(AProjection.Height, AY + AH);
  if (X2 <= X1) or (Y2 <= Y1) then
    Exit;
  if AProjection.PixelToGeo(X1, Y1, P1) and
     AProjection.PixelToGeo(X2, Y2, P2) then
    Result.SetValue(P1, P2);
end;

function ViewRectsClose(const A, B: TViewRect): Boolean;
var
  TolW, TolH: TReal;
begin
  if (A.Width <= 0) or (A.Height <= 0) or (B.Width <= 0) or (B.Height <= 0) then
    Exit(False);
  TolW := Max(2.0, Abs(A.Width) * 0.01);
  TolH := Max(2.0, Abs(A.Height) * 0.01);
  Result := (Abs(A.X - B.X) <= 2.0) and (Abs(A.Y - B.Y) <= 2.0) and
    (Abs(A.Width - B.Width) <= TolW) and (Abs(A.Height - B.Height) <= TolH);
end;

{ TBuilderWorker }

constructor TBuilderWorker.Create(AOwner: TObjectBuilder);
begin
  FOwner := AOwner;
  inherited Create(False);
end;

procedure TBuilderWorker.Execute;
var
  Req: TBuilderRequest;
  LocalEpoch, LocalLevel: Integer;
  ScanDone: Boolean;
  ScannedVersion: Integer;
begin
  LocalEpoch := -1;
  LocalLevel := -1;
  ScanDone := False;
  ScannedVersion := -1;

  while not Terminated do
  begin
    FOwner.FWakeEvent.WaitFor(50);
    if Terminated then
      Break;
    if not FOwner.GetRequest(Req) then
      Continue;

    if Req.Epoch <> LocalEpoch then
    begin
      try
        FOwner.WorkerResetEpoch;
      except
        on E: Exception do
          FOwner.SetWorkerError(E.Message);
      end;
      LocalEpoch := Req.Epoch;
      LocalLevel := -1;
      ScanDone := False;
      ScannedVersion := -1;
      if not Req.Active then
        FOwner.SignalIdle(LocalEpoch);
    end;

    if not Req.Active then
      Continue;

    if LocalLevel <> Req.Level then
    begin
      try
        FOwner.WorkerInitLevel(Req.Level, Req.Dpi);
        LocalLevel := Req.Level;
        ScanDone := False;
        ScannedVersion := -1;
      except
        on E: Exception do
        begin
          FOwner.SetWorkerError(E.Message);
          Sleep(100);
          Continue;
        end;
      end;
    end;

    if ScanDone and (ScannedVersion = Req.Version) then
      Continue;

    ScannedVersion := Req.Version;
    try
      ScanDone := FOwner.WorkerScan(Req);
    except
      on E: Exception do
      begin
        FOwner.SetWorkerError(E.Message);
        ScanDone := True;
      end;
    end;
    if not ScanDone then
      ScannedVersion := -1;
  end;
end;

{ TObjectBuilder }

constructor TObjectBuilder.Create(AData: TMapData; AStyleConfig: TStyleConfig;
  ABaseParameters: TMapParameter);
begin
  inherited Create;
  FData := AData;
  FStyleConfig := AStyleConfig;
  FBaseParameters := ABaseParameters;
  FLock := TCriticalSection.Create;
  FWakeEvent := TEvent.Create(nil, False, False, '');
  FIdleEvent := TEvent.Create(nil, False, False, '');

  FRequest.Epoch := 0;
  FRequest.Active := False;
  FRequest.Level := 0;
  FRequest.Dpi := 96.0;
  FRequest.Version := 0;
  FWorkerAckEpoch := 0;
  FCommandCount := 0;

  FEpoch := 0;
  FActive := False;
  FViewValid := False;
  FView.X := 0;
  FView.Y := 0;
  FView.Width := 0;
  FView.Height := 0;
  FLabelsDirty := False;
  FLastLabelPassTime := 0;

  FCommitted := TStringList.Create;
  FCommitted.Sorted := True;
  FCommitted.CaseSensitive := True;
  FCommitted.Duplicates := dupError;
  FPassTextLabels := TTextLabelList.Create(False);
  FPassContourLabels := TContourLabelList.Create(False);

  FWorkerPainter := nil;
  FWorkerProjection := nil;
  FWorkerParams := nil;
  FPreparedKeys := TStringList.Create;
  FPreparedKeys.Sorted := True;
  FPreparedKeys.CaseSensitive := True;
  FPreparedKeys.Duplicates := dupError;
  FSkippedKeys := TStringList.Create;
  FSkippedKeys.Sorted := True;
  FSkippedKeys.CaseSensitive := True;
  FSkippedKeys.Duplicates := dupError;
  FWorkerStatus := 'Idle';
  FWorkerError := '';

  FWorker := TBuilderWorker.Create(Self);
end;

destructor TObjectBuilder.Destroy;
begin
  if Assigned(FWorker) then
  begin
    FWorker.Terminate;
    FWakeEvent.SetEvent;
    FWorker.WaitFor;
    FreeAndNil(FWorker);
  end;
  FreeAndNil(FWorkerPainter);
  FreeAndNil(FWorkerParams);
  FreeAndNil(FWorkerProjection);
  FreeAndNil(FPreparedKeys);
  FreeAndNil(FSkippedKeys);
  FreeAndNil(FPassTextLabels);
  FreeAndNil(FPassContourLabels);
  FreeAndNil(FCommitted);
  FreeAndNil(FIdleEvent);
  FreeAndNil(FWakeEvent);
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TObjectBuilder.AddCommand(const ACmd: TBuilderCommand);
begin
  // caller holds FLock
  if FCommandCount >= Length(FCommands) then
    SetLength(FCommands, Max(16, FCommandCount * 2));
  FCommands[FCommandCount] := ACmd;
  Inc(FCommandCount);
end;

function TObjectBuilder.IsStale(AVersion, AEpoch: Integer): Boolean;
begin
  FLock.Enter;
  try
    Result := (not FRequest.Active) or (FRequest.Epoch <> AEpoch) or
      (FRequest.Version <> AVersion);
  finally
    FLock.Leave;
  end;
end;

function TObjectBuilder.GetRequest(out AReq: TBuilderRequest): Boolean;
begin
  FLock.Enter;
  try
    AReq := FRequest;
    Result := True;
  finally
    FLock.Leave;
  end;
end;

procedure TObjectBuilder.SignalIdle(AEpoch: Integer);
begin
  FLock.Enter;
  try
    FWorkerAckEpoch := AEpoch;
    FIdleEvent.SetEvent;
  finally
    FLock.Leave;
  end;
end;

procedure TObjectBuilder.SetWorkerStatus(const AValue: string);
begin
  FLock.Enter;
  try
    FWorkerStatus := AValue;
  finally
    FLock.Leave;
  end;
end;

procedure TObjectBuilder.SetWorkerError(const AValue: string);
begin
  FLock.Enter;
  try
    FWorkerError := AValue;
  finally
    FLock.Leave;
  end;
end;

procedure TObjectBuilder.ClearCommitted;
var
  i: Integer;
begin
  for i := 0 to FCommitted.Count - 1 do
    TObject(FCommitted.Objects[i]).Free;
  FCommitted.Clear;
end;

procedure TObjectBuilder.DiscardCommands;
var
  Cmds: array of TBuilderCommand;
  i: Integer;
begin
  FLock.Enter;
  try
    Cmds := FCommands;
    FCommands := nil;
    FCommandCount := 0;
  finally
    FLock.Leave;
  end;
  for i := 0 to High(Cmds) do
    if (Cmds[i].Kind = bckAddObject) and Assigned(Cmds[i].Obj) then
      Cmds[i].Obj.Free;
end;

procedure TObjectBuilder.CommitObject(APainter: TMapPainterOpenGL;
  AObj: TPreparedObject);
var
  Scene: TScene;
  Layer: TSceneLayer;
  i, Idx: Integer;
  OldObj: TPreparedObject;
begin
  if not Assigned(AObj) then
    Exit;
  Scene := APainter.Scene;

  // replace previous committed instance of same object, if any
  Idx := FCommitted.IndexOf(AObj.Key);
  if Idx >= 0 then
  begin
    OldObj := TPreparedObject(FCommitted.Objects[Idx]);
    FCommitted.Delete(Idx);
    Scene.RemoveObject(OldObj.Ref);
    OldObj.Free;
  end;

  if AObj.Items.Count > 0 then
  begin
    Layer := nil;
    case AObj.Kind of
      pokArea: Layer := Scene.GetBuiltinLayer(SceneLayerAreas);
      pokWay:  Layer := Scene.GetBuiltinLayer(SceneLayerWays);
    end;
    if Assigned(Layer) then
    begin
      for i := 0 to AObj.Items.Count - 1 do
        Layer.AddItemSorted(TSceneItem(AObj.Items[i]));
      AObj.Items.Clear;
    end;
  end;

  FCommitted.AddObject(AObj.Key, AObj);
end;

procedure TObjectBuilder.RemoveCommitted(APainter: TMapPainterOpenGL;
  const ARef: TObjectFileRef);
var
  K: string;
  Idx: Integer;
  Obj: TPreparedObject;
begin
  K := RefKey(ARef.RefType, ARef.Offset);
  Idx := FCommitted.IndexOf(K);
  if Idx >= 0 then
  begin
    Obj := TPreparedObject(FCommitted.Objects[Idx]);
    FCommitted.Delete(Idx);
    APainter.Scene.RemoveObject(ARef);
    Obj.Free;
  end
  else
    APainter.Scene.RemoveObject(ARef);
end;

procedure TObjectBuilder.StartBuild(ALevel: Integer; ADpi: TReal;
  const AView: TViewRect);
begin
  // ensure worker dropped all previous-epoch work and committed objects
  Suspend(True);

  FView := AView;
  FViewValid := True;
  FActive := True;
  FLabelsDirty := True;
  FLastLabelPassTime := 0;

  FLock.Enter;
  try
    FRequest.Epoch := FEpoch;
    FRequest.Active := True;
    FRequest.Level := ALevel;
    FRequest.Dpi := ADpi;
    FRequest.View := AView;
    Inc(FRequest.Version);
  finally
    FLock.Leave;
  end;
  FWakeEvent.SetEvent;
end;

procedure TObjectBuilder.Suspend(AWaitIdle: Boolean);
var
  NewEpoch: Integer;
  Done: Boolean;
begin
  NewEpoch := FEpoch + 1;
  FEpoch := NewEpoch;
  FActive := False;
  FViewValid := False;
  FLabelsDirty := False;
  ClearCommitted;
  DiscardCommands;

  FLock.Enter;
  try
    FRequest.Epoch := NewEpoch;
    FRequest.Active := False;
    Inc(FRequest.Version);
  finally
    FLock.Leave;
  end;
  FWakeEvent.SetEvent;

  if AWaitIdle and Assigned(FWorker) then
  begin
    Done := False;
    while not Done do
    begin
      if FIdleEvent.WaitFor(3000) <> wrSignaled then
        Break;
      FLock.Enter;
      try
        Done := (FWorkerAckEpoch >= NewEpoch);
      finally
        FLock.Leave;
      end;
    end;
    DiscardCommands;
  end;
end;

function TObjectBuilder.UpdateView(const AView: TViewRect): Boolean;
begin
  Result := False;
  if not FActive then
    Exit;
  if FViewValid and ViewRectsClose(FView, AView) then
    Exit;
  FView := AView;
  FViewValid := True;
  FLabelsDirty := True;
  Result := True;

  FLock.Enter;
  try
    if FRequest.Active then
    begin
      FRequest.View := AView;
      Inc(FRequest.Version);
    end;
  finally
    FLock.Leave;
  end;
  FWakeEvent.SetEvent;
end;

function TObjectBuilder.ProcessResults(APainter: TMapPainterOpenGL): Boolean;
var
  Cmds: array of TBuilderCommand;
  i: Integer;
  Cmd: TBuilderCommand;
begin
  Result := False;
  FLock.Enter;
  try
    Cmds := FCommands;
    FCommands := nil;
    FCommandCount := 0;
  finally
    FLock.Leave;
  end;
  if Length(Cmds) = 0 then
    Exit;

  for i := 0 to High(Cmds) do
  begin
    Cmd := Cmds[i];
    if (not FActive) or (Cmd.Epoch <> FEpoch) then
    begin
      if (Cmd.Kind = bckAddObject) and Assigned(Cmd.Obj) then
        Cmd.Obj.Free;
      Continue;
    end;
    case Cmd.Kind of
      bckAddObject:
        begin
          CommitObject(APainter, Cmd.Obj);
          Result := True;
        end;
      bckRemoveObject:
        begin
          RemoveCommitted(APainter, Cmd.Ref);
          Result := True;
        end;
    end;
  end;
  if Result then
    FLabelsDirty := True;
end;

function TObjectBuilder.RunLabelPass(APainter: TMapPainterOpenGL;
  AProjection: TProjection; AParameter: TMapParameter): Boolean;
var
  Box: TGeoBox;
  Margin: TReal;
  i, j: Integer;
  Obj: TPreparedObject;
  VR: TDoubleRectangle;
begin
  Result := False;
  if (not FActive) or (not FViewValid) or (not FLabelsDirty) then
    Exit;
  // throttle relayout during continuous panning; timer will finish it
  if (FLastLabelPassTime <> 0) and
     (GetTickCount64() - FLastLabelPassTime < 60) then
    Exit;
  FLabelsDirty := False;
  FLastLabelPassTime := GetTickCount64();

  FPassTextLabels.Clear;
  FPassContourLabels.Clear;

  Margin := Max(FView.Width, FView.Height) * 0.25 + 128.0;
  Box := ViewRectToBox(AProjection, FView.X - Margin, FView.Y - Margin,
    FView.Width + 2 * Margin, FView.Height + 2 * Margin);
  if Box.Valid then
  begin
    for i := 0 to FCommitted.Count - 1 do
    begin
      Obj := TPreparedObject(FCommitted.Objects[i]);
      if (Obj.TextLabels.Count = 0) and (Obj.ContourLabels.Count = 0) then
        Continue;
      if Obj.BBox.Valid and (not Obj.BBox.IsIntersects(Box)) then
        Continue;
      for j := 0 to Obj.TextLabels.Count - 1 do
        FPassTextLabels.Add(Obj.TextLabels[j]);
      for j := 0 to Obj.ContourLabels.Count - 1 do
        FPassContourLabels.Add(Obj.ContourLabels[j]);
    end;
  end;

  VR.Init(FView.X, FView.Y, FView.Width, FView.Height);
  APainter.ApplyObjectLabels(AProjection, AParameter, FPassTextLabels,
    FPassContourLabels, VR);
  Result := True;
end;

function TObjectBuilder.GetStatusStr: string;
var
  Err: string;
  WorkerState: string;
begin
  FLock.Enter;
  try
    WorkerState := FWorkerStatus;
    Err := FWorkerError;
  finally
    FLock.Leave;
  end;
  if not FActive then
    Result := 'Objects: suspended'
  else
    Result := Format('Objects: %d committed, worker: %s', [FCommitted.Count, WorkerState]);
  if Err <> '' then
    Result := Result + ' [error: ' + Err + ']';
end;

{ --- Worker-thread methods --- }

procedure TObjectBuilder.WorkerResetEpoch;
begin
  if Assigned(FPreparedKeys) then
    FPreparedKeys.Clear;
  if Assigned(FSkippedKeys) then
    FSkippedKeys.Clear;
  SetWorkerError('');
  SetWorkerStatus('Idle');
end;

procedure TObjectBuilder.WorkerInitLevel(ALevel: Integer; ADpi: TReal);
begin
  if not Assigned(FWorkerPainter) then
    FWorkerPainter := TMapPainterOpenGL.Create(FStyleConfig);
  if not Assigned(FWorkerProjection) then
    FWorkerProjection := TMercatorProjection.Create;
  if not Assigned(FWorkerParams) then
  begin
    FWorkerParams := TMapParameter.Create;
    FWorkerParams.AssignParams(FBaseParameters);
  end;
  if not SetupWorldProjection(FWorkerProjection, ALevel, ADpi) then
    raise Exception.CreateFmt('Cannot setup world projection for level %d', [ALevel]);
  FWorkerPainter.PrepareBegin(FWorkerProjection, FWorkerParams);
  FPreparedKeys.Clear;
  FSkippedKeys.Clear;
  SetWorkerStatus(Format('Level %d', [ALevel]));
end;

function TObjectBuilder.WorkerScan(const AReq: TBuilderRequest): Boolean;
var
  PrepBox, KeepBox: TGeoBox;
  Margin, KeepMargin: TReal;
  i, nAreas: Integer;
begin
  Margin := Max(AReq.View.Width, AReq.View.Height) * 0.75;
  if Margin < 256.0 then
    Margin := 256.0;
  KeepMargin := Margin * 2.0;
  PrepBox := ViewRectToBox(FWorkerProjection, AReq.View.X - Margin,
    AReq.View.Y - Margin, AReq.View.Width + 2 * Margin,
    AReq.View.Height + 2 * Margin);
  KeepBox := ViewRectToBox(FWorkerProjection, AReq.View.X - KeepMargin,
    AReq.View.Y - KeepMargin, AReq.View.Width + 2 * KeepMargin,
    AReq.View.Height + 2 * KeepMargin);
  Result := True;
  if not PrepBox.Valid then
    Exit;

  SetWorkerStatus(Format('Scanning level %d', [AReq.Level]));

  // Areas
  nAreas := FData.AreaList.Count;
  for i := 0 to nAreas - 1 do
  begin
    if ((i and 7) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      Exit(False);
    WorkerProcessArea(FData.AreaList[i], i, AReq, PrepBox, KeepBox);
  end;
  for i := 0 to FData.PoiAreaList.Count - 1 do
  begin
    if ((i and 7) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      Exit(False);
    WorkerProcessArea(FData.PoiAreaList[i], nAreas + i, AReq, PrepBox, KeepBox);
  end;

  // Ways
  for i := 0 to FData.WayList.Count - 1 do
  begin
    if ((i and 7) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      Exit(False);
    WorkerProcessWay(FData.WayList[i], AReq, PrepBox, KeepBox);
  end;
  for i := 0 to FData.PoiWayList.Count - 1 do
  begin
    if ((i and 7) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      Exit(False);
    WorkerProcessWay(FData.PoiWayList[i], AReq, PrepBox, KeepBox);
  end;

  // Nodes (point objects)
  for i := 0 to FData.NodeList.Count - 1 do
  begin
    if ((i and 31) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      Exit(False);
    WorkerProcessNode(FData.NodeList[i], AReq, PrepBox, KeepBox);
  end;
  for i := 0 to FData.PoiNodeList.Count - 1 do
  begin
    if ((i and 31) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      Exit(False);
    WorkerProcessNode(FData.PoiNodeList[i], AReq, PrepBox, KeepBox);
  end;

  SetWorkerStatus('Up to date');
  Result := True;
end;

procedure TObjectBuilder.WorkerProcessArea(AArea: TMapArea; AOrderIndex: Integer;
  const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
var
  B: TGeoBox;
  K: string;
  O: TPreparedObject;
begin
  if not Assigned(AArea) then
    Exit;
  B := AArea.GetBoundingBox();
  K := RefKey(refArea, AArea.FileOffset);
  if B.Valid and B.IsIntersects(APrepBox) then
  begin
    if (FPreparedKeys.IndexOf(K) < 0) and (FSkippedKeys.IndexOf(K) < 0) then
    begin
      O := WorkerPrepareArea(AArea, AOrderIndex);
      if Assigned(O) then
      begin
        if WorkerDeliver(O, AReq) then
          FPreparedKeys.Add(K);
      end
      else
        // nothing visible for this object at current level
        FSkippedKeys.Add(K);
    end;
  end
  else if (not B.IsIntersects(AKeepBox)) then
  begin
    if FPreparedKeys.IndexOf(K) >= 0 then
      WorkerEvict(AArea.GetObjectFileRef(), AReq.Epoch)
    else if FSkippedKeys.IndexOf(K) >= 0 then
      FSkippedKeys.Delete(FSkippedKeys.IndexOf(K));
  end;
end;

procedure TObjectBuilder.WorkerProcessWay(AWay: TMapWay;
  const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
var
  B: TGeoBox;
  K: string;
  O: TPreparedObject;
begin
  if not Assigned(AWay) then
    Exit;
  B := AWay.GetBoundingBox();
  K := RefKey(refWay, AWay.FileOffset);
  if B.Valid and B.IsIntersects(APrepBox) then
  begin
    if (FPreparedKeys.IndexOf(K) < 0) and (FSkippedKeys.IndexOf(K) < 0) then
    begin
      O := WorkerPrepareWay(AWay);
      if Assigned(O) then
      begin
        if WorkerDeliver(O, AReq) then
          FPreparedKeys.Add(K);
      end
      else
        // nothing visible for this object at current level
        FSkippedKeys.Add(K);
    end;
  end
  else if (not B.IsIntersects(AKeepBox)) then
  begin
    if FPreparedKeys.IndexOf(K) >= 0 then
      WorkerEvict(AWay.GetObjectFileRef(), AReq.Epoch)
    else if FSkippedKeys.IndexOf(K) >= 0 then
      FSkippedKeys.Delete(FSkippedKeys.IndexOf(K));
  end;
end;

procedure TObjectBuilder.WorkerProcessNode(ANode: TMapNode;
  const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
var
  InPrep, InKeep: Boolean;
  K: string;
  O: TPreparedObject;
begin
  if not Assigned(ANode) then
    Exit;
  InPrep := APrepBox.IsIncludes(ANode.Coord);
  K := RefKey(refNode, ANode.FileOffset);
  if InPrep then
  begin
    if (FPreparedKeys.IndexOf(K) < 0) and (FSkippedKeys.IndexOf(K) < 0) then
    begin
      O := WorkerPrepareNode(ANode);
      if Assigned(O) then
      begin
        if WorkerDeliver(O, AReq) then
          FPreparedKeys.Add(K);
      end
      else
        // node has no visible labels at current level
        FSkippedKeys.Add(K);
    end;
  end
  else
  begin
    InKeep := AKeepBox.IsIncludes(ANode.Coord);
    if (not InKeep) then
    begin
      if FPreparedKeys.IndexOf(K) >= 0 then
        WorkerEvict(ANode.GetObjectFileRef(), AReq.Epoch)
      else if FSkippedKeys.IndexOf(K) >= 0 then
        FSkippedKeys.Delete(FSkippedKeys.IndexOf(K));
    end;
  end;
end;

function TObjectBuilder.WorkerPrepareArea(AArea: TMapArea;
  AOrderIndex: Integer): TPreparedObject;
var
  Ref: TObjectFileRef;
begin
  Result := nil;
  Ref := AArea.GetObjectFileRef();
  FWorkerPainter.ObjectBegin(pokArea, Ref);
  try
    FWorkerPainter.PrepareAreaObject(FWorkerProjection, FWorkerParams, AArea,
      AOrderIndex);
  finally
    Result := FWorkerPainter.ObjectEnd;
  end;
  if Assigned(Result) then
  begin
    Result.BBox := AArea.GetBoundingBox();
    if not Result.HasContent then
      FreeAndNil(Result);
  end;
end;

function TObjectBuilder.WorkerPrepareWay(AWay: TMapWay): TPreparedObject;
var
  Ref: TObjectFileRef;
begin
  Result := nil;
  Ref := AWay.GetObjectFileRef();
  FWorkerPainter.ObjectBegin(pokWay, Ref);
  try
    FWorkerPainter.PrepareWayObject(FWorkerProjection, FWorkerParams, AWay);
  finally
    Result := FWorkerPainter.ObjectEnd;
  end;
  if Assigned(Result) then
  begin
    Result.BBox := AWay.GetBoundingBox();
    if not Result.HasContent then
      FreeAndNil(Result);
  end;
end;

function TObjectBuilder.WorkerPrepareNode(ANode: TMapNode): TPreparedObject;
var
  Ref: TObjectFileRef;
begin
  Result := nil;
  Ref := ANode.GetObjectFileRef();
  FWorkerPainter.ObjectBegin(pokNode, Ref);
  try
    FWorkerPainter.PrepareNodeObject(FWorkerProjection, FWorkerParams, ANode);
  finally
    Result := FWorkerPainter.ObjectEnd;
  end;
  if Assigned(Result) then
  begin
    Result.BBox.SetValue(ANode.Coord, ANode.Coord);
    if not Result.HasContent then
      FreeAndNil(Result);
  end;
end;

function TObjectBuilder.WorkerDeliver(AObj: TPreparedObject;
  const AReq: TBuilderRequest): Boolean;
var
  Cmd: TBuilderCommand;
begin
  Result := False;
  Cmd.Kind := bckAddObject;
  Cmd.Epoch := AReq.Epoch;
  Cmd.Obj := AObj;
  Cmd.Ref.Invalidate();
  FLock.Enter;
  try
    if FRequest.Active and (FRequest.Epoch = AReq.Epoch) then
    begin
      AddCommand(Cmd);
      Result := True;
    end;
  finally
    FLock.Leave;
  end;
  if not Result then
    AObj.Free;
end;

procedure TObjectBuilder.WorkerEvict(const ARef: TObjectFileRef; AEpoch: Integer);
var
  K: string;
  Idx: Integer;
  Cmd: TBuilderCommand;
begin
  K := RefKey(ARef.RefType, ARef.Offset);
  Idx := FPreparedKeys.IndexOf(K);
  if Idx >= 0 then
    FPreparedKeys.Delete(Idx);
  Cmd.Kind := bckRemoveObject;
  Cmd.Epoch := AEpoch;
  Cmd.Obj := nil;
  Cmd.Ref := ARef;
  FLock.Enter;
  try
    if FRequest.Active and (FRequest.Epoch = AEpoch) then
      AddCommand(Cmd);
  finally
    FLock.Leave;
  end;
end;

end.
