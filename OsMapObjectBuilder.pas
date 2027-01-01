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
    Slot: Integer;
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
    FCommittedList: TList;                    // committed objects, for label pass
    FCommittedBySlot: array of TPreparedObject; // slot -> committed object
    FNextCommitTag: Int64;                    // unique generation tag for scene items
    FNeedSweep: Boolean;                      // scene has stale builder items
    FLabelsDirty: Boolean;
    FLastLabelPassTime: QWord;
    FPassTextLabels: TTextLabelList;   // non-owning scratch list
    FPassContourLabels: TContourLabelList; // non-owning scratch list

    // worker-thread state
    FWorker: TBuilderWorker;
    FWorkerPainter: TMapPainterOpenGL;
    FWorkerProjection: TMercatorProjection;
    FWorkerParams: TMapParameter;
    FObjectState: array of Byte; // per-object state flag mask: prepared / skipped (worker)
    FPreparedCount: Integer;
    FSkippedCount: Integer;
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
    procedure RemoveFromCommittedList(AObj: TPreparedObject);
    procedure CommitObject(APainter: TMapPainterOpenGL; AObj: TPreparedObject;
      ASlot: Integer);
    procedure RemoveCommitted(ASlot: Integer);
    procedure SweepScene(APainter: TMapPainterOpenGL);

    procedure WorkerResetEpoch;
    procedure WorkerInitLevel(ALevel: Integer; ADpi: TReal);
    function WorkerScan(const AReq: TBuilderRequest): Boolean;
    procedure WorkerProcessArea(AArea: TMapArea; AOrderIndex, ASlot: Integer;
      const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
    procedure WorkerProcessWay(AWay: TMapWay; ASlot: Integer;
      const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
    procedure WorkerProcessNode(ANode: TMapNode; ASlot: Integer;
      const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
    function WorkerPrepareArea(AArea: TMapArea;
      AOrderIndex: Integer): TPreparedObject;
    function WorkerPrepareWay(AWay: TMapWay): TPreparedObject;
    function WorkerPrepareNode(ANode: TMapNode): TPreparedObject;
    function WorkerDeliver(AObj: TPreparedObject;
      const AReq: TBuilderRequest; ASlot: Integer): Boolean;
    procedure WorkerEvict(const ARef: TObjectFileRef; AEpoch, ASlot: Integer);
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
    { True when worker scan is complete, all commands are committed and
      the label pass has finished for the current view. }
    function IsReady: Boolean;

    property Active: Boolean read FActive;
    property Epoch: Integer read FEpoch;
  end;

function ViewRectToBox(AProjection: TProjection; AX, AY, AW, AH: TReal): TGeoBox;

implementation

uses OsMapProfile;

const
  ObjectStateNone = 0;
  ObjectStatePrepared = 1; // bit flag: object prepared and has visible content
  ObjectStateSkipped = 2;  // bit flag: object has no visible content at level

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

    {$ifdef PROFILE_BUILD_SCENE}
    ProfEnter(pnWorkerActive);
    {$endif}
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
          {$ifdef PROFILE_BUILD_SCENE}
          ProfLeave(pnWorkerActive);
          {$endif}
          Continue;
        end;
      end;
    end;

    if ScanDone and (ScannedVersion = Req.Version) then
    begin
      {$ifdef PROFILE_BUILD_SCENE}
      ProfLeave(pnWorkerActive);
      {$endif}
      Continue;
    end;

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
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnWorkerActive);
    {$endif}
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

  FCommittedList := TList.Create;
  FCommittedBySlot := nil;
  FNextCommitTag := 0;
  FNeedSweep := False;
  FPassTextLabels := TTextLabelList.Create(False);
  FPassContourLabels := TContourLabelList.Create(False);

  FWorkerPainter := nil;
  FWorkerProjection := nil;
  FWorkerParams := nil;
  FObjectState := nil;
  FPreparedCount := 0;
  FSkippedCount := 0;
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
  FObjectState := nil;
  FreeAndNil(FPassTextLabels);
  FreeAndNil(FPassContourLabels);
  FreeAndNil(FCommittedList);
  FCommittedBySlot := nil;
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
  Obj: TPreparedObject;
begin
  for i := 0 to FCommittedList.Count - 1 do
  begin
    Obj := TPreparedObject(FCommittedList[i]);
    Obj.ListIndex := -1;
    Obj.Free;
  end;
  if FCommittedList.Count > 0 then
    FNeedSweep := True;
  FCommittedList.Clear;
  FCommittedBySlot := nil;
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

procedure TObjectBuilder.RemoveFromCommittedList(AObj: TPreparedObject);
var
  Idx, Last: Integer;
  LastObj: TPreparedObject;
begin
  Idx := AObj.ListIndex;
  if (Idx < 0) or (Idx >= FCommittedList.Count) or
     (TPreparedObject(FCommittedList[Idx]) <> AObj) then
  begin
    Idx := FCommittedList.IndexOf(AObj);
    if Idx < 0 then
      Exit;
  end;
  Last := FCommittedList.Count - 1;
  if Idx <> Last then
  begin
    LastObj := TPreparedObject(FCommittedList[Last]);
    FCommittedList[Idx] := LastObj;
    LastObj.ListIndex := Idx;
  end;
  FCommittedList.Delete(Last);
  AObj.ListIndex := -1;
end;

procedure TObjectBuilder.CommitObject(APainter: TMapPainterOpenGL;
  AObj: TPreparedObject; ASlot: Integer);
var
  Scene: TScene;
  Layer: TSceneLayer;
  Item: TSceneItem;
  i: Integer;
  OldObj: TPreparedObject;
begin
  if not Assigned(AObj) then
    Exit;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnCommitObject);
  {$endif}
  Scene := APainter.Scene;

  if ASlot >= Length(FCommittedBySlot) then
    SetLength(FCommittedBySlot,
      Max(ASlot + 1, Length(FCommittedBySlot) * 2));

  // replace previous committed instance in this slot, if any
  OldObj := FCommittedBySlot[ASlot];
  if Assigned(OldObj) then
  begin
    FCommittedBySlot[ASlot] := nil;
    RemoveFromCommittedList(OldObj);
    OldObj.Free;
    // stale scene items of old object will be removed by sweep
    FNeedSweep := True;
  end;

  Inc(FNextCommitTag);
  if FNextCommitTag = 0 then
    Inc(FNextCommitTag);
  AObj.Slot := ASlot;
  AObj.Tag := FNextCommitTag;
  AObj.ListIndex := FCommittedList.Count;
  FCommittedList.Add(AObj);
  FCommittedBySlot[ASlot] := AObj;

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
      begin
        Item := TSceneItem(AObj.Items[i]);
        Item.Slot := ASlot;
        Item.OwnerTag := AObj.Tag;
        Layer.AddItemSorted(Item);
      end;
      AObj.Items.Clear;
    end;
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnCommitObject);
  {$endif}
end;

procedure TObjectBuilder.RemoveCommitted(ASlot: Integer);
var
  Obj: TPreparedObject;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnRemoveCommitted);
  {$endif}
  if (ASlot >= 0) and (ASlot < Length(FCommittedBySlot)) then
    Obj := FCommittedBySlot[ASlot]
  else
    Obj := nil;
  if Assigned(Obj) then
  begin
    FCommittedBySlot[ASlot] := nil;
    RemoveFromCommittedList(Obj);
    Obj.Free;
  end;
  // remove associated scene items in one pass after the command batch
  FNeedSweep := True;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnRemoveCommitted);
  {$endif}
end;

procedure TObjectBuilder.SweepScene(APainter: TMapPainterOpenGL);
var
  Scene: TScene;

  procedure SweepLayer(ALayer: TSceneLayer);
  var
    i, Slot, Count: Integer;
    Item: TSceneItem;
    OwnerTag: Int64;
    Indices: array of Integer;
  begin
    if not Assigned(ALayer) then
      Exit;
    Count := ALayer.Count;
    SetLength(Indices, 0);
    for i := 0 to Count - 1 do
    begin
      Item := ALayer.Items[i];
      Slot := Item.Slot;
      if Slot < 0 then
        Continue;
      if (Slot < Length(FCommittedBySlot)) and
         Assigned(FCommittedBySlot[Slot]) then
        OwnerTag := FCommittedBySlot[Slot].Tag
      else
        OwnerTag := 0;
      if (Slot >= Length(FObjectState)) or
         ((FObjectState[Slot] and ObjectStatePrepared) = 0) or
         (Item.OwnerTag <> OwnerTag) then
      begin
        SetLength(Indices, Length(Indices) + 1);
        Indices[High(Indices)] := i;
      end;
    end;
    if Length(Indices) > 0 then
      ALayer.RemoveItems(Indices);
  end;

begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnSceneRemoveObject);
  {$endif}
  Scene := APainter.Scene;
  SweepLayer(Scene.GetBuiltinLayer(SceneLayerAreas));
  SweepLayer(Scene.GetBuiltinLayer(SceneLayerWays));
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnSceneRemoveObject);
  {$endif}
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

  {$ifdef PROFILE_BUILD_SCENE}
  ProfSample(atBuildBuilderCommitted, FCommittedList.Count);
  ProfSample(atBuildBuilderCommandsUsed, FCommandCount);
  ProfSample(atBuildBuilderCommandsCap, Length(FCommands));
  ProfSample(atBuildPassTextLabels, FPassTextLabels.Count);
  ProfSample(atBuildPassContourLabels, FPassContourLabels.Count);
  {$endif}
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

  {$ifdef PROFILE_BUILD_SCENE}
  // view changed by pan/zoom/resize: a new builder pass starts here
  ProfBeginBuild;
  {$endif}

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
  CmdUsed, CmdCap: Integer;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnProcessResults);
  {$endif}
  Result := False;
  CmdUsed := 0;
  CmdCap := 0;
  FLock.Enter;
  try
    Cmds := FCommands;
    {$ifdef PROFILE_BUILD_SCENE}
    CmdUsed := FCommandCount;
    CmdCap := Length(FCommands);
    {$endif}
    FCommands := nil;
    FCommandCount := 0;
  finally
    FLock.Leave;
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfSample(atBuildBuilderCommandsUsed, CmdUsed);
  ProfSample(atBuildBuilderCommandsCap, CmdCap);
  {$endif}
  if Length(Cmds) = 0 then
  begin
    if FActive and FNeedSweep then
    begin
      FNeedSweep := False;
      SweepScene(APainter);
      Result := True;
    end;
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnProcessResults);
    {$endif}
    Exit;
  end;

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
          CommitObject(APainter, Cmd.Obj, Cmd.Slot);
          Result := True;
        end;
      bckRemoveObject:
        begin
          RemoveCommitted(Cmd.Slot);
          Result := True;
        end;
    end;
  end;
  if FNeedSweep then
  begin
    FNeedSweep := False;
    SweepScene(APainter);
  end;
  if Result then
    FLabelsDirty := True;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfSample(atBuildBuilderCommitted, FCommittedList.Count);
  {$endif}
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnProcessResults);
  {$endif}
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
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnRunLabelPass);
  {$endif}
  Result := False;
  if (not FActive) or (not FViewValid) or (not FLabelsDirty) then
  begin
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnRunLabelPass);
    {$endif}
    Exit;
  end;
  // throttle relayout during continuous panning; timer will finish it
  if (FLastLabelPassTime <> 0) and
     (GetTickCount64() - FLastLabelPassTime < 60) then
  begin
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnRunLabelPass);
    {$endif}
    Exit;
  end;
  FLabelsDirty := False;
  FLastLabelPassTime := GetTickCount64();

  FPassTextLabels.Clear;
  FPassContourLabels.Clear;

  Margin := Max(FView.Width, FView.Height) * 0.25 + 128.0;
  Box := ViewRectToBox(AProjection, FView.X - Margin, FView.Y - Margin,
    FView.Width + 2 * Margin, FView.Height + 2 * Margin);
  if Box.Valid then
  begin
    for i := 0 to FCommittedList.Count - 1 do
    begin
      Obj := TPreparedObject(FCommittedList[i]);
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

  {$ifdef PROFILE_BUILD_SCENE}
  ProfSample(atBuildBuilderCommitted, FCommittedList.Count);
  ProfSample(atBuildPassTextLabels, FPassTextLabels.Count);
  ProfSample(atBuildPassContourLabels, FPassContourLabels.Count);
  {$endif}

  VR.Init(FView.X, FView.Y, FView.Width, FView.Height);
  APainter.ApplyObjectLabels(AProjection, AParameter, FPassTextLabels,
    FPassContourLabels, VR);
  Result := True;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnRunLabelPass);
  {$endif}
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
    Result := Format('Objects: %d committed, worker: %s', [FCommittedList.Count, WorkerState]);
  if Err <> '' then
    Result := Result + ' [error: ' + Err + ']';
end;

function TObjectBuilder.IsReady: Boolean;
begin
  Result := False;
  if (not FActive) or (not FViewValid) or FLabelsDirty then
    Exit;
  FLock.Enter;
  try
    Result := (FCommandCount = 0) and (FWorkerStatus = 'Up to date');
  finally
    FLock.Leave;
  end;
end;

{ --- Worker-thread methods --- }

procedure TObjectBuilder.WorkerResetEpoch;
begin
  if Length(FObjectState) > 0 then
    FillChar(FObjectState[0], Length(FObjectState), 0);
  FPreparedCount := 0;
  FSkippedCount := 0;
  SetWorkerError('');
  SetWorkerStatus('Idle');
end;

procedure TObjectBuilder.WorkerInitLevel(ALevel: Integer; ADpi: TReal);
var
  TotalCount: Integer;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerInitLevel);
  {$endif}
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
  TotalCount := FData.AreaList.Count + FData.PoiAreaList.Count +
    FData.WayList.Count + FData.PoiWayList.Count +
    FData.NodeList.Count + FData.PoiNodeList.Count;
  SetLength(FObjectState, TotalCount);
  if TotalCount > 0 then
    FillChar(FObjectState[0], TotalCount, 0);
  FPreparedCount := 0;
  FSkippedCount := 0;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfSample(atBuildWorkerPreparedKeys, FPreparedCount);
  ProfSample(atBuildWorkerSkippedKeys, FSkippedCount);
  {$endif}
  SetWorkerStatus(Format('Level %d', [ALevel]));
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnWorkerInitLevel);
  {$endif}
end;

function TObjectBuilder.WorkerScan(const AReq: TBuilderRequest): Boolean;
var
  PrepBox, KeepBox: TGeoBox;
  Margin, KeepMargin: TReal;
  i, nAreas: Integer;
  SlotPoiArea, SlotWay, SlotPoiWay, SlotNode, SlotPoiNode: Integer;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerScan);
  {$endif}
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
    begin
      {$ifdef PROFILE_BUILD_SCENE}
      ProfLeave(pnWorkerScan);
      {$endif}
      Exit;
    end;

    SetWorkerStatus(Format('Scanning level %d', [AReq.Level]));

    // Areas
    nAreas := FData.AreaList.Count;
    SlotPoiArea := nAreas;
    SlotWay := SlotPoiArea + FData.PoiAreaList.Count;
    SlotPoiWay := SlotWay + FData.WayList.Count;
    SlotNode := SlotPoiWay + FData.PoiWayList.Count;
    SlotPoiNode := SlotNode + FData.NodeList.Count;
    {$ifdef PROFILE_BUILD_SCENE}
    ProfIter(pnWorkerScan, nAreas + FData.PoiAreaList.Count +
      FData.WayList.Count + FData.PoiWayList.Count +
      FData.NodeList.Count + FData.PoiNodeList.Count);
    {$endif}
    for i := 0 to nAreas - 1 do
    begin
      if ((i and 7) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      begin
        {$ifdef PROFILE_BUILD_SCENE}
        ProfLeave(pnWorkerScan);
        {$endif}
        Exit(False);
      end;
      WorkerProcessArea(FData.AreaList[i], i, i, AReq, PrepBox, KeepBox);
    end;
    for i := 0 to FData.PoiAreaList.Count - 1 do
    begin
      if ((i and 7) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      begin
        {$ifdef PROFILE_BUILD_SCENE}
        ProfLeave(pnWorkerScan);
        {$endif}
        Exit(False);
      end;
      WorkerProcessArea(FData.PoiAreaList[i], nAreas + i, SlotPoiArea + i,
        AReq, PrepBox, KeepBox);
    end;

    // Ways
    for i := 0 to FData.WayList.Count - 1 do
    begin
      if ((i and 7) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      begin
        {$ifdef PROFILE_BUILD_SCENE}
        ProfLeave(pnWorkerScan);
        {$endif}
        Exit(False);
      end;
      WorkerProcessWay(FData.WayList[i], SlotWay + i, AReq, PrepBox, KeepBox);
    end;
    for i := 0 to FData.PoiWayList.Count - 1 do
    begin
      if ((i and 7) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      begin
        {$ifdef PROFILE_BUILD_SCENE}
        ProfLeave(pnWorkerScan);
        {$endif}
        Exit(False);
      end;
      WorkerProcessWay(FData.PoiWayList[i], SlotPoiWay + i, AReq, PrepBox, KeepBox);
    end;

    // Nodes (point objects)
    for i := 0 to FData.NodeList.Count - 1 do
    begin
      if ((i and 31) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      begin
        {$ifdef PROFILE_BUILD_SCENE}
        ProfLeave(pnWorkerScan);
        {$endif}
        Exit(False);
      end;
      WorkerProcessNode(FData.NodeList[i], SlotNode + i, AReq, PrepBox, KeepBox);
    end;
    for i := 0 to FData.PoiNodeList.Count - 1 do
    begin
      if ((i and 31) = 0) and IsStale(AReq.Version, AReq.Epoch) then
      begin
        {$ifdef PROFILE_BUILD_SCENE}
        ProfLeave(pnWorkerScan);
        {$endif}
        Exit(False);
      end;
      WorkerProcessNode(FData.PoiNodeList[i], SlotPoiNode + i, AReq, PrepBox, KeepBox);
    end;

    {$ifdef PROFILE_BUILD_SCENE}
    ProfSample(atBuildWorkerPreparedKeys, FPreparedCount);
    ProfSample(atBuildWorkerSkippedKeys, FSkippedCount);
    {$endif}
    SetWorkerStatus('Up to date');
    Result := True;
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnWorkerScan);
    {$endif}
end;

procedure TObjectBuilder.WorkerProcessArea(AArea: TMapArea;
  AOrderIndex, ASlot: Integer; const AReq: TBuilderRequest;
  const APrepBox, AKeepBox: TGeoBox);
var
  B: TGeoBox;
  O: TPreparedObject;
begin
  if not Assigned(AArea) then
    Exit;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerProcessArea);
  {$endif}
  B := AArea.GetBoundingBox();
  if B.Valid and B.IsIntersects(APrepBox) then
  begin
    if FObjectState[ASlot] = ObjectStateNone then
    begin
      O := WorkerPrepareArea(AArea, AOrderIndex);
      if Assigned(O) then
      begin
        if WorkerDeliver(O, AReq, ASlot) then
        begin
          FObjectState[ASlot] := ObjectStatePrepared;
          Inc(FPreparedCount);
        end;
      end
      else
      begin
        // nothing visible for this object at current level
        FObjectState[ASlot] := ObjectStateSkipped;
        Inc(FSkippedCount);
      end;
    end;
  end
  else if (not B.IsIntersects(AKeepBox)) then
  begin
    case FObjectState[ASlot] of
      ObjectStatePrepared:
      begin
        FObjectState[ASlot] := ObjectStateNone;
        Dec(FPreparedCount);
        WorkerEvict(AArea.GetObjectFileRef(), AReq.Epoch, ASlot);
      end;
      ObjectStateSkipped:
      begin
        FObjectState[ASlot] := ObjectStateNone;
        Dec(FSkippedCount);
      end;
    end;
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnWorkerProcessArea);
  {$endif}
end;

procedure TObjectBuilder.WorkerProcessWay(AWay: TMapWay; ASlot: Integer;
  const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
var
  B: TGeoBox;
  O: TPreparedObject;
begin
  if not Assigned(AWay) then
    Exit;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerProcessWay);
  {$endif}
  B := AWay.GetBoundingBox();
  if B.Valid and B.IsIntersects(APrepBox) then
  begin
    if FObjectState[ASlot] = ObjectStateNone then
    begin
      O := WorkerPrepareWay(AWay);
      if Assigned(O) then
      begin
        if WorkerDeliver(O, AReq, ASlot) then
        begin
          FObjectState[ASlot] := ObjectStatePrepared;
          Inc(FPreparedCount);
        end;
      end
      else
      begin
        // nothing visible for this object at current level
        FObjectState[ASlot] := ObjectStateSkipped;
        Inc(FSkippedCount);
      end;
    end;
  end
  else if (not B.IsIntersects(AKeepBox)) then
  begin
    case FObjectState[ASlot] of
      ObjectStatePrepared:
        begin
          FObjectState[ASlot] := ObjectStateNone;
          Dec(FPreparedCount);
          WorkerEvict(AWay.GetObjectFileRef(), AReq.Epoch, ASlot);
        end;
      ObjectStateSkipped:
        begin
          FObjectState[ASlot] := ObjectStateNone;
          Dec(FSkippedCount);
        end;
    end;
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnWorkerProcessWay);
  {$endif}
end;

procedure TObjectBuilder.WorkerProcessNode(ANode: TMapNode; ASlot: Integer;
  const AReq: TBuilderRequest; const APrepBox, AKeepBox: TGeoBox);
var
  InPrep, InKeep: Boolean;
  O: TPreparedObject;
begin
  if not Assigned(ANode) then
    Exit;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerProcessNode);
  {$endif}
  InPrep := APrepBox.IsIncludes(ANode.Coord);
  if InPrep then
  begin
    if FObjectState[ASlot] = ObjectStateNone then
    begin
      O := WorkerPrepareNode(ANode);
      if Assigned(O) then
      begin
        if WorkerDeliver(O, AReq, ASlot) then
        begin
          FObjectState[ASlot] := ObjectStatePrepared;
          Inc(FPreparedCount);
        end;
      end
      else
      begin
        // node has no visible labels at current level
        FObjectState[ASlot] := ObjectStateSkipped;
        Inc(FSkippedCount);
      end;
    end;
  end
  else
  begin
    InKeep := AKeepBox.IsIncludes(ANode.Coord);
    if (not InKeep) then
    begin
      case FObjectState[ASlot] of
        ObjectStatePrepared:
          begin
            FObjectState[ASlot] := ObjectStateNone;
            Dec(FPreparedCount);
            WorkerEvict(ANode.GetObjectFileRef(), AReq.Epoch, ASlot);
          end;
        ObjectStateSkipped:
          begin
            FObjectState[ASlot] := ObjectStateNone;
            Dec(FSkippedCount);
          end;
      end;
    end;
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnWorkerProcessNode);
  {$endif}
end;

function TObjectBuilder.WorkerPrepareArea(AArea: TMapArea;
  AOrderIndex: Integer): TPreparedObject;
var
  Ref: TObjectFileRef;
begin
  Result := nil;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerPrepareArea);
  {$endif}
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
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnWorkerPrepareArea);
  {$endif}
end;

function TObjectBuilder.WorkerPrepareWay(AWay: TMapWay): TPreparedObject;
var
  Ref: TObjectFileRef;
begin
  Result := nil;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerPrepareWay);
  {$endif}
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
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnWorkerPrepareWay);
  {$endif}
end;

function TObjectBuilder.WorkerPrepareNode(ANode: TMapNode): TPreparedObject;
var
  Ref: TObjectFileRef;
begin
  Result := nil;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerPrepareNode);
  {$endif}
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
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnWorkerPrepareNode);
  {$endif}
end;

function TObjectBuilder.WorkerDeliver(AObj: TPreparedObject;
  const AReq: TBuilderRequest; ASlot: Integer): Boolean;
var
  Cmd: TBuilderCommand;
begin
  Result := False;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnWorkerDeliver);
  {$endif}
  Cmd.Kind := bckAddObject;
  Cmd.Epoch := AReq.Epoch;
  Cmd.Slot := ASlot;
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
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnWorkerDeliver);
  {$endif}
end;

procedure TObjectBuilder.WorkerEvict(const ARef: TObjectFileRef;
  AEpoch, ASlot: Integer);
var
  Cmd: TBuilderCommand;
begin
  Cmd.Kind := bckRemoveObject;
  Cmd.Epoch := AEpoch;
  Cmd.Slot := ASlot;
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
