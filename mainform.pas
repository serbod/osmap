unit MainForm;

{$mode objfpc}{$H+}

{$define OpenGLPainter}
{//$define AggPainter}
{//$define BGRAPainter}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  Spin, Menus, Buttons, Types, IniFiles,
  OsMapPainter, OsMapProjection, OsMapObjects,
  OsMapStyleConfig, OsMapObjTypes, OsMapManager, OsMapFormatMp, OsMapFormatPbf, OsMapTypes,
  OsMapGeometry, OsMapProfile
  {$ifdef AggPainter}
  , OsMapPainterAgg, PainterAggForm
  {$endif}
  {$ifdef BGRAPainter}
  , OsMapPainterBGRA, PainterBgraForm
  {$endif}
  {$ifdef OpenGLPainter}
  , OsMapPainterOpenGL, PainterOpenGLForm, OsMapObjectBuilder, OsMapSceneOpenGL
  {$endif}
  ;

type

  { TForm1 }

  TForm1 = class(TForm)
    btnInfo: TBitBtn;
    btnLog: TBitBtn;
    btnStart: TButton;
    btnShow: TButton;
    btnTest: TButton;
    cbProfiler: TCheckBox;
    edSearch: TEdit;
    fseLat: TFloatSpinEdit;
    fseLon: TFloatSpinEdit;
    lbState: TLabel;
    memoInfo: TMemo;
    memoLog: TMemo;
    MenuItem1: TMenuItem;
    miOsmTileTest: TMenuItem;
    miLoadMapFiles: TMenuItem;
    miSaveMapFiles: TMenuItem;
    panBottom: TPanel;
    panInfo: TPanel;
    panLog: TPanel;
    pmMain: TPopupMenu;
    seMagLevel: TSpinEdit;
    Timer100ms: TTimer;
    procedure Agg2DControl1MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure Agg2DControl1MouseMove(Sender: TObject; Shift: TShiftState; X,
      Y: Integer);
    procedure btnInfoClick(Sender: TObject);
    procedure btnLogClick(Sender: TObject);
    procedure btnShowClick(Sender: TObject);
    procedure btnStartClick(Sender: TObject);
    procedure btnTestClick(Sender: TObject);
    procedure cbProfilerChange(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormMouseWheel(Sender: TObject; Shift: TShiftState;
      WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
    procedure miOsmTileTestClick(Sender: TObject);
    procedure miLoadMapFilesClick(Sender: TObject);
    procedure miSaveMapFilesClick(Sender: TObject);
    procedure Timer100msTimer(Sender: TObject);
  private
    FMapProjection: TMercatorProjection;
    FMapProjectionTile: TTileProjection;
    FMapManager: TMapManager;

    {$ifdef AggPainter}
    FMapPainter: TMapPainterAgg;
    FPainterForm: TFormPainterAgg;
    {$endif}
    {$ifdef BGRAPainter}
    FMapPainter: TMapPainterBGRA;
    FPainterForm: TFormPainterBGRA;
    {$endif}
    {$ifdef OpenGLPainter}
    FMapPainter: TMapPainterOpenGL;
    FPainterForm: TFormPainterOpenGL;
    FBuilder: TObjectBuilder;
    {$endif}

    Fsl: TStringList;
    FIsStarted: Boolean;

    {$ifdef OpenGLPainter}
    procedure UpdateBuilderView();
    {$ifdef PROFILE_BUILD_SCENE}
    procedure SampleBuildSceneArrays();
    {$endif}
    {$endif}

    procedure ReadIni();

    procedure LoadMap(AFileName: string);

    procedure PrepareLoadedMaps();

    procedure RenderAt(ALat, ALon: TReal; AMagLevel: Integer);
  public
    procedure RenderMap(ALat, ALon: TReal; AMagLevel: Integer);
    procedure ShowObjectsAt(ALon, ALat: Real);
    procedure LogMsg(AMsg: string);
    {$ifdef OpenGLPainter}
    function ProcessBuilder(): Boolean;
    function BuilderIsReady(): Boolean;
    {$endif}

    property MapManager: TMapManager read FMapManager;
  end;

var
  Form1: TForm1;

implementation

{$R *.lfm}

uses Math;

{ TForm1 }

procedure TForm1.btnStartClick(Sender: TObject);
begin
  btnStart.Enabled := False;
  btnShow.Enabled := True;
end;

procedure TForm1.btnTestClick(Sender: TObject);
var
  pt: TGeoPoint;
begin
  if FMapManager.MapGeocoder.GetStreetStart(edSearch.Text, pt) then
  begin
    fseLat.Value := pt.Lat;
    fseLon.Value := pt.Lon;
    btnShowClick(nil);
  end;
end;

procedure TForm1.cbProfilerChange(Sender: TObject);
begin
  {$if defined(PROFILE_LOAD_PBF) or defined(PROFILE_BUILD_SCENE) or defined(PROFILE_RENDER_SCENE)}
  if cbProfiler.Checked then
    ProfStart
  else
    ProfCancel;
  {$endif}
end;

procedure TForm1.FormCreate(Sender: TObject);
var
  ini: TIniFile;
begin
  panInfo.Visible := False;
  panLog.Visible := False;

  // fullscreen mode from [main] FullScreen (default 0 - normal window)
  ini := TIniFile.Create('test.ini');
  try
    if ini.ReadInteger('main', 'FullScreen', 0) <> 0 then
    begin
      BorderStyle := bsNone;
      FormStyle := fsStayOnTop;
    end;
  finally
    ini.Free;
  end;

  {$ifdef AggPainter}
  FPainterForm := TFormPainterAgg.Create(Self);
  {$endif}
  {$ifdef BGRAPainter}
  FPainterForm := TFormPainterBGRA.Create(Self);
  {$endif}
  {$ifdef OpenGLPainter}
  FPainterForm := TFormPainterOpenGL.Create(Self);
  {$endif}
  FPainterForm.Parent := Self;
  FPainterForm.Align := alClient;
  FPainterForm.BorderStyle := bsNone;
  FPainterForm.SendToBack();
  FPainterForm.Visible := True;

  FMapProjection := TMercatorProjection.Create();
  FMapProjectionTile := TTileProjection.Create();

  FMapManager := TMapManager.Create(Self);
  FMapManager.MapProjection := FMapProjection;
  FMapManager.InitTypesFromIni('style.ini');

  {$ifdef AggPainter}
  FMapPainter := TMapPainterAgg.Create(FMapManager.MapStyleConfig);
  FMapPainter.Agg2D := FPainterForm.Agg2DControl1.Agg2D;
  {$endif}
  {$ifdef BGRAPainter}
  FMapPainter := TMapPainterBGRA.Create(FMapManager.MapStyleConfig, FPainterForm.Canvas);
  FPainterForm.Bitmap := FMapPainter.Bitmap;
  {$endif}
  {$ifdef OpenGLPainter}
  FMapPainter := TMapPainterOpenGL.Create(FMapManager.MapStyleConfig);
  FPainterForm.Scene := FMapPainter.Scene;
  {$endif}

  FMapManager.MapPainter := FMapPainter;

  {$ifdef OpenGLPainter}
  FBuilder := TObjectBuilder.Create(FMapManager.MapData,
    FMapManager.MapStyleConfig, FMapManager.MapParameter);
  {$endif}

  Fsl := TStringList.Create();
  //btnStartClick(nil);

  FIsStarted := False;
end;

procedure TForm1.FormDestroy(Sender: TObject);
begin
  {$ifdef OpenGLPainter}
  FreeAndNil(FBuilder);
  {$endif}
end;

{$ifdef OpenGLPainter}
procedure TForm1.UpdateBuilderView();
var
  W, H: Integer;
  Zoom: TReal;
  V: TViewRect;
begin
  if not Assigned(FBuilder) then
    Exit;
  W := FPainterForm.OpenGLControl1.Width;
  H := FPainterForm.OpenGLControl1.Height;
  if W <= 0 then
    W := FPainterForm.Width;
  if H <= 0 then
    H := FPainterForm.Height;
  if (W <= 0) or (H <= 0) then
    Exit;
  Zoom := FMapPainter.Scene.Camera.Zoom;
  if Zoom <= 0 then
    Zoom := 1.0;
  V.X := FMapPainter.Scene.Camera.X;
  V.Y := FMapPainter.Scene.Camera.Y;
  V.Width := W / Zoom;
  V.Height := H / Zoom;
  FBuilder.UpdateView(V);
end;

function TForm1.ProcessBuilder(): Boolean;
begin
  Result := False;
  if not Assigned(FBuilder) then
    Exit;
  UpdateBuilderView();
  Result := FBuilder.ProcessResults(FMapPainter);
  if FBuilder.RunLabelPass(FMapPainter, FMapProjection,
    FMapManager.MapParameter) then
    Result := True;
end;

{$ifdef PROFILE_BUILD_SCENE}
procedure TForm1.SampleBuildSceneArrays();
var
  Scene: TScene;
  Layer: TSceneLayer;

  procedure SampleLayer(ATag: TProfArrayTag; const AName: string);
  begin
    Layer := Scene.FindLayer(AName);
    if Assigned(Layer) then
      ProfSample(ATag, Layer.Count)
    else
      ProfSample(ATag, 0);
  end;

begin
  if not Assigned(FMapPainter) then
    Exit;
  Scene := FMapPainter.Scene;
  if not Assigned(Scene) then
    Exit;
  SampleLayer(atBuildSceneBackground, SceneLayerBackground);
  SampleLayer(atBuildSceneAreas, SceneLayerAreas);
  SampleLayer(atBuildSceneWays, SceneLayerWays);
  SampleLayer(atBuildSceneDecorations, SceneLayerDecorations);
  SampleLayer(atBuildSceneSymbols, SceneLayerSymbols);
  SampleLayer(atBuildSceneLabels, SceneLayerLabels);
  SampleLayer(atBuildSceneOverlays, SceneLayerOverlays);
  ProfSample(atBuildSceneTotal, Scene.TotalItemCount);
end;
{$endif}

function TForm1.BuilderIsReady(): Boolean;
begin
  Result := Assigned(FBuilder) and FBuilder.IsReady();
  {$ifdef PROFILE_BUILD_SCENE}
  if Result then
    SampleBuildSceneArrays();
  {$endif}
end;
{$endif}

procedure TForm1.FormMouseWheel(Sender: TObject; Shift: TShiftState;
  WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
begin
  if WheelDelta > 0 then
    seMagLevel.Value := seMagLevel.Value + 1
  else
    seMagLevel.Value := seMagLevel.Value - 1;
end;

procedure TForm1.miOsmTileTestClick(Sender: TObject);
var
  //Coord: TGeoPoint;
  MagLev: Byte;
  TileXY: TOSMTileXY;
begin
  {$ifdef OpenGLPainter}
  // background builder shares style config and map data with main painter
  if Assigned(FBuilder) then
    FBuilder.Suspend(True);
  {$endif}
  // OSM Tile test
  //Coord.Lat := fseLat.Value; // 53.89579
  //Coord.Lon := fseLon.Value; // 27.54783
  //Maglev := MAG_LEVEL_DETAIL;
  //Maglev := Byte(seMagLevel.Value);

  Maglev := 16;
  TileXY.Init(37780, 21069);
  FMapProjectionTile.Setup(TileXY, Magnification(MagLev), Screen.PixelsPerInch,
    256, 256);
  //{$ifdef AggPainter}
  //(FMapManager.MapProjection as TMercatorProjection).Setup(Coord, 0, Magnification(MagLev), Screen.PixelsPerInch,
  //  FPainterForm.Width, FPainterForm.Height);
  //{$endif}

  FMapManager.MapProjection := FMapProjectionTile;
  FMapManager.Render();
  // cell projection is used only for this synchronous test render
  FMapManager.MapProjection := FMapProjection;

  {$ifdef OpenGLPainter}
  FPainterForm.OpenGLControl1.Invalidate;
  {$endif}
  //Agg2DControl1.Invalidate();

end;

procedure TForm1.miLoadMapFilesClick(Sender: TObject);
begin
  LoadMap('map.mbd');
  PrepareLoadedMaps();
end;

procedure TForm1.miSaveMapFilesClick(Sender: TObject);
begin
  MapManager.SaveWaysToFile(MapManager.WaysFileName);
  MapManager.SaveAreasToFile(MapManager.AreasFileName);
  ShowMessage('Saved!');
end;

procedure TForm1.Timer100msTimer(Sender: TObject);
begin
  if not FIsStarted then
  begin
    FIsStarted := True;
    ReadIni();
    btnShow.Click();
  end;

  {$ifdef OpenGLPainter}
  lbState.Caption := FBuilder.GetStatusStr();
  if ProcessBuilder() then
    FPainterForm.OpenGLControl1.Invalidate;
  {$else}
  lbState.Caption := FMapManager.MapPainter.GetStateStr();
  {$endif}
  {$ifdef AggPainter}
  FPainterForm.Agg2DControl1.Invalidate();
  {$endif}
  {$ifdef BGRAPainter}
  {$endif}
end;

procedure TForm1.ReadIni();
var
  ini: TIniFile;
  n: Integer;
  s: string;
begin
  {$if defined(PROFILE_LOAD_PBF) or defined(PROFILE_BUILD_SCENE) or defined(PROFILE_RENDER_SCENE)}
  ProfStart;
  {$endif}
  ini := TIniFile.Create('test.ini');
  try
    // autoload maps
    n := ini.ReadInteger('main', 'AutoLoadMaps', 0);
    if n <> 0 then
    begin
      s := ini.ReadString('maps', 'map' + IntToStr(n), '');
      LoadMap(s);
      PrepareLoadedMaps();
    end;

    // set start point and zoom
    fseLat.Value := ini.ReadFloat('main', 'StartPointLat', fseLat.Value);
    fseLon.Value := ini.ReadFloat('main', 'StartPointLon', fseLon.Value);
    seMagLevel.Value := ini.ReadInteger('main', 'StartMagLevel', seMagLevel.Value);

    // fullscreen window
    if ini.ReadInteger('main', 'FullScreen', 0) <> 0 then
      Self.WindowState := wsMaximized;
  finally
    FreeAndNil(ini);
  end;
end;

procedure TForm1.LoadMap(AFileName: string);
var
  sExt: string;
  dt1, dt2: TDateTime;
begin
  if (AFileName = '') then
    Exit;
  if not FileExists(AFileName) then
    Exit;
  {$ifdef OpenGLPainter}
  // worker must not read map data while importer modifies lists
  if Assigned(FBuilder) then
    FBuilder.Suspend(True);
  {$endif}
  sExt := LowerCase(ExtractFileExt(AFileName));

  dt1 := Now();
  if sExt = '.mp' then
    ImportFromMpFile(MapManager, AFileName)
  else if sExt = '.pbf' then
  begin
    {$ifdef PROFILE_LOAD_PBF}
    ProfBeginLoadPbf;
    ProfSample(atLoadAreaList, MapManager.MapData.AreaList.Count);
    ProfSample(atLoadWayList, MapManager.MapData.WayList.Count);
    ProfSample(atLoadNodeList, MapManager.MapData.NodeList.Count);
    {$endif}
    ImportFromPbfFile(MapManager, AFileName);
    {$ifdef PROFILE_LOAD_PBF}
    ProfSample(atLoadAreaList, MapManager.MapData.AreaList.Count);
    ProfSample(atLoadWayList, MapManager.MapData.WayList.Count);
    ProfSample(atLoadNodeList, MapManager.MapData.NodeList.Count);
    {$endif}
  end
  else if sExt = '.mbd' then
  begin
    MapManager.LoadWaysFromFile(MapManager.WaysFileName);
    MapManager.LoadAreasFromFile(MapManager.AreasFileName);
  end;
  dt2 := Now();

  LogMsg(Format('Map %s loaded (%s)', [ExtractFileName(AFileName), FormatDateTime('nn:ss.zzz', dt2-dt1)]));
end;

procedure TForm1.PrepareLoadedMaps();
var
  Bitmap: TBitmap;
  gp: TGeoPoint;
  dt1, dt2: TDateTime;
begin
  dt1 := Now();
  MapManager.SortAreas();
  dt2 := Now();

  {$ifdef PROFILE_LOAD_PBF}
  ProfSample(atLoadAreaList, MapManager.MapData.AreaList.Count);
  ProfSample(atLoadWayList, MapManager.MapData.WayList.Count);
  ProfSample(atLoadNodeList, MapManager.MapData.NodeList.Count);
  ProfEndLoadPbf;
  {$endif}

  LogMsg(Format('Areas sorted (%s)', [FormatDateTime('nn:ss.zzz', dt2-dt1)]));

  {Bitmap := Image1.Picture.Bitmap;
  Bitmap.PixelFormat := TPixelFormat.pf32bit;

  FMapPainter.Agg2D.Attach(Bitmap.ScanLine[Bitmap.Height - 1], Bitmap.Width, Bitmap.Height,
    -Bitmap.Width * 4); }

  // position to first object
  if FMapManager.MapData.AreaList.Count > 0 then
  begin
    if FMapManager.MapData.AreaList[0].GetCenter(gp) then
    begin
      fseLat.Value := gp.Lat;
      fseLon.Value := gp.Lon;
    end;
  end;
  btnShow.Enabled := True;
end;

procedure TForm1.ShowObjectsAt(ALon, ALat: Real);
var
  i, ii: Integer;
  mpt: TGeoPoint;
  TmpArea: TMapArea;
  TmpWay: TMapWay;
  s, ss: string;
  //pDrawOptions: Pointer;
begin
  FSl.Clear();
  mpt.Init(ALat, ALon);
  // areas
  for i := 0 to FMapManager.MapData.AreaList.Count-1 do
  begin
    TmpArea := FMapManager.MapData.AreaList.Items[i];
    if TmpArea.GetBoundingBox().IsIncludes(mpt) then
    begin
      s := '';
      //pDrawOptions := Addr(TmpArea.Rings[0].DrawOptions);

      {for ii := 0 to FMapManager.MapPainter.AreaDataList.Count-1 do
      begin
        if FMapManager.MapPainter.AreaDataList.PItems[ii]^.pDrawOptions = pDrawOptions then
        begin
          s := Format('(%d:%d)', [ii, TmpArea.FileOffset]);
        end;
      end; }

      Fsl.Add(Format('%s id=%d ZOrder=%d (%s) Rings=%d',
        [TmpArea.TypeInfo.TypeName,
        TmpArea.FileOffset,
        TmpArea.TypeInfo.ZOrder,
        BoolToStr(TmpArea.Rings[0].DrawOptions.IsStyleVisible, 'show', 'invis'),
        Length(TmpArea.Rings)
        ]));
      Fsl.Add('Layer=' + TmpArea.Rings[0].FeatureValueBuffer.GetFeatureValue(ftLayer));
      Fsl.Add('Name=' + TmpArea.Rings[0].FeatureValueBuffer.GetFeatureValue(ftName));
      Fsl.Add('Addr=' + TmpArea.Rings[0].FeatureValueBuffer.GetFeatureValue(ftAddress));
      {$ifdef DEBUG}
      Fsl.Add(TmpArea.DebugStr);
      for ii := 0 to Length(TmpArea.Rings)-1 do
        Fsl.Add(Format('Ring[%d] Ring=%d  %s', [ii, TmpArea.Rings[ii].Ring, TmpArea.Rings[ii].DebugStr]));
      {$endif}
      Fsl.Add('');
    end;
  end;

  // ways
  for i := 0 to FMapManager.MapData.WayList.Count-1 do
  begin
    TmpWay := FMapManager.MapData.WayList.Items[i];
    if TmpWay.GetBoundingBox().IsIncludes(mpt) then
    begin
      s := '';
      Fsl.Add(Format('%s id=%d ZOrder=%d (%s) Nodes=%d',
        [TmpWay.GetType().TypeName,
        TmpWay.FileOffset,
        TmpWay.GetType().ZOrder,
        BoolToStr(TmpWay.DrawOptions.IsStyleVisible, 'show', 'invis'),
        Length(TmpWay.Nodes)
        ]));
      Fsl.Add('Layer=' + TmpWay.FeatureValueBuffer.GetFeatureValue(ftLayer));
      Fsl.Add('Name=' + TmpWay.FeatureValueBuffer.GetFeatureValue(ftName));
      Fsl.Add('Addr=' + TmpWay.FeatureValueBuffer.GetFeatureValue(ftAddress));
      {$ifdef DEBUG}
      Fsl.Add(TmpWay.DebugStr);
      {$endif}
      Fsl.Add('');
    end;
  end;

  memoInfo.Lines.Assign(Fsl);
  if not panInfo.Visible then
    btnInfo.Click();
end;

procedure TForm1.LogMsg(AMsg: string);
begin
  memoLog.Append(AMsg);
end;

procedure TForm1.RenderAt(ALat, ALon: TReal; AMagLevel: Integer);
var
  Coord: TGeoPoint;
  MagLev: Byte;
  ProjWidth, ProjHeight: Integer;
  {$ifdef OpenGLPainter}
  ViewW, ViewH: Integer;
  WX, WY: TReal;
  View: TViewRect;
  {$endif}
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfBeginBuild;
  {$endif}

  Coord.Lat := ALat;
  Coord.Lon := ALon;
  MagLev := Byte(AMagLevel);

  ProjWidth := FPainterForm.Width;
  ProjHeight := FPainterForm.Height;
  {$ifdef OpenGLPainter}
  // OpenGL painter builds the scene in whole-world coordinates of current level
  FMapPainter.ViewportWidth := FPainterForm.Width;
  FMapPainter.ViewportHeight := FPainterForm.Height;
  FMapPainter.CenterLat := Coord.Lat;
  FMapPainter.CenterLon := Coord.Lon;
  FMapPainter.CenterValid := True;
  if not SetupWorldProjection(FMapProjection, MagLev, Screen.PixelsPerInch) then
    Exit;

  FMapManager.MapProjection := FMapProjection;

  // begin new level: clears map layers (including background and labels)
  FMapPainter.Scene.BeginWorldLevel(MagLev, FMapProjection.Width);
  FMapPainter.DrawBackgroundGround(FMapProjection, FMapManager.MapParameter);

  ViewW := FPainterForm.OpenGLControl1.Width;
  ViewH := FPainterForm.OpenGLControl1.Height;
  if ViewW <= 0 then
    ViewW := FPainterForm.Width;
  if ViewH <= 0 then
    ViewH := FPainterForm.Height;
  if ViewW <= 0 then
    ViewW := 1;
  if ViewH <= 0 then
    ViewH := 1;

  WX := FMapProjection.Width / 2.0;
  WY := FMapProjection.Height / 2.0;
  FMapProjection.GeoToPixel(Coord, WX, WY);
  FMapPainter.Scene.CenterCamera(WX, WY, ViewW, ViewH);

  View.X := FMapPainter.Scene.Camera.X;
  View.Y := FMapPainter.Scene.Camera.Y;
  View.Width := ViewW;
  View.Height := ViewH;
  if Assigned(FBuilder) then
    FBuilder.StartBuild(MagLev, Screen.PixelsPerInch, View);
  {$ifdef PROFILE_BUILD_SCENE}
  SampleBuildSceneArrays();
  {$endif}

  FPainterForm.OpenGLControl1.Invalidate;
  {$else}
  FMapProjection.Setup(Coord, 0, Magnification(MagLev), Screen.PixelsPerInch,
    ProjWidth, ProjHeight);

  FMapManager.MapProjection := FMapProjection;
  FMapManager.Render();
  {$endif}
end;

procedure TForm1.RenderMap(ALat, ALon: TReal; AMagLevel: Integer);
begin
  fseLat.Value := ALat;
  fseLon.Value := ALon;
  seMagLevel.Value := AMagLevel;
  RenderAt(ALat, ALon, AMagLevel);
end;

procedure TForm1.btnShowClick(Sender: TObject);
begin
  RenderAt(fseLat.Value, fseLon.Value, seMagLevel.Value);
end;

procedure TForm1.Agg2DControl1MouseMove(Sender: TObject; Shift: TShiftState; X,
  Y: Integer);
var
  Coord: TGeoPoint;
begin
  if FMapManager.MapProjection.IsValid() then
  begin
    FMapManager.MapProjection.PixelToGeo(X, Y, Coord);
    fseLat.Value := Coord.Lat;
    fseLon.Value := Coord.Lon;
  end;
end;

procedure TForm1.btnInfoClick(Sender: TObject);
begin
  panInfo.Visible := not panInfo.Visible;
  btnInfo.BringToFront;
end;

procedure TForm1.btnLogClick(Sender: TObject);
begin
  panLog.Visible := not panLog.Visible;
  btnLog.BringToFront;
end;

procedure TForm1.Agg2DControl1MouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if ssShift in Shift then
  begin
    ShowObjectsAt(fseLon.Value, fseLat.Value);
  end
  else
    btnShowClick(nil);
end;

end.

