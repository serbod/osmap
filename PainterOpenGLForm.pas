unit PainterOpenGLForm;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Menus, Math,
  OpenGLContext,
  OsMapTypes, OsMapGeometry, OsMapStyles, OsMapManager, OsMapSceneOpenGL, Types,
  OsMapProfile;

type

  { TFormPainterOpenGL }

  TFormPainterOpenGL = class(TForm)
    OpenGLControl1: TOpenGLControl;
    PopupMenu1: TPopupMenu;
    miAddLabel: TMenuItem;
    miAddSymbol: TMenuItem;
    miAddLayer: TMenuItem;
    miRemoveLast: TMenuItem;
    miRemoveLayer: TMenuItem;
    miResetView: TMenuItem;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure OpenGLControl1MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure OpenGLControl1MouseMove(Sender: TObject; Shift: TShiftState;
      X, Y: Integer);
    procedure OpenGLControl1MouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure OpenGLControl1MouseWheel(Sender: TObject; Shift: TShiftState;
      WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
    procedure OpenGLControl1Paint(Sender: TObject);
    procedure OpenGLControl1Resize(Sender: TObject);
    procedure miAddLabelClick(Sender: TObject);
    procedure miAddSymbolClick(Sender: TObject);
    procedure miAddLayerClick(Sender: TObject);
    procedure miRemoveLastClick(Sender: TObject);
    procedure miRemoveLayerClick(Sender: TObject);
    procedure miResetViewClick(Sender: TObject);
  private
    FScene: TScene;
    FButtonDown: Boolean;
    FPanning: Boolean;
    FDragMoved: Boolean;
    FDownX, FDownY: Integer;
    FLastX, FLastY: Integer;
    FLabelCounter: Integer;
    procedure UpdateCoord(X, Y: Integer);
    procedure CheckZoomRebuild;
    function EnsureDemoLayer: TSceneLayer;
    function BuildDemoSymbol: TSceneSymbolData;
  public
    property Scene: TScene read FScene write FScene;
  end;

var
  FormPainterOpenGL: TFormPainterOpenGL;

implementation

{$R *.lfm}

uses
  MainForm;

{ TFormPainterOpenGL }

procedure TFormPainterOpenGL.FormCreate(Sender: TObject);
begin
  FButtonDown := False;
  FPanning := False;
  FDragMoved := False;
  FLabelCounter := 0;
end;

procedure TFormPainterOpenGL.FormDestroy(Sender: TObject);
begin
  if Assigned(FScene) and OpenGLControl1.HandleAllocated then
  begin
    try
      if OpenGLControl1.MakeCurrent then
        FScene.ReleaseGLResources;
    except
      // context may be already destroyed
    end;
  end;
end;

procedure TFormPainterOpenGL.UpdateCoord(X, Y: Integer);
var
  Coord: TGeoPoint;
  WX, WY: TReal;
begin
  if not Assigned(FScene) then
    Exit;
  if Form1.MapManager.MapProjection.IsValid() then
  begin
    FScene.Camera.ScreenToWorld(X, Y, WX, WY);
    if Form1.MapManager.MapProjection.PixelToGeo(WX, WY, Coord) then
    begin
      Form1.fseLat.Value := Coord.Lat;
      Form1.fseLon.Value := Coord.Lon;
    end;
  end;
end;

procedure TFormPainterOpenGL.CheckZoomRebuild;
var
  Zoom, WX, WY: TReal;
  Coord: TGeoPoint;
  NewLevel: Integer;
begin
  if not Assigned(FScene) then
    Exit;
  if not Form1.MapManager.MapProjection.IsValid() then
    Exit;

  Zoom := FScene.Camera.Zoom;
  if (Zoom <= 2.0) and (Zoom >= 0.5) then
    Exit;

  FScene.Camera.ScreenToWorld(OpenGLControl1.Width / 2,
    OpenGLControl1.Height / 2, WX, WY);
  if not Form1.MapManager.MapProjection.PixelToGeo(WX, WY, Coord) then
    Exit;

  NewLevel := Form1.seMagLevel.Value;
  if Zoom > 2.0 then
    Inc(NewLevel)
  else
    Dec(NewLevel);

  if NewLevel > Form1.seMagLevel.MaxValue then
  begin
    FScene.Camera.Zoom := 2.0;
    OpenGLControl1.Invalidate;
    Exit;
  end;
  if NewLevel < Form1.seMagLevel.MinValue then
  begin
    FScene.Camera.Zoom := 0.5;
    OpenGLControl1.Invalidate;
    Exit;
  end;

  Form1.RenderMap(Coord.Lat, Coord.Lon, NewLevel);
end;

procedure TFormPainterOpenGL.OpenGLControl1MouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if Button <> mbLeft then
    Exit;

  UpdateCoord(X, Y);
  if ssShift in Shift then
  begin
    Form1.ShowObjectsAt(Form1.fseLon.Value, Form1.fseLat.Value);
    Exit;
  end;

  FButtonDown := True;
  FPanning := False;
  FDragMoved := False;
  FDownX := X;
  FDownY := Y;
  FLastX := X;
  FLastY := Y;
end;

procedure TFormPainterOpenGL.OpenGLControl1MouseMove(Sender: TObject;
  Shift: TShiftState; X, Y: Integer);
begin
  UpdateCoord(X, Y);

  if FButtonDown and (ssLeft in Shift) and Assigned(FScene) then
  begin
    if (not FDragMoved) and
      ((Abs(X - FDownX) + Abs(Y - FDownY)) >= 3) then
    begin
      FDragMoved := True;
      FPanning := True;
    end;
    if FPanning then
    begin
      FScene.Camera.Pan(X - FLastX, Y - FLastY);
      FLastX := X;
      FLastY := Y;
      OpenGLControl1.Invalidate;
    end;
  end;
end;

procedure TFormPainterOpenGL.OpenGLControl1MouseUp(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if Button <> mbLeft then
    Exit;
  if not FButtonDown then
    Exit;

  FButtonDown := False;
  FPanning := False;
  UpdateCoord(X, Y);
  if not FDragMoved then
    Form1.btnShowClick(nil);
end;

procedure TFormPainterOpenGL.OpenGLControl1MouseWheel(Sender: TObject;
  Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint;
  var Handled: Boolean);
var
  Factor: TReal;
begin
  Handled := True;
  if (not Assigned(FScene)) or (WheelDelta = 0) then
    Exit;
  if not Form1.MapManager.MapProjection.IsValid() then
    Exit;

  Factor := Power(1.2, WheelDelta / 120.0);
  FScene.Camera.ZoomAt(MousePos.X, MousePos.Y, Factor);
  OpenGLControl1.Invalidate;
  CheckZoomRebuild;
end;

procedure TFormPainterOpenGL.OpenGLControl1Paint(Sender: TObject);
{$if defined(PROFILE_BUILD_SCENE) or defined(PROFILE_RENDER_SCENE)}
var
  ProfRenderStarted: Boolean;
{$endif}
begin
  // commit background-built objects and relayout labels for current view
  if Assigned(FScene) then
    Form1.ProcessBuilder();
  {$if defined(PROFILE_BUILD_SCENE) or defined(PROFILE_RENDER_SCENE)}
  ProfRenderStarted := False;
  if Assigned(FScene) then
    ProfBeginRenderIfReady(Form1.BuilderIsReady(), ProfRenderStarted);
  {$endif}
  if Assigned(FScene) then
    FScene.Render(OpenGLControl1.Width, OpenGLControl1.Height);
  {$ifdef PROFILE_RENDER_SCENE}
  if ProfRenderStarted then
    ProfEnter(pnSwapBuffers);
  {$endif}
  OpenGLControl1.SwapBuffers;
  {$ifdef PROFILE_RENDER_SCENE}
  if ProfRenderStarted then
  begin
    ProfLeave(pnSwapBuffers);
    ProfEndRender;
  end;
  {$endif}
end;

procedure TFormPainterOpenGL.OpenGLControl1Resize(Sender: TObject);
begin
  OpenGLControl1.Invalidate;
end;

function TFormPainterOpenGL.EnsureDemoLayer: TSceneLayer;
begin
  Result := FScene.FindLayer('demo');
  if not Assigned(Result) then
    Result := FScene.AddLayer('demo', 350);
end;

function TFormPainterOpenGL.BuildDemoSymbol: TSceneSymbolData;
var
  Shape: TSceneSymbolShape;
  i, SegCount: Integer;
  Radius: TReal;
  EmptyHoles: TScenePointArrayArray;
begin
  Result := nil;
  SetLength(Result, 1);
  SetLength(EmptyHoles, 0);
  Shape.Outline := nil;
  Shape.Triangles := nil;
  Shape.HasFill := True;
  Shape.FillColor := SceneColor(255, 180, 40, 255);
  Shape.HasBorder := True;
  Shape.BorderColor := SceneColor(90, 50, 0, 255);
  Shape.BorderWidth := 2.0;

  SegCount := 24;
  Radius := 10.0;
  SetLength(Shape.Outline, SegCount);
  for i := 0 to SegCount - 1 do
  begin
    Shape.Outline[i].X := Cos(2 * Pi * i / SegCount) * Radius;
    Shape.Outline[i].Y := Sin(2 * Pi * i / SegCount) * Radius;
  end;
  SceneTessellatePolygon(Shape.Outline, EmptyHoles, Shape.Triangles);
  Result[0] := Shape;
end;

procedure TFormPainterOpenGL.miAddLabelClick(Sender: TObject);
var
  Layer: TSceneLayer;
  WX, WY: TReal;
begin
  if not Assigned(FScene) then
    Exit;
  Layer := EnsureDemoLayer;
  FScene.Camera.ScreenToWorld(OpenGLControl1.Width / 2,
    OpenGLControl1.Height / 2, WX, WY);
  Inc(FLabelCounter);
  Layer.AddText(WX - 70, WY - 12,
    'OpenGL label ' + IntToStr(FLabelCounter), 18,
    SceneColor(170, 20, 20, 255), True);
  OpenGLControl1.Invalidate;
end;

procedure TFormPainterOpenGL.miAddSymbolClick(Sender: TObject);
var
  Layer: TSceneLayer;
  WX, WY: TReal;
begin
  if not Assigned(FScene) then
    Exit;
  Layer := EnsureDemoLayer;
  FScene.Camera.ScreenToWorld(OpenGLControl1.Width / 2,
    OpenGLControl1.Height / 2, WX, WY);
  Layer.AddSymbol(WX, WY + 20, BuildDemoSymbol);
  OpenGLControl1.Invalidate;
end;

procedure TFormPainterOpenGL.miAddLayerClick(Sender: TObject);
var
  Layer: TSceneLayer;
  WX, WY: TReal;
  Polygon: TScenePointArray;
  Line: TScenePointArray;
begin
  if not Assigned(FScene) then
    Exit;
  Layer := FScene.FindLayer('user_layer');
  if Assigned(Layer) then
    Exit;
  Layer := FScene.AddLayer('user_layer', 250);

  FScene.Camera.ScreenToWorld(OpenGLControl1.Width / 2,
    OpenGLControl1.Height / 2, WX, WY);

  SetLength(Polygon, 4);
  Polygon[0].X := WX - 110; Polygon[0].Y := WY - 70;
  Polygon[1].X := WX + 110; Polygon[1].Y := WY - 70;
  Polygon[2].X := WX + 110; Polygon[2].Y := WY + 70;
  Polygon[3].X := WX - 110; Polygon[3].Y := WY + 70;
  with Layer.AddPolygon(Polygon) do
  begin
    HasFill := True;
    FillColor := SceneColor(40, 120, 220, 70);
    HasBorder := True;
    BorderColor := SceneColor(20, 70, 160, 255);
    BorderWidth := 3.0;
    Tessellate;
  end;

  SetLength(Line, 3);
  Line[0].X := WX - 90; Line[0].Y := WY + 40;
  Line[1].X := WX; Line[1].Y := WY - 40;
  Line[2].X := WX + 90; Line[2].Y := WY + 40;
  Layer.AddLine(Line, SceneColor(20, 70, 160, 255), 4.0, [3.0, 2.0],
    capButt, capButt);

  OpenGLControl1.Invalidate;
end;

procedure TFormPainterOpenGL.miRemoveLastClick(Sender: TObject);
var
  Layer: TSceneLayer;
begin
  if not Assigned(FScene) then
    Exit;
  Layer := FScene.FindLayer('demo');
  if Assigned(Layer) and (Layer.Count > 0) then
  begin
    Layer.RemoveLast;
    OpenGLControl1.Invalidate;
  end;
end;

procedure TFormPainterOpenGL.miRemoveLayerClick(Sender: TObject);
begin
  if not Assigned(FScene) then
    Exit;
  if FScene.RemoveLayerByName('user_layer') then
    OpenGLControl1.Invalidate;
end;

procedure TFormPainterOpenGL.miResetViewClick(Sender: TObject);
begin
  if not Assigned(FScene) then
    Exit;
  FScene.ResetCamera(OpenGLControl1.Width, OpenGLControl1.Height);
  OpenGLControl1.Invalidate;
end;

end.
