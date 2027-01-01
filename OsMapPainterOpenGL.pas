(*
  OsMap components for offline rendering and routing functionalities
  based on OpenStreetMap data

  Copyright (C) 2026  Sergey Bodrov

*)
unit OsMapPainterOpenGL;

{$ifdef FPC}
{$mode objfpc}{$H+}
{$endif}

interface

uses
  Classes, SysUtils, Graphics, Math,
  BGRABitmap, BGRABitmapTypes,
  OsMapPainter, OsMapLabels, OsMapParameters, OsMapStyles,
  OsMapTypes, OsMapTransform, OsMapGeometry, OsMapStyleConfig, OsMapProjection,
  OsMapObjects, OsMapSceneOpenGL;

const
  { Built projection is larger than viewport to allow panning without rebuild }
  OpenGLBuildScale = 3;

type
  TPreparedObjectKind = (pokArea, pokWay, pokNode);

  { Prepared map object: scene geometry items and label candidates built in
    background and transferred to the main scene. }
  TPreparedObject = class
  public
    Ref: TObjectFileRef;
    Kind: TPreparedObjectKind;
    Slot: Integer;             // Builder slot index, -1 if not assigned
    ListIndex: Integer;        // Index in builder committed list
    Tag: Int64;                // Unique commit generation tag
    BBox: TGeoBox;
    Items: TList; // owned TSceneItem objects (polygons for areas, lines for ways)
    TextLabels: TTextLabelList;
    ContourLabels: TContourLabelList;
    constructor Create(AKind: TPreparedObjectKind; const ARef: TObjectFileRef);
    destructor Destroy; override;
    function Key: string;
    function HasContent: Boolean;
  end;

  { TMapPainterOpenGL }
  { Map painter backend that builds retained OpenGL scene. Map build callbacks
    fill scene layers; actual drawing is performed later by TScene.Render. }
  TMapPainterOpenGL = class(TMapPainter)
  private
    FScene: TScene;
    FLabelLayouter: TLabelLayouter;
    FLabelBitmap: TBGRABitmap;
    FMutex: TRTLCriticalSection;
    FFontSize: TReal;
    FIsDrawingWayBorder: Boolean;
    FCurrentWayRef: TObjectFileRef;
    FViewportWidth: Integer;
    FViewportHeight: Integer;
    // World-mode camera target (geo coordinates of view center)
    FCenterLat: TReal;
    FCenterLon: TReal;
    FCenterValid: Boolean;
    // Current way paint order state
    FCurrentWaySortKey: TSceneSortKey;
    FWaySubOrder: Integer;
    // Per-object capture state (set while building a single object)
    FPrepareTarget: TPreparedObject;

    procedure SetFont(AProjection: TProjection; AParameter: TMapParameter;
      ASize: TReal);

    procedure AddLabelItem(ALayer: TSceneLayer; X, Y: TReal;
      const AMapLabel: TMapLabel; const ALabel: TLabelData);

    procedure DrawGlyphs(AProjection: TProjection;
      AParameter: TMapParameter;
      AStyle: TPathTextStyle;
      const AGlyphs: TMapGlyphArray);

    procedure DrawLabel(AProjection: TProjection;
      AParameter: TMapParameter;
      X, Y: TReal;
      const AMapLabel: TMapLabel;
      const ALabel: TLabelData);

    procedure DrawLabelLists(const AProjection: TProjection;
      const AParameter: TMapParameter;
      ATextLabels: TTextLabelList;
      AContourLabels: TContourLabelList);
  protected
    function HasIcon(AStyleConfig: TStyleConfig; AProjection: TProjection;
      AParameter: TMapParameter; AStyle: TIconStyle): Boolean; override;

    function GetFontHeight(const AProjection: TProjection;
      const AParameter: TMapParameter; AFontSize: TReal): TReal; override;

    procedure DrawGround(const AProjection: TProjection;
      const AParameter: TMapParameter; const AStyle: TFillStyle); override;

    procedure DrawIcon(AStyle: TIconStyle; ACenterX, ACenterY: TReal;
      AWidth, AHeight: TReal); override;

    procedure DrawSymbol(AProjection: TProjection;
      AParameter: TMapParameter;
      ASymbol: TMapSymbol;
      X, Y: TReal); override;

    procedure DrawPath(const AProjection: TProjection;
      const AParameter: TMapParameter; const AColor: TMapColor; AWidth: TReal;
      const ADash: array of TReal; AStartCap: TLineCapStyle;
      AEndCap: TLineCapStyle; ATransStart, ATransEnd: Integer); override;

    procedure RegisterRegularLabel(const AProjection: TProjection;
      const AParameter: TMapParameter; const ALabels: TLabelDataList;
      const APosition: TVertex2D; AObjectWidth: TReal); override;

    procedure RegisterContourLabel(const AProjection: TProjection;
      const AParameter: TMapParameter; const ALabel: TPathLabelData;
      const ALabelPath: TLabelPath); override;

    procedure DrawLabels(const AProjection: TProjection;
      const AParameter: TMapParameter; const AData: TMapData); override;

    procedure BeforeDrawing(const AStyleConfig: TStyleConfig;
      const AProjection: TProjection; const AParameter: TMapParameter;
      const AData: TMapData); override;

    procedure DrawContourSymbol(const AProjection: TProjection;
      const AParameter: TMapParameter; const ASymbol: TMapSymbol;
      ASpace: TReal; ATransStart, ATransEnd: Integer); override;

    procedure DrawArea(const AProjection: TProjection;
      const AParameter: TMapParameter; const AAreaData: TAreaData); override;

    procedure OnTextLayoutHandler(out ALabel: TMapLabel;
      AProjection: TProjection;
      AParameter: TMapParameter;
      const AText: string;
      AFontSize, AObjectWidth: TReal;
      AEnableWrapping: Boolean = False;
      AContourLabel: Boolean = False);

    procedure DrawWay(AStyleConfig: TStyleConfig;
      const AProjection: TProjection;
      const AParameter: TMapParameter;
      const AData: TWayData); override;
  public
    constructor Create(const AStyleConfig: TStyleConfig);
    destructor Destroy; override;

    function DrawMap(AProjection: TProjection;
      AParameter: TMapParameter;
      AData: TMapData): Boolean; override;

    { --- Background per-object preparation API --- }

    { Initialize painter state for building objects one by one. }
    procedure PrepareBegin(const AProjection: TProjection;
      const AParameter: TMapParameter);
    { Start capturing painter output for one map object. }
    procedure ObjectBegin(AKind: TPreparedObjectKind;
      const ARef: TObjectFileRef);
    { Finish capture and return prepared object (caller takes ownership). }
    function ObjectEnd: TPreparedObject;

    { Layout and draw labels for given candidates in visible world rectangle.
      Replaces content of label layers (labels/overlays/symbols). }
    procedure ApplyObjectLabels(const AProjection: TProjection;
      const AParameter: TMapParameter;
      ATextLabels: TTextLabelList;
      AContourLabels: TContourLabelList;
      const AViewRect: TDoubleRectangle);

    property Scene: TScene read FScene;
    { Viewport size in pixels, used to center camera after map build }
    property ViewportWidth: Integer read FViewportWidth write FViewportWidth;
    property ViewportHeight: Integer read FViewportHeight write FViewportHeight;
    { Geo coordinate of view center for world-mode scene build }
    property CenterLat: TReal read FCenterLat write FCenterLat;
    property CenterLon: TReal read FCenterLon write FCenterLon;
    property CenterValid: Boolean read FCenterValid write FCenterValid;
  end;

implementation

uses LazUTF8, OsMapProfile;

{ TPreparedObject }

constructor TPreparedObject.Create(AKind: TPreparedObjectKind;
  const ARef: TObjectFileRef);
begin
  inherited Create;
  Ref := ARef;
  Kind := AKind;
  Slot := -1;
  ListIndex := -1;
  Tag := 0;
  BBox.Invalidate();
  Items := TList.Create;
  TextLabels := TTextLabelList.Create(True);
  ContourLabels := TContourLabelList.Create(True);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfObjCreated(okPreparedObject);
  {$endif}
end;

destructor TPreparedObject.Destroy;
var
  i: Integer;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfObjDestroyed(okPreparedObject);
  {$endif}
  if Assigned(Items) then
  begin
    for i := 0 to Items.Count - 1 do
      TObject(Items[i]).Free;
    FreeAndNil(Items);
  end;
  FreeAndNil(TextLabels);
  FreeAndNil(ContourLabels);
  inherited Destroy;
end;

function TPreparedObject.Key: string;
begin
  Result := IntToStr(Ord(Ref.RefType)) + ':' + IntToStr(Ref.Offset);
end;

function TPreparedObject.HasContent: Boolean;
begin
  Result := (Items.Count > 0) or (TextLabels.Count > 0) or (ContourLabels.Count > 0);
end;

{ TMapPainterOpenGL }

constructor TMapPainterOpenGL.Create(const AStyleConfig: TStyleConfig);
begin
  inherited Create(AStyleConfig);

  FScene := TScene.Create;
  FLabelBitmap := TBGRABitmap.Create(1, 1);
  FLabelLayouter := TLabelLayouter.Create;
  FLabelLayouter.OnTextLayout := @OnTextLayoutHandler;

  InitCriticalSection(FMutex);
  FFontSize := 0;
  FIsDrawingWayBorder := False;
  FCurrentWayRef.Invalidate();
  FViewportWidth := 0;
  FViewportHeight := 0;
  FCenterLat := 0;
  FCenterLon := 0;
  FCenterValid := False;
  SceneClearSortKey(FCurrentWaySortKey);
  FWaySubOrder := 0;
  FPrepareTarget := nil;
end;

destructor TMapPainterOpenGL.Destroy;
begin
  FreeAndNil(FPrepareTarget);
  DoneCriticalSection(FMutex);
  FreeAndNil(FLabelLayouter);
  FreeAndNil(FLabelBitmap);
  FreeAndNil(FScene);
  inherited Destroy;
end;

procedure TMapPainterOpenGL.SetFont(AProjection: TProjection;
  AParameter: TMapParameter; ASize: TReal);
begin
  LockFontEngine;
  try
    try
      FLabelBitmap.FontName := AParameter.FontName;
      FLabelBitmap.FontHeight := Round(ASize);
      FLabelBitmap.FontAntialias := True;
      FFontSize := ASize;
    except
      WriteLn('Cannot load font: ', AParameter.FontName);
    end;
  finally
    UnlockFontEngine;
  end;
end;

function TMapPainterOpenGL.HasIcon(AStyleConfig: TStyleConfig;
  AProjection: TProjection; AParameter: TMapParameter;
  AStyle: TIconStyle): Boolean;
begin
  Result := False;
end;

function TMapPainterOpenGL.GetFontHeight(const AProjection: TProjection;
  const AParameter: TMapParameter; AFontSize: TReal): TReal;
begin
  LockFontEngine;
  try
    if FFontSize <> 0 then
      Result := FLabelBitmap.FontHeight / FFontSize * AFontSize
    else
      Result := FLabelBitmap.FontHeight;
  finally
    UnlockFontEngine;
  end;
end;

procedure TMapPainterOpenGL.DrawGround(const AProjection: TProjection;
  const AParameter: TMapParameter; const AStyle: TFillStyle);
var
  Item: TScenePolygonItem;
  Points: TScenePointArray;
  Layer: TSceneLayer;
  W, H: TReal;
begin
  if not Assigned(AStyle) then
    Exit;

  W := AProjection.Width;
  H := AProjection.Height;
  SetLength(Points, 4);
  Points[0].X := 0; Points[0].Y := 0;
  Points[1].X := W; Points[1].Y := 0;
  Points[2].X := W; Points[2].Y := H;
  Points[3].X := 0; Points[3].Y := H;

  Item := TScenePolygonItem.Create;
  Item.SetOuterRing(Points);
  Item.HasFill := AStyle.FillColor.IsVisible;
  Item.FillColor := SceneColorFromMap(AStyle.FillColor);
  Item.Tessellate;

  Layer := FScene.GetBuiltinLayer(SceneLayerBackground);
  Layer.AddItem(Item);
end;

procedure TMapPainterOpenGL.DrawIcon(AStyle: TIconStyle; ACenterX,
  ACenterY: TReal; AWidth, AHeight: TReal);
begin
  // icons are not supported, same as other backends
end;

procedure TMapPainterOpenGL.DrawSymbol(AProjection: TProjection;
  AParameter: TMapParameter; ASymbol: TMapSymbol; X, Y: TReal);
var
  MinX, MinY, MaxX, MaxY, CenterX, CenterY: TReal;
  Primitive: TDrawPrimitive;
  Polygon: TPolygonPrimitive;
  TmpRectangle: TRectanglePrimitive;
  TmpCircle: TCirclePrimitive;
  FillStyle: TFillStyle;
  BorderStyle: TBorderStyle;
  BorderWidth, XPos, YPos, Width, Height, Radius: TReal;
  Shapes: TSceneSymbolData;
  ShapeIdx, i, SegCount: Integer;
  Pixel: TVertex2D;
  Layer: TSceneLayer;
  EmptyHoles: TScenePointArrayArray;

  procedure InitShape(AShapeSource: TDrawPrimitive);
  begin
    Inc(ShapeIdx);
    SetLength(Shapes, ShapeIdx + 1);
    FillStyle := AShapeSource.FillStyle;
    BorderStyle := AShapeSource.BorderStyle;

    Shapes[ShapeIdx].HasFill := Assigned(FillStyle) and FillStyle.FillColor.IsVisible;
    if Shapes[ShapeIdx].HasFill then
      Shapes[ShapeIdx].FillColor := SceneColorFromMap(FillStyle.FillColor)
    else
      Shapes[ShapeIdx].FillColor := SceneColorTransparent;

    BorderWidth := 0;
    if Assigned(BorderStyle) and (BorderStyle.WidthMM > 0) then
      BorderWidth := AProjection.MillimetersToPixels(BorderStyle.WidthMM);
    Shapes[ShapeIdx].HasBorder := Assigned(BorderStyle) and
      (BorderStyle.WidthMM > 0) and
      (BorderWidth >= AParameter.LineMinWidthPixel) and
      BorderStyle.Color.IsVisible;
    Shapes[ShapeIdx].BorderWidth := BorderWidth;
    if Shapes[ShapeIdx].HasBorder then
      Shapes[ShapeIdx].BorderColor := SceneColorFromMap(BorderStyle.Color)
    else
      Shapes[ShapeIdx].BorderColor := SceneColorTransparent;
  end;

begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawSymbol);
  {$endif}
  if not Assigned(ASymbol) then
  begin
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnDrawSymbol);
    {$endif}
    Exit;
  end;

  ASymbol.GetBoundingBox(MinX, MinY, MaxX, MaxY);
  CenterX := (MinX + MaxX) / 2;
  CenterY := (MinY + MaxY) / 2;

  SetLength(Shapes, 0);
  ShapeIdx := -1;
  SetLength(EmptyHoles, 0);

  for Primitive in ASymbol.Primitives do
  begin
    if Primitive is TPolygonPrimitive then
    begin
      Polygon := Primitive as TPolygonPrimitive;
      InitShape(Polygon);
      SetLength(Shapes[ShapeIdx].Outline, Length(Polygon.Coords));
      for i := 0 to Length(Polygon.Coords) - 1 do
      begin
        Pixel := Polygon.Coords[i];
        Shapes[ShapeIdx].Outline[i].X :=
          AProjection.MillimetersToPixels(Pixel.X - CenterX);
        Shapes[ShapeIdx].Outline[i].Y :=
          AProjection.MillimetersToPixels(Pixel.Y - CenterY);
      end;
    end
    else if Primitive is TRectanglePrimitive then
    begin
      TmpRectangle := Primitive as TRectanglePrimitive;
      InitShape(TmpRectangle);
      XPos := AProjection.MillimetersToPixels(TmpRectangle.TopLeft.X - CenterX);
      YPos := AProjection.MillimetersToPixels(TmpRectangle.TopLeft.Y - CenterY);
      Width := AProjection.MillimetersToPixels(TmpRectangle.Width);
      Height := AProjection.MillimetersToPixels(TmpRectangle.Height);
      SetLength(Shapes[ShapeIdx].Outline, 4);
      Shapes[ShapeIdx].Outline[0].X := XPos;
      Shapes[ShapeIdx].Outline[0].Y := YPos;
      Shapes[ShapeIdx].Outline[1].X := XPos + Width;
      Shapes[ShapeIdx].Outline[1].Y := YPos;
      Shapes[ShapeIdx].Outline[2].X := XPos + Width;
      Shapes[ShapeIdx].Outline[2].Y := YPos + Height;
      Shapes[ShapeIdx].Outline[3].X := XPos;
      Shapes[ShapeIdx].Outline[3].Y := YPos + Height;
    end
    else if Primitive is TCirclePrimitive then
    begin
      TmpCircle := Primitive as TCirclePrimitive;
      InitShape(TmpCircle);
      XPos := AProjection.MillimetersToPixels(TmpCircle.Center.X - CenterX);
      YPos := AProjection.MillimetersToPixels(TmpCircle.Center.Y - CenterY);
      Radius := AProjection.MillimetersToPixels(TmpCircle.Radius);
      SegCount := 32;
      SetLength(Shapes[ShapeIdx].Outline, SegCount);
      for i := 0 to SegCount - 1 do
      begin
        Shapes[ShapeIdx].Outline[i].X := XPos + Cos(2 * Pi * i / SegCount) * Radius;
        Shapes[ShapeIdx].Outline[i].Y := YPos + Sin(2 * Pi * i / SegCount) * Radius;
      end;
    end
    else
      Continue;

    if Shapes[ShapeIdx].HasFill then
      SceneTessellatePolygon(Shapes[ShapeIdx].Outline, EmptyHoles,
        Shapes[ShapeIdx].Triangles);

    if Length(Shapes[ShapeIdx].Outline) = 0 then
    begin
      SetLength(Shapes, ShapeIdx);
      Dec(ShapeIdx);
    end;
  end;

  if Length(Shapes) = 0 then
  begin
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnDrawSymbol);
    {$endif}
    Exit;
  end;

  Layer := FScene.GetBuiltinLayer(SceneLayerSymbols);
  Layer.AddSymbol(X, Y, Shapes);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawSymbol);
  {$endif}
end;

procedure TMapPainterOpenGL.DrawPath(const AProjection: TProjection;
  const AParameter: TMapParameter; const AColor: TMapColor; AWidth: TReal;
  const ADash: array of TReal; AStartCap: TLineCapStyle;
  AEndCap: TLineCapStyle; ATransStart, ATransEnd: Integer);
var
  Item: TSceneLineItem;
  i, n: Integer;
  Pixel: TVertex2D;
  Layer: TSceneLayer;
  Key: TSceneSortKey;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawPath);
  {$endif}
  if AParameter.IsDrawWaysBorder and (not FIsDrawingWayBorder) then
  begin
    FIsDrawingWayBorder := True;
    try
      DrawPath(AProjection, AParameter, AColor.Darken(0.3),
        AWidth, ADash, AStartCap, AEndCap, ATransStart, ATransEnd);
    finally
      FIsDrawingWayBorder := False;
    end;
    AWidth := AWidth - 0.5;
  end;

  if AWidth <= 0 then
    AWidth := 0.5;

  n := ATransEnd - ATransStart + 1;
  if n <= 0 then
  begin
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnDrawPath);
    {$endif}
    Exit;
  end;

  Item := TSceneLineItem.Create;
  SetLength(Item.Points, n);
  for i := ATransStart to ATransEnd do
  begin
    Pixel := FTransBuffer.Buffer[i];
    Item.Points[i - ATransStart].X := Pixel.X;
    Item.Points[i - ATransStart].Y := Pixel.Y;
  end;
  Item.Color := SceneColorFromMap(AColor);
  Item.Width := AWidth;
  SetLength(Item.Dash, Length(ADash));
  for i := 0 to Length(ADash) - 1 do
    Item.Dash[i] := ADash[i];
  Item.StartCap := AStartCap;
  Item.EndCap := AEndCap;
  if FCurrentWayRef.IsValid then
    Item.Ref.Assign(FCurrentWayRef);

  SceneClearSortKey(Key);
  for i := 0 to 5 do
    Key[i] := FCurrentWaySortKey[i];
  Key[6] := FWaySubOrder;
  Inc(FWaySubOrder);
  Item.SortKey := Key;
  Item.UpdateBounds;

  Layer := FScene.GetBuiltinLayer(SceneLayerWays);
  Layer.AddItemSorted(Item);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawPath);
  {$endif}
end;

procedure TMapPainterOpenGL.RegisterRegularLabel(const AProjection: TProjection;
  const AParameter: TMapParameter; const ALabels: TLabelDataList;
  const APosition: TVertex2D; AObjectWidth: TReal);
begin
  if Assigned(FPrepareTarget) then
    FPrepareTarget.TextLabels.Add(FLabelLayouter.BuildTextLabel(AProjection,
      AParameter, APosition, ALabels, AObjectWidth))
  else
    FLabelLayouter.RegisterLabel(AProjection, AParameter, APosition, ALabels,
      AObjectWidth);
end;

procedure TMapPainterOpenGL.RegisterContourLabel(const AProjection: TProjection;
  const AParameter: TMapParameter; const ALabel: TPathLabelData;
  const ALabelPath: TLabelPath);
begin
  if Assigned(FPrepareTarget) then
    FLabelLayouter.BuildContourLabels(AProjection, AParameter, ALabel,
      ALabelPath, FPrepareTarget.ContourLabels)
  else
    FLabelLayouter.RegisterContourLabel(AProjection, AParameter, ALabel,
      ALabelPath);
end;

procedure TMapPainterOpenGL.AddLabelItem(ALayer: TSceneLayer; X, Y: TReal;
  const AMapLabel: TMapLabel; const ALabel: TLabelData);
var
  TmpStyle: TTextStyle;
  FillColor, OutlineColor: TSceneColor;
  TextColor: TMapColor;
  Outline: Boolean;
  FontHeight: Integer;
begin
  if not (ALabel.Style is TTextStyle) then
    Exit;
  TmpStyle := ALabel.Style as TTextStyle;

  FillColor := SceneColorFromMap(TmpStyle.TextColor);
  TextColor.Init(1, 1, 1, ALabel.Alpha);
  OutlineColor := SceneColorFromMap(TextColor);
  Outline := (TmpStyle.Style = tssEmphasize);
  FontHeight := Round(ALabel.FontSize);

  ALayer.AddText(X, Y, AMapLabel.Text, FontHeight, FillColor,
    AMapLabel.Width, AMapLabel.Height, Outline, OutlineColor);
end;

procedure TMapPainterOpenGL.DrawLabel(AProjection: TProjection;
  AParameter: TMapParameter; X, Y: TReal; const AMapLabel: TMapLabel;
  const ALabel: TLabelData);
var
  Layer: TSceneLayer;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawLabel);
  {$endif}
  if FLabelLayouter.IsOverlay(ALabel) then
    Layer := FScene.GetBuiltinLayer(SceneLayerOverlays)
  else
    Layer := FScene.GetBuiltinLayer(SceneLayerLabels);
  AddLabelItem(Layer, X, Y, AMapLabel, ALabel);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawLabel);
  {$endif}
end;

procedure TMapPainterOpenGL.DrawGlyphs(AProjection: TProjection;
  AParameter: TMapParameter; AStyle: TPathTextStyle;
  const AGlyphs: TMapGlyphArray);
var
  layoutGlyph: TMapGlyph;
  Layer: TSceneLayer;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawGlyphs);
  {$endif}
  Assert(Assigned(AStyle));
  Layer := FScene.GetBuiltinLayer(SceneLayerOverlays);
  for layoutGlyph in AGlyphs do
  begin
    Layer.AddGlyph(layoutGlyph.Position.X, layoutGlyph.Position.Y,
      layoutGlyph.TextChar, layoutGlyph.Width, layoutGlyph.Height,
      layoutGlyph.Angle, SceneColorBlack);
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawGlyphs);
  {$endif}
end;

procedure TMapPainterOpenGL.DrawLabelLists(const AProjection: TProjection;
  const AParameter: TMapParameter;
  ATextLabels: TTextLabelList;
  AContourLabels: TContourLabelList);
var
  TextLabel: TTextLabel;
  el: TTextLabelElement;
  OverlayElements, TextElements: TTextLabelElementList;
  elementRectangle: TDoubleRectangle;
  ConLabel: TContourLabel;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawLabelLists);
  {$endif}
  OverlayElements.Clear();
  TextElements.Clear();
  // draw symbols and icons first, then standard labels and then overlays

  for TextLabel in ATextLabels do
  begin
    if TextLabel.Priority < 0 then
      Continue;
    for el in TextLabel.Elements.Items do
    begin
      if not el.IsVisible then
        Continue;
      if el.LabelData.DataType = ldtText then
        elementRectangle.Init(el.x, el.y, el.MapLabel.Width, el.MapLabel.Height)
      else
        elementRectangle.Init(el.x, el.y, el.LabelData.IconWidth,
          el.LabelData.IconHeight);

      if not FLabelLayouter.VisibleViewport.Intersects(elementRectangle) then
        Continue;

      if el.LabelData.DataType = ldtSymbol then
      begin
        DrawSymbol(AProjection, AParameter,
          el.LabelData.IconStyle.Symbol,
          el.X + el.LabelData.IconWidth / 2,
          el.Y + el.LabelData.IconHeight / 2);
      end
      else if el.LabelData.DataType = ldtIcon then
      begin
        DrawIcon(el.LabelData.IconStyle,
          el.X + el.LabelData.IconWidth / 2,
          el.Y + el.LabelData.IconHeight / 2,
          el.LabelData.IconWidth, el.LabelData.IconHeight);
      end
      else
      begin
        if FLabelLayouter.IsOverlay(el.LabelData) then
          OverlayElements.Add(el)
        else
          TextElements.Add(el);
      end;
    end;
  end;

  for el in TextElements.Items do
    DrawLabel(AProjection, AParameter, el.X, el.Y, el.MapLabel, el.LabelData);

  for el in OverlayElements.Items do
    DrawLabel(AProjection, AParameter, el.X, el.Y, el.MapLabel, el.LabelData);

  for ConLabel in AContourLabels do
  begin
    if ConLabel.Priority < 0 then
      Continue;
    DrawGlyphs(AProjection, AParameter, ConLabel.Style, ConLabel.Glyphs);
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawLabelLists);
  {$endif}
end;

procedure TMapPainterOpenGL.DrawLabels(const AProjection: TProjection;
  const AParameter: TMapParameter; const AData: TMapData);
begin
  FLabelLayouter.Layout(AProjection, AParameter);
  DrawLabelLists(AProjection, AParameter, FLabelLayouter.TextLabels,
    FLabelLayouter.ContourLabels);
  FLabelLayouter.Reset();
end;

procedure TMapPainterOpenGL.ApplyObjectLabels(const AProjection: TProjection;
  const AParameter: TMapParameter;
  ATextLabels: TTextLabelList;
  AContourLabels: TContourLabelList;
  const AViewRect: TDoubleRectangle);
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnApplyObjectLabels);
  {$endif}
  FScene.FontName := AParameter.FontName;
  FLabelLayouter.Reset();
  FLabelLayouter.SetViewport(AViewRect);
  if AParameter.IsDropNotVisiblePointLabels then
    FLabelLayouter.SetLayoutOverlap(0)
  else
    FLabelLayouter.SetLayoutOverlap(1);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnLayoutLists);
  {$endif}
  FLabelLayouter.LayoutLists(AProjection, AParameter, ATextLabels,
    AContourLabels);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnLayoutLists);
  {$endif}
  // replace label layers atomically
  FScene.GetBuiltinLayer(SceneLayerLabels).Clear;
  FScene.GetBuiltinLayer(SceneLayerOverlays).Clear;
  FScene.GetBuiltinLayer(SceneLayerSymbols).Clear;
  DrawLabelLists(AProjection, AParameter, ATextLabels, AContourLabels);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnApplyObjectLabels);
  {$endif}
end;

procedure TMapPainterOpenGL.PrepareBegin(const AProjection: TProjection;
  const AParameter: TMapParameter);
var
  V: TDoubleRectangle;
begin
  BeginObjectPrepare(AProjection, AParameter);
  if FFontSize = 0 then
    SetFont(AProjection, AParameter, AParameter.FontSize);
  FScene.FontName := AParameter.FontName;
  FLabelLayouter.Reset();
  V.Init(0, 0, AProjection.Width, AProjection.Height);
  FLabelLayouter.SetViewport(V);
  FLabelLayouter.SetLayoutOverlap(0);
end;

procedure TMapPainterOpenGL.ObjectBegin(AKind: TPreparedObjectKind;
  const ARef: TObjectFileRef);
begin
  FreeAndNil(FPrepareTarget);
  // staging layers must be empty between objects
  FScene.GetBuiltinLayer(SceneLayerAreas).Clear;
  FScene.GetBuiltinLayer(SceneLayerWays).Clear;
  FScene.GetBuiltinLayer(SceneLayerDecorations).Clear;
  FScene.GetBuiltinLayer(SceneLayerSymbols).Clear;
  FPrepareTarget := TPreparedObject.Create(AKind, ARef);
end;

function TMapPainterOpenGL.ObjectEnd: TPreparedObject;
var
  Layer: TSceneLayer;
begin
  Result := FPrepareTarget;
  FPrepareTarget := nil;
  if not Assigned(Result) then
    Exit;
  Layer := FScene.GetBuiltinLayer(SceneLayerAreas);
  while Layer.Count > 0 do
    Result.Items.Add(Layer.ExtractItem(Layer.Count - 1));
  Layer := FScene.GetBuiltinLayer(SceneLayerWays);
  while Layer.Count > 0 do
    Result.Items.Add(Layer.ExtractItem(Layer.Count - 1));
end;

procedure TMapPainterOpenGL.BeforeDrawing(const AStyleConfig: TStyleConfig;
  const AProjection: TProjection; const AParameter: TMapParameter;
  const AData: TMapData);
var
  V: TDoubleRectangle;
begin
  FScene.FontName := AParameter.FontName;
  FLabelLayouter.Reset();
  if AProjection.IsWorld then
    FScene.BeginWorldLevel(AProjection.Magnification.Level, AProjection.Width)
  else
    FScene.BeginMapBuild;
  V.Init(0, 0, AProjection.Width, AProjection.Height);
  FLabelLayouter.SetViewport(V);
  if AParameter.IsDropNotVisiblePointLabels then
    FLabelLayouter.SetLayoutOverlap(0)
  else
    FLabelLayouter.SetLayoutOverlap(1);
end;

procedure TMapPainterOpenGL.DrawContourSymbol(const AProjection: TProjection;
  const AParameter: TMapParameter; const ASymbol: TMapSymbol; ASpace: TReal;
  ATransStart, ATransEnd: Integer);
begin
  // not supported, same as other backends
end;

procedure TMapPainterOpenGL.DrawArea(const AProjection: TProjection;
  const AParameter: TMapParameter; const AAreaData: TAreaData);
var
  Item: TScenePolygonItem;
  Points: TScenePointArray;
  i, j: Integer;
  Pixel: TVertex2D;
  BorderWidth: TReal;
  HasFill, HasBorder: Boolean;
  Layer: TSceneLayer;
  Key: TSceneSortKey;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawArea);
  {$endif}
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawAreaInit);
  {$endif}
  HasFill := Assigned(AAreaData.FillStyle) and
    AAreaData.FillStyle.FillColor.IsVisible;

  BorderWidth := 0;
  HasBorder := Assigned(AAreaData.BorderStyle) and
    (AAreaData.BorderStyle.WidthMM > 0);
  if HasBorder then
  begin
    BorderWidth := AProjection.MillimetersToPixels(
      AAreaData.BorderStyle.WidthMM);
    HasBorder := (BorderWidth >= AParameter.LineMinWidthPixel) and
      AAreaData.BorderStyle.Color.IsVisible;
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawAreaInit);
  {$endif}

  if (not HasFill) and (not HasBorder) then
  begin
    {$ifdef PROFILE_BUILD_SCENE}
    ProfLeave(pnDrawArea);
    {$endif}
    Exit;
  end;

  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawAreaItem);
  {$endif}
  Item := TScenePolygonItem.Create;
  Item.Ref.Assign(AAreaData.Ref);

  SetLength(Points, AAreaData.TransEnd - AAreaData.TransStart + 1);
  for i := AAreaData.TransStart to AAreaData.TransEnd do
  begin
    Pixel := FTransBuffer.Buffer[i];
    Points[i - AAreaData.TransStart].X := Pixel.X;
    Points[i - AAreaData.TransStart].Y := Pixel.Y;
  end;
  Item.SetOuterRing(Points);

  for i := 0 to Length(AAreaData.Clippings) - 1 do
  begin
    SetLength(Points, AAreaData.Clippings[i].TransEnd -
      AAreaData.Clippings[i].TransStart + 1);
    for j := AAreaData.Clippings[i].TransStart to
      AAreaData.Clippings[i].TransEnd do
    begin
      Pixel := FTransBuffer.Buffer[j];
      Points[j - AAreaData.Clippings[i].TransStart].X := Pixel.X;
      Points[j - AAreaData.Clippings[i].TransStart].Y := Pixel.Y;
    end;
    Item.AddHole(Points);
  end;

  Item.HasFill := HasFill;
  if HasFill then
    Item.FillColor := SceneColorFromMap(AAreaData.FillStyle.FillColor)
  else
    Item.FillColor := SceneColorTransparent;

  Item.HasBorder := HasBorder;
  if HasBorder then
  begin
    Item.BorderColor := SceneColorFromMap(AAreaData.BorderStyle.Color);
    Item.BorderWidth := BorderWidth;
    SetLength(Item.BorderDash, Length(AAreaData.BorderStyle.Dash));
    for i := 0 to Length(AAreaData.BorderStyle.Dash) - 1 do
      Item.BorderDash[i] := AAreaData.BorderStyle.Dash[i];
  end
  else
  begin
    Item.BorderColor := SceneColorTransparent;
    Item.BorderWidth := 0;
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawAreaItem);
  {$endif}

  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawAreaTessellate);
  {$endif}
  if HasFill then
    Item.Tessellate;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawAreaTessellate);
  {$endif}

  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawAreaLayer);
  {$endif}
  SceneClearSortKey(Key);
  Key[0] := AAreaData.AreaIndex;
  Key[1] := AAreaData.SubIndex;
  Item.SortKey := Key;

  Layer := FScene.GetBuiltinLayer(SceneLayerAreas);
  Layer.AddItemSorted(Item);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawAreaLayer);
  {$endif}
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawArea);
  {$endif}
end;

procedure TMapPainterOpenGL.OnTextLayoutHandler(out ALabel: TMapLabel;
  AProjection: TProjection; AParameter: TMapParameter; const AText: string;
  AFontSize, AObjectWidth: TReal; AEnableWrapping: Boolean;
  AContourLabel: Boolean);
var
  x, y, w, h, cw: TReal;
  sz: TSize;
  i: Integer;
  ws: WideString;
  ch: string;
begin
  LockFontEngine;
  try
    FLabelBitmap.FontHeight := Round(AFontSize);
    FLabelBitmap.FontAntialias := True;

    h := Round(AFontSize);
    x := 0;
    y := FLabelBitmap.FontVerticalAnchorOffset;
    w := 0;

    ws := UTF8ToUTF16(AText);
    if AContourLabel then
    begin
      SetLength(ALabel.Glyphs, Length(ws));
      for i := 1 to Length(ws) do
      begin
        ch := UTF8Encode(WideString(ws[i]));
        sz := FLabelBitmap.TextSize(ch);
        cw := sz.cx;
        if cw < 1 then
          cw := 1;

        ALabel.Glyphs[i - 1].Position.X := x;
        ALabel.Glyphs[i - 1].Position.Y := y;
        ALabel.Glyphs[i - 1].Width := cw;
        ALabel.Glyphs[i - 1].Height := h;
        ALabel.Glyphs[i - 1].TextChar := ws[i];

        w := w + cw;
        x := x + cw;
      end;
    end
    else
    begin
      w := FLabelBitmap.TextSize(AText).cx;
    end;
  finally
    UnlockFontEngine;
  end;

  ALabel.pLabel := nil;
  ALabel.Height := h;
  ALabel.Width := w;
  ALabel.FontSize := AFontSize;
  ALabel.Text := AText;
end;

procedure TMapPainterOpenGL.DrawWay(AStyleConfig: TStyleConfig;
  const AProjection: TProjection; const AParameter: TMapParameter;
  const AData: TWayData);
begin
  {$ifdef PROFILE_BUILD_SCENE}
  ProfEnter(pnDrawWay);
  {$endif}
  FCurrentWayRef.Assign(AData.Ref);
  SceneClearSortKey(FCurrentWaySortKey);
  FCurrentWaySortKey[0] := AData.SortGroup;
  FCurrentWaySortKey[1] := AData.Layer;
  FCurrentWaySortKey[2] := AData.LineStyle.ZIndex;
  FCurrentWaySortKey[3] := AData.LineStyle.Priority;
  FCurrentWaySortKey[4] := AData.WayPriority;
  FWaySubOrder := 0;
  try
    inherited DrawWay(AStyleConfig, AProjection, AParameter, AData);
  finally
    FCurrentWayRef.Invalidate();
  end;
  {$ifdef PROFILE_BUILD_SCENE}
  ProfLeave(pnDrawWay);
  {$endif}
end;

function TMapPainterOpenGL.DrawMap(AProjection: TProjection;
  AParameter: TMapParameter; AData: TMapData): Boolean;
var
  WR: TSceneRect;
  CX, CY: TReal;
begin
  EnterCriticalSection(FMutex);
  try
    if FFontSize = 0 then
      SetFont(AProjection, AParameter, AParameter.FontSize);

    Result := inherited DrawMap(AProjection, AParameter, AData);

    if Result then
    begin
      WR.X := 0;
      WR.Y := 0;
      WR.Width := AProjection.Width;
      WR.Height := AProjection.Height;
      FScene.WorldBounds := WR;

      if AProjection.IsWorld then
      begin
        if FViewportWidth <= 0 then
          FViewportWidth := Max(1, AProjection.Width);
        if FViewportHeight <= 0 then
          FViewportHeight := Max(1, AProjection.Height);

        CX := AProjection.Width / 2.0;
        CY := AProjection.Height / 2.0;
        if FCenterValid then
          AProjection.GeoToPixel(GeoCoord(FCenterLat, FCenterLon), CX, CY);
        FScene.CenterCamera(CX, CY, FViewportWidth, FViewportHeight);
      end
      else
      begin
        if FViewportWidth <= 0 then
          FViewportWidth := Max(1, AProjection.Width div OpenGLBuildScale);
        if FViewportHeight <= 0 then
          FViewportHeight := Max(1, AProjection.Height div OpenGLBuildScale);

        FScene.ResetCamera(FViewportWidth, FViewportHeight);
      end;
    end;
  finally
    LeaveCriticalSection(FMutex);
  end;
end;

end.
