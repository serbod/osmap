(*
  OsMap components for offline rendering and routing functionalities
  based on OpenStreetMap data

  Copyright (C) 2026  Sergey Bodrov

  OpenGL scene with objects

* TSceneCamera - transforms world coordinates to screen coordinates
* TScenePolygonItem - area
* TSceneLineItem - way
* TSceneTextItem - normal text
* TSceneGlyphItem - rotated text character
* TSceneLayer - collection of items (areas, ways, symbols)

*)
unit OsMapSceneOpenGL;

{$ifdef FPC}
{$mode objfpc}{$H+}
{$endif}

interface

uses
  Classes, SysUtils, Math, Types,
  gl,
  BGRABitmap, BGRABitmapTypes,
  OsMapTypes, OsMapStyles, OsMapEarCut;

const
  SceneLayerBackground  = 'background';
  SceneLayerAreas       = 'areas';
  SceneLayerWays        = 'ways';
  SceneLayerDecorations = 'decorations';
  SceneLayerSymbols     = 'symbols';
  SceneLayerLabels      = 'labels';
  SceneLayerOverlays    = 'overlays';

  SceneLayerBackgroundZ  = -1000;
  SceneLayerAreasZ       = -500;
  SceneLayerWaysZ        = 0;
  SceneLayerDecorationsZ = 100;
  SceneLayerSymbolsZ     = 200;
  SceneLayerLabelsZ      = 300;
  SceneLayerOverlaysZ    = 400;

  SceneDefaultFontName = 'Tahoma';
  SceneMiterLimit = 4.0;

  { GL_CLAMP_TO_EDGE is absent in gl.pp }
  SceneGLClampToEdge = $812F;

type
  { Scene item color in RGBA bytes }
  TSceneColor = packed record
    R, G, B, A: Byte;
  end;

  { Deterministic paint order key. Items with smaller keys are drawn first.
    Equal keys preserve insertion order. }
  TSceneSortKey = array[0..7] of Int64;

  { Point in scene world coordinates (built map pixels) }
  TScenePoint = record
    X, Y: TReal;
  end;

  TScenePointArray = array of TScenePoint;
  TScenePointArrayArray = array of TScenePointArray;
  TSceneRealArray = array of TReal;

  { Rectangle in scene world coordinates }
  TSceneRect = record
    X, Y, Width, Height: TReal;
  end;

  TSceneTextVertex = packed record
    X, Y: Single;
    R, G, B, A: Byte;
  end;
  PSceneTextVertex = ^TSceneTextVertex;

const
  SceneColorTransparent: TSceneColor = (R: 0; G: 0; B: 0; A: 0);
  SceneColorWhite: TSceneColor = (R: 255; G: 255; B: 255; A: 255);
  SceneColorBlack: TSceneColor = (R: 0; G: 0; B: 0; A: 255);

function SceneColor(AR, AG, AB, AA: Byte): TSceneColor;
function SceneColorFromMap(const AColor: TMapColor): TSceneColor;
procedure SceneClearSortKey(out AKey: TSceneSortKey);
function SceneCompareSortKey(const A, B: TSceneSortKey): Integer;

{ Triangulate polygon with holes using Earcut. }
function SceneTessellatePolygon(const AOuterRing: TScenePointArray;
  const AHoles: TScenePointArrayArray;
  out ATriangles: TScenePointArray): Boolean;

type
  { TSceneCamera }
  { Camera transforms world coordinates to screen coordinates:
      screen = (world - Camera.X/Y) * Zoom }
  TSceneCamera = class
  private
    FX: TReal;
    FY: TReal;
    FZoom: TReal;
    procedure SetZoom(AValue: TReal);
  public
    constructor Create;

    { Center viewport on world bounds center with Zoom = 1 }
    procedure ResetForWorld(AWorldWidth, AWorldHeight: TReal;
      AViewWidth, AViewHeight: TReal);
    { Move view by screen pixel delta (drag image right/down) }
    procedure Pan(ADeltaScreenX, ADeltaScreenY: TReal);
    { Zoom around screen point (cursor) }
    procedure ZoomAt(AScreenX, AScreenY, AFactor: TReal);
    procedure WorldToScreen(AX, AY: TReal; out AScreenX, AScreenY: TReal);
    procedure ScreenToWorld(AScreenX, AScreenY: TReal;
      out AWorldX, AWorldY: TReal);

    property X: TReal read FX write FX;
    property Y: TReal read FY write FY;
    property Zoom: TReal read FZoom write SetZoom;
  end;

  { TSceneItem }
  TSceneItem = class
  public
    Ref: TObjectFileRef;       // Reference to map object, if item built from map data
    SortKey: TSceneSortKey;    // Paint order key used by sorted insertion
    Visible: Boolean;
    Slot: Integer;             // Builder object slot, -1 if item not built by builder
    OwnerTag: Int64;           // Builder generation tag of the object that owns item
    BoundsValid: Boolean;
    MinX, MinY, MaxX, MaxY: TReal;

    constructor Create;
    destructor Destroy; override;
    procedure ResetBounds;
    procedure IncludePoint(AX, AY: TReal);
    procedure UpdateBounds; virtual;
  end;

  { TScenePolygonItem }
  TScenePolygonItem = class(TSceneItem)
  public
    OuterRing: TScenePointArray;
    Holes: TScenePointArrayArray;
    Triangles: TScenePointArray;
    HasFill: Boolean;
    FillColor: TSceneColor;
    HasBorder: Boolean;
    BorderColor: TSceneColor;
    BorderWidth: TReal;        // in scene pixels
    BorderDash: TSceneRealArray; // in multiples of BorderWidth

    constructor Create;
    procedure SetOuterRing(const APoints: array of TScenePoint);
    procedure AddHole(const APoints: array of TScenePoint);
    procedure Tessellate;
    procedure UpdateBounds; override;
  end;

  { TSceneLineItem }
  TSceneLineItem = class(TSceneItem)
  public
    Points: TScenePointArray;
    Closed: Boolean;
    Color: TSceneColor;
    Width: TReal;              // in scene pixels
    Dash: TSceneRealArray;     // in multiples of Width
    StartCap: TLineCapStyle;
    EndCap: TLineCapStyle;

    constructor Create;
    procedure UpdateBounds; override;
  end;

  { One filled/bordered shape of vector symbol. Coordinates are pixels relative
    to symbol center, so shape is scaled smoothly with camera zoom. }
  TSceneSymbolShape = record
    Outline: TScenePointArray;
    Triangles: TScenePointArray;
    HasFill: Boolean;
    FillColor: TSceneColor;
    HasBorder: Boolean;
    BorderColor: TSceneColor;
    BorderWidth: TReal;        // in scene pixels
  end;

  TSceneSymbolData = array of TSceneSymbolShape;

  { TSceneSymbolItem }
  TSceneSymbolItem = class(TSceneItem)
  public
    X, Y: TReal;               // symbol center in world coordinates
    Shapes: TSceneSymbolData;

    constructor Create;
    procedure UpdateBounds; override;
  end;

  { TSceneTextItem }
  TSceneTextItem = class(TSceneItem)
  public
    X, Y: TReal;               // left-top corner in world coordinates
    Text: string;              // UTF-8 text
    FontName: string;
    FontHeight: Integer;       // font height in scene pixels
    Width, Height: TReal;      // layout box in scene pixels
    Color: TSceneColor;
    Outline: Boolean;
    OutlineColor: TSceneColor;

    constructor Create;
    procedure UpdateBounds; override;
  end;

  { TSceneGlyphItem }
  TSceneGlyphItem = class(TSceneItem)
  public
    X, Y: TReal;               // glyph baseline position, quad is drawn above it
    TextChar: WideChar;
    TextUTF8: string;          // cached UTF-8 glyph text for texture lookup
    Width, Height: TReal;      // local unscaled box
    Angle: TReal;              // clockwise rotation in radians
    Color: TSceneColor;

    constructor Create;
    procedure UpdateBounds; override;
  end;

  { TSceneLayer }
  TSceneLayer = class
  private
    FName: string;
    FZOrder: Integer;
    FVisible: Boolean;
    FBuiltin: Boolean;
    FItems: TList;
    function GetCount: Integer;
    function GetItem(AIndex: Integer): TSceneItem;
  public
    constructor Create(const AName: string; AZOrder: Integer; ABuiltin: Boolean);
    destructor Destroy; override;

    function AddItem(AItem: TSceneItem): TSceneItem;
    { Insert item keeping ascending SortKey order; equal keys go after
      existing items (stable). }
    function AddItemSorted(AItem: TSceneItem): TSceneItem;
    function RemoveItem(AItem: TSceneItem): Boolean;
    function RemoveItemAt(AIndex: Integer): Boolean;
    { Remove items at ascending indices preserving order; frees removed items }
    function RemoveItems(const AIndices: array of Integer): Integer;
    procedure Clear;
    { Remove last item }
    function RemoveLast: Boolean;
    { Remove item at index and return it without freeing; caller takes ownership }
    function ExtractItem(AIndex: Integer): TSceneItem;

    function AddPolygon(const AOuterRing: array of TScenePoint): TScenePolygonItem;
    function AddLine(const APoints: array of TScenePoint;
      const AColor: TSceneColor; AWidth: TReal;
      const ADash: array of TReal;
      AStartCap, AEndCap: TLineCapStyle): TSceneLineItem; overload;
    function AddLine(const APoints: array of TScenePoint;
      const AColor: TSceneColor; AWidth: TReal): TSceneLineItem; overload;
    function AddText(AX, AY: TReal; const AText: string; AFontHeight: Integer;
      const AColor: TSceneColor; AOutline: Boolean = False): TSceneTextItem; overload;
    function AddText(AX, AY: TReal; const AText: string; AFontHeight: Integer;
      const AColor: TSceneColor; AWidth, AHeight: TReal;
      AOutline: Boolean; const AOutlineColor: TSceneColor): TSceneTextItem; overload;
    function AddGlyph(AX, AY: TReal; ATextChar: WideChar;
      AWidth, AHeight, AAngle: TReal; const AColor: TSceneColor): TSceneGlyphItem;
    function AddSymbol(AX, AY: TReal; const AShapes: TSceneSymbolData): TSceneSymbolItem;

    property Name: string read FName;
    property ZOrder: Integer read FZOrder;
    property Visible: Boolean read FVisible write FVisible;
    property Builtin: Boolean read FBuiltin;
    property Count: Integer read GetCount;
    property Items[AIndex: Integer]: TSceneItem read GetItem;
  end;

  TScene = class;
  TSceneTextureCache = class;
  TSceneRenderer = class;

  { TScene }
  { Retained scene: layers sorted by ZOrder and items in world coordinates.
    Built-in layers are cleared at each map build, user layers are persistent. }
  TScene = class
  private
    FLayers: TList;
    FCamera: TSceneCamera;
    FWorldBounds: TSceneRect;
    FFontName: string;
    FLastViewWidth: Integer;
    FLastViewHeight: Integer;
    FTextureCache: TSceneTextureCache;
    FRenderer: TSceneRenderer;
    FLevel: Integer;
    function GetLayerCount: Integer;
    function GetLayer(AIndex: Integer): TSceneLayer;
    procedure InsertLayerSorted(ALayer: TSceneLayer);
  public
    constructor Create;
    destructor Destroy; override;

    { Layers }
    function AddLayer(const AName: string; AZOrder: Integer): TSceneLayer;
    function FindLayer(const AName: string): TSceneLayer;
    function FindLayerByZOrder(AZOrder: Integer): TSceneLayer;
    function GetBuiltinLayer(const AName: string): TSceneLayer;
    function RemoveLayer(ALayer: TSceneLayer): Boolean;
    function RemoveLayerByName(const AName: string): Boolean;
    { Clear built-in layers only, ensure they exist and are sorted }
    procedure BeginMapBuild;
    { Clear built-in layers and set up scene for whole-world coordinates of
      given magnification level. WorldBounds becomes (0,0,AWorldSize,AWorldSize). }
    procedure BeginWorldLevel(ALevel: Integer; AWorldSize: TReal);
    { Clear built-in map layers, keep background layer (and user layers) }
    procedure ClearMapLayers;
    function TotalItemCount: Integer;

    { Runtime object visibility and removal by map object reference }
    function HideObject(const ARef: TObjectFileRef): Integer;
    function ShowObject(const ARef: TObjectFileRef): Integer;
    function RemoveObject(const ARef: TObjectFileRef): Integer;

    { Reset camera to world bounds center with zoom 1 }
    procedure ResetCamera(AViewWidth, AViewHeight: TReal);
    { Center viewport on given world point with zoom 1 }
    procedure CenterCamera(AWorldX, AWorldY, AViewWidth, AViewHeight: TReal);
    { Render scene with current camera, requires current OpenGL context }
    procedure Render(AWidth, AHeight: Integer);
    { Free GL textures, requires current OpenGL context. Destructor doesn't call GL. }
    procedure ReleaseGLResources;
    { Same as ReleaseGLResources, kept for API compatibility }
    procedure ClearTextureCache;

    property Camera: TSceneCamera read FCamera;
    property WorldBounds: TSceneRect read FWorldBounds write FWorldBounds;
    { Map magnification level of the scene, -1 if not set }
    property Level: Integer read FLevel write FLevel;
    property FontName: string read FFontName write FFontName;
    property LayerCount: Integer read GetLayerCount;
    property Layers[AIndex: Integer]: TSceneLayer read GetLayer;
    property TextureCache: TSceneTextureCache read FTextureCache;
    property LastViewWidth: Integer read FLastViewWidth;
    property LastViewHeight: Integer read FLastViewHeight;
  end;

  { Cached text texture }
  TSceneTextTexture = record
    TextureID: GLuint;
    Width, Height: Integer;    // image size in pixels
    UMax, VMax: Single;        // texture coordinates for image size (POT correction)
  end;
  PSceneTextTexture = ^TSceneTextTexture;

  { TSceneTextureCache }
  { Text is rendered by BGRABitmap to luminance+alpha texture. Lazy GL upload
    is done on render thread. Destructor never calls OpenGL functions. }
  TSceneTextureCache = class
  private
    FEntries: TStringList;
    FBitmap: TBGRABitmap;
    procedure ClearEntries;
  public
    constructor Create;
    destructor Destroy; override;
    function GetTexture(const AFontName: string; AFontHeight: Integer;
      const AText: string; out AEntry: TSceneTextTexture): Boolean;
    function Count: Integer;
    procedure ReleaseGLResources;
  end;

  { TSceneRenderer }
  { Simple legacy OpenGL 1.1 renderer with vertex arrays for geometry batches
    and glBegin/glEnd quads for textured labels. }
  TSceneRenderer = class
  private
    FScene: TScene;
    FWidth, FHeight: Integer;
    FVerts: array of TSceneTextVertex;
    FVertCount: Integer;
    FCamX, FCamY, FCamZoom: TReal;
    FViewMinX, FViewMinY, FViewMaxX, FViewMaxY: TReal;
    // reusable scratch buffers to avoid per-frame dynamic array allocations
    FScreenPts: TScenePointArray;
    FPts, FLeftPts, FRightPts: TScenePointArray;
    FPath, FSub: TScenePointArray;
    FCum: TSceneRealArray;

    procedure EnsureSpace(ACount: Integer); inline;
    procedure AddVertex(AX, AY: TReal; const AColor: TSceneColor); inline;
    procedure AddTriangle(const AP1, AP2, AP3: TScenePoint;
      const AColor: TSceneColor); inline;
    procedure AddQuad(const AP1, AP2, AP3, AP4: TScenePoint;
      const AColor: TSceneColor);
    procedure Flush;
    procedure AddCircle(AX, AY, ARadius: TReal; const AColor: TSceneColor;
      ASegments: Integer = 16);
    procedure AddCap(const ACenter, ANormal, AOutward: TScenePoint;
      AHalfWidth: TReal; const AColor: TSceneColor; ACap: TLineCapStyle);
    procedure StrokeScreenPath(const APoints: array of TScenePoint;
      AClosed: Boolean; AHalfWidth: TReal; const AColor: TSceneColor;
      AStartCap, AEndCap: TLineCapStyle);
    procedure StrokeDashedScreenPath(const APoints: TScenePointArray;
      AClosed: Boolean; AWidth: TReal; const ADash: TSceneRealArray;
      const AColor: TSceneColor; AStartCap, AEndCap: TLineCapStyle);
    procedure StrokeScreenPolyline(const APoints: TScenePointArray;
      AClosed: Boolean; AWidth: TReal; const ADash: TSceneRealArray;
      const AColor: TSceneColor; AStartCap, AEndCap: TLineCapStyle);
    procedure WorldPointsToScreen(const APoints: TScenePointArray);
    function IsVisibleRect(AX1, AY1, AX2, AY2: TReal): Boolean;
    function IsVisibleBounds(AItem: TSceneItem): Boolean;

    procedure RenderPolygon(AItem: TScenePolygonItem);
    procedure RenderLine(AItem: TSceneLineItem);
    procedure RenderSymbol(AItem: TSceneSymbolItem);
    procedure RenderText(AItem: TSceneTextItem);
    procedure RenderGlyph(AItem: TSceneGlyphItem);
    procedure RenderItem(AItem: TSceneItem);
    procedure DrawTexturedQuad(AX, AY, AWidth, AHeight: TReal;
      const AEntry: TSceneTextTexture; const AColor: TSceneColor);
    procedure DrawRotatedTexturedQuad(const AEntry: TSceneTextTexture;
      AX, AY, AWidth, AHeight, AAngle: TReal; const AColor: TSceneColor);
  public
    constructor Create(AScene: TScene);
    procedure Render(AWidth, AHeight: Integer);
  end;

  { Global lock serializing text measurement/rendering calls (BGRABitmap/FreeType).
    Map geometry preparation runs in a background thread and measures text labels,
    while the main thread renders text textures for the scene. }

procedure LockFontEngine;
procedure UnlockFontEngine;

implementation

uses OsMapProfile;

{$macro on}
{$ifdef Windows}
  {$define scneglext:=stdcall}
{$else}
  {$define scneglext:=cdecl}
{$endif}

var
  GFontEngineLock: TRTLCriticalSection;

procedure LockFontEngine;
begin
  EnterCriticalSection(GFontEngineLock);
end;

procedure UnlockFontEngine;
begin
  LeaveCriticalSection(GFontEngineLock);
end;

function SceneColor(AR, AG, AB, AA: Byte): TSceneColor;
begin
  Result.R := AR;
  Result.G := AG;
  Result.B := AB;
  Result.A := AA;
end;

procedure SceneClearSortKey(out AKey: TSceneSortKey);
var
  i: Integer;
begin
  for i := 0 to High(AKey) do
    AKey[i] := 0;
end;

function SceneCompareSortKey(const A, B: TSceneSortKey): Integer;
var
  i: Integer;
begin
  for i := 0 to High(TSceneSortKey) do
  begin
    if A[i] < B[i] then
      Exit(-1)
    else if A[i] > B[i] then
      Exit(1);
  end;
  Result := 0;
end;

function SceneColorFromMap(const AColor: TMapColor): TSceneColor;
var
  R, G, B, A: Byte;
begin
  AColor.ToBytes(R, G, B, A);
  Result.R := R;
  Result.G := G;
  Result.B := B;
  Result.A := A;
end;

function SceneTessellatePolygon(const AOuterRing: TScenePointArray;
  const AHoles: TScenePointArrayArray;
  out ATriangles: TScenePointArray): Boolean;
var
  Points: TScenePointArray;
  Data: array of Double;
  HoleIndices: array of Integer;
  TriIndices: TEarCutIntArray;
  i, j, k, OuterCount, RingCount, TotalPts, HoleCount: Integer;

  function PointEquals(const A, B: TScenePoint): Boolean; inline;
  begin
    Result := (Abs(A.X - B.X) < 1e-9) and (Abs(A.Y - B.Y) < 1e-9);
  end;

  procedure CountRing(const ARing: TScenePointArray; out ACount: Integer);
  begin
    ACount := Length(ARing);
    if (ACount > 1) and PointEquals(ARing[0], ARing[ACount - 1]) then
      Dec(ACount);
  end;

  procedure AddPoints(const ARing: TScenePointArray; ACount: Integer);
  var
    m: Integer;
  begin
    for m := 0 to ACount - 1 do
    begin
      Points[TotalPts] := ARing[m];
      Data[TotalPts * 2] := ARing[m].X;
      Data[TotalPts * 2 + 1] := ARing[m].Y;
      Inc(TotalPts);
    end;
  end;

begin
  Result := False;
  SetLength(ATriangles, 0);

  CountRing(AOuterRing, OuterCount);
  if OuterCount < 3 then
    Exit;

  TotalPts := OuterCount;
  HoleCount := 0;
  for j := 0 to Length(AHoles) - 1 do
  begin
    CountRing(AHoles[j], RingCount);
    if RingCount >= 3 then
    begin
      Inc(TotalPts, RingCount);
      Inc(HoleCount);
    end;
  end;

  SetLength(Points, TotalPts);
  SetLength(Data, TotalPts * 2);
  SetLength(HoleIndices, HoleCount);

  TotalPts := 0;
  AddPoints(AOuterRing, OuterCount);

  k := 0;
  for j := 0 to Length(AHoles) - 1 do
  begin
    CountRing(AHoles[j], RingCount);
    if RingCount >= 3 then
    begin
      HoleIndices[k] := TotalPts;
      Inc(k);
      AddPoints(AHoles[j], RingCount);
    end;
  end;

  TriIndices := EarCut(Data, HoleIndices);
  if Length(TriIndices) < 3 then
    Exit;

  SetLength(ATriangles, Length(TriIndices));
  for i := 0 to Length(TriIndices) - 1 do
    ATriangles[i] := Points[TriIndices[i]];
  Result := True;
end;

{ TSceneColor / TLineCap helpers }

{ TSceneCamera }

constructor TSceneCamera.Create;
begin
  inherited Create;
  FX := 0;
  FY := 0;
  FZoom := 1.0;
end;

procedure TSceneCamera.SetZoom(AValue: TReal);
begin
  if AValue < 0.01 then
    AValue := 0.01
  else if AValue > 100.0 then
    AValue := 100.0;
  FZoom := AValue;
end;

procedure TSceneCamera.ResetForWorld(AWorldWidth, AWorldHeight: TReal;
  AViewWidth, AViewHeight: TReal);
begin
  FZoom := 1.0;
  FX := (AWorldWidth - AViewWidth) / 2.0;
  FY := (AWorldHeight - AViewHeight) / 2.0;
end;

procedure TSceneCamera.Pan(ADeltaScreenX, ADeltaScreenY: TReal);
begin
  FX := FX - ADeltaScreenX / FZoom;
  FY := FY - ADeltaScreenY / FZoom;
end;

procedure TSceneCamera.ZoomAt(AScreenX, AScreenY, AFactor: TReal);
var
  WorldX, WorldY: TReal;
begin
  if AFactor <= 0 then
    Exit;
  ScreenToWorld(AScreenX, AScreenY, WorldX, WorldY);
  Zoom := FZoom * AFactor;
  FX := WorldX - AScreenX / FZoom;
  FY := WorldY - AScreenY / FZoom;
end;

procedure TSceneCamera.WorldToScreen(AX, AY: TReal;
  out AScreenX, AScreenY: TReal);
begin
  AScreenX := (AX - FX) * FZoom;
  AScreenY := (AY - FY) * FZoom;
end;

procedure TSceneCamera.ScreenToWorld(AScreenX, AScreenY: TReal;
  out AWorldX, AWorldY: TReal);
begin
  AWorldX := FX + AScreenX / FZoom;
  AWorldY := FY + AScreenY / FZoom;
end;

{ TSceneItem }

constructor TSceneItem.Create;
begin
  inherited Create;
  Ref.Invalidate();
  SceneClearSortKey(SortKey);
  Visible := True;
  Slot := -1;
  OwnerTag := 0;
  BoundsValid := False;
  MinX := 0;
  MinY := 0;
  MaxX := 0;
  MaxY := 0;
  {$ifdef PROFILE_BUILD_SCENE}
  if Self is TScenePolygonItem then
    ProfObjCreated(okScenePolygonItem)
  else if Self is TSceneLineItem then
    ProfObjCreated(okSceneLineItem)
  else if Self is TSceneSymbolItem then
    ProfObjCreated(okSceneSymbolItem)
  else if Self is TSceneTextItem then
    ProfObjCreated(okSceneTextItem)
  else if Self is TSceneGlyphItem then
    ProfObjCreated(okSceneGlyphItem);
  {$endif}
end;

destructor TSceneItem.Destroy;
begin
  {$ifdef PROFILE_BUILD_SCENE}
  if Self is TScenePolygonItem then
    ProfObjDestroyed(okScenePolygonItem)
  else if Self is TSceneLineItem then
    ProfObjDestroyed(okSceneLineItem)
  else if Self is TSceneSymbolItem then
    ProfObjDestroyed(okSceneSymbolItem)
  else if Self is TSceneTextItem then
    ProfObjDestroyed(okSceneTextItem)
  else if Self is TSceneGlyphItem then
    ProfObjDestroyed(okSceneGlyphItem);
  {$endif}
  inherited Destroy;
end;

procedure TSceneItem.ResetBounds;
begin
  BoundsValid := False;
  MinX := 0;
  MinY := 0;
  MaxX := 0;
  MaxY := 0;
end;

procedure TSceneItem.IncludePoint(AX, AY: TReal);
begin
  if not BoundsValid then
  begin
    MinX := AX;
    MaxX := AX;
    MinY := AY;
    MaxY := AY;
    BoundsValid := True;
  end
  else
  begin
    if AX < MinX then MinX := AX;
    if AX > MaxX then MaxX := AX;
    if AY < MinY then MinY := AY;
    if AY > MaxY then MaxY := AY;
  end;
end;

procedure TSceneItem.UpdateBounds;
begin
  ResetBounds;
end;

{ TScenePolygonItem }

constructor TScenePolygonItem.Create;
begin
  inherited Create;
  HasFill := False;
  FillColor := SceneColorTransparent;
  HasBorder := False;
  BorderColor := SceneColorTransparent;
  BorderWidth := 0;
end;

procedure TScenePolygonItem.SetOuterRing(const APoints: array of TScenePoint);
var
  i: Integer;
begin
  SetLength(OuterRing, Length(APoints));
  for i := 0 to Length(APoints) - 1 do
    OuterRing[i] := APoints[i];
  {$ifdef PROFILE_BUILD_SCENE}
  ProfGeomAdd(gkPolyOuterRings);
  ProfGeomAdd(gkPolyOuterPoints, Length(APoints));
  {$endif}
  UpdateBounds;
end;

procedure TScenePolygonItem.AddHole(const APoints: array of TScenePoint);
var
  i, n: Integer;
begin
  n := Length(Holes);
  SetLength(Holes, n + 1);
  SetLength(Holes[n], Length(APoints));
  for i := 0 to Length(APoints) - 1 do
    Holes[n][i] := APoints[i];
  {$ifdef PROFILE_BUILD_SCENE}
  ProfGeomAdd(gkPolyHoleRings);
  ProfGeomAdd(gkPolyHolePoints, Length(APoints));
  {$endif}
  UpdateBounds;
end;

procedure TScenePolygonItem.Tessellate;
begin
  SceneTessellatePolygon(OuterRing, Holes, Triangles);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfGeomAdd(gkPolyTriangles, Length(Triangles) div 3);
  {$endif}
end;

procedure TScenePolygonItem.UpdateBounds;
var
  i, j: Integer;
begin
  ResetBounds;
  for i := 0 to Length(OuterRing) - 1 do
    IncludePoint(OuterRing[i].X, OuterRing[i].Y);
  for j := 0 to Length(Holes) - 1 do
    for i := 0 to Length(Holes[j]) - 1 do
      IncludePoint(Holes[j][i].X, Holes[j][i].Y);
end;

{ TSceneLineItem }

constructor TSceneLineItem.Create;
begin
  inherited Create;
  Closed := False;
  Color := SceneColorBlack;
  Width := 1.0;
  StartCap := capButt;
  EndCap := capButt;
end;

procedure TSceneLineItem.UpdateBounds;
var
  i: Integer;
begin
  ResetBounds;
  for i := 0 to Length(Points) - 1 do
    IncludePoint(Points[i].X, Points[i].Y);
  {$ifdef PROFILE_BUILD_SCENE}
  ProfGeomAdd(gkLinePoints, Length(Points));
  {$endif}
end;

{ TSceneSymbolItem }

constructor TSceneSymbolItem.Create;
begin
  inherited Create;
  X := 0;
  Y := 0;
end;

procedure TSceneSymbolItem.UpdateBounds;
var
  i, j: Integer;
  Shape: TSceneSymbolShape;
begin
  ResetBounds;
  for i := 0 to Length(Shapes) - 1 do
  begin
    Shape := Shapes[i];
    for j := 0 to Length(Shape.Outline) - 1 do
      IncludePoint(X + Shape.Outline[j].X, Y + Shape.Outline[j].Y);
  end;
end;

{ TSceneTextItem }

constructor TSceneTextItem.Create;
begin
  inherited Create;
  X := 0;
  Y := 0;
  FontHeight := 10;
  Width := 0;
  Height := 10;
  Color := SceneColorBlack;
  Outline := False;
  OutlineColor := SceneColorWhite;
end;

procedure TSceneTextItem.UpdateBounds;
begin
  ResetBounds;
  IncludePoint(X, Y);
  IncludePoint(X + Width, Y + Height);
end;

{ TSceneGlyphItem }

constructor TSceneGlyphItem.Create;
begin
  inherited Create;
  X := 0;
  Y := 0;
  TextChar := #0;
  TextUTF8 := '';
  Width := 1;
  Height := 1;
  Angle := 0;
  Color := SceneColorBlack;
end;

procedure TSceneGlyphItem.UpdateBounds;
var
  CosA, SinA, X1, Y1: TReal;

  procedure AddCorner(ALocalX, ALocalY: TReal);
  begin
    X1 := X + ALocalX * CosA - ALocalY * SinA;
    Y1 := Y + ALocalX * SinA + ALocalY * CosA;
    IncludePoint(X1, Y1);
  end;

begin
  ResetBounds;
  CosA := Cos(Angle);
  SinA := Sin(Angle);
  // glyph position is the text baseline, the quad is placed above it
  AddCorner(0, -Height);
  AddCorner(Width, -Height);
  AddCorner(Width, 0);
  AddCorner(0, 0);
end;

{ TSceneLayer }

constructor TSceneLayer.Create(const AName: string; AZOrder: Integer;
  ABuiltin: Boolean);
begin
  inherited Create;
  FName := AName;
  FZOrder := AZOrder;
  FVisible := True;
  FBuiltin := ABuiltin;
  FItems := TList.Create;
end;

destructor TSceneLayer.Destroy;
begin
  Clear;
  FreeAndNil(FItems);
  inherited Destroy;
end;

function TSceneLayer.GetCount: Integer;
begin
  Result := FItems.Count;
end;

function TSceneLayer.GetItem(AIndex: Integer): TSceneItem;
begin
  Result := TSceneItem(FItems[AIndex]);
end;

function TSceneLayer.AddItem(AItem: TSceneItem): TSceneItem;
begin
  FItems.Add(AItem);
  Result := AItem;
end;

function TSceneLayer.AddItemSorted(AItem: TSceneItem): TSceneItem;
var
  Lo, Hi, Mid, Cmp, n: Integer;
begin
  n := FItems.Count;
  Lo := 0;
  Hi := n;
  // Upper bound: equal keys are inserted after existing items (stable)
  while Lo < Hi do
  begin
    Mid := (Lo + Hi) div 2;
    Cmp := SceneCompareSortKey(TSceneItem(FItems[Mid]).SortKey, AItem.SortKey);
    if Cmp <= 0 then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  FItems.Insert(Lo, AItem);
  Result := AItem;
end;

function TSceneLayer.RemoveItemAt(AIndex: Integer): Boolean;
var
  Item: TSceneItem;
begin
  Result := False;
  if (AIndex < 0) or (AIndex >= FItems.Count) then
    Exit;
  Item := TSceneItem(FItems[AIndex]);
  FItems.Delete(AIndex);
  Item.Free;
  Result := True;
end;

function TSceneLayer.RemoveItem(AItem: TSceneItem): Boolean;
var
  Idx: Integer;
begin
  Idx := FItems.IndexOf(AItem);
  Result := RemoveItemAt(Idx);
end;

function TSceneLayer.RemoveItems(const AIndices: array of Integer): Integer;
var
  i, n, k: Integer;
begin
  Result := 0;
  n := FItems.Count;
  if (Length(AIndices) = 0) or (n = 0) then
    Exit;
  k := 0;
  for i := 0 to n - 1 do
  begin
    if (k < Length(AIndices)) and (AIndices[k] = i) then
    begin
      TSceneItem(FItems[i]).Free;
      Inc(k);
      Inc(Result);
    end
    else if Result > 0 then
      FItems[i - Result] := FItems[i];
  end;
  if Result > 0 then
    FItems.Count := n - Result;
end;

function TSceneLayer.RemoveLast: Boolean;
begin
  Result := RemoveItemAt(FItems.Count - 1);
end;

function TSceneLayer.ExtractItem(AIndex: Integer): TSceneItem;
begin
  Result := nil;
  if (AIndex < 0) or (AIndex >= FItems.Count) then
    Exit;
  Result := TSceneItem(FItems[AIndex]);
  FItems.Delete(AIndex);
end;

procedure TSceneLayer.Clear;
var
  i: Integer;
begin
  for i := FItems.Count - 1 downto 0 do
    TSceneItem(FItems[i]).Free;
  FItems.Clear;
end;

function TSceneLayer.AddPolygon(
  const AOuterRing: array of TScenePoint): TScenePolygonItem;
begin
  Result := TScenePolygonItem.Create;
  Result.SetOuterRing(AOuterRing);
  AddItem(Result);
end;

function TSceneLayer.AddLine(const APoints: array of TScenePoint;
  const AColor: TSceneColor; AWidth: TReal; const ADash: array of TReal;
  AStartCap, AEndCap: TLineCapStyle): TSceneLineItem;
var
  i: Integer;
begin
  Result := TSceneLineItem.Create;
  SetLength(Result.Points, Length(APoints));
  for i := 0 to Length(APoints) - 1 do
    Result.Points[i] := APoints[i];
  SetLength(Result.Dash, Length(ADash));
  for i := 0 to Length(ADash) - 1 do
    Result.Dash[i] := ADash[i];
  Result.Color := AColor;
  Result.Width := AWidth;
  Result.StartCap := AStartCap;
  Result.EndCap := AEndCap;
  Result.UpdateBounds;
  AddItem(Result);
end;

function TSceneLayer.AddLine(const APoints: array of TScenePoint;
  const AColor: TSceneColor; AWidth: TReal): TSceneLineItem;
var
  EmptyDash: array of TReal;
begin
  SetLength(EmptyDash, 0);
  Result := AddLine(APoints, AColor, AWidth, EmptyDash, capButt, capButt);
end;

function TSceneLayer.AddText(AX, AY: TReal; const AText: string;
  AFontHeight: Integer; const AColor: TSceneColor;
  AOutline: Boolean): TSceneTextItem;
begin
  Result := AddText(AX, AY, AText, AFontHeight, AColor, 0, AFontHeight,
    AOutline, SceneColorWhite);
end;

function TSceneLayer.AddText(AX, AY: TReal; const AText: string;
  AFontHeight: Integer; const AColor: TSceneColor; AWidth, AHeight: TReal;
  AOutline: Boolean; const AOutlineColor: TSceneColor): TSceneTextItem;
begin
  Result := TSceneTextItem.Create;
  Result.X := AX;
  Result.Y := AY;
  Result.Text := AText;
  Result.FontHeight := AFontHeight;
  Result.Width := AWidth;
  Result.Height := AHeight;
  Result.Color := AColor;
  Result.Outline := AOutline;
  Result.OutlineColor := AOutlineColor;
  Result.UpdateBounds;
  AddItem(Result);
end;

function TSceneLayer.AddGlyph(AX, AY: TReal; ATextChar: WideChar;
  AWidth, AHeight, AAngle: TReal; const AColor: TSceneColor): TSceneGlyphItem;
begin
  Result := TSceneGlyphItem.Create;
  Result.X := AX;
  Result.Y := AY;
  Result.TextChar := ATextChar;
  Result.TextUTF8 := UTF8Encode(WideString(ATextChar));
  Result.Width := AWidth;
  Result.Height := AHeight;
  Result.Angle := AAngle;
  Result.Color := AColor;
  Result.UpdateBounds;
  AddItem(Result);
end;

function TSceneLayer.AddSymbol(AX, AY: TReal;
  const AShapes: TSceneSymbolData): TSceneSymbolItem;
var
  i: Integer;
begin
  Result := TSceneSymbolItem.Create;
  Result.X := AX;
  Result.Y := AY;
  SetLength(Result.Shapes, Length(AShapes));
  for i := 0 to Length(AShapes) - 1 do
    Result.Shapes[i] := AShapes[i];
  {$ifdef PROFILE_BUILD_SCENE}
  ProfGeomAdd(gkSymbolShapes, Length(AShapes));
  for i := 0 to Length(AShapes) - 1 do
  begin
    ProfGeomAdd(gkSymbolOutlinePoints, Length(AShapes[i].Outline));
    ProfGeomAdd(gkSymbolTriangles, Length(AShapes[i].Triangles) div 3);
  end;
  {$endif}
  Result.UpdateBounds;
  AddItem(Result);
end;

{ TScene }

constructor TScene.Create;
begin
  inherited Create;
  FLayers := TList.Create;
  FCamera := TSceneCamera.Create;
  FWorldBounds.X := 0;
  FWorldBounds.Y := 0;
  FWorldBounds.Width := 0;
  FWorldBounds.Height := 0;
  FFontName := SceneDefaultFontName;
  FLastViewWidth := 0;
  FLastViewHeight := 0;
  FLevel := -1;

  // create built-in layers
  AddLayer(SceneLayerBackground, SceneLayerBackgroundZ).FBuiltin := True;
  AddLayer(SceneLayerAreas, SceneLayerAreasZ).FBuiltin := True;
  AddLayer(SceneLayerWays, SceneLayerWaysZ).FBuiltin := True;
  AddLayer(SceneLayerDecorations, SceneLayerDecorationsZ).FBuiltin := True;
  AddLayer(SceneLayerSymbols, SceneLayerSymbolsZ).FBuiltin := True;
  AddLayer(SceneLayerLabels, SceneLayerLabelsZ).FBuiltin := True;
  AddLayer(SceneLayerOverlays, SceneLayerOverlaysZ).FBuiltin := True;

  FTextureCache := TSceneTextureCache.Create;
  FRenderer := TSceneRenderer.Create(Self);
end;

destructor TScene.Destroy;
begin
  // GL resource release is caller responsibility (ReleaseGLResources)
  FreeAndNil(FRenderer);
  FreeAndNil(FTextureCache);
  FreeAndNil(FCamera);
  if Assigned(FLayers) then
  begin
    while FLayers.Count > 0 do
    begin
      TSceneLayer(FLayers[FLayers.Count - 1]).Free;
      FLayers.Delete(FLayers.Count - 1);
    end;
    FreeAndNil(FLayers);
  end;
  inherited Destroy;
end;

function TScene.GetLayerCount: Integer;
begin
  Result := FLayers.Count;
end;

function TScene.GetLayer(AIndex: Integer): TSceneLayer;
begin
  Result := TSceneLayer(FLayers[AIndex]);
end;

procedure TScene.InsertLayerSorted(ALayer: TSceneLayer);
var
  i: Integer;
begin
  i := 0;
  while (i < FLayers.Count) and
    (TSceneLayer(FLayers[i]).ZOrder <= ALayer.ZOrder) do
    Inc(i);
  FLayers.Insert(i, ALayer);
end;

function TScene.AddLayer(const AName: string; AZOrder: Integer): TSceneLayer;
begin
  Result := TSceneLayer.Create(AName, AZOrder, False);
  InsertLayerSorted(Result);
end;

function TScene.FindLayer(const AName: string): TSceneLayer;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to FLayers.Count - 1 do
    if TSceneLayer(FLayers[i]).Name = AName then
    begin
      Result := TSceneLayer(FLayers[i]);
      Exit;
    end;
end;

function TScene.FindLayerByZOrder(AZOrder: Integer): TSceneLayer;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to FLayers.Count - 1 do
    if TSceneLayer(FLayers[i]).ZOrder = AZOrder then
    begin
      Result := TSceneLayer(FLayers[i]);
      Exit;
    end;
end;

function TScene.GetBuiltinLayer(const AName: string): TSceneLayer;
var
  ZOrder: Integer;
begin
  Result := FindLayer(AName);
  if Assigned(Result) then
    Exit;

  if AName = SceneLayerBackground then
    ZOrder := SceneLayerBackgroundZ
  else if AName = SceneLayerAreas then
    ZOrder := SceneLayerAreasZ
  else if AName = SceneLayerWays then
    ZOrder := SceneLayerWaysZ
  else if AName = SceneLayerDecorations then
    ZOrder := SceneLayerDecorationsZ
  else if AName = SceneLayerSymbols then
    ZOrder := SceneLayerSymbolsZ
  else if AName = SceneLayerLabels then
    ZOrder := SceneLayerLabelsZ
  else if AName = SceneLayerOverlays then
    ZOrder := SceneLayerOverlaysZ
  else
    ZOrder := 0;

  Result := TSceneLayer.Create(AName, ZOrder, True);
  InsertLayerSorted(Result);
end;

function TScene.RemoveLayer(ALayer: TSceneLayer): Boolean;
begin
  Result := False;
  if not Assigned(ALayer) then
    Exit;
  if FLayers.Remove(ALayer) >= 0 then
  begin
    ALayer.Free;
    Result := True;
  end;
end;

function TScene.RemoveLayerByName(const AName: string): Boolean;
var
  Layer: TSceneLayer;
begin
  Layer := FindLayer(AName);
  Result := RemoveLayer(Layer);
end;

procedure TScene.BeginMapBuild;
begin
  GetBuiltinLayer(SceneLayerBackground).Clear;
  GetBuiltinLayer(SceneLayerAreas).Clear;
  GetBuiltinLayer(SceneLayerWays).Clear;
  GetBuiltinLayer(SceneLayerDecorations).Clear;
  GetBuiltinLayer(SceneLayerSymbols).Clear;
  GetBuiltinLayer(SceneLayerLabels).Clear;
  GetBuiltinLayer(SceneLayerOverlays).Clear;
end;

procedure TScene.BeginWorldLevel(ALevel: Integer; AWorldSize: TReal);
begin
  BeginMapBuild;
  FLevel := ALevel;
  FWorldBounds.X := 0;
  FWorldBounds.Y := 0;
  FWorldBounds.Width := AWorldSize;
  FWorldBounds.Height := AWorldSize;
end;

procedure TScene.ClearMapLayers;
begin
  GetBuiltinLayer(SceneLayerAreas).Clear;
  GetBuiltinLayer(SceneLayerWays).Clear;
  GetBuiltinLayer(SceneLayerDecorations).Clear;
  GetBuiltinLayer(SceneLayerSymbols).Clear;
  GetBuiltinLayer(SceneLayerLabels).Clear;
  GetBuiltinLayer(SceneLayerOverlays).Clear;
end;

function TScene.TotalItemCount: Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to FLayers.Count - 1 do
    Inc(Result, TSceneLayer(FLayers[i]).Count);
end;

function TScene.HideObject(const ARef: TObjectFileRef): Integer;
var
  i, j: Integer;
  Layer: TSceneLayer;
  Item: TSceneItem;
begin
  Result := 0;
  if not ARef.IsValid then
    Exit;
  for i := 0 to FLayers.Count - 1 do
  begin
    Layer := TSceneLayer(FLayers[i]);
    for j := 0 to Layer.Count - 1 do
    begin
      Item := Layer.Items[j];
      if Item.Ref.IsValid and Item.Ref.IsEqual(ARef) and Item.Visible then
      begin
        Item.Visible := False;
        Inc(Result);
      end;
    end;
  end;
end;

function TScene.ShowObject(const ARef: TObjectFileRef): Integer;
var
  i, j: Integer;
  Layer: TSceneLayer;
  Item: TSceneItem;
begin
  Result := 0;
  if not ARef.IsValid then
    Exit;
  for i := 0 to FLayers.Count - 1 do
  begin
    Layer := TSceneLayer(FLayers[i]);
    for j := 0 to Layer.Count - 1 do
    begin
      Item := Layer.Items[j];
      if Item.Ref.IsValid and Item.Ref.IsEqual(ARef) and (not Item.Visible) then
      begin
        Item.Visible := True;
        Inc(Result);
      end;
    end;
  end;
end;

function TScene.RemoveObject(const ARef: TObjectFileRef): Integer;
var
  i, j: Integer;
  Layer: TSceneLayer;
  Item: TSceneItem;
begin
  Result := 0;
  if not ARef.IsValid then
    Exit;
  for i := 0 to FLayers.Count - 1 do
  begin
    Layer := TSceneLayer(FLayers[i]);
    j := Layer.Count - 1;
    while j >= 0 do
    begin
      Item := Layer.Items[j];
      if Item.Ref.IsValid and Item.Ref.IsEqual(ARef) then
      begin
        Layer.RemoveItemAt(j);
        Inc(Result);
      end;
      Dec(j);
    end;
  end;
end;

procedure TScene.ResetCamera(AViewWidth, AViewHeight: TReal);
begin
  if AViewWidth <= 0 then
    AViewWidth := FLastViewWidth;
  if AViewHeight <= 0 then
    AViewHeight := FLastViewHeight;
  if AViewWidth <= 0 then
    AViewWidth := FWorldBounds.Width;
  if AViewHeight <= 0 then
    AViewHeight := FWorldBounds.Height;
  FCamera.ResetForWorld(FWorldBounds.Width, FWorldBounds.Height,
    AViewWidth, AViewHeight);
end;

procedure TScene.CenterCamera(AWorldX, AWorldY, AViewWidth, AViewHeight: TReal);
begin
  FCamera.SetZoom(1.0);
  FCamera.X := AWorldX - AViewWidth / 2.0;
  FCamera.Y := AWorldY - AViewHeight / 2.0;
end;

procedure TScene.Render(AWidth, AHeight: Integer);
begin
  if (AWidth <= 0) or (AHeight <= 0) then
    Exit;
  FLastViewWidth := AWidth;
  FLastViewHeight := AHeight;
  FRenderer.Render(AWidth, AHeight);
end;

procedure TScene.ReleaseGLResources;
begin
  if Assigned(FTextureCache) then
    FTextureCache.ReleaseGLResources;
end;

procedure TScene.ClearTextureCache;
begin
  if Assigned(FTextureCache) then
    FTextureCache.ReleaseGLResources;
end;

{ TSceneTextureCache }

constructor TSceneTextureCache.Create;
begin
  inherited Create;
  FEntries := TStringList.Create;
  FEntries.Sorted := True;
  FEntries.CaseSensitive := True;
  FEntries.Duplicates := dupError;
  FBitmap := TBGRABitmap.Create(1, 1);
end;

destructor TSceneTextureCache.Destroy;
begin
  ClearEntries;
  LockFontEngine;
  try
    FreeAndNil(FBitmap);
  finally
    UnlockFontEngine;
  end;
  FreeAndNil(FEntries);
  inherited Destroy;
end;

procedure TSceneTextureCache.ClearEntries;
var
  i: Integer;
begin
  if not Assigned(FEntries) then
    Exit;
  for i := 0 to FEntries.Count - 1 do
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfObjDestroyed(okSceneTextTexture);
    {$endif}
    Dispose(PSceneTextTexture(FEntries.Objects[i]));
  end;
  FEntries.Clear;
end;

function TSceneTextureCache.Count: Integer;
begin
  Result := FEntries.Count;
end;

function TSceneTextureCache.GetTexture(const AFontName: string;
  AFontHeight: Integer; const AText: string;
  out AEntry: TSceneTextTexture): Boolean;
var
  Key: string;
  Idx, W, H, POTW, POTH, x, y: Integer;
  Sz: TSize;
  Buf: array of Byte;
  Src: PBGRAPixel;
  Row: PByte;
  TexID: GLuint;
  Entry: PSceneTextTexture;
  FontH: Integer;
begin
  {$ifdef PROFILE_RENDER_SCENE}
  ProfEnter(pnGetTexture);
  {$endif}
  Result := False;
  FillChar(AEntry, SizeOf(AEntry), 0);
  FontH := Max(1, AFontHeight);
  Key := AFontName + '#' + IntToStr(FontH) + '#' + AText;
  Idx := FEntries.IndexOf(Key);
  if Idx >= 0 then
  begin
    AEntry := PSceneTextTexture(FEntries.Objects[Idx])^;
    Result := True;
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnGetTexture);
    {$endif}
    Exit;
  end;

  try
    LockFontEngine;
    try
      FBitmap.FontName := AFontName;
      FBitmap.FontFullHeight := FontH;
      FBitmap.FontAntialias := True;
      Sz := FBitmap.TextSize(AText);
      W := Max(1, Sz.cx);
      H := Max(1, FontH);

      FBitmap.SetSize(W, H);
      FBitmap.Fill(TBGRAPixel.New(0, 0, 0, 0));
      FBitmap.FontName := AFontName;
      FBitmap.FontFullHeight := FontH;
      FBitmap.FontAntialias := True;
      FBitmap.TextOut(0, 0, AText, TBGRAPixel.New(255, 255, 255, 255),
        taLeftJustify);

      POTW := 1;
      while POTW < W do
        POTW := POTW * 2;
      POTH := 1;
      while POTH < H do
        POTH := POTH * 2;
      // white luminance + alpha: 2 bytes per texel instead of RGBA
      SetLength(Buf, POTW * POTH * 2);
      FillChar(Buf[0], Length(Buf), 0);

      for y := 0 to H - 1 do
      begin
        Src := FBitmap.ScanLine[y];
        Row := @Buf[0];
        Inc(Row, y * POTW * 2);
        for x := 0 to W - 1 do
        begin
          Row^ := 255;
          Inc(Row);
          Row^ := Src^.alpha;
          Inc(Row);
          Inc(Src);
        end;
      end;
    finally
      UnlockFontEngine;
    end;

    TexID := 0;
    glGenTextures(1, @TexID);
    glBindTexture(GL_TEXTURE_2D, TexID);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, SceneGLClampToEdge);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, SceneGLClampToEdge);
    glTexEnvi(GL_TEXTURE_ENV, GL_TEXTURE_ENV_MODE, GL_MODULATE);
    glTexImage2D(GL_TEXTURE_2D, 0, GL_LUMINANCE_ALPHA, POTW, POTH, 0,
      GL_LUMINANCE_ALPHA, GL_UNSIGNED_BYTE, @Buf[0]);
    glBindTexture(GL_TEXTURE_2D, 0);

    New(Entry);
    Entry^.TextureID := TexID;
    Entry^.Width := W;
    Entry^.Height := H;
    Entry^.UMax := W / POTW;
    Entry^.VMax := H / POTH;
    FEntries.AddObject(Key, TObject(Entry));
    {$ifdef PROFILE_RENDER_SCENE}
    ProfObjCreated(okSceneTextTexture);
    ProfSample(atRenderTextureEntries, FEntries.Count);
    {$endif}
    AEntry := Entry^;
    Result := True;
  except
    Result := False;
  end;
  {$ifdef PROFILE_RENDER_SCENE}
  ProfLeave(pnGetTexture);
  {$endif}
end;

procedure TSceneTextureCache.ReleaseGLResources;
var
  IDs: array of GLuint;
  i: Integer;
begin
  if FEntries.Count > 0 then
  begin
    SetLength(IDs, FEntries.Count);
    for i := 0 to FEntries.Count - 1 do
      IDs[i] := PSceneTextTexture(FEntries.Objects[i])^.TextureID;
    glDeleteTextures(Length(IDs), @IDs[0]);
  end;
  ClearEntries;
end;

{ TSceneRenderer }

constructor TSceneRenderer.Create(AScene: TScene);
begin
  inherited Create;
  FScene := AScene;
  FWidth := 0;
  FHeight := 0;
  FVertCount := 0;
  FCamX := 0;
  FCamY := 0;
  FCamZoom := 1.0;
end;

procedure TSceneRenderer.EnsureSpace(ACount: Integer);
var
  NewCap: Integer;
begin
  if FVertCount + ACount > Length(FVerts) then
  begin
    NewCap := Length(FVerts) * 2;
    if NewCap < 256 then
      NewCap := 256;
    while NewCap < FVertCount + ACount do
      NewCap := NewCap * 2;
    SetLength(FVerts, NewCap);
    {$ifdef PROFILE_RENDER_SCENE}
    ProfSample(atRenderVertsCap, Length(FVerts));
    {$endif}
  end;
end;

procedure TSceneRenderer.AddVertex(AX, AY: TReal; const AColor: TSceneColor);
var
  V: PSceneTextVertex;
begin
  EnsureSpace(1);
  V := @FVerts[FVertCount];
  V^.X := AX;
  V^.Y := AY;
  V^.R := AColor.R;
  V^.G := AColor.G;
  V^.B := AColor.B;
  V^.A := AColor.A;
  Inc(FVertCount);
end;

procedure TSceneRenderer.AddTriangle(const AP1, AP2, AP3: TScenePoint;
  const AColor: TSceneColor);
begin
  EnsureSpace(3);
  AddVertex(AP1.X, AP1.Y, AColor);
  AddVertex(AP2.X, AP2.Y, AColor);
  AddVertex(AP3.X, AP3.Y, AColor);
end;

procedure TSceneRenderer.AddQuad(const AP1, AP2, AP3, AP4: TScenePoint;
  const AColor: TSceneColor);
begin
  AddTriangle(AP1, AP2, AP3, AColor);
  AddTriangle(AP1, AP3, AP4, AColor);
end;

procedure TSceneRenderer.Flush;
begin
  {$ifdef PROFILE_RENDER_SCENE}
  ProfEnter(pnFlush);
  {$endif}
  if FVertCount <= 0 then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnFlush);
    {$endif}
    Exit;
  end;
  glDisable(GL_TEXTURE_2D);
  glEnableClientState(GL_VERTEX_ARRAY);
  glEnableClientState(GL_COLOR_ARRAY);
  glVertexPointer(2, GL_FLOAT, SizeOf(TSceneTextVertex), @FVerts[0].X);
  glColorPointer(4, GL_UNSIGNED_BYTE, SizeOf(TSceneTextVertex), @FVerts[0].R);
  glDrawArrays(GL_TRIANGLES, 0, FVertCount);
  glDisableClientState(GL_COLOR_ARRAY);
  glDisableClientState(GL_VERTEX_ARRAY);
  FVertCount := 0;
  {$ifdef PROFILE_RENDER_SCENE}
  ProfLeave(pnFlush);
  {$endif}
end;

procedure TSceneRenderer.AddCircle(AX, AY, ARadius: TReal;
  const AColor: TSceneColor; ASegments: Integer);
var
  i: Integer;
  A1, A2, C: TScenePoint;
  Step: TReal;
begin
  if ARadius <= 0 then
    Exit;
  if ASegments < 4 then
    ASegments := 4;
  C.X := AX;
  C.Y := AY;
  Step := 2 * Pi / ASegments;
  A1.X := AX + ARadius;
  A1.Y := AY;
  for i := 1 to ASegments do
  begin
    A2.X := AX + Cos(i * Step) * ARadius;
    A2.Y := AY + Sin(i * Step) * ARadius;
    AddTriangle(C, A1, A2, AColor);
    A1 := A2;
  end;
end;

procedure TSceneRenderer.AddCap(const ACenter, ANormal, AOutward: TScenePoint;
  AHalfWidth: TReal; const AColor: TSceneColor; ACap: TLineCapStyle);
var
  P1, P2, P3, P4: TScenePoint;
  i: Integer;
  Ang, CosA, SinA: TReal;
  Prev, Cur: TScenePoint;
  Limit: TReal;
begin
  if ACap = capButt then
    Exit;

  if ACap = capSquare then
  begin
    P1.X := ACenter.X + ANormal.X * AHalfWidth;
    P1.Y := ACenter.Y + ANormal.Y * AHalfWidth;
    P2.X := ACenter.X - ANormal.X * AHalfWidth;
    P2.Y := ACenter.Y - ANormal.Y * AHalfWidth;
    P3.X := P2.X + AOutward.X * AHalfWidth;
    P3.Y := P2.Y + AOutward.Y * AHalfWidth;
    P4.X := P1.X + AOutward.X * AHalfWidth;
    P4.Y := P1.Y + AOutward.Y * AHalfWidth;
    AddQuad(P1, P2, P3, P4, AColor);
    Exit;
  end;

  if ACap = capRound then
  begin
    Limit := 8;
    Ang := 0;
    Prev.X := ACenter.X + ANormal.X * AHalfWidth;
    Prev.Y := ACenter.Y + ANormal.Y * AHalfWidth;
    for i := 1 to Round(Limit) do
    begin
      Ang := Pi * i / Limit;
      CosA := Cos(Ang);
      SinA := Sin(Ang);
      Cur.X := ACenter.X + (ANormal.X * CosA + AOutward.X * SinA) * AHalfWidth;
      Cur.Y := ACenter.Y + (ANormal.Y * CosA + AOutward.Y * SinA) * AHalfWidth;
      AddTriangle(ACenter, Prev, Cur, AColor);
      Prev := Cur;
    end;
  end;
end;

procedure TSceneRenderer.StrokeScreenPath(const APoints: array of TScenePoint;
  AClosed: Boolean; AHalfWidth: TReal; const AColor: TSceneColor;
  AStartCap, AEndCap: TLineCapStyle);
var
  n, i, j, SegCount: Integer;
  PrevIdx, CurIdx, NextIdx: Integer;
  DX, DY, Len, NX, NY: TReal;
  NInX, NInY, NOutX, NOutY, SumX, SumY, SumLen, Denom, MLen, MaxMLen: TReal;
  DirX, DirY: TReal;
  P1, P2, P3, P4: TScenePoint;
begin
  if AHalfWidth <= 0 then
    Exit;

  // remove consecutive duplicate points (and closing duplicate)
  SetLength(FPts, Length(APoints));
  n := 0;
  for i := 0 to Length(APoints) - 1 do
  begin
    if (n > 0) and (Abs(APoints[i].X - FPts[n - 1].X) < 1e-7) and
      (Abs(APoints[i].Y - FPts[n - 1].Y) < 1e-7) then
      Continue;
    FPts[n] := APoints[i];
    Inc(n);
  end;
  if (n > 1) and (Abs(FPts[0].X - FPts[n - 1].X) < 1e-7) and
    (Abs(FPts[0].Y - FPts[n - 1].Y) < 1e-7) then
    Dec(n);
  SetLength(FPts, n);

  if n = 0 then
    Exit;

  if n = 1 then
  begin
    if AClosed then
      AddCircle(FPts[0].X, FPts[0].Y, AHalfWidth, AColor)
    else if (AStartCap = capRound) or (AEndCap = capRound) then
      AddCircle(FPts[0].X, FPts[0].Y, AHalfWidth, AColor)
    else if (AStartCap = capSquare) or (AEndCap = capSquare) then
    begin
      P1.X := FPts[0].X - AHalfWidth; P1.Y := FPts[0].Y - AHalfWidth;
      P2.X := FPts[0].X + AHalfWidth; P2.Y := FPts[0].Y - AHalfWidth;
      P3.X := FPts[0].X + AHalfWidth; P3.Y := FPts[0].Y + AHalfWidth;
      P4.X := FPts[0].X - AHalfWidth; P4.Y := FPts[0].Y + AHalfWidth;
      AddQuad(P1, P2, P3, P4, AColor);
    end;
    Exit;
  end;

  SetLength(FLeftPts, n);
  SetLength(FRightPts, n);

  // compute miter offsets for each path vertex (clamped miter limit produces bevel)
  MaxMLen := AHalfWidth * SceneMiterLimit;
  for i := 0 to n - 1 do
  begin
    // incoming segment: PrevIdx -> CurIdx
    if AClosed then
    begin
      PrevIdx := (i - 1 + n) mod n;
      CurIdx := i;
    end
    else if i = 0 then
    begin
      PrevIdx := 0;
      CurIdx := 1;
    end
    else
    begin
      PrevIdx := i - 1;
      CurIdx := i;
    end;
    DX := FPts[CurIdx].X - FPts[PrevIdx].X;
    DY := FPts[CurIdx].Y - FPts[PrevIdx].Y;
    Len := Hypot(DX, DY);
    if Len < 1e-9 then
    begin
      NInX := 0; NInY := -1;
    end
    else
    begin
      NInX := -DY / Len;
      NInY := DX / Len;
    end;

    // outgoing segment: CurIdx -> NextIdx
    if AClosed then
    begin
      CurIdx := i;
      NextIdx := (i + 1) mod n;
    end
    else if i = n - 1 then
    begin
      CurIdx := n - 2;
      NextIdx := n - 1;
    end
    else
    begin
      CurIdx := i;
      NextIdx := i + 1;
    end;
    DX := FPts[NextIdx].X - FPts[CurIdx].X;
    DY := FPts[NextIdx].Y - FPts[CurIdx].Y;
    Len := Hypot(DX, DY);
    if Len < 1e-9 then
    begin
      NOutX := NInX; NOutY := NInY;
    end
    else
    begin
      NOutX := -DY / Len;
      NOutY := DX / Len;
    end;

    if (not AClosed) and (i = 0) then
    begin
      FLeftPts[i].X := FPts[i].X + NOutX * AHalfWidth;
      FLeftPts[i].Y := FPts[i].Y + NOutY * AHalfWidth;
      FRightPts[i].X := FPts[i].X - NOutX * AHalfWidth;
      FRightPts[i].Y := FPts[i].Y - NOutY * AHalfWidth;
    end
    else if (not AClosed) and (i = n - 1) then
    begin
      FLeftPts[i].X := FPts[i].X + NInX * AHalfWidth;
      FLeftPts[i].Y := FPts[i].Y + NInY * AHalfWidth;
      FRightPts[i].X := FPts[i].X - NInX * AHalfWidth;
      FRightPts[i].Y := FPts[i].Y - NInY * AHalfWidth;
    end
    else
    begin
      SumX := NInX + NOutX;
      SumY := NInY + NOutY;
      SumLen := Hypot(SumX, SumY);
      if SumLen < 1e-6 then
      begin
        SumX := NInX;
        SumY := NInY;
        SumLen := 1;
      end;
      SumX := SumX / SumLen;
      SumY := SumY / SumLen;
      Denom := SumX * NInX + SumY * NInY;
      if Denom < 0.05 then
      begin
        SumX := NInX;
        SumY := NInY;
        Denom := 1;
      end;
      MLen := AHalfWidth / Denom;
      if MLen > MaxMLen then
        MLen := MaxMLen;
      FLeftPts[i].X := FPts[i].X + SumX * MLen;
      FLeftPts[i].Y := FPts[i].Y + SumY * MLen;
      FRightPts[i].X := FPts[i].X - SumX * MLen;
      FRightPts[i].Y := FPts[i].Y - SumY * MLen;
    end;
  end;

  // body quads between shared cross-sections
  if AClosed then
    SegCount := n
  else
    SegCount := n - 1;
  for i := 0 to SegCount - 1 do
  begin
    j := (i + 1) mod n;
    AddQuad(FLeftPts[i], FLeftPts[j], FRightPts[j], FRightPts[i], AColor);
  end;

  if not AClosed then
  begin
    // start cap
    DX := FPts[1].X - FPts[0].X;
    DY := FPts[1].Y - FPts[0].Y;
    Len := Hypot(DX, DY);
    if Len > 1e-9 then
    begin
      DirX := -DX / Len;
      DirY := -DY / Len;
      P1.X := -DirY;  // inward normal for start cap is segment normal
      P1.Y := DirX;
      P2.X := DirX;   // outward direction (negative segment direction)
      P2.Y := DirY;
      // segment normal: (-DY/len, DX/len) = (DirY, -DirX) for outward = -d
      P3.X := DY / Len;
      P3.Y := -DX / Len;
      AddCap(FPts[0], P3, P2, AHalfWidth, AColor, AStartCap);
    end;

    // end cap
    DX := FPts[n - 1].X - FPts[n - 2].X;
    DY := FPts[n - 1].Y - FPts[n - 2].Y;
    Len := Hypot(DX, DY);
    if Len > 1e-9 then
    begin
      P3.X := -DY / Len;
      P3.Y := DX / Len;
      P2.X := DX / Len;
      P2.Y := DY / Len;
      AddCap(FPts[n - 1], P3, P2, AHalfWidth, AColor, AEndCap);
    end;
  end;
end;

function PathPointAtLength(const APath: TScenePointArray;
  const ACum: TSceneRealArray; ADist: TReal): TScenePoint;
var
  Lo, Hi, Mid, n: Integer;
  SegLen, T: TReal;
begin
  n := Length(APath);
  if n = 0 then
  begin
    Result.X := 0; Result.Y := 0;
    Exit;
  end;
  if ADist <= ACum[0] then
  begin
    Result := APath[0];
    Exit;
  end;
  if ADist >= ACum[n - 1] then
  begin
    Result := APath[n - 1];
    Exit;
  end;
  Lo := 0;
  Hi := n - 1;
  while Lo + 1 < Hi do
  begin
    Mid := (Lo + Hi) div 2;
    if ACum[Mid] <= ADist then
      Lo := Mid
    else
      Hi := Mid;
  end;
  SegLen := ACum[Hi] - ACum[Lo];
  if SegLen <= 1e-12 then
    Result := APath[Lo]
  else
  begin
    T := (ADist - ACum[Lo]) / SegLen;
    Result.X := APath[Lo].X + (APath[Hi].X - APath[Lo].X) * T;
    Result.Y := APath[Lo].Y + (APath[Hi].Y - APath[Lo].Y) * T;
  end;
end;

procedure TSceneRenderer.StrokeDashedScreenPath(const APoints: TScenePointArray;
  AClosed: Boolean; AWidth: TReal; const ADash: TSceneRealArray;
  const AColor: TSceneColor; AStartCap, AEndCap: TLineCapStyle);
var
  n, i, k, PatternLen: Integer;
  Total, Pos, DashLen, EndPos, DX, DY: TReal;
  IsOn: Boolean;
  PatternIdx: Integer;
  SubCount: Integer;
  CapS, CapE: TLineCapStyle;
  HasDash: Boolean;

  procedure AddSubPoint(const AP: TScenePoint);
  begin
    if (SubCount > 0) and
      (Abs(FSub[SubCount - 1].X - AP.X) < 1e-7) and
      (Abs(FSub[SubCount - 1].Y - AP.Y) < 1e-7) then
      Exit;
    if SubCount >= Length(FSub) then
      SetLength(FSub, Max(8, Length(FSub) * 2));
    FSub[SubCount] := AP;
    Inc(SubCount);
  end;

begin
  if AWidth <= 0 then
    Exit;

  // prepare path, append closing point for closed path
  SetLength(FPath, Length(APoints) + 1);
  n := 0;
  for i := 0 to Length(APoints) - 1 do
  begin
    if (n > 0) and (Abs(APoints[i].X - FPath[n - 1].X) < 1e-7) and
      (Abs(APoints[i].Y - FPath[n - 1].Y) < 1e-7) then
      Continue;
    FPath[n] := APoints[i];
    Inc(n);
  end;
  if (not AClosed) and (n > 0) then
    SetLength(FPath, n)
  else if AClosed and (n > 1) then
  begin
    if (Abs(FPath[0].X - FPath[n - 1].X) > 1e-7) or
      (Abs(FPath[0].Y - FPath[n - 1].Y) > 1e-7) then
    begin
      FPath[n] := FPath[0];
      Inc(n);
    end;
    SetLength(FPath, n);
  end
  else
    SetLength(FPath, n);

  if Length(FPath) < 2 then
    Exit;

  SetLength(FCum, Length(FPath));
  FCum[0] := 0;
  for i := 1 to Length(FPath) - 1 do
  begin
    DX := FPath[i].X - FPath[i - 1].X;
    DY := FPath[i].Y - FPath[i - 1].Y;
    FCum[i] := FCum[i - 1] + Hypot(DX, DY);
  end;
  Total := FCum[Length(FPath) - 1];
  if Total <= 1e-9 then
    Exit;

  PatternLen := Length(ADash);
  HasDash := False;
  for i := 0 to PatternLen - 1 do
    if ADash[i] > 1e-9 then
      HasDash := True;
  if not HasDash then
  begin
    StrokeScreenPath(FPath, AClosed, AWidth / 2.0, AColor, AStartCap, AEndCap);
    Exit;
  end;

  // ensure even number of pattern entries (pairs on/off)
  if PatternLen < 2 then
    Exit;
  if (PatternLen mod 2) <> 0 then
    Dec(PatternLen);
  if PatternLen < 2 then
    Exit;

  SetLength(FSub, 16);
  Pos := 0;
  PatternIdx := 0;
  IsOn := True;
  while Pos < Total - 1e-9 do
  begin
    DashLen := ADash[PatternIdx mod PatternLen] * AWidth;
    Inc(PatternIdx);
    if DashLen <= 1e-9 then
    begin
      IsOn := not IsOn;
      Continue;
    end;
    EndPos := Pos + DashLen;
    if EndPos > Total then
      EndPos := Total;

    if IsOn then
    begin
      SubCount := 0;
      SetLength(FSub, 16);
      AddSubPoint(PathPointAtLength(FPath, FCum, Pos));
      for k := 1 to Length(FPath) - 2 do
        if (FCum[k] > Pos + 1e-7) and (FCum[k] < EndPos - 1e-7) then
          AddSubPoint(FPath[k]);
      AddSubPoint(PathPointAtLength(FPath, FCum, EndPos));

      if SubCount >= 2 then
      begin
        CapS := capButt;
        CapE := capButt;
        if (not AClosed) and (Pos <= 1e-7) then
          CapS := AStartCap;
        if (not AClosed) and (EndPos >= Total - 1e-7) then
          CapE := AEndCap;
        SetLength(FSub, SubCount);
        StrokeScreenPath(FSub, False, AWidth / 2.0, AColor, CapS, CapE);
      end;
    end;
    Pos := EndPos;
    IsOn := not IsOn;
  end;
end;

procedure TSceneRenderer.StrokeScreenPolyline(const APoints: TScenePointArray;
  AClosed: Boolean; AWidth: TReal; const ADash: TSceneRealArray;
  const AColor: TSceneColor; AStartCap, AEndCap: TLineCapStyle);
var
  HasDash: Boolean;
  i: Integer;
begin
  if AWidth <= 0 then
    Exit;
  HasDash := False;
  if (Length(ADash) >= 2) then
    for i := 0 to Length(ADash) - 1 do
      if ADash[i] > 1e-9 then
      begin
        HasDash := True;
        Break;
      end;
  if HasDash then
    StrokeDashedScreenPath(APoints, AClosed, AWidth, ADash, AColor,
      AStartCap, AEndCap)
  else
    StrokeScreenPath(APoints, AClosed, AWidth / 2.0, AColor, AStartCap, AEndCap);
end;

procedure TSceneRenderer.WorldPointsToScreen(const APoints: TScenePointArray);
var
  i: Integer;
begin
  if Length(FScreenPts) <> Length(APoints) then
  begin
    SetLength(FScreenPts, Length(APoints));
    {$ifdef PROFILE_RENDER_SCENE}
    ProfSample(atRenderScreenPtsCap, Length(FScreenPts));
    {$endif}
  end;
  for i := 0 to Length(APoints) - 1 do
  begin
    FScreenPts[i].X := (APoints[i].X - FCamX) * FCamZoom;
    FScreenPts[i].Y := (APoints[i].Y - FCamY) * FCamZoom;
  end;
end;

function TSceneRenderer.IsVisibleRect(AX1, AY1, AX2, AY2: TReal): Boolean;
begin
  Result := (AX2 >= FViewMinX) and (AX1 <= FViewMaxX) and
    (AY2 >= FViewMinY) and (AY1 <= FViewMaxY);
end;

function TSceneRenderer.IsVisibleBounds(AItem: TSceneItem): Boolean;
begin
  if AItem.BoundsValid then
    Result := IsVisibleRect(AItem.MinX, AItem.MinY, AItem.MaxX, AItem.MaxY)
  else
    Result := True;
end;

procedure TSceneRenderer.RenderPolygon(AItem: TScenePolygonItem);
var
  i: Integer;
  Margin: TReal;

  procedure RenderFill;
  var
    k: Integer;
    V: PSceneTextVertex;
  begin
    if (not AItem.HasFill) or (AItem.FillColor.A = 0) then
      Exit;
    EnsureSpace(Length(AItem.Triangles));
    for k := 0 to Length(AItem.Triangles) - 1 do
    begin
      V := @FVerts[FVertCount];
      V^.X := (AItem.Triangles[k].X - FCamX) * FCamZoom;
      V^.Y := (AItem.Triangles[k].Y - FCamY) * FCamZoom;
      V^.R := AItem.FillColor.R;
      V^.G := AItem.FillColor.G;
      V^.B := AItem.FillColor.B;
      V^.A := AItem.FillColor.A;
      Inc(FVertCount);
    end;
  end;

  procedure RenderRing(const ARing: TScenePointArray);
  begin
    if Length(ARing) < 2 then
      Exit;
    WorldPointsToScreen(ARing);
    if Length(AItem.BorderDash) = 0 then
      StrokeScreenPolyline(FScreenPts, True, AItem.BorderWidth * FCamZoom,
        AItem.BorderDash, AItem.BorderColor, capRound, capRound)
    else
      StrokeScreenPolyline(FScreenPts, True, AItem.BorderWidth * FCamZoom,
        AItem.BorderDash, AItem.BorderColor, capButt, capButt);
  end;

begin
  {$ifdef PROFILE_RENDER_SCENE}
  ProfEnter(pnRenderPolygon);
  {$endif}
  Margin := (AItem.BorderWidth + 2) / FCamZoom;
  if not IsVisibleRect(AItem.MinX - Margin, AItem.MinY - Margin,
    AItem.MaxX + Margin, AItem.MaxY + Margin) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderPolygon);
    {$endif}
    Exit;
  end;

  RenderFill;

  if AItem.HasBorder and (AItem.BorderWidth > 0) and (AItem.BorderColor.A > 0) then
  begin
    RenderRing(AItem.OuterRing);
    for i := 0 to Length(AItem.Holes) - 1 do
      RenderRing(AItem.Holes[i]);
  end;
  {$ifdef PROFILE_RENDER_SCENE}
  ProfLeave(pnRenderPolygon);
  {$endif}
end;

procedure TSceneRenderer.RenderLine(AItem: TSceneLineItem);
var
  Margin: TReal;
begin
  {$ifdef PROFILE_RENDER_SCENE}
  ProfEnter(pnRenderLine);
  {$endif}
  if Length(AItem.Points) = 0 then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderLine);
    {$endif}
    Exit;
  end;
  Margin := (AItem.Width + 2) / FCamZoom;
  if not IsVisibleRect(AItem.MinX - Margin, AItem.MinY - Margin,
    AItem.MaxX + Margin, AItem.MaxY + Margin) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderLine);
    {$endif}
    Exit;
  end;
  WorldPointsToScreen(AItem.Points);
  StrokeScreenPolyline(FScreenPts, AItem.Closed, AItem.Width * FCamZoom,
    AItem.Dash, AItem.Color, AItem.StartCap, AItem.EndCap);
  {$ifdef PROFILE_RENDER_SCENE}
  ProfLeave(pnRenderLine);
  {$endif}
end;

procedure TSceneRenderer.RenderSymbol(AItem: TSceneSymbolItem);
var
  OX, OY, Z: TReal;
  Shape: TSceneSymbolShape;
  i, j: Integer;
  V: PSceneTextVertex;
begin
  {$ifdef PROFILE_RENDER_SCENE}
  ProfEnter(pnRenderSymbol);
  {$endif}
  if Length(AItem.Shapes) = 0 then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderSymbol);
    {$endif}
    Exit;
  end;
  if not IsVisibleBounds(AItem) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderSymbol);
    {$endif}
    Exit;
  end;

  Z := FCamZoom;
  OX := (AItem.X - FCamX) * Z;
  OY := (AItem.Y - FCamY) * Z;

  for i := 0 to Length(AItem.Shapes) - 1 do
  begin
    Shape := AItem.Shapes[i];

    if Shape.HasFill and (Shape.FillColor.A > 0) then
    begin
      EnsureSpace(Length(Shape.Triangles));
      j := 0;
      while j + 2 < Length(Shape.Triangles) do
      begin
        V := @FVerts[FVertCount];
        V^.X := OX + Shape.Triangles[j].X * Z;
        V^.Y := OY + Shape.Triangles[j].Y * Z;
        V^.R := Shape.FillColor.R;
        V^.G := Shape.FillColor.G;
        V^.B := Shape.FillColor.B;
        V^.A := Shape.FillColor.A;
        Inc(FVertCount);
        V := @FVerts[FVertCount];
        V^.X := OX + Shape.Triangles[j + 1].X * Z;
        V^.Y := OY + Shape.Triangles[j + 1].Y * Z;
        V^.R := Shape.FillColor.R;
        V^.G := Shape.FillColor.G;
        V^.B := Shape.FillColor.B;
        V^.A := Shape.FillColor.A;
        Inc(FVertCount);
        V := @FVerts[FVertCount];
        V^.X := OX + Shape.Triangles[j + 2].X * Z;
        V^.Y := OY + Shape.Triangles[j + 2].Y * Z;
        V^.R := Shape.FillColor.R;
        V^.G := Shape.FillColor.G;
        V^.B := Shape.FillColor.B;
        V^.A := Shape.FillColor.A;
        Inc(FVertCount);
        Inc(j, 3);
      end;
    end;

    if Shape.HasBorder and (Shape.BorderWidth > 0) and
      (Shape.BorderColor.A > 0) and (Length(Shape.Outline) >= 2) then
    begin
      SetLength(FScreenPts, Length(Shape.Outline));
      for j := 0 to Length(Shape.Outline) - 1 do
      begin
        FScreenPts[j].X := OX + Shape.Outline[j].X * Z;
        FScreenPts[j].Y := OY + Shape.Outline[j].Y * Z;
      end;
      StrokeScreenPath(FScreenPts, True, Shape.BorderWidth * Z / 2.0,
        Shape.BorderColor, capRound, capRound);
    end;
  end;
  {$ifdef PROFILE_RENDER_SCENE}
  ProfLeave(pnRenderSymbol);
  {$endif}
end;

procedure TSceneRenderer.DrawTexturedQuad(AX, AY, AWidth, AHeight: TReal;
  const AEntry: TSceneTextTexture; const AColor: TSceneColor);
begin
  glColor4ub(AColor.R, AColor.G, AColor.B, AColor.A);
  glTexCoord2f(0, 0);
  glVertex2f(AX, AY);
  glTexCoord2f(AEntry.UMax, 0);
  glVertex2f(AX + AWidth, AY);
  glTexCoord2f(AEntry.UMax, AEntry.VMax);
  glVertex2f(AX + AWidth, AY + AHeight);
  glTexCoord2f(0, AEntry.VMax);
  glVertex2f(AX, AY + AHeight);
end;

procedure TSceneRenderer.DrawRotatedTexturedQuad(
  const AEntry: TSceneTextTexture; AX, AY, AWidth, AHeight, AAngle: TReal;
  const AColor: TSceneColor);
var
  CosA, SinA: TReal;

  procedure Vertex(AU, AV, ALocalX, ALocalY: TReal);
  var
    PX, PY: TReal;
  begin
    PX := AX + ALocalX * CosA - ALocalY * SinA;
    PY := AY + ALocalX * SinA + ALocalY * CosA;
    glTexCoord2f(AU, AV);
    glVertex2f(PX, PY);
  end;

begin
  CosA := Cos(AAngle);
  SinA := Sin(AAngle);
  glColor4ub(AColor.R, AColor.G, AColor.B, AColor.A);
  Vertex(0, 0, 0, 0);
  Vertex(AEntry.UMax, 0, AWidth, 0);
  Vertex(AEntry.UMax, AEntry.VMax, AWidth, AHeight);
  Vertex(0, AEntry.VMax, 0, AHeight);
end;

procedure TSceneRenderer.RenderText(AItem: TSceneTextItem);
var
  Entry: TSceneTextTexture;
  SX, SY, DW, DH, Off, Z: TReal;
  k: Integer;
  OX, OY: TReal;
  FontName: string;
const
  OutlineOffsets: array[0..7, 0..1] of Integer = (
    (1, 0), (-1, 0), (0, 1), (0, -1),
    (1, 1), (1, -1), (-1, 1), (-1, -1)
  );
begin
  {$ifdef PROFILE_RENDER_SCENE}
  ProfEnter(pnRenderText);
  {$endif}
  if (AItem.Text = '') or (AItem.Color.A = 0) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderText);
    {$endif}
    Exit;
  end;
  if not IsVisibleBounds(AItem) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderText);
    {$endif}
    Exit;
  end;

  FontName := AItem.FontName;
  if FontName = '' then
    FontName := FScene.FontName;
  if not FScene.TextureCache.GetTexture(FontName, AItem.FontHeight,
    AItem.Text, Entry) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderText);
    {$endif}
    Exit;
  end;
  // Entry has scene pixel size; test it against world camera view bounds
  if not IsVisibleRect(AItem.X, AItem.Y, AItem.X + Entry.Width,
    AItem.Y + Entry.Height) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderText);
    {$endif}
    Exit;
  end;

  Z := FCamZoom;
  SX := (AItem.X - FCamX) * Z;
  SY := (AItem.Y - FCamY) * Z;
  DW := Entry.Width * Z;
  DH := Entry.Height * Z;

  Flush;
  glEnable(GL_TEXTURE_2D);
  glBindTexture(GL_TEXTURE_2D, Entry.TextureID);
  glTexEnvi(GL_TEXTURE_ENV, GL_TEXTURE_ENV_MODE, GL_MODULATE);
  glBegin(GL_QUADS);
  try
    if AItem.Outline then
    begin
      Off := Z;
      if Off < 1.0 then
        Off := 1.0;
      for k := 0 to 7 do
      begin
        OX := OutlineOffsets[k][0] * Off;
        OY := OutlineOffsets[k][1] * Off;
        DrawTexturedQuad(SX + OX, SY + OY, DW, DH, Entry, AItem.OutlineColor);
      end;
    end;
    DrawTexturedQuad(SX, SY, DW, DH, Entry, AItem.Color);
  finally
    glEnd;
    glBindTexture(GL_TEXTURE_2D, 0);
    glDisable(GL_TEXTURE_2D);
  end;
  {$ifdef PROFILE_RENDER_SCENE}
  ProfLeave(pnRenderText);
  {$endif}
end;

procedure TSceneRenderer.RenderGlyph(AItem: TSceneGlyphItem);
var
  Entry: TSceneTextTexture;
  SX, SY, Z: TReal;
begin
  {$ifdef PROFILE_RENDER_SCENE}
  ProfEnter(pnRenderGlyph);
  {$endif}
  if (AItem.Color.A = 0) or (AItem.TextUTF8 = '') then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderGlyph);
    {$endif}
    Exit;
  end;
  if not IsVisibleBounds(AItem) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderGlyph);
    {$endif}
    Exit;
  end;
  if not FScene.TextureCache.GetTexture(FScene.FontName,
    Round(AItem.Height), AItem.TextUTF8, Entry) then
  begin
    {$ifdef PROFILE_RENDER_SCENE}
    ProfLeave(pnRenderGlyph);
    {$endif}
    Exit;
  end;

  Z := FCamZoom;
  SX := (AItem.X - FCamX) * Z;
  // glyph position is the text baseline, draw the quad above it
  SY := (AItem.Y - AItem.Height - FCamY) * Z;

  Flush;
  glEnable(GL_TEXTURE_2D);
  glBindTexture(GL_TEXTURE_2D, Entry.TextureID);
  glTexEnvi(GL_TEXTURE_ENV, GL_TEXTURE_ENV_MODE, GL_MODULATE);
  glBegin(GL_QUADS);
  try
    DrawRotatedTexturedQuad(Entry, SX, SY, AItem.Width * Z, AItem.Height * Z,
      AItem.Angle, AItem.Color);
  finally
    glEnd;
    glBindTexture(GL_TEXTURE_2D, 0);
    glDisable(GL_TEXTURE_2D);
  end;
  {$ifdef PROFILE_RENDER_SCENE}
  ProfLeave(pnRenderGlyph);
  {$endif}
end;

procedure TSceneRenderer.RenderItem(AItem: TSceneItem);
begin
  if AItem is TScenePolygonItem then
    RenderPolygon(TScenePolygonItem(AItem))
  else if AItem is TSceneLineItem then
    RenderLine(TSceneLineItem(AItem))
  else if AItem is TSceneSymbolItem then
    RenderSymbol(TSceneSymbolItem(AItem))
  else if AItem is TSceneTextItem then
    RenderText(TSceneTextItem(AItem))
  else if AItem is TSceneGlyphItem then
    RenderGlyph(TSceneGlyphItem(AItem));
end;

procedure TSceneRenderer.Render(AWidth, AHeight: Integer);
var
  i, j: Integer;
  Layer: TSceneLayer;
  Item: TSceneItem;
  Margin: TReal;
begin
  {$ifdef PROFILE_RENDER_SCENE}
  ProfEnter(pnRendererRender);
  ProfSample(atRenderVertsCap, Length(FVerts));
  ProfSample(atRenderScreenPtsCap, Length(FScreenPts));
  ProfSample(atRenderTextureEntries, FScene.TextureCache.Count);
  {$endif}
  FWidth := AWidth;
  FHeight := AHeight;
  FVertCount := 0;
  FCamX := FScene.Camera.X;
  FCamY := FScene.Camera.Y;
  FCamZoom := FScene.Camera.Zoom;
  Margin := 8.0;
  FViewMinX := FCamX - Margin / FCamZoom;
  FViewMinY := FCamY - Margin / FCamZoom;
  FViewMaxX := FCamX + (AWidth + Margin) / FCamZoom;
  FViewMaxY := FCamY + (AHeight + Margin) / FCamZoom;

  glViewport(0, 0, AWidth, AHeight);
  glMatrixMode(GL_PROJECTION);
  glLoadIdentity();
  glOrtho(0, AWidth, AHeight, 0, -1, 1);
  glMatrixMode(GL_MODELVIEW);
  glLoadIdentity();
  glDisable(GL_DEPTH_TEST);
  glDisable(GL_CULL_FACE);
  glDisable(GL_LIGHTING);
  glDisable(GL_ALPHA_TEST);
  glDisable(GL_TEXTURE_2D);
  glEnable(GL_BLEND);
  glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
  glShadeModel(GL_SMOOTH);
  glClearColor(1.0, 1.0, 1.0, 1.0);
  glClear(GL_COLOR_BUFFER_BIT);

  for i := 0 to FScene.LayerCount - 1 do
  begin
    Layer := FScene.Layers[i];
    if not Layer.Visible then
      Continue;
    for j := 0 to Layer.Count - 1 do
    begin
      Item := Layer.Items[j];
      if not Item.Visible then
        Continue;
      RenderItem(Item);
    end;
    Flush;
  end;
  Flush;
  glDisable(GL_TEXTURE_2D);
  {$ifdef PROFILE_RENDER_SCENE}
  ProfSample(atRenderVertsCap, Length(FVerts));
  ProfSample(atRenderScreenPtsCap, Length(FScreenPts));
  ProfSample(atRenderTextureEntries, FScene.TextureCache.Count);
  {$endif}
  {$ifdef PROFILE_RENDER_SCENE}
  ProfLeave(pnRendererRender);
  {$endif}
end;

initialization
  InitCriticalSection(GFontEngineLock);

finalization
  DoneCriticalSection(GFontEngineLock);

end.
