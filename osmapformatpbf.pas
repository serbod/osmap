(*
  OsMap components for offline rendering and routing functionalities
  based on OpenStreetMap data

  Copyright (C) 2026  Sergey Bodrov
*)
(*
  OsMap OSM PBF format importer.
  Reads .osm.pbf and fills TMapData with nodes/ways/areas.

  limitations:
  - only multipolygon/boundary relations are assembled (as areas)
  - type mapping to predefined types
*)
unit OsMapFormatPbf;

{$ifdef FPC}
{$mode objfpc}{$H+}
{$endif}

{//$define DEBUG}
{$ifdef DEBUG}
  {//$define DEBUG_PRIMITIVE_BLOCK}
  {//$define DEBUG_AREAS}
  {//$define DEBUG_NODES}
  {//$define DEBUG_WAYS}
  {//$define DEBUG_RELATIONS}
{$endif}

interface

uses
  Classes, SysUtils, Types,
  OsMapTypes, OsMapGeometry, OsMapManager, OsMapObjects, OsMapObjTypes, OsMapObjFeatures,
  {$ifdef DEBUG}OsMapFiles,{$endif}
  OsMapPbfReader;

type
  { Simple hash map: OSM node/way id -> index in compact arrays }
  TPbfNodeIdIndex = object
  private
    FKeys: TInt64DynArray;
    FValues: TIntegerDynArray; // index into compact entity arrays
    FUsed: array of Byte;      // 0=empty, 1=used
    FCount: Integer;
    FMask: Integer;
    procedure Grow;
    function FindSlot(AKey: Int64; out AIndex: Integer): Boolean;
  public
    procedure Init(AInitialCapacity: Integer = 1024);
    procedure Done;
    procedure Add(AKey: Int64; AValue: Integer);
    function TryGetValue(AKey: Int64; out AValue: Integer): Boolean;
    property Count: Integer read FCount;
  end;

  { Global string interner (dedup across all PBF blocks). }

  { TPbfStringInterner }

  TPbfStringInterner = object
  private
    FValues: array of string;    // StringId -> canonical string
    FIds: TIntegerDynArray;   // hash slot -> StringId+1 (0 = empty)
    FUsed: array of Byte;
    FCount: Integer;
    FMask: Integer;
    procedure Grow;
    function FindSlot(const AValue: string; out AIndex: Integer): Boolean;
  public
    procedure Init(AInitialCapacity: Integer = 4096);
    procedure Done;
    function Intern(const AValue: string): Integer;
    function GetString(AId: Integer): string;
    property Count: Integer read FCount;
  end;

  TPbfTagRef = record
    KeyId: Integer;
    ValId: Integer;
  end;
  TPbfTagRefArray = array of TPbfTagRef;

  TPbfTagSlice = record
    First: Integer; // index in global tag pool
    Count: Word;
  end;

  TPbfNodeRec = record
    Coord: TGeoPoint;
    TagSlice: TPbfTagSlice;
  end;
  TPbfNodeRecArray = array of TPbfNodeRec;

  TPbfWayRec = record
    Id: Int64;
    RefFirst: Integer; // index in FWayRefNodeIdxPool (node indices)
    RefCount: Integer;
    TagSlice: TPbfTagSlice;
    UsedByRelation: Boolean;
    HasCoords: Boolean;
  end;
  TPbfWayRecArray = array of TPbfWayRec;

  TPbfRelationRec = record
    Id: Int64;
    Members: TPbfRelationMemberArray;
    TagSlice: TPbfTagSlice;
  end;
  TPbfRelationRecArray = array of TPbfRelationRec;

  { TPbfFileImporter }

  TPbfFileImporter = object
  private
    FManager: TMapManager;

    // String/tag dedup storage
    FStringInterner: TPbfStringInterner;
    FTagPool: TPbfTagRefArray;
    FTagPoolCount: Integer;

    // Nodes: id -> node index, compact node records (coord + tag slice)
    FNodeIndex: TPbfNodeIdIndex;
    FNodes: TPbfNodeRecArray;
    FNodeCount: Integer;

    // Ways: id -> way index, compact way records
    FWayIndex: TPbfNodeIdIndex; // way id -> index in FWays
    FWays: TPbfWayRecArray;
    FWayCount: Integer;
    FWayRefNodeIdxPool: TIntegerDynArray; // resolved node indices for way refs
    FWayRefNodeIdxCount: Integer;

    FRelations: TPbfRelationRecArray;
    FRelationCount: Integer;

    function AddNodeCoord(const ACoord: TGeoPoint): Integer; // returns node index
    function AddWay(const AId: Int64; const ARefNodeIdx: TIntegerDynArray; ARefCount: Integer;
      ATagFirst: Integer; ATagCount: Word): Integer;
    function FindWayIndex(AWayId: Int64; out AIndex: Integer): Boolean;
    function InternString(const AValue: string): Integer; inline;
    function GetInternString(AId: Integer): string; inline;
    function GetTagValue(const ATagSlice: TPbfTagSlice; const AKey: string): string;
    function GetTagKeyByIndex(const ATagSlice: TPbfTagSlice; AIndex: Integer): string;
    function GetTagValueByIndex(const ATagSlice: TPbfTagSlice; AIndex: Integer): string;
    function HasTagKey(const ATagSlice: TPbfTagSlice; const AKey: string): Boolean;
    function TagSliceIsEmpty(const ATagSlice: TPbfTagSlice): Boolean; inline;
    function GetNodeTagValue(ANodeIndex: Integer; const AKey: string): string;
    function TagSliceAsStr(const ATagSlice: TPbfTagSlice): string;

    procedure ApplyCommonTags(const ATagSlice: TPbfTagSlice; var ABuffer: TFeatureValueBuffer);
    // AIsClosed - way begin=end
    function ResolveWayAreaType(const ATagSlice: TPbfTagSlice; AIsClosed: Boolean;
      out AWayType, AAreaType: TTypeInfo): Boolean;
    function ResolveNodeType(const ATagSlice: TPbfTagSlice): TTypeInfo;

    procedure ProcessPrimitiveBlock(const ABlock: TPbfPrimitiveBlock);
    procedure ProcessNodes(const ABlock: TPbfPrimitiveBlock);
    procedure ProcessWays(const ABlock: TPbfPrimitiveBlock);
    procedure ProcessRelations(const ABlock: TPbfPrimitiveBlock);
    procedure EmitPendingWays;
    procedure EmitPendingRelations;
    procedure ProfileArrays;
    function TagsAsStr(const ABlock: TPbfPrimitiveBlock; const ATags: TPbfTagArray): string;

    // True if first and last point in way is equal
    function IsClosedWayRefs(ARefFirst, ARefCount: Integer): Boolean;
    function CoordsEqual(const A, B: TGeoPoint): Boolean;
    function AppendNodeRefsAsCoords(var ADest: TGeoPointArray; const ARefNodeIdx: TIntegerDynArray;
      ARefFirst, ARefCount: Integer; AReverse: Boolean; ASkipFirst: Boolean): Integer;
  public
    procedure Init(AManager: TMapManager);
    procedure Done;
    function Import(AManager: TMapManager; const AFileName: string): Boolean;
  end;

function ImportFromPbfFile(AManager: TMapManager; const AFileName: string): Boolean;

implementation

uses OsMapProfile;

const
  PBF_INVALID_TAG_SLICE = -1;

{$ifdef DEBUG}
var
  sfw: TSimpleFileWriter;

procedure _Log(AStr: string);
begin
  if sfw.FileName = '' then
  begin
    sfw.FileName := 'PdbDebug.log';
    sfw.Init()
  end;
  sfw.Write(AStr + sLineBreak);
end;

{$endif}

function HashInt64(AValue: Int64): Cardinal; inline;
var
  u: UInt64;
begin
{$PUSH}
{$Q-} // Disable overflow checking
{$R-} // Disable range checking
  u := UInt64(AValue);
  // simple 64-bit mix
  u := u xor (u shr 33);
  u := u * UInt64($ff51afd7ed558ccd);
  u := u xor (u shr 33);
  u := u * UInt64($c4ceb9fe1a85ec53);
  u := u xor (u shr 33);
  Result := Cardinal(u);
{$POP}
end;

{ TPbfNodeIdIndex }

procedure TPbfNodeIdIndex.Init(AInitialCapacity: Integer);
var
  Cap: Integer;
begin
  Cap := 1024;
  while Cap < AInitialCapacity do
    Cap := Cap * 2;
  SetLength(FKeys, Cap);
  SetLength(FValues, Cap);
  SetLength(FUsed, Cap);
  FillChar(FUsed[0], Length(FUsed), 0);
  FMask := Cap - 1;
  FCount := 0;
end;

procedure TPbfNodeIdIndex.Done;
begin
  SetLength(FKeys, 0);
  SetLength(FValues, 0);
  SetLength(FUsed, 0);
  FCount := 0;
end;

function TPbfNodeIdIndex.FindSlot(AKey: Int64; out AIndex: Integer): Boolean;
var
  Idx: Integer;
begin
  Idx := Integer(HashInt64(AKey) and FMask);
  while True do
  begin
    if FUsed[Idx] = 0 then
    begin
      AIndex := Idx;
      Result := False; // not found, empty slot
      Exit;
    end;
    if FKeys[Idx] = AKey then
    begin
      AIndex := Idx;
      Result := True;
      Exit;
    end;
    Idx := (Idx + 1) and FMask;
  end;
end;

procedure TPbfNodeIdIndex.Grow;
var
  OldKeys: TInt64DynArray;
  OldValues: TIntegerDynArray;
  OldUsed: array of Byte;
  I, NewCap, Idx: Integer;
begin
  OldKeys := FKeys;
  OldValues := FValues;
  OldUsed := FUsed;
  NewCap := Length(FKeys) * 2;
  SetLength(FKeys, NewCap);
  SetLength(FValues, NewCap);
  SetLength(FUsed, NewCap);
  FillChar(FUsed[0], Length(FUsed), 0);
  FMask := NewCap - 1;
  FCount := 0;
  for I := 0 to Length(OldKeys) - 1 do
  begin
    if OldUsed[I] <> 0 then
    begin
      if not FindSlot(OldKeys[I], Idx) then
      begin
        FKeys[Idx] := OldKeys[I];
        FValues[Idx] := OldValues[I];
        FUsed[Idx] := 1;
        Inc(FCount);
      end;
    end;
  end;
end;

procedure TPbfNodeIdIndex.Add(AKey: Int64; AValue: Integer);
var
  Idx: Integer;
begin
  if (FCount * 10) >= (Length(FKeys) * 7) then
    Grow;
  if FindSlot(AKey, Idx) then
  begin
    FValues[Idx] := AValue; // update
    Exit;
  end;
  FKeys[Idx] := AKey;
  FValues[Idx] := AValue;
  FUsed[Idx] := 1;
  Inc(FCount);
end;

function TPbfNodeIdIndex.TryGetValue(AKey: Int64; out AValue: Integer): Boolean;
var
  Idx: Integer;
begin
  Result := FindSlot(AKey, Idx);
  if Result then
    AValue := FValues[Idx]
  else
    AValue := -1;
end;

{ TPbfFileImporter }

function ImportFromPbfFile(AManager: TMapManager; const AFileName: string): Boolean;
var
  Importer: TPbfFileImporter;
begin
  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnImport);
  {$endif}
  Importer.Init(AManager);
  Result := Importer.Import(AManager, AFileName);
  Importer.Done;
  {$ifdef PROFILE_LOAD_PBF}
  ProfLeave(pnImport);
  {$endif}
end;

{ TPbfStringInterner }

procedure TPbfStringInterner.Init(AInitialCapacity: Integer);
var
  Cap: Integer;
begin
  Cap := 1024;
  while Cap < AInitialCapacity do
    Cap := Cap * 2;
  SetLength(FValues, 0);
  SetLength(FIds, Cap);
  FillChar(FIds[0], Length(FIds) * SizeOf(Integer), 0);
  SetLength(FUsed, Cap);
  FillChar(FUsed[0], Length(FUsed), 0);
  FMask := Cap - 1;
  FCount := 0;
end;

procedure TPbfStringInterner.Done;
begin
  SetLength(FValues, 0);
  SetLength(FIds, 0);
  SetLength(FUsed, 0);
  FCount := 0;
  FMask := 0;
end;

function HashStringValue(const S: string): Cardinal; inline;
var
  i: Integer;
begin
{$PUSH}
{$Q-} // Disable overflow checking
{$R-} // Disable range checking
  Result := 2166136261;
  for i := 1 to Length(S) do
    Result := (Result xor Cardinal(Ord(S[i]))) * 16777619;
{$POP}
end;

function TPbfStringInterner.FindSlot(const AValue: string; out AIndex: Integer): Boolean;
var
  Idx, Id: Integer;
begin
  Idx := Integer(HashStringValue(AValue) and Cardinal(FMask));
  while True do
  begin
    if FUsed[Idx] = 0 then
    begin
      AIndex := Idx;
      Result := False;
      Exit;
    end;
    Id := FIds[Idx] - 1;
    if (Id >= 0) and (Id < Length(FValues)) and (FValues[Id] = AValue) then
    begin
      AIndex := Idx;
      Result := True;
      Exit;
    end;
    Idx := (Idx + 1) and FMask;
  end;
end;

procedure TPbfStringInterner.Grow;
var
  OldIds: TIntegerDynArray;
  OldUsed: array of Byte;
  i, NewCap, Idx, Id: Integer;
begin
  OldIds := FIds;
  OldUsed := FUsed;
  NewCap := Length(FIds) * 2;
  SetLength(FIds, NewCap);
  FillChar(FIds[0], Length(FIds) * SizeOf(Integer), 0);
  SetLength(FUsed, NewCap);
  FillChar(FUsed[0], Length(FUsed), 0);
  FMask := NewCap - 1;

  for i := 0 to Length(OldIds) - 1 do
  begin
    if OldUsed[i] <> 0 then
    begin
      Id := OldIds[i] - 1;
      if (Id >= 0) and (Id < Length(FValues)) then
      begin
        if not FindSlot(FValues[Id], Idx) then
        begin
          FIds[Idx] := Id + 1;
          FUsed[Idx] := 1;
        end;
      end;
    end;
  end;
end;

function TPbfStringInterner.Intern(const AValue: string): Integer;
var
  Idx: Integer;
begin
  if (FCount * 10) >= (Length(FIds) * 7) then
    Grow;

  if FindSlot(AValue, Idx) then
  begin
    Result := FIds[Idx] - 1;
    Exit;
  end;

  Result := Length(FValues);
  SetLength(FValues, Result + 1);
  FValues[Result] := AValue;
  FIds[Idx] := Result + 1;
  FUsed[Idx] := 1;
  Inc(FCount);
end;

function TPbfStringInterner.GetString(AId: Integer): string;
begin
  if (AId >= 0) and (AId < Length(FValues)) then
    Result := FValues[AId]
  else
    Result := '';
end;

procedure TPbfFileImporter.Init(AManager: TMapManager);
begin
  FManager := AManager;

  FStringInterner.Init(1024 * 16);
  SetLength(FTagPool, 0);
  FTagPoolCount := 0;

  FNodeIndex.Init(1024 * 64);
  SetLength(FNodes, 0);
  FNodeCount := 0;

  FWayIndex.Init(1024 * 16);
  SetLength(FWays, 0);
  FWayCount := 0;
  SetLength(FWayRefNodeIdxPool, 0);
  FWayRefNodeIdxCount := 0;

  SetLength(FRelations, 0);
  FRelationCount := 0;
end;

procedure TPbfFileImporter.Done;
begin
  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnDone);
  ProfileArrays;
  {$endif}
  SetLength(FTagPool, 0);
  FTagPoolCount := 0;

  // Release index tables and compact storages.
  FNodeIndex.Done;
  SetLength(FNodes, 0);
  FNodeCount := 0;

  FWayIndex.Done;
  SetLength(FWays, 0);
  FWayCount := 0;
  SetLength(FWayRefNodeIdxPool, 0);
  FWayRefNodeIdxCount := 0;

  FStringInterner.Done();

  SetLength(FRelations, 0);
  FRelationCount := 0;
  {$ifdef PROFILE_LOAD_PBF}
  ProfileArrays;
  {$endif}
  {$ifdef DEBUG}
  sfw.Term();
  {$endif}
  {$ifdef PROFILE_LOAD_PBF}
  ProfLeave(pnDone);
  {$endif}
end;

procedure TPbfFileImporter.ProfileArrays;
begin
  {$ifdef PROFILE_LOAD_PBF}
  ProfSample(atLoadFNodesUsed, FNodeCount);
  ProfSample(atLoadFNodesCap, Length(FNodes));
  ProfSample(atLoadNodeIndexCount, FNodeIndex.Count);
  ProfSample(atLoadNodeIndexCap, Length(FNodeIndex.FKeys));
  ProfSample(atLoadFWaysUsed, FWayCount);
  ProfSample(atLoadFWaysCap, Length(FWays));
  ProfSample(atLoadWayIndexCount, FWayIndex.Count);
  ProfSample(atLoadWayIndexCap, Length(FWayIndex.FKeys));
  ProfSample(atLoadFRelationsUsed, FRelationCount);
  ProfSample(atLoadFRelationsCap, Length(FRelations));
  ProfSample(atLoadFTagPoolUsed, FTagPoolCount);
  ProfSample(atLoadFTagPoolCap, Length(FTagPool));
  ProfSample(atLoadWayRefPoolUsed, FWayRefNodeIdxCount);
  ProfSample(atLoadWayRefPoolCap, Length(FWayRefNodeIdxPool));
  ProfSample(atLoadStringCount, FStringInterner.Count);
  ProfSample(atLoadStringCap, Length(FStringInterner.FIds));
  {$endif}
end;

function TPbfFileImporter.AddNodeCoord(const ACoord: TGeoPoint): Integer;
var
  nGrow: Integer;
begin
  Result := FNodeCount;
  if FNodeCount >= Length(FNodes) then
  begin
    nGrow := FNodeCount div 10;
    if nGrow < $10000 then
      nGrow := $10000;
    SetLength(FNodes, FNodeCount + nGrow);
  end;
  FNodes[Result].Coord := ACoord;
  FNodes[Result].TagSlice.First := PBF_INVALID_TAG_SLICE;
  FNodes[Result].TagSlice.Count := 0;
  Inc(FNodeCount);
end;

function TPbfFileImporter.InternString(const AValue: string): Integer;
begin
  Result := FStringInterner.Intern(AValue);
end;

function TPbfFileImporter.GetInternString(AId: Integer): string;
begin
  Result := FStringInterner.GetString(AId);
end;

function TPbfFileImporter.TagSliceIsEmpty(const ATagSlice: TPbfTagSlice): Boolean;
begin
  Result := (ATagSlice.Count = 0) or (ATagSlice.First < 0);
end;

function TPbfFileImporter.GetNodeTagValue(ANodeIndex: Integer; const AKey: string): string;
begin
  Result := '';
  if (ANodeIndex < 0) or (ANodeIndex >= FNodeCount) then
    Exit;
  Result := GetTagValue(FNodes[ANodeIndex].TagSlice, AKey);
end;

function TPbfFileImporter.TagsAsStr(const ABlock: TPbfPrimitiveBlock;
  const ATags: TPbfTagArray): string;
var
  i: Integer;
begin
  Result := '';
  for i := Low(ATags) to High(ATags) do
  begin
    if i > Low(ATags) then
      Result := Result + '; ';
    Result := Result + ABlock.StringTable[ATags[i].KeyId]
      + '=' + ABlock.StringTable[ATags[i].ValId];
  end;
end;

function TPbfFileImporter.TagSliceAsStr(const ATagSlice: TPbfTagSlice): string;
var
  i, n: Integer;
begin
  Result := '';
  for i := 0 to ATagSlice.Count - 1 do
  begin
    if i > 0 then
      Result := Result + '; ';
    n := ATagSlice.First + i;
    Result := Result + GetInternString(FTagPool[n].KeyId)
      + '=' + GetInternString(FTagPool[n].ValId);
  end;
end;

function TPbfFileImporter.GetTagValue(const ATagSlice: TPbfTagSlice; const AKey: string): string;
var
  i, p: Integer;
begin
  Result := '';
  if TagSliceIsEmpty(ATagSlice) then
    Exit;
  for i := 0 to ATagSlice.Count - 1 do
  begin
    p := ATagSlice.First + i;
    if GetInternString(FTagPool[p].KeyId) = AKey then
    begin
      Result := GetInternString(FTagPool[p].ValId);
      Exit;
    end;
  end;
end;

function TPbfFileImporter.GetTagKeyByIndex(const ATagSlice: TPbfTagSlice;
  AIndex: Integer): string;
begin
  if AIndex < ATagSlice.Count then
    Result := GetInternString(FTagPool[ATagSlice.First + AIndex].KeyId)
  else
    Result := '';
end;

function TPbfFileImporter.GetTagValueByIndex(const ATagSlice: TPbfTagSlice;
  AIndex: Integer): string;
begin
  if AIndex < ATagSlice.Count then
    Result := GetInternString(FTagPool[ATagSlice.First + AIndex].ValId)
  else
    Result := '';
end;

function TPbfFileImporter.HasTagKey(const ATagSlice: TPbfTagSlice; const AKey: string): Boolean;
var
  i, p: Integer;
begin
  Result := False;
  if TagSliceIsEmpty(ATagSlice) then
    Exit;
  for i := 0 to ATagSlice.Count - 1 do
  begin
    p := ATagSlice.First + i;
    if GetInternString(FTagPool[p].KeyId) = AKey then
    begin
      Result := True;
      Exit;
    end;
  end;
end;

procedure TPbfFileImporter.ApplyCommonTags(const ATagSlice: TPbfTagSlice; var ABuffer: TFeatureValueBuffer);
var
  i, p: Integer;
  sVal, sKey: string;
begin
  if TagSliceIsEmpty(ATagSlice) then
    Exit;
  for i := 0 to ATagSlice.Count - 1 do
  begin
    p := ATagSlice.First + i;
    sKey := GetInternString(FTagPool[p].KeyId);
    sVal := GetInternString(FTagPool[p].ValId);
    if sKey = 'name' then
      ABuffer.SetFeatureValue(ftName, sVal)
    else if sKey = 'ref' then
      ABuffer.SetFeatureValue(ftRef, sVal)
    else if sKey = 'addr:housename' then
      ABuffer.SetFeatureValue(ftNameAlt, sVal)
    else if sKey = 'addr:housenumber' then
      ABuffer.SetFeatureValue(ftName, sVal)
    else if sKey = 'addr:street' then
      ABuffer.SetFeatureValue(ftAddress, sVal)
    else if sKey = 'layer' then
      ABuffer.SetFeatureValue(ftLayer, sVal)
    else if sKey = 'website' then
      ABuffer.SetFeatureValue(ftWebsite, sVal)
    else if sKey = 'phone' then
      ABuffer.SetFeatureValue(ftPhone, sVal);
  end;
end;

function TPbfFileImporter.ResolveNodeType(const ATagSlice: TPbfTagSlice): TTypeInfo;
var
  i, p: Integer;
  sKey, sVal: string;
begin
  Result := nil;
  if FManager = nil then Exit;

  // manual mapping by common tags
  if TagSliceIsEmpty(ATagSlice) then
    Exit;
  for i := 0 to ATagSlice.Count - 1 do
  begin
    p := ATagSlice.First + i;
    sKey := GetInternString(FTagPool[p].KeyId);
    sVal := GetInternString(FTagPool[p].ValId);
    if sKey = 'place' then
    begin
      if (sVal = 'city')
      or (sVal = 'town')
      or (sVal = 'village')
      or (sVal = 'hamlet')
      or (sVal = 'suburb') then
      begin
        Result := FManager.MapTypeConfig.GetTypeInfo('place_' + sVal);
        if Result.IsIgnore then
          Result := FManager.MapTypeConfig.GetTypeInfo('poi');
        Exit;
      end;
    end
    else
    if (sKey = 'amenity')
    or (sKey = 'shop')
    or (sKey = 'tourism')
    or (sKey = 'historic')
    or (sKey = 'railway')
    then
    begin
      Result := FManager.MapTypeConfig.GetTypeInfo('poi');
      Exit;
    end
    else
    if (sKey = 'natural') and (sVal = 'peak') then
    begin
      Result := FManager.MapTypeConfig.GetTypeInfo(sVal);
      Exit;
    end;
  end;
end;

function TPbfFileImporter.ResolveWayAreaType(const ATagSlice: TPbfTagSlice; AIsClosed: Boolean;
  out AWayType, AAreaType: TTypeInfo): Boolean;
var
  sAreaTag, sTypeName, sKey, sVal: string;
  IsArea, IsIgnore: Boolean;
  i, p: Integer;
begin
  AWayType := nil;
  AAreaType := nil;
  Result := False;
  if FManager = nil then Exit;

  sTypeName := '';
  sAreaTag := '';
  IsArea := False;
  IsIgnore := False;

  if not TagSliceIsEmpty(ATagSlice) then
  for i := 0 to ATagSlice.Count - 1 do
  begin
    p := ATagSlice.First + i;
    sKey := GetInternString(FTagPool[p].KeyId);
    sVal := GetInternString(FTagPool[p].ValId);

    if sKey = 'highway' then
    begin
      if (sVal = 'motorway')
      or (sVal = 'motorway_link')
      or (sVal = 'trunk')
      or (sVal = 'trunk_link') then
        sTypeName := 'highway_trunk'
      else
      if (sVal = 'primary')
      or (sVal = 'primary_link') then
        sTypeName := 'highway_primary'
      else
      if (sVal = 'secondary')
      or (sVal = 'secondary_link') then
        sTypeName := 'highway_secondary'
      else
      if (sVal = 'tertiary')
      or (sVal = 'tertiary_link')
      or (sVal = 'unclassified') then
        sTypeName := 'highway_secondary'
      else
      if (sVal = 'residential')
      or (sVal = 'living_street')
      or ((sVal = 'pedestrian') and (not AIsClosed)) then
        sTypeName := 'highway_residential'
      else
      if (sVal = 'service') then
        sTypeName := 'highway_service'
      else
      if (sVal = 'construction') then
        sTypeName := 'highway_construction'
      else
      if (sVal = 'footway')
      or (sVal = 'path')
      or (sVal = 'cycleway') then
        sTypeName := 'highway_path'
      //else if (sVal = 'track') then sTypeName := 'railway_rail'
      else
      if (sVal = 'tram') then
        sTypeName := 'railway_tram'
      else
      if (sVal = 'pedestrian') and AIsClosed then
      begin
        sTypeName := 'landuse_walking';
        IsArea := True;
      end
      else
      if (sVal = 'raceway') and AIsClosed then
      begin
        sTypeName := 'landuse_sport';
        IsArea := True;
      end
      else
        sTypeName := 'highway_other';
    end
    else
    if sKey = 'building' then
    begin
      if (sVal = 'house')
      or (sVal = 'apartments')
      then
        sTypeName := 'building_apartments'
      else
      if (sVal = 'administrative')
      or (sVal = 'hospital')
      then
        sTypeName := 'building_social'
      else
      if (sVal = 'industrial')
      or (sVal = 'garages')
      then
        sTypeName := 'building_industrial'
      else
        sTypeName := 'building';
      IsArea := True;
    end
    else
    if sKey = 'natural' then
    begin
      if (sVal = 'water') or (sVal = 'wetland') then sTypeName := 'water'
      else if (sVal = 'wood') or (sVal = 'scrub') or (sVal = 'heath') then sTypeName := 'forest'
      else if (sVal = 'grassland') or (sVal = 'meadow') then sTypeName := 'grass'
      else if sVal = 'beach' then sTypeName := 'farmland'
      else if sVal = 'coastline' then sTypeName := 'coastline'
      else if sVal = 'tree_row' then Exit // ignore
      else
        sTypeName := 'natural';
      IsArea := AIsClosed;
    end
    else
    if sKey = 'landuse' then
    begin
      if (sVal = 'forest') or (sVal = 'orchard') then sTypeName := 'forest'
      else if (sVal = 'grass') or (sVal = 'meadow') then sTypeName := 'grass'
      else if (sVal = 'farmland') or (sVal = 'farmyard') then sTypeName := 'farmland'
      else if (sVal = 'residential') then sTypeName := 'landuse_residential'
      else if (sVal = 'industrial') or (sVal = 'construction') then sTypeName := 'landuse_industrial'
      else if (sVal = 'commercial') or (sVal = 'retail') then sTypeName := 'landuse_commercial'
      else if (sVal = 'education') then sTypeName := 'landuse_social'
      else if (sVal = 'cemetery') then sTypeName := 'cemetery'
      else if (sVal = 'garages') then sTypeName := 'landuse_parking'
      else sTypeName := 'landuse_other';
      IsArea := True;
    end
    else
    if sKey = 'waterway' then
    begin
      if (sVal = 'riverbank') then
      begin
        sTypeName := 'water';
        IsArea := True;
      end
      else if (sVal = 'river') and AIsClosed then
        sTypeName := 'water'
      else
        sTypeName := 'water_way';
    end
    else
    if sKey = 'railway' then
    begin
      if sVal = 'construction' then Exit;
      if sVal = 'subway' then Exit;
      sTypeName := 'railway_' + sVal;
      IsArea := False;
    end
    else
    if sKey = 'leisure' then
    begin
      if (sVal = 'park') or (sVal = 'garden') then
        sTypeName := 'forest'
      else if (sVal = 'pitch') or (sVal = 'playground') then
        sTypeName := 'landuse_sport'
      else if sTypeName = '' then
        sTypeName := 'leisure';
      IsArea := AIsClosed;
    end
    else
    if sKey = 'amenity' then
    begin
      if (sVal = 'parking') then sTypeName := 'landuse_parking'
      else
        sTypeName := 'amenity';
      IsArea := AIsClosed;
    end
    else
    if sKey = 'boundary' then
    begin
      if sVal = 'administrative' then
        sTypeName := 'admin_boundary'
      else
        sTypeName := 'boundary';
      IsArea := AIsClosed;
      IsIgnore := True; // ignore boundaries
    end
    else
    if sKey = 'place' then
    begin
      // named places (square)
      IsIgnore := True; // ignore
    end
    else
    if (sKey = 'barrier')
    or (sKey = 'power')
    or (sKey = 'indoor')
    or (sKey = 'building:part')
    or (sKey = 'area:highway')
    then
    begin
      IsIgnore := True; // ignore
    end
    else
    if sKey = 'type' then
    begin
      if sVal = 'route' then Exit; // ignore
      if sVal = 'boundary' then Exit; // ignore
    end
    else
    if sKey = 'man_made' then
    begin
      if sVal = 'bridge' then // can be area
      begin
        IsArea := AIsClosed;
        if AIsClosed then
          sTypeName := 'landuse_other'
        else
          IsIgnore := True; // ignore
      end;
      if sVal = 'pipeline' then Exit; // ignore
      if sVal = 'embankment' then Exit; // ignore
    end
    else
    if sKey = 'area' then
    begin
      sAreaTag := sVal;
    end;
  end;

  if sAreaTag = 'yes' then
    IsArea := True
  else
  if sAreaTag = 'no' then
    IsArea := False;

  if IsArea then
  begin
    AAreaType := FManager.MapTypeConfig.GetTypeInfo(sTypeName);
    if (AAreaType = nil) and (not IsIgnore) then
    begin
      AAreaType := FManager.MapTypeConfig.GetTypeInfo('landuse_other');
    end;
  end
  else
  begin
    AWayType := FManager.MapTypeConfig.GetTypeInfo(sTypeName);
    // undefined way (for debug)
    if (AWayType = nil) and (not IsIgnore) then
    begin
      AWayType := FManager.MapTypeConfig.GetTypeInfo('highway_other');
    end;
  end;

  Result := ((AWayType <> nil) and (not AWayType.IsIgnore))
         or ((AAreaType <> nil) and (not AAreaType.IsIgnore));
end;

function TPbfFileImporter.IsClosedWayRefs(ARefFirst, ARefCount: Integer): Boolean;
begin
  Result := (ARefCount >= 4) and (FWayRefNodeIdxPool[ARefFirst] = FWayRefNodeIdxPool[ARefFirst + ARefCount - 1]);
end;

function TPbfFileImporter.CoordsEqual(const A, B: TGeoPoint): Boolean;
begin
  Result := (A.Lat = B.Lat) and (A.Lon = B.Lon);
end;

function TPbfFileImporter.AppendNodeRefsAsCoords(var ADest: TGeoPointArray; const ARefNodeIdx: TIntegerDynArray;
  ARefFirst, ARefCount: Integer; AReverse: Boolean; ASkipFirst: Boolean): Integer;
var
  i, iStart, iEnd, iStep, NodeIdx: Integer;
begin
  Result := 0;
  if ARefCount <= 0 then
    Exit;

  if AReverse then
  begin
    iStart := ARefFirst + ARefCount - 1;
    iEnd := ARefFirst;
    iStep := -1;
  end
  else
  begin
    iStart := ARefFirst;
    iEnd := ARefFirst + ARefCount - 1;
    iStep := 1;
  end;

  if ASkipFirst then
    iStart := iStart + iStep;

  i := iStart;
  while True do
  begin
    if ((iStep > 0) and (i > iEnd)) or ((iStep < 0) and (i < iEnd)) then
      Break;
    NodeIdx := ARefNodeIdx[i];
    if (NodeIdx >= 0) and (NodeIdx < FNodeCount) then
    begin
      AppendGeoPointToArray(ADest, FNodes[NodeIdx].Coord);
      Inc(Result);
    end;
    i := i + iStep;
  end;
end;

function TPbfFileImporter.AddWay(const AId: Int64; const ARefNodeIdx: TIntegerDynArray; ARefCount: Integer;
  ATagFirst: Integer; ATagCount: Word): Integer;
var
  i, nGrow, OldIdx: Integer;
begin
  Result := -1;
  if ARefCount < 2 then
    Exit;

  if FWayCount >= Length(FWays) then
  begin
    nGrow := FWayCount div 8;
    if nGrow < $10000 then
      nGrow := $10000;
    SetLength(FWays, FWayCount + nGrow);
  end;

  if (FWayRefNodeIdxCount + ARefCount) > Length(FWayRefNodeIdxPool) then
  begin
    nGrow := (FWayRefNodeIdxCount + ARefCount) div 8;
    if nGrow < $10000 then
      nGrow := $10000;
    SetLength(FWayRefNodeIdxPool, (FWayRefNodeIdxCount + ARefCount) + nGrow);
  end;

  Result := FWayCount;
  FWays[Result].Id := AId;
  FWays[Result].RefFirst := FWayRefNodeIdxCount;
  FWays[Result].RefCount := ARefCount;
  FWays[Result].TagSlice.First := ATagFirst;
  FWays[Result].TagSlice.Count := ATagCount;
  FWays[Result].UsedByRelation := False;
  FWays[Result].HasCoords := True;

  for i := 0 to ARefCount - 1 do
  begin
    FWayRefNodeIdxPool[FWayRefNodeIdxCount] := ARefNodeIdx[i];
    Inc(FWayRefNodeIdxCount);
  end;
  Inc(FWayCount);

  // store id -> index (last wins, unlikely duplicates)
  if FWayIndex.TryGetValue(AId, OldIdx) then
    FWayIndex.Add(AId, Result)
  else
    FWayIndex.Add(AId, Result);
end;

function TPbfFileImporter.FindWayIndex(AWayId: Int64; out AIndex: Integer): Boolean;
begin
  Result := FWayIndex.TryGetValue(AWayId, AIndex);
  if Result then
    Result := (AIndex >= 0) and (AIndex < FWayCount) and FWays[AIndex].HasCoords and (FWays[AIndex].RefCount >= 2);
end;

procedure TPbfFileImporter.ProcessRelations(const ABlock: TPbfPrimitiveBlock);
var
  i, n, j, nGrow, mCount: Integer;
  relRec: TPbfRelationRec;
  src: TPbfRelation;
begin
  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnProcessRelations);
  ProfIter(pnProcessRelations, Length(ABlock.Relations));
  {$endif}
  if Length(ABlock.Relations) = 0 then
  begin
    {$ifdef PROFILE_LOAD_PBF}
    ProfLeave(pnProcessRelations);
    {$endif}
    Exit;
  end;

  n := Length(ABlock.Relations);
  if (FRelationCount + n) > Length(FRelations) then
  begin
    nGrow := (FRelationCount + n) div 8;
    if nGrow < $1000 then
      nGrow := $1000;
    SetLength(FRelations, (FRelationCount + n) + nGrow);
  end;

  for i := 0 to n - 1 do
  begin
    src := ABlock.Relations[i];
    relRec.Id := src.Id;

    {$ifdef DEBUG_PRIMITIVE_BLOCK}
    // tags
    _Log(Format('==Rel Id=%d Tags=%s', [src.Id, TagsAsStr(ABlock, src.Tags)]));
    // members
    for j := 0 to Length(src.Members) - 1 do
    begin
      _Log(Format('-Member Ref=%d Type=%d Role=%s', [src.Members[j].Ref, Ord(src.Members[j].MemberType), src.Members[j].Role]));
    end;
    {$endif}

    // Intern relation tags (block string-table IDs -> global string IDs).
    if Length(src.Tags) > 0 then
    begin
      if (FTagPoolCount + Length(src.Tags)) > Length(FTagPool) then
      begin
        nGrow := (FTagPoolCount + Length(src.Tags)) div 8;
        if nGrow < $1000 then
          nGrow := $1000;
        SetLength(FTagPool, (FTagPoolCount + Length(src.Tags)) + nGrow);
      end;
      relRec.TagSlice.First := FTagPoolCount;
      relRec.TagSlice.Count := Word(Length(src.Tags));
      for j := 0 to Length(src.Tags) - 1 do
      begin
        if (src.Tags[j].KeyId >= 0) and (src.Tags[j].KeyId < Length(ABlock.StringTable)) then
          FTagPool[FTagPoolCount].KeyId := InternString(ABlock.StringTable[src.Tags[j].KeyId])
        else
          FTagPool[FTagPoolCount].KeyId := InternString('');
        if (src.Tags[j].ValId >= 0) and (src.Tags[j].ValId < Length(ABlock.StringTable)) then
          FTagPool[FTagPoolCount].ValId := InternString(ABlock.StringTable[src.Tags[j].ValId])
        else
          FTagPool[FTagPoolCount].ValId := InternString('');
        Inc(FTagPoolCount);
      end;
    end
    else
    begin
      relRec.TagSlice.First := PBF_INVALID_TAG_SLICE;
      relRec.TagSlice.Count := 0;
    end;

    // copy members (roles are strings in parsed relation; keep as-is for now)
    mCount := Length(src.Members);
    SetLength(relRec.Members, mCount);
    for j := 0 to mCount - 1 do
      relRec.Members[j] := src.Members[j];

    FRelations[FRelationCount] := relRec;
    Inc(FRelationCount);
  end;
  {$ifdef PROFILE_LOAD_PBF}
  ProfLeave(pnProcessRelations);
  {$endif}
end;

procedure TPbfFileImporter.EmitPendingWays;
var
  i, j, refFirst, refCount: Integer;
  w: TPbfWayRec;
  WayType, AreaType: TTypeInfo;
  MapWay: TMapWay;
  MapArea: TMapArea;
  IsArea: Boolean;
  FirstCoord, LastCoord: TGeoPoint;
  {$ifdef DEBUG}
  s: string;
  ii: Integer;
  {$endif}
begin
  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnEmitPendingWays);
  ProfIter(pnEmitPendingWays, FWayCount);
  {$endif}
  for i := 0 to FWayCount - 1 do
  begin
    w := FWays[i];
    if (not w.HasCoords) or (w.RefCount < 2) then
      Continue;

    {$ifdef DEBUG_WAYS_RAW}
    // own tags
    s := TagSliceAsStr(w.TagSlice);
    _Log(Format('==Way Id=%d Tags=%s', [w.Id, s]));
    // nodes tags
    for j := 0 to refCount - 1 do
    begin
      s := TagSliceAsStr(FNodes[FWayRefNodeIdxPool[refFirst + j]].TagSlice);
      if s <> '' then
        _Log(Format('-Node Id=%d Tags=%s', [FNodeIndex.FKeys[FWayRefNodeIdxPool[refFirst + j]], s]));
    end;
    {$endif}

    if not ResolveWayAreaType(w.TagSlice, IsClosedWayRefs(w.RefFirst, w.RefCount), WayType, AreaType) then
      Continue;

    IsArea := (AreaType <> nil) and (not AreaType.IsIgnore);

    refFirst := w.RefFirst;
    refCount := w.RefCount;

    // If mapped as area but geometry is not closed, fall back to way where possible.
    {FirstCoord := FNodes[FWayRefNodeIdxPool[refFirst]].Coord;
    LastCoord := FNodes[FWayRefNodeIdxPool[refFirst + refCount - 1]].Coord;
    if IsArea and (not CoordsEqual(FirstCoord, LastCoord)) then
    begin
      if (WayType <> nil) and (not WayType.IsIgnore) then
        IsArea := False
      else
        Continue;
    end; }

    // Ways consumed by multipolygon relations are not emitted as standalone areas.
    if w.UsedByRelation and IsArea then
      Continue;

    if IsArea then
    begin
      if refCount < 3 then
        Continue;

      MapArea := TMapArea.Create();
      MapArea.Rings[0].SetType(AreaType);
      MapArea.Rings[0].FeatureValueBuffer.SetType(AreaType);
      ApplyCommonTags(w.TagSlice, MapArea.Rings[0].FeatureValueBuffer);
      MapArea.FileOffset := w.Id;
      {$ifdef DEBUG}
      MapArea.DebugStr := 'Tags: ' + TagSliceAsStr(w.TagSlice);
      {$endif}

      for j := 0 to refCount - 1 do
        AppendGeoPointToArray(MapArea.Rings[0].Nodes, FNodes[FWayRefNodeIdxPool[refFirst + j]].Coord);

      if Length(MapArea.Rings[0].Nodes) >= 3 then
      begin
        MapArea.UpdateBoundingBox();
        FManager.MapData.AreaList.Add(MapArea);
        {$ifdef PROFILE_LOAD_PBF}
        ProfGeomAdd(gkLoadAreaRings);
        ProfGeomAdd(gkLoadAreaPoints, Length(MapArea.Rings[0].Nodes));
        {$endif}
        {$ifdef DEBUG_AREAS}
        s := '';
        for ii := 0 to MapArea.Rings[0].FeatureValueBuffer.FeatureCount-1 do
          s := s + MapArea.Rings[0].FeatureValueBuffer.GetFeature(ii).GetName
             + '=' + MapArea.Rings[0].FeatureValueBuffer.GetValue(ii) + '; ';
        _Log(Format('Area (%s) Id=%d Features=%s', [MapArea.TypeInfo.TypeName, MapArea.FileOffset, s]));
        {$endif}
      end
      else
        MapArea.Free;
    end
    else
    begin
      if (WayType = nil) or WayType.IsIgnore then
        Continue;
      if w.UsedByRelation then
        Continue; // used as relation member; avoid duplicating geometry

      MapWay := TMapWay.Create();
      MapWay.SetType(WayType);
      MapWay.FeatureValueBuffer.SetType(WayType);
      ApplyCommonTags(w.TagSlice, MapWay.FeatureValueBuffer);
      MapWay.FileOffset := w.Id;
      {$ifdef DEBUG}
      MapWay.DebugStr := 'Tags: ' + TagSliceAsStr(w.TagSlice);
      {$endif}

      for j := 0 to refCount - 1 do
        AppendGeoPointToArray(MapWay.Nodes, FNodes[FWayRefNodeIdxPool[refFirst + j]].Coord);

      if Length(MapWay.Nodes) >= 2 then
      begin
        MapWay.UpdateBoundingBox();
        FManager.MapData.WayList.Add(MapWay);
        {$ifdef PROFILE_LOAD_PBF}
        ProfGeomAdd(gkLoadWayPoints, Length(MapWay.Nodes));
        {$endif}
      end
      else
        MapWay.Free;
    end;
  end;
  {$ifdef PROFILE_LOAD_PBF}
  ProfLeave(pnEmitPendingWays);
  {$endif}
end;

procedure TPbfFileImporter.EmitPendingRelations;
var
  r, m, i, j, k, segCount, ringCount: Integer;
  rel: TPbfRelationRec;
  sRelType, sRole: string;
  WayType, AreaType: TTypeInfo;
  MapArea: TMapArea;
  RingCoords: TGeoPointArray;
  SegRefFirst: array of Integer;
  SegRefCount: array of Integer;
  SegUsed: array of Boolean;
  SegRoleOuter: array of Boolean;
  SegWayIndex: array of Integer;
  IsFound: Boolean;
  IsReverse: Boolean;
  StartPt, EndPt, PtA, PtB: TGeoPoint;
  IsOuter: Boolean;
  IsAnyRing: Boolean;
  MemberWayIdx: Integer;
  w: TPbfWayRec;
  s: string;
begin
  SetLength(SegRefFirst, 0);
  SetLength(SegRefCount, 0);
  SetLength(SegUsed, 0);
  SetLength(SegRoleOuter, 0);
  SetLength(SegWayIndex, 0);

  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnEmitPendingRelations);
  ProfIter(pnEmitPendingRelations, FRelationCount);
  {$endif}
  for r := 0 to FRelationCount - 1 do
  begin
    rel := FRelations[r];
    if Length(rel.Members) = 0 then
      Continue;

    sRelType := GetTagValue(rel.TagSlice, 'type');
    if (sRelType <> 'multipolygon') and (sRelType <> 'boundary') then
      Continue;

    // Determine area type from relation tags (prefer explicit area mapping).
    WayType := nil;
    AreaType := nil;
    if not ResolveWayAreaType(rel.TagSlice, True, WayType, AreaType) then
      AreaType := nil;

    {$ifdef DEBUG_RELATIONS}
    if Assigned(AreaType) then
      s := AreaType.TypeName
    else
      s := '';
    _Log(Format('Rel (%s) Id=%d Tags=%s', [s, rel.Id, TagSliceAsStr(rel.TagSlice)]));
    {$endif}

    if Assigned(AreaType) and AreaType.IsIgnore then
    begin
      {$ifdef DEBUG_RELATIONS}
      _Log('Skip, type ignored');
      {$endif}
      Continue;
    end;

    // Collect way member segments (as refs into node-index pool)
    segCount := 0;

    for m := 0 to Length(rel.Members) - 1 do
    begin
      if rel.Members[m].MemberType <> pmtWay then
        Continue;
      sRole := rel.Members[m].Role;
      if (sRole <> 'outer') and (sRole <> 'inner') and (sRole <> '') then
      begin
        {$ifdef DEBUG_RELATIONS}
        _Log(Format('Skip member [%d] Role=%s', [m, sRole]));
        {$endif}
        Continue;
      end;

      if not FindWayIndex(rel.Members[m].Ref, MemberWayIdx) then
      begin
        {$ifdef DEBUG_RELATIONS}
        _Log(Format('Skip member [%d] Way ref=%d not found', [m, rel.Members[m].Ref]));
        {$endif}
        Continue;
      end;

      w := FWays[MemberWayIdx];
      if w.RefCount < 2 then
      begin
        {$ifdef DEBUG_RELATIONS}
        _Log(Format('Skip member [%d] Way ref=%d ref_count=%d', [m, rel.Members[m].Ref, w.RefCount]));
        {$endif}
        Continue;
      end;

      // If relation has no area tags, infer type from first outer member way.
      if (AreaType = nil) and (sRole <> 'inner') then
      begin
        ResolveWayAreaType(w.TagSlice, IsClosedWayRefs(w.RefFirst, w.RefCount), WayType, AreaType);
        {$ifdef DEBUG_RELATIONS}
        s := '';
        if Assigned(WayType) then
          s := s + ' WayType=' + WayType.TypeName;
        if Assigned(AreaType) then
          s := s + ' AreaType=' + AreaType.TypeName;
        _Log(Format('Member [%d] Way ref=%d %s', [m, rel.Members[m].Ref, s]));
        {$endif}
      end;

      if segCount >= Length(SegRefFirst) then
      begin
        if segCount = 0 then
        begin
          SetLength(SegRefFirst, 8);
          SetLength(SegRefCount, 8);
          SetLength(SegUsed, 8);
          SetLength(SegRoleOuter, 8);
          SetLength(SegWayIndex, 8);
        end
        else
        begin
          SetLength(SegRefFirst, segCount * 2);
          SetLength(SegRefCount, segCount * 2);
          SetLength(SegUsed, segCount * 2);
          SetLength(SegRoleOuter, segCount * 2);
          SetLength(SegWayIndex, segCount * 2);
        end;
        {$ifdef PROFILE_LOAD_PBF}
        ProfSample(atLoadSegRefCap, Length(SegRefFirst));
        {$endif}
      end;

      SegRefFirst[segCount] := w.RefFirst;
      SegRefCount[segCount] := w.RefCount;
      SegUsed[segCount] := False;
      SegRoleOuter[segCount] := (sRole <> 'inner'); // default/empty -> outer
      SegWayIndex[segCount] := MemberWayIdx;
      Inc(segCount);
    end;
    // !!!
    if rel.Id = 19788 then
      beep;

    if (segCount = 0) or (AreaType = nil) or AreaType.IsIgnore then
      Continue;

    MapArea := TMapArea.Create();
    MapArea.Rings[0].SetType(AreaType);
    MapArea.Rings[0].FeatureValueBuffer.SetType(AreaType);
    ApplyCommonTags(rel.TagSlice, MapArea.Rings[0].FeatureValueBuffer);
    MapArea.FileOffset := rel.Id;
    {$ifdef DEBUG}
    MapArea.DebugStr := 'Tags: ' + TagSliceAsStr(rel.TagSlice);
    //MapArea.Rings[0].DebugStr := 'Tags: ' + TagSliceAsStr(rel.TagSlice);
    {$endif}

    // Rebuild rings list
    SetLength(MapArea.Rings, 0);
    ringCount := 0;
    IsAnyRing := False;

    for i := 0 to segCount - 1 do
    begin
      if SegUsed[i] then
        Continue;

      // start a new ring from segment i
      {$ifdef PROFILE_LOAD_PBF}
      ProfEnter(pnEmitPendingRelationsStitch);
      ProfIter(pnEmitPendingRelationsStitch);
      {$endif}
      SetLength(RingCoords, 0);
      AppendNodeRefsAsCoords(RingCoords, FWayRefNodeIdxPool, SegRefFirst[i], SegRefCount[i], False, False);
      SegUsed[i] := True;
      IsOuter := SegRoleOuter[i];
      if Length(RingCoords) = 0 then
      begin
        {$ifdef PROFILE_LOAD_PBF}
        ProfLeave(pnEmitPendingRelationsStitch);
        {$endif}
        Continue;
      end;
      StartPt := RingCoords[0];
      EndPt := RingCoords[High(RingCoords)];
      MemberWayIdx := SegWayIndex[i];

      // try to extend until closed or no match
      for k := 0 to segCount - 1 do
      begin
        if CoordsEqual(StartPt, EndPt) then
          Break;

        IsFound := False;
        for j := 0 to segCount - 1 do
        begin
          if SegUsed[j] then
            Continue;
          // only stitch segments of same role
          if SegRoleOuter[j] <> IsOuter then
            Continue;

          PtA := FNodes[FWayRefNodeIdxPool[SegRefFirst[j]]].Coord;
          PtB := FNodes[FWayRefNodeIdxPool[SegRefFirst[j] + SegRefCount[j] - 1]].Coord;
          IsReverse := False;

          if CoordsEqual(EndPt, PtA) then
            IsReverse := False
          else if CoordsEqual(EndPt, PtB) then
            IsReverse := True
          else
            Continue;

          AppendNodeRefsAsCoords(RingCoords, FWayRefNodeIdxPool, SegRefFirst[j], SegRefCount[j], IsReverse, True);
          SegUsed[j] := True;
          EndPt := RingCoords[High(RingCoords)];
          IsFound := True;
          Break;
        end;

        if not IsFound then
          Break;
      end;
      {$ifdef PROFILE_LOAD_PBF}
      ProfLeave(pnEmitPendingRelationsStitch);
      ProfSample(atLoadRingCoordsCap, Length(RingCoords));
      {$endif}

      if (Length(RingCoords) < 4) or (not CoordsEqual(RingCoords[0], RingCoords[High(RingCoords)])) then
        Continue;

      // Add ring
      if ringCount >= Length(MapArea.Rings) then
        SetLength(MapArea.Rings, ringCount + 1);
      MapArea.Rings[ringCount].Init();
      MapArea.Rings[ringCount].SetType(AreaType);
      MapArea.Rings[ringCount].FeatureValueBuffer.SetType(AreaType);
      ApplyCommonTags(rel.TagSlice, MapArea.Rings[ringCount].FeatureValueBuffer);
      if IsOuter then
        MapArea.Rings[ringCount].Ring := OUTER_RING_ID
      else
        MapArea.Rings[ringCount].Ring := OUTER_RING_ID + 1;
      MapArea.Rings[ringCount].Nodes := Copy(RingCoords);
      {$ifdef DEBUG}
      MapArea.Rings[ringCount].DebugStr := 'Tags: ' + TagSliceAsStr(FWays[MemberWayIdx].TagSlice);
      {$endif}
      Inc(ringCount);
      IsAnyRing := True;
      {$ifdef PROFILE_LOAD_PBF}
      ProfGeomAdd(gkLoadAreaRings);
      ProfGeomAdd(gkLoadAreaPoints, Length(RingCoords));
      {$endif}
    end;

    if (not IsAnyRing) or (ringCount = 0) then
    begin
      MapArea.Free;
      Continue;
    end;

    // Ensure there is at least one outer ring; painter expects outer rings.
    IsFound := False;
    for i := 0 to ringCount - 1 do
      if MapArea.Rings[i].IsOuterRing() then
      begin
        IsFound := True;
        Break;
      end;
    if not IsFound then
    begin
      // promote first ring to outer
      MapArea.Rings[0].Ring := OUTER_RING_ID;
    end;

    // Mark member ways as used (so we don't emit duplicate standalone areas)
    for i := 0 to segCount - 1 do
    begin
      if (SegWayIndex[i] >= 0) and (SegWayIndex[i] < FWayCount) then
        FWays[SegWayIndex[i]].UsedByRelation := True;
    end;

    MapArea.UpdateBoundingBox();
    FManager.MapData.AreaList.Add(MapArea);
  end;
  {$ifdef PROFILE_LOAD_PBF}
  ProfSample(atLoadSegRefCap, Length(SegRefFirst));
  ProfSample(atLoadRingCoordsCap, Length(RingCoords));
  ProfLeave(pnEmitPendingRelations);
  {$endif}
end;

procedure TPbfFileImporter.ProcessNodes(const ABlock: TPbfPrimitiveBlock);
var
  i, j, nGrow, NodeIndex: Integer;
  PbfNode: TPbfNode;
  Coord: TGeoPoint;
  NodeType: TTypeInfo;
  MapNode: TMapNode;
  HasUsefulTags: Boolean;
  TagSlice: TPbfTagSlice;
begin
  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnProcessNodes);
  ProfIter(pnProcessNodes, Length(ABlock.Nodes));
  {$endif}
  for i := 0 to Length(ABlock.Nodes) - 1 do
  begin
    PbfNode := ABlock.Nodes[i];

    Coord.Init(PbfNode.Lat, PbfNode.Lon);
    NodeIndex := AddNodeCoord(Coord);
    FNodeIndex.Add(PbfNode.Id, NodeIndex);

    HasUsefulTags := Length(PbfNode.Tags) > 0;
    if not HasUsefulTags then
      Continue;

    // Intern tags once into global pool and store slice on node (for future use by ways).
    if (FTagPoolCount + Length(PbfNode.Tags)) > Length(FTagPool) then
    begin
      nGrow := (FTagPoolCount + Length(PbfNode.Tags)) div 8;
      if nGrow < $1000 then
        nGrow := $1000;
      SetLength(FTagPool, (FTagPoolCount + Length(PbfNode.Tags)) + nGrow);
    end;
    TagSlice.First := FTagPoolCount;
    TagSlice.Count := Word(Length(PbfNode.Tags));
    for j := 0 to Length(PbfNode.Tags) - 1 do
    begin
      if (PbfNode.Tags[j].KeyId >= 0) and (PbfNode.Tags[j].KeyId < Length(ABlock.StringTable)) then FTagPool[FTagPoolCount].KeyId := InternString(ABlock.StringTable[PbfNode.Tags[j].KeyId]) else FTagPool[FTagPoolCount].KeyId := InternString('');
      if (PbfNode.Tags[j].ValId >= 0) and (PbfNode.Tags[j].ValId < Length(ABlock.StringTable)) then FTagPool[FTagPoolCount].ValId := InternString(ABlock.StringTable[PbfNode.Tags[j].ValId]) else FTagPool[FTagPoolCount].ValId := InternString('');
      Inc(FTagPoolCount);
    end;
    FNodes[NodeIndex].TagSlice := TagSlice;

    {$ifdef DEBUG_PRIMITIVE_BLOCK}
    _Log(Format('Node Id=%d Lat=%f Lon=%f Tags=%s', [PbfNode.Id, PbfNode.Lat, PbfNode.Lon, TagsAsStr(ABlock, PbfNode.Tags)]));
    {$endif}

    NodeType := ResolveNodeType(TagSlice);
    if (NodeType = nil) or NodeType.IsIgnore then
      Continue;

    MapNode := TMapNode.Create();
    MapNode.FileOffset := PbfNode.Id;
    MapNode.SetType(NodeType);
    MapNode.FeatureValueBuffer.SetType(NodeType);
    MapNode.Coord := Coord;
    ApplyCommonTags(TagSlice, MapNode.FeatureValueBuffer);
    FManager.MapData.NodeList.Add(MapNode);
  end;
  {$ifdef PROFILE_LOAD_PBF}
  ProfLeave(pnProcessNodes);
  {$endif}
end;

procedure TPbfFileImporter.ProcessWays(const ABlock: TPbfPrimitiveBlock);
var
  i, j, nGrow, NodeIndex, RefCount: Integer;
  w: TPbfWay;
  RefNodeIdx: TIntegerDynArray;
  IsOk: Boolean;
  TagSlice: TPbfTagSlice;
begin
  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnProcessWays);
  ProfIter(pnProcessWays, Length(ABlock.Ways));
  {$endif}
  for i := 0 to Length(ABlock.Ways) - 1 do
  begin
    w := ABlock.Ways[i];
    if Length(w.Refs) < 2 then
      Continue;

    {$ifdef DEBUG_PRIMITIVE_BLOCK}
    _Log(Format('Way Id=%d Refs=%d Tags=%s', [w.Id, Length(w.Refs), TagsAsStr(ABlock, w.Tags)]));
    {$endif}

    // Resolve node refs to node indices now (fast and compact). Keep only indices.
    RefCount := Length(w.Refs);
    SetLength(RefNodeIdx, RefCount);
    IsOk := True;
    for j := 0 to RefCount - 1 do
    begin
      if not FNodeIndex.TryGetValue(w.Refs[j], NodeIndex) then
      begin
        IsOk := False;
        Break;
      end;
      RefNodeIdx[j] := NodeIndex;
    end;
    if not IsOk then
      Continue;

    // Intern way tags into global pool and store only a slice.
    if Length(w.Tags) > 0 then
    begin
      if (FTagPoolCount + Length(w.Tags)) > Length(FTagPool) then
      begin
        nGrow := (FTagPoolCount + Length(w.Tags)) div 8;
        if nGrow < $1000 then
          nGrow := $1000;
        SetLength(FTagPool, (FTagPoolCount + Length(w.Tags)) + nGrow);
      end;
      TagSlice.First := FTagPoolCount;
      TagSlice.Count := Word(Length(w.Tags));
      for j := 0 to Length(w.Tags) - 1 do
      begin
        if (w.Tags[j].KeyId >= 0) and (w.Tags[j].KeyId < Length(ABlock.StringTable)) then FTagPool[FTagPoolCount].KeyId := InternString(ABlock.StringTable[w.Tags[j].KeyId]) else FTagPool[FTagPoolCount].KeyId := InternString('');
        if (w.Tags[j].ValId >= 0) and (w.Tags[j].ValId < Length(ABlock.StringTable)) then FTagPool[FTagPoolCount].ValId := InternString(ABlock.StringTable[w.Tags[j].ValId]) else FTagPool[FTagPoolCount].ValId := InternString('');
        Inc(FTagPoolCount);
      end;
    end
    else
    begin
      TagSlice.First := PBF_INVALID_TAG_SLICE;
      TagSlice.Count := 0;
    end;

    AddWay(w.Id, RefNodeIdx, RefCount, TagSlice.First, TagSlice.Count);
  end;
  {$ifdef PROFILE_LOAD_PBF}
  ProfLeave(pnProcessWays);
  {$endif}
end;

procedure TPbfFileImporter.ProcessPrimitiveBlock(const ABlock: TPbfPrimitiveBlock);
begin
  {$ifdef DEBUG_PRIMITIVE_BLOCK}
  _Log(Format('==PrimitiveBlock  Granularity=%d  LatOffset=%d  LonOffset=%d  DateGranularity=%d' + sLinebreak
    + 'StringTable Count=%d' + sLinebreak
    + 'Nodes Count=%d' + sLinebreak
    + 'Ways Count=%d' + sLinebreak
    + 'Relations Count=%d',
    [ABlock.Granularity, ABlock.LatOffset, ABlock.LonOffset, ABlock.DateGranularity,
    Length(ABlock.StringTable), Length(ABlock.Nodes), Length(ABlock.Ways), Length(ABlock.Relations)]
    ));
  {$endif}

  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnProcessPrimitiveBlock);
  {$endif}
  // First pass in block: nodes (fill node-id -> node index and store compact node recs)
  ProcessNodes(ABlock);
  // Second pass: ways (resolve refs via node index, store compact way recs)
  ProcessWays(ABlock);
  // Collect relations for post-pass (after all ways from all blocks are known)
  ProcessRelations(ABlock);
  {$ifdef PROFILE_LOAD_PBF}
  ProfLeave(pnProcessPrimitiveBlock);
  {$endif}
end;

function TPbfFileImporter.Import(AManager: TMapManager; const AFileName: string): Boolean;
var
  FS: TFileStream;
  Reader: TPbfBlobReader;
  BlockType: string;
  Data: TBytes;
  Block: TPbfPrimitiveBlock;
begin
  Result := False;
  Init(AManager);
  try
    if not FileExists(AFileName) then
      Exit;

    FS := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
    Reader := TPbfBlobReader.Create(FS, True);
    try
      BlockType := '';
      {$ifdef PROFILE_LOAD_PBF}
      ProfEnter(pnReadParseBlocks);
      {$endif}
      while True do
      begin
        {$ifdef PROFILE_LOAD_PBF}
        ProfEnter(pnNextBlock);
        {$endif}
        if not Reader.NextBlock(BlockType, Data) then
        begin
          {$ifdef PROFILE_LOAD_PBF}
          ProfLeave(pnNextBlock);
          {$endif}
          Break;
        end;
        {$ifdef PROFILE_LOAD_PBF}
        ProfLeave(pnNextBlock);
        ProfIter(pnReadParseBlocks);
        {$endif}
        if BlockType = 'OSMData' then
        begin
          Block := ParsePrimitiveBlock(Data);
          ProcessPrimitiveBlock(Block);
        end
        else
        if BlockType = 'OSMHeader' then
        begin
          // skip header
        end;
        {$ifdef PROFILE_LOAD_PBF}
        ProfileArrays;
        {$endif}
      end;
      {$ifdef PROFILE_LOAD_PBF}
      ProfLeave(pnReadParseBlocks);
      {$endif}

      // truncate unused array items
      SetLength(FRelations, FRelationCount);
      SetLength(FWays, FWayCount);
      SetLength(FWayRefNodeIdxPool, FWayRefNodeIdxCount);
      SetLength(FNodes, FNodeCount);
      SetLength(FTagPool, FTagPoolCount);
      {$ifdef PROFILE_LOAD_PBF}
      ProfileArrays;
      {$endif}

      // Assemble multipolygon/boundary relations and emit remaining ways/areas.
      EmitPendingRelations();
      EmitPendingWays();
      {$ifdef PROFILE_LOAD_PBF}
      ProfileArrays;
      {$endif}

      Result := True;
    finally
      Reader.Free; // frees FS (owns stream)
    end;
  finally
    Done;
  end;
end;

end.
