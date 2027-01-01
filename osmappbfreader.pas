(*
  OsMap components for offline rendering and routing functionalities
  based on OpenStreetMap data

  Copyright (C) 2026  Sergey Bodrov
*)
(*
  OSM PBF (Protocolbuffer Binary Format) low-level reader.

  https://wiki.openstreetmap.org/wiki/PBF_Format

  Reads .osm.pbf file blocks
  Supports Blob payloads: raw and zlib_data.
  Decodes OSM primitive blocks: stringtable, PrimitiveGroup (DenseNodes, Nodes, Ways,
    Relations) with delta decoding.
*)
unit OsMapPbfReader;

{$ifdef FPC}
{$mode objfpc}{$H+}
{$endif}

interface

uses
  SysUtils, Classes, Types, ZStream;

type
  TPbfStringTable = array of string;

  TPbfTag = record
    KeyId: Integer; // index in PrimitiveBlock.StringTable
    ValId: Integer; // index in PrimitiveBlock.StringTable
  end;
  TPbfTagArray = array of TPbfTag;

  TPbfNode = record
    Id: Int64;
    Lat: Double;   // degrees
    Lon: Double;   // degrees
    Tags: TPbfTagArray;
  end;
  TPbfNodeArray = array of TPbfNode;

  TPbfWay = record
    Id: Int64;
    Refs: TInt64DynArray; // node ids (delta-decoded)
    Tags: TPbfTagArray;
  end;
  TPbfWayArray = array of TPbfWay;

  TPbfMemberType = (pmtNode, pmtWay, pmtRelation);

  TPbfRelationMember = record
    Ref: Int64;           // delta-decoded id
    MemberType: TPbfMemberType;
    Role: string;
  end;
  TPbfRelationMemberArray = array of TPbfRelationMember;

  TPbfRelation = record
    Id: Int64;
    Members: TPbfRelationMemberArray;
    Tags: TPbfTagArray;
  end;
  TPbfRelationArray = array of TPbfRelation;

  { Parsed content of one OSM PrimitiveBlock (may contain multiple groups). }
  TPbfPrimitiveBlock = record
    Granularity: Integer;
    LatOffset: Int64;
    LonOffset: Int64;
    DateGranularity: Integer;
    StringTable: TPbfStringTable;
    Nodes: TPbfNodeArray;
    Ways: TPbfWayArray;
    Relations: TPbfRelationArray;
  end;

  EPbfError = class(Exception);

  { TPbfBlobReader - reads OSM PBF file and yields decompressed blocks. }
  TPbfBlobReader = class
  private
    FStream: TStream;
    FOwnsStream: Boolean;
    FBuffer: TBytes;

    procedure EnsureBuffer(ASize: Integer);
    function ReadBlobHeader(var AType: string; out ADataSize: Integer): Boolean;
    function ReadBlobPayload(ADataSize: Integer; var AData: TBytes): Boolean;
    function DecompressZlib(const ASource: TBytes; ASourceOffset, ASourceSize, ARawSize: Integer): TBytes;
  public
    constructor Create(AStream: TStream; AOwnsStream: Boolean = False);
    destructor Destroy; override;

    { Read next OSMHeader or OSMData block.
      Returns False on EOF. For OSMHeader, ABlockType='OSMHeader' and AData is header bytes.
      For OSMData, ABlockType='OSMData' and AData is decompressed PrimitiveBlock bytes. }
    function NextBlock(var ABlockType: string; var AData: TBytes): Boolean;
  end;

{ Parse decompressed PrimitiveBlock bytes into structured data }
function ParsePrimitiveBlock(const AData: TBytes): TPbfPrimitiveBlock;

{ Decode one unsigned varint from buffer }
function PbfReadVarint(const ABuf: PByte; ABufSize: Integer; var APos: Integer;
  out AValue: UInt64): Boolean;
{ Decode signed ZigZag varint }
function PbfReadSVarint(const ABuf: PByte; ABufSize: Integer; var APos: Integer;
  out AValue: Int64): Boolean;

implementation

uses OsMapProfile;

const
  // protobuf wire types
  PBF_WIRE_VARINT = 0;
  PBF_WIRE_64BIT  = 1;
  PBF_WIRE_LEN    = 2;
  PBF_WIRE_32BIT  = 5;

  // BlobHeader fields
  BH_FIELD_TYPE      = 1;
  BH_FIELD_DATASIZE  = 3;

  // Blob fields
  BLOB_FIELD_RAW       = 1;
  BLOB_FIELD_RAW_SIZE  = 2;
  BLOB_FIELD_ZLIB_DATA = 3;
  BLOB_FIELD_LZMA_DATA = 4;
  BLOB_FIELD_BZIP2_DATA = 5;
  BLOB_FIELD_LZ4_DATA  = 6;
  BLOB_FIELD_ZSTD_DATA = 7;

  // PrimitiveBlock
  PB_FIELD_STRINGTABLE      = 1;
  PB_FIELD_PRIMITIVEGROUP   = 2;
  PB_FIELD_GRANULARITY      = 17;
  PB_FIELD_DATE_GRANULARITY = 18;
  PB_FIELD_LAT_OFFSET       = 19;
  PB_FIELD_LON_OFFSET       = 20;

  // StringTable
  ST_FIELD_S = 1;

  // PrimitiveGroup
  PG_FIELD_NODES     = 1;
  PG_FIELD_DENSE     = 2;
  PG_FIELD_WAYS      = 3;
  PG_FIELD_RELATIONS = 4;

  // Node
  N_FIELD_ID   = 1;
  N_FIELD_KEYS = 2;
  N_FIELD_VALS = 3;
  N_FIELD_LAT  = 8;
  N_FIELD_LON  = 9;

  // DenseNodes
  DN_FIELD_ID        = 1;  // packed sint64 delta
  DN_FIELD_LAT       = 8;  // packed sint64 delta
  DN_FIELD_LON       = 9;  // packed sint64 delta
  DN_FIELD_KEYS_VALS = 10; // packed int32

  // Way
  W_FIELD_ID   = 1;
  W_FIELD_KEYS = 2;
  W_FIELD_VALS = 3;
  W_FIELD_REFS = 8; // packed sint64 delta

  // Relation
  R_FIELD_ID        = 1;
  R_FIELD_KEYS      = 2;
  R_FIELD_VALS      = 3;
  R_FIELD_ROLES_SID = 8;  // packed int32
  R_FIELD_MEMIDS    = 9;  // packed sint64 delta
  R_FIELD_TYPES     = 10; // packed enum

procedure PbfError(const AMsg: string);
begin
  raise EPbfError.Create(AMsg);
end;

function PbfReadVarint(const ABuf: PByte; ABufSize: Integer; var APos: Integer; out AValue: UInt64): Boolean;
var
  Shift: Integer;
  B: Byte;
begin
  AValue := 0;
  Shift := 0;
  while APos < ABufSize do
  begin
    B := ABuf[APos];
    Inc(APos);
    if Shift < 64 then
      AValue := AValue or (UInt64(B and $7F) shl Shift);
    if (B and $80) = 0 then
    begin
      Result := True;
      Exit;
    end;
    Inc(Shift, 7);
    if Shift > 70 then
    begin
      Result := False;
      Exit;
    end;
  end;
  Result := False;
end;

function PbfReadSVarint(const ABuf: PByte; ABufSize: Integer; var APos: Integer; out AValue: Int64): Boolean;
var
  U: UInt64;
begin
  AValue := 0;
  Result := PbfReadVarint(ABuf, ABufSize, APos, U);
  if not Result then
    Exit;
  // ZigZag decode
  AValue := Int64((U shr 1) xor (UInt64(-(Int64(U) and 1))));
end;

function PbfReadFixed32(const ABuf: PByte; ABufSize: Integer; var APos: Integer; out AValue: Cardinal): Boolean;
begin
  AValue := 0;
  Result := (APos + 4) <= ABufSize;
  if not Result then
    Exit;
  Move(ABuf[APos], AValue, 4);
  Inc(APos, 4);
end;

function PbfReadFixed64(const ABuf: PByte; ABufSize: Integer; var APos: Integer; out AValue: UInt64): Boolean;
begin
  AValue := 0;
  Result := (APos + 8) <= ABufSize;
  if not Result then
    Exit;
  Move(ABuf[APos], AValue, 8);
  Inc(APos, 8);
end;

function PbfReadLength(const ABuf: PByte; ABufSize: Integer; var APos: Integer; out ALen: Integer): Boolean;
var
  U: UInt64;
begin
  Result := PbfReadVarint(ABuf, ABufSize, APos, U);
  if (not Result) or (U > UInt64(MaxInt)) then
  begin
    ALen := 0;
    Result := False;
    Exit;
  end;
  ALen := Integer(U);
  if (ALen < 0) or (APos + ALen > ABufSize) then
  begin
    Result := False;
    ALen := 0;
  end;
end;

procedure PbfSkipField(const ABuf: PByte; ABufSize: Integer; var APos: Integer; AWireType: Integer);
var
  iLen: Integer;
  Dummy32: Cardinal;
  Dummy64: UInt64;
begin
  case AWireType of
    PBF_WIRE_VARINT:
    begin
      if not PbfReadVarint(ABuf, ABufSize, APos, Dummy64) then
        PbfError('PBF: invalid varint');
    end;

    PBF_WIRE_64BIT:
    begin
      if not PbfReadFixed64(ABuf, ABufSize, APos, Dummy64) then
        PbfError('PBF: invalid fixed64');
    end;

    PBF_WIRE_LEN:
    begin
      if not PbfReadLength(ABuf, ABufSize, APos, iLen) then
        PbfError('PBF: invalid length-delimited field');
      Inc(APos, iLen);
    end;

    PBF_WIRE_32BIT:
    begin
      if not PbfReadFixed32(ABuf, ABufSize, APos, Dummy32) then
        PbfError('PBF: invalid fixed32');
    end;
  else
    PbfError('PBF: unknown wire type ' + IntToStr(AWireType));
  end;
end;

function PbfReadKey(const ABuf: PByte; ABufSize: Integer; var APos: Integer;
  out AFieldNum: Integer; out AWireType: Integer): Boolean;
var
  Key: UInt64;
begin
  AFieldNum := 0;
  AWireType := 0;
  Result := False;
  if APos >= ABufSize then
    Exit;
  Result := PbfReadVarint(ABuf, ABufSize, APos, Key);
  if Result then
  begin
    AWireType := Integer(Key and $07);
    AFieldNum := Integer(Key shr 3);
  end;
end;

function PbfReadBytes(const ABuf: PByte; ABufSize: Integer; var APos: Integer; var AData: TBytes): Boolean;
var
  Len: Integer;
begin
  Result := PbfReadLength(ABuf, ABufSize, APos, Len);
  if not Result then
  begin
    SetLength(AData, 0);
    Exit;
  end;
  SetLength(AData, Len);
  if Len > 0 then
    Move(ABuf[APos], AData[0], Len);
  Inc(APos, Len);
end;

function PbfReadString(const ABuf: PByte; ABufSize: Integer; var APos: Integer; var AStr: string): Boolean;
var
  Len: Integer;
  Raw: RawByteString;
begin
  Result := PbfReadLength(ABuf, ABufSize, APos, Len);
  if not Result then
  begin
    AStr := '';
    Exit;
  end;
  SetLength(Raw, Len);
  if Len > 0 then
    Move(ABuf[APos], Raw[1], Len);
  Inc(APos, Len);
  // PBF strings are UTF-8
  SetCodePage(Raw, CP_UTF8, False);
  AStr := string(Raw);
end;

function PbfReadPackedInt64(const ABuf: PByte; ABufSize: Integer; var APos: Integer;
  var AValues: TInt64DynArray; var ACount: Integer): Boolean;
var
  Len, EndPos: Integer;
  V: Int64;
begin
  ACount := 0;
  Result := PbfReadLength(ABuf, ABufSize, APos, Len);
  if not Result then Exit;
  EndPos := APos + Len;
  while APos < EndPos do
  begin
    if not PbfReadSVarint(ABuf, ABufSize, APos, V) then
    begin
      Result := False;
      Exit;
    end;
    if ACount >= Length(AValues) then
      SetLength(AValues, (ACount + 1) * 2);
    AValues[ACount] := V;
    Inc(ACount);
  end;
  SetLength(AValues, ACount);
  Result := (APos = EndPos);
end;

function PbfReadPackedUInt32AsInt(const ABuf: PByte; ABufSize: Integer; var APos: Integer;
  var AValues: TIntegerDynArray; var ACount: Integer): Boolean;
var
  Len, EndPos: Integer;
  U: UInt64;
begin
  ACount := 0;
  Result := PbfReadLength(ABuf, ABufSize, APos, Len);
  if not Result then Exit;
  EndPos := APos + Len;
  while APos < EndPos do
  begin
    if not PbfReadVarint(ABuf, ABufSize, APos, U) then
    begin
      Result := False;
      Exit;
    end;
    if ACount >= Length(AValues) then
      SetLength(AValues, (ACount + 1) * 2);
    AValues[ACount] := Integer(U);
    Inc(ACount);
  end;
  SetLength(AValues, ACount);
  Result := (APos = EndPos);
end;

function PbfReadPackedUInt32AsIntUnpackedOrPacked(const ABuf: PByte; AFieldLen: Integer; AFieldPos: Integer;
  var AValues: TIntegerDynArray; var ACount: Integer): Boolean;
var
  CurPos, EndPos: Integer;
  U: UInt64;
begin
  ACount := 0;
  CurPos := AFieldPos;
  EndPos := AFieldPos + AFieldLen;
  while CurPos < EndPos do
  begin
    if not PbfReadVarint(ABuf, EndPos, CurPos, U) then
    begin
      Result := False;
      Exit;
    end;
    if ACount >= Length(AValues) then
      SetLength(AValues, (ACount + 1) * 2);
    AValues[ACount] := Integer(U);
    Inc(ACount);
  end;
  SetLength(AValues, ACount);
  Result := (CurPos = EndPos);
end;

{ TPbfBlobReader }

constructor TPbfBlobReader.Create(AStream: TStream; AOwnsStream: Boolean);
begin
  inherited Create;
  FStream := AStream;
  FOwnsStream := AOwnsStream;
  SetLength(FBuffer, 0);
end;

destructor TPbfBlobReader.Destroy;
begin
  if FOwnsStream then
    FreeAndNil(FStream);
  inherited Destroy;
end;

procedure TPbfBlobReader.EnsureBuffer(ASize: Integer);
begin
  if Length(FBuffer) < ASize then
    SetLength(FBuffer, ASize);
end;

function TPbfBlobReader.ReadBlobHeader(var AType: string; out ADataSize: Integer): Boolean;
var
  HeaderLenBE: Cardinal;
  n: Integer;
  iPos, FieldNum, WireType, iLen, HeaderLen: Integer;
  u: UInt64;
  s: string;
  pBuf: PByte;
begin
  // message BlobHeader
  // required type: string  = 1;
  // optional indexdata: bytes = 2;
  // required datasize: int32  = 3;

  AType := '';
  ADataSize := 0;
  Result := False;

  if FStream = nil then
    Exit;
  if FStream.Position >= FStream.Size then
    Exit;

  n := FStream.Read(HeaderLenBE, SizeOf(HeaderLenBE));
  if n = 0 then
    Exit; // EOF
  if n <> SizeOf(HeaderLenBE) then
    PbfError('PBF: truncated blob header length');

  // BlobHeader length is big-endian uint32
  HeaderLenBE := ((HeaderLenBE and $FF) shl 24) or ((HeaderLenBE and $FF00) shl 8)
    or ((HeaderLenBE and $FF0000) shr 8) or ((HeaderLenBE shr 24) and $FF);

  if (HeaderLenBE = 0) or (HeaderLenBE > 64 * 1024) then
    PbfError('PBF: invalid BlobHeader length');

  HeaderLen := Integer(HeaderLenBE);
  EnsureBuffer(HeaderLen);
  if FStream.Read(FBuffer[0], HeaderLen) <> HeaderLen then
    PbfError('PBF: truncated BlobHeader');

  pBuf := @FBuffer[0];
  iPos := 0;
  while iPos < HeaderLen do
  begin
    if not PbfReadKey(pBuf, HeaderLen, iPos, FieldNum, WireType) then
      PbfError('PBF: invalid BlobHeader key');
    case FieldNum of
      BH_FIELD_TYPE:
      begin
        if not PbfReadString(pBuf, HeaderLen, iPos, s) then
          PbfError('PBF: invalid BlobHeader.type');
        AType := s;
      end;

      BH_FIELD_DATASIZE:
      begin
        if not PbfReadVarint(pBuf, HeaderLen, iPos, u) then
          PbfError('PBF: invalid BlobHeader.datasize');
        ADataSize := Integer(u);
      end;
    else
      begin
        // indexdata or unknown
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(pBuf, HeaderLen, iPos, iLen) then
            PbfError('PBF: invalid BlobHeader field');
          Inc(iPos, iLen);
        end
        else
          PbfSkipField(pBuf, HeaderLen, iPos, WireType);
      end;
    end;
  end;

  if (AType = '') or (ADataSize <= 0) then
    PbfError('PBF: incomplete BlobHeader');
  Result := True;
end;

function TPbfBlobReader.DecompressZlib(const ASource: TBytes; ASourceOffset, ASourceSize, ARawSize: Integer): TBytes;
var
  Src: TMemoryStream;
  Dst: TMemoryStream;
  Decomp: TDecompressionStream;
  ReadCount: Integer;
  Chunk: array[0..8191] of Byte;
begin
  SetLength(Result, 0);
  Src := TMemoryStream.Create();
  Dst := TMemoryStream.Create();
  try
    if ASourceSize > 0 then
      Src.WriteBuffer(ASource[ASourceOffset], ASourceSize);
    Src.Position := 0;
    Decomp := TDecompressionStream.Create(Src);
    try
      repeat
        ReadCount := Decomp.Read(Chunk[0], SizeOf(Chunk));
        if ReadCount > 0 then
          Dst.WriteBuffer(Chunk[0], ReadCount);
      until ReadCount = 0;
    finally
      Decomp.Free;
    end;
    if (ARawSize > 0) and (Dst.Size <> ARawSize) then
      PbfError('PBF: raw_size mismatch after zlib decompression');
    SetLength(Result, Dst.Size);
    if Dst.Size > 0 then
    begin
      Dst.Position := 0;
      Dst.ReadBuffer(Result[0], Dst.Size);
    end;
  finally
    Dst.Free;
    Src.Free;
  end;
end;

function TPbfBlobReader.ReadBlobPayload(ADataSize: Integer; var AData: TBytes): Boolean;
var
  iPos, FieldNum, WireType, RawSize: Integer;
  u: UInt64;
  pBuf: PByte;
  HasRaw, HasZlib: Boolean;
  RawPos, RawLen: Integer;
  ZlibPos, ZlibLen: Integer;
begin
  Result := False;
  SetLength(AData, 0);
  if ADataSize <= 0 then
    PbfError('PBF: invalid blob datasize');
  EnsureBuffer(ADataSize);
  if FStream.Read(FBuffer[0], ADataSize) <> ADataSize then
    PbfError('PBF: truncated Blob');

  pBuf := @FBuffer[0];
  iPos := 0;
  RawSize := -1;
  HasRaw := False;
  HasZlib := False;
  RawPos := 0; RawLen := 0;
  ZlibPos := 0; ZlibLen := 0;

  while iPos < ADataSize do
  begin
    if not PbfReadKey(pBuf, ADataSize, iPos, FieldNum, WireType) then
      PbfError('PBF: invalid Blob key');
    case FieldNum of
      BLOB_FIELD_RAW:
      begin
        if not PbfReadLength(pBuf, ADataSize, iPos, RawLen) then
          PbfError('PBF: invalid Blob.raw');
        RawPos := iPos;
        Inc(iPos, RawLen);
        HasRaw := True;
      end;

      BLOB_FIELD_RAW_SIZE:
      begin
        if not PbfReadVarint(pBuf, ADataSize, iPos, u) then
          PbfError('PBF: invalid Blob.raw_size');
        RawSize := Integer(u);
      end;

      BLOB_FIELD_ZLIB_DATA:
      begin
        if not PbfReadLength(pBuf, ADataSize, iPos, ZlibLen) then
          PbfError('PBF: invalid Blob.zlib_data');
        ZlibPos := iPos;
        Inc(iPos, ZlibLen);
        HasZlib := True;
      end;

      BLOB_FIELD_LZMA_DATA,
      BLOB_FIELD_BZIP2_DATA,
      BLOB_FIELD_LZ4_DATA,
      BLOB_FIELD_ZSTD_DATA:
        PbfError('PBF: unsupported compression (only raw/zlib supported)');
    else
      PbfSkipField(pBuf, ADataSize, iPos, WireType);
    end;
  end;

  if HasRaw then
  begin
    SetLength(AData, RawLen);
    if RawLen > 0 then
      Move(FBuffer[RawPos], AData[0], RawLen);
    if (RawSize >= 0) and (RawSize <> RawLen) then
      PbfError('PBF: raw_size mismatch');
    Result := True;
    Exit;
  end;

  if HasZlib then
  begin
    AData := DecompressZlib(FBuffer, ZlibPos, ZlibLen, RawSize);
    Result := True;
    Exit;
  end;

  PbfError('PBF: Blob has no supported payload');
end;

function TPbfBlobReader.NextBlock(var ABlockType: string; var AData: TBytes): Boolean;
var
  DataSize: Integer;
begin
  ABlockType := '';
  SetLength(AData, 0);
  Result := ReadBlobHeader(ABlockType, DataSize);
  if not Result then
    Exit;
  ReadBlobPayload(DataSize, AData);
  Result := True;
end;
{ ===================== PrimitiveBlock parsing ===================== }

procedure InitPrimitiveBlock(out B: TPbfPrimitiveBlock);
begin
  B.Granularity := 100;
  B.LatOffset := 0;
  B.LonOffset := 0;
  B.DateGranularity := 1000;
  SetLength(B.StringTable, 0);
  SetLength(B.Nodes, 0);
  SetLength(B.Ways, 0);
  SetLength(B.Relations, 0);
end;

function ParseStringTable(const ABuf: PByte; ABufSize: Integer): TPbfStringTable;
var
  iPos, FieldNum, WireType, iCount: Integer;
  s: string;
begin
  SetLength(Result, 0);
  iCount := 0;
  iPos := 0;
  while iPos < ABufSize do
  begin
    if not PbfReadKey(ABuf, ABufSize, iPos, FieldNum, WireType) then
      PbfError('PBF: invalid StringTable key');
    if FieldNum = ST_FIELD_S then
    begin
      if not PbfReadString(ABuf, ABufSize, iPos, s) then
        PbfError('PBF: invalid StringTable.s');
      if iCount >= Length(Result) then
        SetLength(Result, (iCount + 16) * 2);
      Result[iCount] := s;
      Inc(iCount);
    end
    else
      PbfSkipField(ABuf, ABufSize, iPos, WireType);
  end;
  SetLength(Result, iCount);
end;

function DecodeLatLon(ALatOffset, ALonOffset: Int64; AGranularity: Integer; ALat, ALon: Int64): Double; inline;
begin
  // degrees = 1e-9 * (offset + granularity * value)
  Result := 0.0; // unused; we return via out params in caller for clarity
end;

function PbfLatToDeg(ALatOffset: Int64; AGranularity: Integer; ALat: Int64): Double; inline;
begin
  Result := 1e-9 * (ALatOffset + (Int64(AGranularity) * ALat));
end;

function PbfLonToDeg(ALonOffset: Int64; AGranularity: Integer; ALon: Int64): Double; inline;
begin
  Result := 1e-9 * (ALonOffset + (Int64(AGranularity) * ALon));
end;

function GetStringById(const ST: TPbfStringTable; Id: Integer): string; inline;
begin
  if (Id >= 0) and (Id < Length(ST)) then
    Result := ST[Id]
  else
    Result := '';
end;

function ParseTagsFromKeysVals(const ST: TPbfStringTable; const AKeys, AVals: TIntegerDynArray; ACount: Integer): TPbfTagArray;
var
  i: Integer;
begin
  SetLength(Result, ACount);
  for i := 0 to ACount - 1 do
  begin
    // Store string-table IDs; importer interns them into a global dictionary.
    if (AKeys[i] >= 0) and (AKeys[i] < Length(ST)) then
      Result[i].KeyId := AKeys[i]
    else
      Result[i].KeyId := 0;
    if (AVals[i] >= 0) and (AVals[i] < Length(ST)) then
      Result[i].ValId := AVals[i]
    else
      Result[i].ValId := 0;
  end;
end;

procedure ParseDenseNodes(const ABuf: PByte; ABufSize: Integer; var ABlock: TPbfPrimitiveBlock);
var
  iPos, FieldNum, WireType: Integer;
  Ids, Lats, Lons, KeysVals: array of Int64;
  IdCount, LatCount, LonCount, KVCount: Integer;
  IdDelta, LatDelta, LonDelta: Int64;
  i, k, NodeIndex: Integer;
  TagCount: Integer;
  Node: TPbfNode;
  iLen, EndPos: Integer;
  v: Int64;
  u: UInt64;
begin
  iPos := 0;
  SetLength(Ids, 0);
  SetLength(Lats, 0);
  SetLength(Lons, 0);
  SetLength(KeysVals, 0);
  IdCount := 0;
  LatCount := 0;
  LonCount := 0;
  KVCount := 0;

  while iPos < ABufSize do
  begin
    if not PbfReadKey(ABuf, ABufSize, iPos, FieldNum, WireType) then
      PbfError('PBF: invalid DenseNodes key');
    case FieldNum of
      DN_FIELD_ID:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad dense id');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadSVarint(ABuf, ABufSize, iPos, v) then PbfError('PBF: bad dense id varint');
            if IdCount >= Length(Ids) then
              SetLength(Ids, (IdCount + 256) * 2);
            Ids[IdCount] := v;
            Inc(IdCount);
          end;
          if iPos <> EndPos then PbfError('PBF: dense id length mismatch');
        end
        else
        begin
          if not PbfReadSVarint(ABuf, ABufSize, iPos, v) then PbfError('PBF: bad dense id');
          if IdCount >= Length(Ids) then
            SetLength(Ids, (IdCount + 8) * 2);
          Ids[IdCount] := v;
          Inc(IdCount);
        end;
      end;

      DN_FIELD_LAT:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad dense lat');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadSVarint(ABuf, ABufSize, iPos, v) then PbfError('PBF: bad dense lat varint');
            if LatCount >= Length(Lats) then
              SetLength(Lats, (LatCount + 256) * 2);
            Lats[LatCount] := v;
            Inc(LatCount);
          end;
          if iPos <> EndPos then PbfError('PBF: dense lat length mismatch');
        end
        else
        begin
          if not PbfReadSVarint(ABuf, ABufSize, iPos, v) then PbfError('PBF: bad dense lat');
          if LatCount >= Length(Lats) then
            SetLength(Lats, (LatCount + 8) * 2);
          Lats[LatCount] := v;
          Inc(LatCount);
        end;
      end;

      DN_FIELD_LON:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad dense lon');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadSVarint(ABuf, ABufSize, iPos, v) then PbfError('PBF: bad dense lon varint');
            if LonCount >= Length(Lons) then
              SetLength(Lons, (LonCount + 256) * 2);
            Lons[LonCount] := v;
            Inc(LonCount);
          end;
          if iPos <> EndPos then PbfError('PBF: dense lon length mismatch');
        end
        else
        begin
          if not PbfReadSVarint(ABuf, ABufSize, iPos, v) then PbfError('PBF: bad dense lon');
          if LonCount >= Length(Lons) then
            SetLength(Lons, (LonCount + 8) * 2);
          Lons[LonCount] := v;
          Inc(LonCount);
        end;
      end;

      DN_FIELD_KEYS_VALS:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad dense keys_vals');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad dense keys_vals varint');
            if KVCount >= Length(KeysVals) then
              SetLength(KeysVals, (KVCount + 256) * 2);
            KeysVals[KVCount] := Int64(u);
            Inc(KVCount);
          end;
          if iPos <> EndPos then PbfError('PBF: dense keys_vals length mismatch');
        end
        else
        begin
          if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad dense keys_vals');
          if KVCount >= Length(KeysVals) then
            SetLength(KeysVals, (KVCount + 8) * 2);
          KeysVals[KVCount] := Int64(u);
          Inc(KVCount);
        end;
      end;
    else
      PbfSkipField(ABuf, ABufSize, iPos, WireType);
    end;
  end;
  if (IdCount <> LatCount) or (IdCount <> LonCount) then
    PbfError('PBF: DenseNodes id/lat/lon count mismatch');

  // Build nodes with delta decoding
  IdDelta := 0;
  LatDelta := 0;
  LonDelta := 0;
  NodeIndex := Length(ABlock.Nodes);
  SetLength(ABlock.Nodes, NodeIndex + IdCount);
  k := 0;
  for i := 0 to IdCount - 1 do
  begin
    Inc(IdDelta, Ids[i]);
    Inc(LatDelta, Lats[i]);
    Inc(LonDelta, Lons[i]);
    Node.Id := IdDelta;
    Node.Lat := PbfLatToDeg(ABlock.LatOffset, ABlock.Granularity, LatDelta);
    Node.Lon := PbfLonToDeg(ABlock.LonOffset, ABlock.Granularity, LonDelta);
    SetLength(Node.Tags, 0);

    // keys_vals: sequences of keyId,valId,...,0
    if KVCount > 0 then
    begin
      // k is current index into KeysVals
      if k < KVCount then
      begin
        if KeysVals[k] = 0 then
        begin
          Inc(k); // no tags
        end
        else
        begin
          TagCount := 0;
          while (k + 1 < KVCount) and (KeysVals[k] <> 0) do
          begin
            if TagCount >= Length(Node.Tags) then
              SetLength(Node.Tags, (TagCount + 4) * 2);
            Node.Tags[TagCount].KeyId := Integer(KeysVals[k]);
            Node.Tags[TagCount].ValId := Integer(KeysVals[k + 1]);
            Inc(TagCount);
            Inc(k, 2);
          end;
          SetLength(Node.Tags, TagCount);
          if (k < KVCount) and (KeysVals[k] = 0) then
            Inc(k);
        end;
      end;
    end;

    ABlock.Nodes[NodeIndex + i] := Node;
  end;
end;

procedure ParseWay(const ABuf: PByte; ABufSize: Integer; var ABlock: TPbfPrimitiveBlock);
var
  iPos, FieldNum, WireType, iLen, EndPos: Integer;
  U: UInt64;
  V: Int64;
  Way: TPbfWay;
  KeyIds, ValIds: TIntegerDynArray;
  KeyCount, ValCount, RefCount: Integer;
  RefDelta: Int64;
begin
  Way.Id := 0;
  SetLength(Way.Refs, 0);
  SetLength(Way.Tags, 0);
  SetLength(KeyIds, 0);
  SetLength(ValIds, 0);
  KeyCount := 0;
  ValCount := 0;
  RefCount := 0;
  RefDelta := 0;

  iPos := 0;
  while iPos < ABufSize do
  begin
    if not PbfReadKey(ABuf, ABufSize, iPos, FieldNum, WireType) then
      PbfError('PBF: invalid Way key');
    case FieldNum of
      W_FIELD_ID:
      begin
        if not PbfReadVarint(ABuf, ABufSize, iPos, U) then PbfError('PBF: bad Way.id');
        Way.Id := Int64(U);
      end;

      W_FIELD_KEYS:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Way.keys');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadVarint(ABuf, ABufSize, iPos, U) then PbfError('PBF: bad Way.keys val');
            if KeyCount >= Length(KeyIds) then
              SetLength(KeyIds, (KeyCount + 8) * 2);
            KeyIds[KeyCount] := Integer(U);
            Inc(KeyCount);
          end;
        end
        else
        begin
          if not PbfReadVarint(ABuf, ABufSize, iPos, U) then PbfError('PBF: bad Way.keys');
          if KeyCount >= Length(KeyIds) then
            SetLength(KeyIds, (KeyCount + 8) * 2);
          KeyIds[KeyCount] := Integer(U);
          Inc(KeyCount);
        end;
      end;

      W_FIELD_VALS:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Way.vals');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadVarint(ABuf, ABufSize, iPos, U) then PbfError('PBF: bad Way.vals val');
            if ValCount >= Length(ValIds) then
              SetLength(ValIds, (ValCount + 8) * 2);
            ValIds[ValCount] := Integer(U);
            Inc(ValCount);
          end;
        end
        else
        begin
          if not PbfReadVarint(ABuf, ABufSize, iPos, U) then PbfError('PBF: bad Way.vals');
          if ValCount >= Length(ValIds) then
            SetLength(ValIds, (ValCount + 8) * 2);
          ValIds[ValCount] := Integer(U);
          Inc(ValCount);
        end;
      end;

      W_FIELD_REFS:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Way.refs');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadSVarint(ABuf, ABufSize, iPos, V) then PbfError('PBF: bad Way.refs val');
            Inc(RefDelta, V);
            if RefCount >= Length(Way.Refs) then
              SetLength(Way.Refs, (RefCount + 16) * 2);
            Way.Refs[RefCount] := RefDelta;
            Inc(RefCount);
          end;
        end
        else
        begin
          if not PbfReadSVarint(ABuf, ABufSize, iPos, V) then PbfError('PBF: bad Way.refs');
          Inc(RefDelta, V);
          if RefCount >= Length(Way.Refs) then
            SetLength(Way.Refs, (RefCount + 8) * 2);
          Way.Refs[RefCount] := RefDelta;
          Inc(RefCount);
        end;
      end;
    else
      PbfSkipField(ABuf, ABufSize, iPos, WireType);
    end;
  end;

  SetLength(Way.Refs, RefCount);
  if KeyCount > ValCount then KeyCount := ValCount;
  Way.Tags := ParseTagsFromKeysVals(ABlock.StringTable, KeyIds, ValIds, KeyCount);

  SetLength(ABlock.Ways, Length(ABlock.Ways) + 1);
  ABlock.Ways[High(ABlock.Ways)] := Way;
end;

procedure ParseRelation(const ABuf: PByte; ABufSize: Integer; var ABlock: TPbfPrimitiveBlock);
var
  iPos, FieldNum, WireType, iLen, EndPos: Integer;
  u: UInt64;
  v: Int64;
  Rel: TPbfRelation;
  KeyIds, ValIds, RoleSids, MemTypes: array of Integer;
  KeyCount, ValCount, RoleCount, MemIdCount, MemTypeCount: Integer;
  MemDelta: Int64;
  i: Integer;
begin
  Rel.Id := 0;
  SetLength(Rel.Members, 0);
  SetLength(Rel.Tags, 0);
  SetLength(KeyIds, 0);
  SetLength(ValIds, 0);
  SetLength(RoleSids, 0);
  SetLength(MemTypes, 0);
  KeyCount := 0;
  ValCount := 0;
  RoleCount := 0;
  MemIdCount := 0;
  MemTypeCount := 0;
  MemDelta := 0;

  iPos := 0;
  while iPos < ABufSize do
  begin
    if not PbfReadKey(ABuf, ABufSize, iPos, FieldNum, WireType) then
      PbfError('PBF: invalid Relation key');
    case FieldNum of
      R_FIELD_ID:
      begin
        if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.id');
        Rel.Id := Int64(u);
      end;

      R_FIELD_KEYS:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Relation.keys');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.keys val');
            if KeyCount >= Length(KeyIds) then
              SetLength(KeyIds, (KeyCount + 8) * 2);
            KeyIds[KeyCount] := Integer(u);
            Inc(KeyCount);
          end;
        end
        else
        begin
          if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.keys');
          if KeyCount >= Length(KeyIds) then
            SetLength(KeyIds, (KeyCount + 8) * 2);
          KeyIds[KeyCount] := Integer(u);
          Inc(KeyCount);
        end;
      end;

      R_FIELD_VALS:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Relation.vals');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.vals val');
            if ValCount >= Length(ValIds) then
              SetLength(ValIds, (ValCount + 8) * 2);
            ValIds[ValCount] := Integer(u);
            Inc(ValCount);
          end;
        end
        else
        begin
          if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.vals');
          if ValCount >= Length(ValIds) then
            SetLength(ValIds, (ValCount + 8) * 2);
          ValIds[ValCount] := Integer(u);
          Inc(ValCount);
        end;
      end;

      R_FIELD_ROLES_SID:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Relation.roles_sid');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.roles_sid val');
            if RoleCount >= Length(RoleSids) then
              SetLength(RoleSids, (RoleCount + 8) * 2);
            RoleSids[RoleCount] := Integer(u);
            Inc(RoleCount);
          end;
        end
        else
        begin
          if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.roles_sid');
          if RoleCount >= Length(RoleSids) then
            SetLength(RoleSids, (RoleCount + 8) * 2);
          RoleSids[RoleCount] := Integer(u);
          Inc(RoleCount);
        end;
      end;

      R_FIELD_MEMIDS:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Relation.memids');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadSVarint(ABuf, ABufSize, iPos, v) then PbfError('PBF: bad Relation.memids val');
            Inc(MemDelta, v);
            if MemIdCount >= Length(Rel.Members) then
              SetLength(Rel.Members, (MemIdCount + 8) * 2);
            Rel.Members[MemIdCount].Ref := MemDelta;
            Rel.Members[MemIdCount].MemberType := pmtNode;
            Rel.Members[MemIdCount].Role := '';
            Inc(MemIdCount);
          end;
        end
        else
        begin
          if not PbfReadSVarint(ABuf, ABufSize, iPos, v) then PbfError('PBF: bad Relation.memids');
          Inc(MemDelta, v);
          if MemIdCount >= Length(Rel.Members) then
            SetLength(Rel.Members, (MemIdCount + 8) * 2);
          Rel.Members[MemIdCount].Ref := MemDelta;
          Rel.Members[MemIdCount].MemberType := pmtNode;
          Rel.Members[MemIdCount].Role := '';
          Inc(MemIdCount);
        end;
      end;

      R_FIELD_TYPES:
      begin
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Relation.types');
          EndPos := iPos + iLen;
          while iPos < EndPos do
          begin
            if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.types val');
            if MemTypeCount >= Length(MemTypes) then
              SetLength(MemTypes, (MemTypeCount + 8) * 2);
            MemTypes[MemTypeCount] := Integer(u);
            Inc(MemTypeCount);
          end;
        end
        else
        begin
          if not PbfReadVarint(ABuf, ABufSize, iPos, u) then PbfError('PBF: bad Relation.types');
          if MemTypeCount >= Length(MemTypes) then
            SetLength(MemTypes, (MemTypeCount + 8) * 2);
          MemTypes[MemTypeCount] := Integer(u);
          Inc(MemTypeCount);
        end;
      end;
    else
      PbfSkipField(ABuf, ABufSize, iPos, WireType);
    end;
  end;

  SetLength(Rel.Members, MemIdCount);
  if MemTypeCount > MemIdCount then MemTypeCount := MemIdCount;
  for i := 0 to MemTypeCount - 1 do
  begin
    case MemTypes[i] of
      0: Rel.Members[i].MemberType := pmtNode;
      1: Rel.Members[i].MemberType := pmtWay;
      2: Rel.Members[i].MemberType := pmtRelation;
    else
      Rel.Members[i].MemberType := pmtNode;
    end;
  end;
  if RoleCount > MemIdCount then RoleCount := MemIdCount;
  for i := 0 to RoleCount - 1 do
    Rel.Members[i].Role := GetStringById(ABlock.StringTable, RoleSids[i]);

  if KeyCount > ValCount then KeyCount := ValCount;
  Rel.Tags := ParseTagsFromKeysVals(ABlock.StringTable, KeyIds, ValIds, KeyCount);

  SetLength(ABlock.Relations, Length(ABlock.Relations) + 1);
  ABlock.Relations[High(ABlock.Relations)] := Rel;
end;

procedure ParsePrimitiveGroup(const ABuf: PByte; ABufSize: Integer; var ABlock: TPbfPrimitiveBlock);
var
  iPos, FieldNum, WireType, iLen: Integer;
  pMsgBuf: PByte;
begin
  iPos := 0;
  while iPos < ABufSize do
  begin
    if not PbfReadKey(ABuf, ABufSize, iPos, FieldNum, WireType) then
      PbfError('PBF: invalid PrimitiveGroup key');
    case FieldNum of
      PG_FIELD_DENSE:
      begin
        if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad DenseNodes');
        if iLen > 0 then
        begin
          pMsgBuf := @ABuf[iPos];
          ParseDenseNodes(pMsgBuf, iLen, ABlock);
        end;
        Inc(iPos, iLen);
      end;

      PG_FIELD_WAYS:
      begin
        if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Way');
        if iLen > 0 then
        begin
          pMsgBuf := @ABuf[iPos];
          ParseWay(pMsgBuf, iLen, ABlock);
        end;
        Inc(iPos, iLen);
      end;

      PG_FIELD_RELATIONS:
      begin
        if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Relation');
        if iLen > 0 then
        begin
          pMsgBuf := @ABuf[iPos];
          ParseRelation(pMsgBuf, iLen, ABlock);
        end;
        Inc(iPos, iLen);
      end;

      PG_FIELD_NODES:
      begin
        // Non-dense nodes are rare in modern .osm.pbf, but skip safely for now
        // or implement if needed. We skip the message.
        if WireType = PBF_WIRE_LEN then
        begin
          if not PbfReadLength(ABuf, ABufSize, iPos, iLen) then PbfError('PBF: bad Node');
          Inc(iPos, iLen);
        end
        else
          PbfSkipField(ABuf, ABufSize, iPos, WireType);
      end;
    else
      PbfSkipField(ABuf, ABufSize, iPos, WireType);
    end;
  end;
end;

function ParsePrimitiveBlock(const AData: TBytes): TPbfPrimitiveBlock;
var
  pBuf, pMsgBuf: PByte;
  BufSize, iPos, FieldNum, WireType, iLen: Integer;
  u: UInt64;
  i64: Int64;
begin
  {$ifdef PROFILE_LOAD_PBF}
  ProfEnter(pnParsePrimitiveBlock);
  {$endif}
  InitPrimitiveBlock(Result);
  BufSize := Length(AData);
  if BufSize = 0 then
  begin
    {$ifdef PROFILE_LOAD_PBF}
    ProfLeave(pnParsePrimitiveBlock);
    {$endif}
    Exit;
  end;
  pBuf := @AData[0];
  iPos := 0;
  while iPos < BufSize do
  begin
    if not PbfReadKey(pBuf, BufSize, iPos, FieldNum, WireType) then
      PbfError('PBF: invalid PrimitiveBlock key');
    case FieldNum of
      PB_FIELD_STRINGTABLE:
      begin
        if not PbfReadLength(pBuf, BufSize, iPos, iLen) then PbfError('PBF: bad StringTable');
        if iLen > 0 then
        begin
          pMsgBuf := @pBuf[iPos];
          Result.StringTable := ParseStringTable(pMsgBuf, iLen);
        end;
        Inc(iPos, iLen);
      end;

      PB_FIELD_PRIMITIVEGROUP:
      begin
        if not PbfReadLength(pBuf, BufSize, iPos, iLen) then PbfError('PBF: bad PrimitiveGroup');
        if iLen > 0 then
        begin
          pMsgBuf := @pBuf[iPos];
          ParsePrimitiveGroup(pMsgBuf, iLen, Result);
        end;
        Inc(iPos, iLen);
      end;

      PB_FIELD_GRANULARITY:
      begin
        if not PbfReadVarint(pBuf, BufSize, iPos, u) then PbfError('PBF: bad granularity');
        Result.Granularity := Integer(u);
        if Result.Granularity <= 0 then
          Result.Granularity := 100;
      end;

      PB_FIELD_LAT_OFFSET:
      begin
        if not PbfReadSVarint(pBuf, BufSize, iPos, i64) then PbfError('PBF: bad lat_offset');
        Result.LatOffset := i64;
      end;

      PB_FIELD_LON_OFFSET:
      begin
        if not PbfReadSVarint(pBuf, BufSize, iPos, i64) then PbfError('PBF: bad lon_offset');
        Result.LonOffset := i64;
      end;

      PB_FIELD_DATE_GRANULARITY:
      begin
        if not PbfReadVarint(pBuf, BufSize, iPos, u) then PbfError('PBF: bad date_granularity');
        Result.DateGranularity := Integer(u);
      end;
    else
      PbfSkipField(pBuf, BufSize, iPos, WireType);
    end;
  end;
  {$ifdef PROFILE_LOAD_PBF}
  ProfLeave(pnParsePrimitiveBlock);
  {$endif}
end;

end.


