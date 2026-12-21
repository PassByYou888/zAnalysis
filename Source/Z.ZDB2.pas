{ ZDB2 - the block storage kernel under the Z series data engines.

  A space is a linear device (file, memory or any TCore_Stream behind a TIOHnd)
  that is managed as a pool of fixed size blocks; a data object is a chain of
  blocks addressed by a TZDB2_BlockHandle. The block map itself is stored in the
  same device as a chain of MD5 protected table chunks, so a space is fully self
  describing and needs no external index.

  On disk: header (C_ZDB2_HeaderSize bytes) | table mirror, in the reserve gap |
  block payloads | table chunks. A checkpoint appends a fresh copy of the table
  chain and then switches the header to it, so every older chain stays readable
  and a torn write can be rolled back - see P0.3, P0.3b and P0.3c below.

  The unit deliberately stops at "raw block store": directories, keys and object
  semantics belong to the layers above (Z.ZDB, Z.ObjectData, ...). }
unit Z.ZDB2;

{$DEFINE FPC_DELPHI_MODE}
{$I Z.Define.inc}

interface

uses
  Z.Core,
{$IFDEF FPC}
  Z.FPC.GenericList,
{$ENDIF FPC}
  Z.PascalStrings, Z.UPascalStrings, Z.UnicodeMixedLib,
  Z.MemoryStream,
  Z.FragmentBuffer,
  Z.Status, Z.Cipher,
  SysUtils
{$IFDEF MSWINDOWS}
  , Windows
  , MMSystem
{$ENDIF MSWINDOWS};

type
  { Raised when a database exists on disk but cannot be read back: corruption, a
    broken space table, or a wrong password. Callers must treat this as "data is
    there, I just cannot read it" - never as "the database is empty". }
  EZDB2_Data_Error = class(Exception)
  end;

  TZDB2_Core_Space = class;
  TZDB2_Mem = TMem64;
  TZDB2_UserCustomHeader = array [0 .. 253] of Byte;
  PZDB2_UserCustomHeader = ^TZDB2_UserCustomHeader;

  TZDB2_FileHeader = packed record
    Flag: Cardinal;
    Major, Minor: WORD;
    Struct_Main: Int64; // file position of the live table chain, 0 = no chain yet
    UserCustomHeader: TZDB2_UserCustomHeader;
    Modification: Boolean; // dirty flag, kept set until a checkpoint is committed
  end;

  { Size is the capacity the block was created with, UsedSpace what it really holds;
    a chain tail can be shorter than a full block and then Size = UsedSpace for it. }
  TZDB2_Block = record
    Position: Int64;
    Size: WORD;
    UsedSpace: WORD;
    Prev, Next: Integer;
    ID: Integer;
  end;

  PZDB2_Block = ^TZDB2_Block;

  TZDB2_BlockCache = record
    Mem: TZDB2_Mem;
    FlushThisCacheToFile: Boolean;
  end;

  TZDB2_ID_Pool = TBigList<Integer>;
  TZDB2_ID_List = TGenericsList<Integer>;
  TZDB2_BlockPtrList_Decl = TGenericsList<PZDB2_Block>;

  TZDB2_BlockPtrList = class(TZDB2_BlockPtrList_Decl)
  public
    function TotalBlockSize: Int64;
    procedure Clean;
  end;

  IZDB2_Cipher = interface
    procedure Encrypt(buff: Pointer; Size: NativeInt);
    procedure Decrypt(buff: Pointer; Size: NativeInt);
    function Get_CipherSecurity: TCipherSecurity;
  end;

  TZDB2_BlockHandle = array of Integer;
  PZDB2_BlockHandle = ^TZDB2_BlockHandle;
  TZDB2_BlockBuffer = array of TZDB2_Block;
  TZDB2_BlockWriteCache = array of TZDB2_BlockCache;
  TZDB2_OnProgress = procedure(Total_, current_: Integer) of object;
  TZDB2_OnNoSpace = procedure(Trigger: TZDB2_Core_Space; Siz_: Int64; var retry: Boolean) of object;

  TZDB2_Block_File = packed record
    Position: Int64;
    Size: WORD;
    UsedSpace: WORD;
    Prev, Next: Integer;
  end;

  TZDB2_Block_File_Buffer = array of TZDB2_Block_File;

  { Chunk on disk: head | records | tail. The two magic words and the MD5 of the
    payload are what make a half written chunk detectable instead of plausible. }
  TZDB2_Block_File_Header = packed record
    Flag1: Cardinal;
    Count: Integer;
    MD5: TMD5;
    Flag2: Cardinal;
  end;

  TZDB2_Block_File_Tail = packed record
    Flag1: Cardinal;
    NextPosition: Int64;
    Flag2: Cardinal;
  end;

  TZDB2_Block_File_Data_Instance = class(TCore_Object_Intermediate)
  private
    Position: Int64;
    NextPosition: Int64;
    Count: Integer;
    Buffer: TZDB2_Block_File_Buffer;
    Last_Update_Head_MD5: TMD5;
    Last_Update_Buffer_MD5: TMD5;
    Last_Update_Encrypt_Buffer_Copy: TMem64;
    Last_Update_Tail_MD5: TMD5;
    { Where the bytes in Last_Update_Encrypt_Buffer_Copy actually live on disk. The
      diff write below may only skip ranges that already hold those bytes, and that is
      true at this offset and nowhere else: a chain laid into a reclaimed extent would
      otherwise be patched with the differences against a copy of a different chunk,
      producing a chunk that is half old table and half new. }
    Last_Update_Position: Int64;
  public
    Chunk_Size: Int64;
    constructor Create;
    destructor Destroy; override;
    function Will_Write(): Boolean;
    function New_Chunk_Size(): Int64;
    function Read(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Position_: Int64; var Hnd_: TIOHnd): Boolean;
    function Write(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Position_: Int64; var Hnd_: TIOHnd): Boolean;
    procedure BuildBlockBuffer(var BlockBuffer_: TZDB2_BlockBuffer);
    class function ComputeSize(BlockNum_: Integer): Int64;
  end;

  TZDB2_Block_File_Data_Instance_List_ = TGenericsList<TZDB2_Block_File_Data_Instance>;

  TZDB2_Block_File_Data_Instance_List = class(TZDB2_Block_File_Data_Instance_List_)
  public
    function BlockSum(): Integer;
    procedure ExtractToStoreBuffer(var Buffer: TZDB2_Block_File_Buffer); overload;
    procedure ExtractToBlockBuffer(var Buffer: TZDB2_BlockBuffer; StartID_: Integer); overload;
    procedure ExtractToBlockBuffer(var Buffer: TZDB2_BlockBuffer); overload;
    function FillFromBlockBuffer(var Buffer: TZDB2_BlockBuffer; StartID_: Integer): Boolean; overload;
    function FillFromBlockBuffer(var Buffer: TZDB2_BlockBuffer): Boolean; overload;
    function Read(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Position_: Int64; var Hnd_: TIOHnd): Boolean;
    function Write(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Position_: Int64; var Hnd_: TIOHnd): Boolean;
    function Publish(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Target_: Int64; Force_: Boolean; var Hnd_: TIOHnd): Boolean; overload;
    function Publish(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; var Hnd_: TIOHnd): Boolean; overload;
    procedure Clean;
    procedure Recycle_Memory;
  end;

  TZDB2_Table_Undo_Rec = packed record
    Flag: Cardinal;
    Size: Int64;
    Target: Int64;
    CRC: Cardinal;
  end;

  TZDB2_Table_Undo = class(TCore_Object_Intermediate)
  private
    FFile: PIOHnd;
    FOpen: Boolean;
    FPath: SystemString;
    FBytes: Int64;
    FRestored: Integer;
    FWritePos: Int64;
    function Get_Active: Boolean;
    procedure Close_And_Delete();
  public
    constructor Create;
    destructor Destroy; override;
    procedure Bind(const FileName_: SystemString);
    function Replay(var Hnd: TIOHnd): Integer;
    function Begin_Batch(Need_Bytes_: Int64): Boolean;
    function Backup(var Hnd: TIOHnd; const Target_, Size_: Int64): Boolean;
    procedure Sync_Journal();
    procedure Commit(var Hnd: TIOHnd);
    procedure Cancel_Batch();
    property Active: Boolean read Get_Active;
    property Restored_Chunks: Integer read FRestored;
    property Journal_Path: SystemString read FPath;
  end;

  { Builds a space by appending: payload goes past the end of the device and the new
    block records are handed to the space map on Flush, which publishes the table
    copy-on-write. No free block list is consulted, so it never reuses space - it is
    the fast path for creating an archive from scratch. }
  TZDB2_Space_Planner = class(TCore_Object_Intermediate)
  private
    FCore: TZDB2_Core_Space;
    FStruct: TZDB2_Block_File_Data_Instance_List;
    FWriteID: Integer;
  public
    constructor Create(Core_: TZDB2_Core_Space);
    destructor Destroy; override;
    function WriteStream(Stream_: TCore_Stream; BlockSize_: WORD; var SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function WriteStream(Stream_: TCore_Stream; BlockSize_: WORD; var ID: Integer): Boolean; overload;
    function WriteFile(FileName_: SystemString; BlockSize_: WORD; var SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function WriteFile(FileName_: SystemString; BlockSize_: WORD; var ID: Integer): Boolean; overload;
    function Flush: Boolean;
  end;

  TZDB2_CRC16 = class(TCore_Object_Intermediate)
  public
    CRC16Buffer: array of WORD;
    constructor Create;
    destructor Destroy; override;
    function Build(Core_: TZDB2_Core_Space): Boolean; overload;
    function Build(Core_: TZDB2_Core_Space; Hnd: TZDB2_BlockHandle): Boolean; overload;
    procedure LoadFromStream(stream: TCore_Stream);
    procedure SaveToStream(stream: TCore_Stream);
    procedure LoadFromFile(FileName_: SystemString);
    procedure SaveToFile(FileName_: SystemString);
  end;

  TZDB2_Cipher = class(TCore_InterfacedObject_Intermediate, IZDB2_Cipher)
  private
    FCipher_: TCipher_Tool_Base;
  public
    class function GetCipherSecurity(CipherSecurityString_: U_String): TCipherSecurity;
    constructor Create(CipherSecurity_: TCipherSecurity; password_: U_String; Level_: Integer; Tail_, CBC_: Boolean); overload;
    constructor Create(CipherSecurityString_: U_String; password_: U_String; Level_: Integer; Tail_, CBC_: Boolean); overload;
    destructor Destroy; override;
    procedure Encrypt(buff: Pointer; Size: NativeInt);
    procedure Decrypt(buff: Pointer; Size: NativeInt);
    function Get_CipherSecurity: TCipherSecurity;
    class procedure Test;
  end;

  { Cache policy per mode. The numbers are the space sizes the mode is meant for:
      smBigData  100G .. 130T,  < 10 million blocks, no cache at all
      smNormal     1G .. 100G,  < 5 million blocks, write cache
      smFast     100M .. 10G,   < 1 million blocks, read and write cache }
  TZDB2_SpaceMode = (smBigData, smNormal, smFast);

  TZDB2_SpaceState = record
    Physics: Int64;
    FreeSpace: Int64;
    Cache: Int64;
    ReadNum: Int64;
    ReadSize: Int64;
    WriteNum: Int64;
    WriteSize: Int64;
    procedure Reset;
  end;

  TZDB2_Atom_SpaceState = class(TAtomVar<TZDB2_SpaceState>)
  public
    constructor Create;
  end;

  PZDB2_Core_SpaceState = ^TZDB2_SpaceState;

  TZDB2_Core_Space_Info_Decl = TCritical_BigList<SystemString>;

  TZDB2_Core_Space_Info = class(TZDB2_Core_Space_Info_Decl)
  public
    procedure DoFree(var Data: SystemString); override;
  end;

  TZDB2_Core_Space_Error_Info = class(TZDB2_Core_Space_Info);
  TZDB2_Core_Space_Warning_Info = class(TZDB2_Core_Space_Info);

  TZDB2_Core_Space = class(TCore_Object_Intermediate)
  private
    FHeader: TZDB2_FileHeader;
    FFault_Shutdown: Boolean;
    FAdopted_Empty: Boolean;
    FAutoCloseIOHnd: Boolean;
    FAutoFreeIOHnd: Boolean;
    FSpace_IOHnd: PIOHnd;
    FFreeSpaceIndexProbe: Integer;
    FBlockCount: Integer;
    FBlockBuffer: TZDB2_BlockBuffer;
    FBlock_File_Data_Instance_List: TZDB2_Block_File_Data_Instance_List;
    FMaxCacheMemory: Int64;
    FUsedReadCache: Boolean;
    FUsedWriteCache: Boolean;
    FBlockWriteCache: TZDB2_BlockWriteCache;
    FMode: TZDB2_SpaceMode;
    FCipher: IZDB2_Cipher;
    FCipherMem: TMem64;
    FState: TZDB2_SpaceState;
    FLast_Modification: TTimeTick;
    FLast_Error_Info: TZDB2_Core_Space_Error_Info;
    FLast_Warning_Info: TZDB2_Core_Space_Warning_Info;
    FOnProgress: TZDB2_OnProgress;
    FOnNoSpace: TZDB2_OnNoSpace;
    FTableUndo: TZDB2_Table_Undo;
    { True while the journal holds pre-images for the checkpoint in progress. }
    FUndo_Active: Boolean;
    { Size of the device as of the last durable checkpoint. Bytes past it are free
      space and never need a pre-image, which is what keeps the journal small. }
    FCommitted_Size: Int64;
    FRecovery_Logged: Boolean;
    { P0.3b: extents of the chains published by the last two WriteTable calls. The
      chain the header points at is live and must not be overwritten in place; the
      one before it is dead and is the only safe reuse target, so two slots alternate.
      Reuse is what keeps the file from growing by a full table on every checkpoint. }
    FLast_Chain_Start: Int64;
    FLast_Chain_Size: Int64;
    FPrev_Chain_Start: Int64;
    FPrev_Chain_Size: Int64;
    FChain_Reuse_Num: Integer;
    FChain_Reuse_Disabled: Boolean;
    FNo_Diff_Write: Boolean;
    { One 64KB block buffer, allocated on first use and kept for the life of the space.
      Read_Position used to allocate and free one of these per call; on Windows a 64KB
      block comes out of the heap's large-block path, and paying that per 56 byte row
      header made opening a 100k row table cost ~10 s. Safe to share because every
      read runs on this space's single queue worker thread. }
    FRead_Swap_Buff: Pointer;

    function Check_ReadCache(ID: Integer): Boolean;
    function ReadCacheBlock(buff: Pointer; ID: Integer): Boolean;
    function WriteCacheBlock(buff: Pointer; siz: Integer; ID: Integer; FlushThisCache_: Boolean): Boolean;
    procedure DeleteCache(ID: Integer);
    procedure ClearCache;
    procedure FlushCache;
    function WriteHeader(): Boolean;
    function Header_Is_Blank(): Boolean;
    procedure Do_Modification();
    function WriteTable(): Boolean;
    procedure PrepareCacheBlock();
    function GetUserCustomHeader: PZDB2_UserCustomHeader;
    procedure SetMode(const Value: TZDB2_SpaceMode);
    procedure DoDecrypt(buff: Pointer; Size: NativeInt);
    procedure DoEncrypt(buff: Pointer; Size: NativeInt);
    function DoEncryptTemp(buff: Pointer; Size: NativeInt; BuffProtected_: Boolean): Pointer;
    function GetState: PZDB2_Core_SpaceState;

  public
    class function CheckStream(stream: TCore_Stream; Cipher_: IZDB2_Cipher): Boolean; overload;
    class function CheckStream(stream: TCore_Stream; Cipher_: IZDB2_Cipher; Check_Fault_Shutdown_: Boolean): Boolean; overload;
    class function Replay_Table_Journal(stream: TCore_Stream; const FileName_: SystemString;
      var Restored_: Integer): Boolean;
    class function Scan_Last_Chain(var Hnd: TIOHnd; out Pos_: Int64): Boolean;

    constructor Create(IOHnd_: PIOHnd);
    destructor Destroy; override;

    property Last_Modification: TTimeTick read FLast_Modification;
    function Is_Modification: Boolean;

    property Last_Error_Info: TZDB2_Core_Space_Error_Info read FLast_Error_Info;
    procedure ErrorInfo(const Text_: SystemString);
    property Last_Warning_Info: TZDB2_Core_Space_Warning_Info read FLast_Warning_Info;
    procedure WarningInfo(const Text_: SystemString);

    procedure Flush();
    procedure Save();

    function Open(): Boolean;
    property Fault_Shutdown: Boolean read FFault_Shutdown;
    { True when Open adopted a space that had never been published: an all-zero
      header with no chain anywhere. There was no shutdown, so Fault_Shutdown is
      set (the first checkpoint still has to write a header) but nothing was lost;
      CheckStream uses this to keep "brand new" apart from "damaged". }
    property Adopted_Empty: Boolean read FAdopted_Empty;
    property Table_Undo: TZDB2_Table_Undo read FTableUndo;
    function Undo_Before_Write(const Position_, Size_: Int64): Boolean;
    procedure Undo_Commit();
    function Table_Undo_Restored: Integer;

    procedure ScanSpace;

    function Fast_BuildSpace(PhySpaceSize: Int64; BlockSize_: WORD): Boolean;
    function Fast_AppendSpace(NewSpaceSize_: Int64; DestBlockSize_: WORD): Boolean;
    function BuildSpace(PhySpaceSize: Int64; BlockSize_: WORD): Boolean;
    function AppendSpace(NewSpaceSize_: Int64; DestBlockSize_: WORD): Boolean;
    function OptimizedSpaceTo(var Dest_IOHnd: TIOHnd): Boolean;

    function Check(ID_: Integer): Boolean;
    function Payload_Present(ID_: Integer): Boolean;
    { true only when the diagnostic trace is switched on (ZDB2_TRACE names a file);
      recovery messages use it so a fault-shutdown log stays silent in production }
    function Diag_Trace_On: Boolean;
    function GetSpaceHndID(ID_: Integer): Integer;
    function GetSpaceHnd(ID_: Integer): TZDB2_BlockHandle;
    function GetSpaceHndAsText(ID_: Integer): U_String;
    function GetSpaceHndPtr(ID_: Integer): TZDB2_BlockPtrList;
    function CheckWriteSpace(Siz_: Int64): Boolean; overload;
    function CheckWriteSpace(Siz_: Int64; Space_: TZDB2_BlockPtrList): Boolean; overload;
    function GetWriteSpaceBlock(): Integer;

    function Block_IO_Read(buff: Pointer; ID: Integer): WORD;
    function Block_IO_Write(buff: Pointer; ID: Integer): Boolean;
    function Block_IO_Custom_Read(buff: Pointer; ID, Block_Offset, Block_Read_Size: Integer): Boolean;

    function WriteStream(Stream_: TCore_Stream; var SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function WriteStream(Stream_: TCore_Stream; var ID: Integer): Boolean; overload;
    function WriteData(buff: TZDB2_Mem; var SpaceHnd: TZDB2_BlockHandle; BuffProtected_: Boolean): Boolean; overload;
    function WriteData(buff: TZDB2_Mem; var SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function WriteData(buff: TZDB2_Mem; var ID: Integer; BuffProtected_: Boolean): Boolean; overload;
    function WriteData(buff: TZDB2_Mem; var ID: Integer): Boolean; overload;

    function Write_Combine_Memory(const arry: TMS64_Array; var SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function Write_Combine_Memory(const arry: TMS64_Array; var ID: Integer): Boolean; overload;
    function Write_Combine_Memory(const arry: TMem64_Array; var SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function Write_Combine_Memory(const arry: TMem64_Array; var ID: Integer): Boolean; overload;
    function Write_Combine_Stream(const arry: TStream_Array; var SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function Write_Combine_Stream(const arry: TStream_Array; var ID: Integer): Boolean; overload;

    function ReadStream(Stream_: TCore_Stream; SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function ReadStream(Stream_: TCore_Stream; ID: Integer): Boolean; overload;
    function ReadData(buff: TZDB2_Mem; SpaceHnd: TZDB2_BlockHandle): Boolean; overload;
    function ReadData(buff: TZDB2_Mem; ID: Integer): Boolean; overload;

    function Compute_Data_Position(SpaceHnd: TZDB2_BlockHandle; const Pos_: Int64; var BlockID_: Integer; var BlockPos_: Int64): Boolean;
    function Compute_Data_Range(SpaceHnd: TZDB2_BlockHandle; const Pos_, Size_: Int64; var Range_Space: TZDB2_ID_List; var BeginBlockPos_, EndBlockPos_: Int64): Boolean;
    function Read_Position(Stream_: TCore_Stream; SpaceHnd: TZDB2_BlockHandle; Begin_Position, Read_Size: Int64): Int64; overload;
    function Read_Position(Stream_: TCore_Stream; ID: Integer; Begin_Position, Read_Size: Int64): Int64; overload;

    function ComputeMD5(SpaceHnd: TZDB2_BlockHandle; var MD5: TMD5): Boolean; overload;
    function ComputeMD5(ID: Integer; var MD5: TMD5): Boolean; overload;
    function RemoveData(SpaceHnd: TZDB2_BlockHandle; SafeClean_: Boolean): Boolean; overload;
    function RemoveData(ID: Integer; SafeClean_: Boolean): Boolean; overload;
    function GetDataSize(SpaceHnd: TZDB2_BlockHandle): Int64; overload;
    function GetDataSize(ID: Integer): Int64; overload;
    function GetDataPhysics(SpaceHnd: TZDB2_BlockHandle): Int64; overload;
    function GetDataPhysics(ID: Integer): Int64; overload;
    function BuildTableID: TZDB2_BlockHandle;
    procedure Format_Space();

    property AutoCloseIOHnd: Boolean read FAutoCloseIOHnd write FAutoCloseIOHnd;
    property AutoFreeIOHnd: Boolean read FAutoFreeIOHnd write FAutoFreeIOHnd;
    property Space_IOHnd: PIOHnd read FSpace_IOHnd write FSpace_IOHnd;
    property IOHnd_Ptr: PIOHnd read FSpace_IOHnd write FSpace_IOHnd;
    property UserCustomHeader: PZDB2_UserCustomHeader read GetUserCustomHeader;
    property UserHeader: PZDB2_UserCustomHeader read GetUserCustomHeader;
    property HeaderUser: PZDB2_UserCustomHeader read GetUserCustomHeader;
    property CustomHeader: PZDB2_UserCustomHeader read GetUserCustomHeader;
    property HeaderCustom: PZDB2_UserCustomHeader read GetUserCustomHeader;
    property BlockCount: Integer read FBlockCount;
    { number of blocks the map says are in use; a database that claims "no rows"
      while blocks are marked used is either lying or lost its row index, and that
      is the signal the recovery path keys on }
    function Used_Block_Count: Integer;
    { public way to say "the in-memory header differs from what is on disk" - the
      dirty flag itself is private to the space and must stay that way }
    procedure Header_Needs_Republish();
    property BlockBuffer: TZDB2_BlockBuffer read FBlockBuffer;
    property MaxCacheMemory: Int64 read FMaxCacheMemory write FMaxCacheMemory;
    property CacheMemory: Int64 read FMaxCacheMemory write FMaxCacheMemory;
    property UsedReadCache: Boolean read FUsedReadCache write FUsedReadCache;
    property UsedWriteCache: Boolean read FUsedWriteCache write FUsedWriteCache;
    property Mode: TZDB2_SpaceMode read FMode write SetMode;
    property Cipher: IZDB2_Cipher read FCipher write FCipher;
    property State: PZDB2_Core_SpaceState read GetState;
    procedure DoProgress(Total_, current_: Integer);
    property OnProgress: TZDB2_OnProgress read FOnProgress write FOnProgress;
    property OnNoSpace: TZDB2_OnNoSpace read FOnNoSpace write FOnNoSpace;

    class function Combine_Handle(hnd1, hnd2: TZDB2_BlockHandle): TZDB2_BlockHandle; overload; static;
    class function Combine_Handle(L1, L2: TZDB2_ID_List): TZDB2_BlockHandle; overload; static;
    class function Get_Handle(Hnd: TZDB2_BlockHandle): TZDB2_BlockHandle; overload; static;
    class function Get_Handle(L: TZDB2_ID_List): TZDB2_BlockHandle; overload; static;
    class function Get_Handle(L: TZDB2_ID_Pool): TZDB2_BlockHandle; overload; static;

    class procedure Test();
    class procedure Test_Cache();
    class procedure Test_Read_Position();
    class procedure Test_Write_Combine();
  end;

  { ZDB2 extract swap define - global functions for handling extraction file names }
function Get_New_ZDB2_Extract_FileName(F: U_String): U_String;
procedure Check_And_Replace_ZDB2_Extract_FileName(F: U_String);

  { Engine deferred free.

    The async completion bridges cannot free themselves while their own callback
    is on the stack, so they are queued for a later free. That queue must be
    drained by something that keeps running: the global Z.Notify scheduler only
    advances when the host pumps a main loop or a worker calls Synchronize, and a
    console, service, Linux daemon or test process has neither. In such a process
    every completed read kept its bridge and its row buffer alive until exit, so a
    steady read load grew private bytes without bound (about 8 KB per row).

    The engine turns the drain on instead: Z.Notify owns the queue and now has a
    Start_Auto_Progress that drives it from one low priority thread, switched on
    the first time this unit queues a free. A windowed host behaves exactly as
    before; a headless one recycles too. }
procedure ZDB2_Delay_Free_Object(Obj: TCore_Object; Delay_MS_: Integer = 1000);

  { Raises the Windows timer resolution to 1 ms while at least one engine is alive.

    Windows schedules a plain Sleep(1) on a 15.6 ms tick. The engine hands a
    command to a worker and the caller waits for the callback with Sleep(1), so
    every round trip paid one or two ticks: a 25 row page measured 31 ms of
    waiting for about 1 ms of work, and a field read cost close to a millisecond.
    One timer request per process fixes both legs (measured: Sleep(1) 14.9 ms ->
    2.3 ms). The request is reference counted per engine, so a host that opens two
    databases still ends with the default resolution when both are closed, and
    ZDB2_NO_TIMER_RESOLUTION=1 keeps a host that manages the timer itself in
    charge. No-op outside Windows. }
procedure ZDB2_Timer_Resolution_Acquire;
procedure ZDB2_Timer_Resolution_Release;

implementation

uses Z.Notify;

function Get_New_ZDB2_Extract_FileName(F: U_String): U_String;
begin
  Result := F + '.~Extract';
  DoStatus('extract define: %s -> %s', [umlGetFileName(F).Text, umlGetFileName(Result).Text]);
end;

procedure Check_And_Replace_ZDB2_Extract_FileName(F: U_String);
var
  OLD_F, New_F: U_String;
begin
  OLD_F := F + '.~OLD';
  New_F := F + '.~Extract';
  if umlFileExists(New_F) then
    begin
      DoStatus('rename %s -> %s', [umlGetFileName(New_F).Text, umlGetFileName(F).Text]);
      umlDeleteFile(OLD_F);
      DoStatus('remove %s', [umlGetFileName(OLD_F).Text]);
      umlRenameFile(F, OLD_F);
      umlRenameFile(New_F, F);
    end;
end;

const
  C_ZDB2_FileHead = $89898989;
  C_ZDB2_MinBlockSize = $40;
  C_ZDB2_SpaceTableHead_1 = $90909090;
  C_ZDB2_SpaceTableHead_2 = $91919191;
  C_ZDB2_SpaceTableTail_1 = $92929292;
  C_ZDB2_SpaceTableTail_2 = $93939393;
  C_ZDB2_HeaderSize = SizeOf(TZDB2_FileHeader);
  { P0.3d: the gap between the file header and the first block is where the space
    table mirror lives. It used to be exactly the size of the initial table, so the
    mirror stopped fitting as soon as the table grew past its first capacity and the
    only surviving copy went back to the append band near the end of the file. A
    megabyte of slack keeps the mirror available for tables of roughly a million
    blocks, at the cost of one megabyte of preallocated file per database. }
  C_ZDB2_Slot_Reserve = 1024 * 1024;
  C_ZDB2_TableUndo_Flag = $9C9C9C9C;
  C_ZDB2_TableUndo_Ext = '.tabundo';
  C_ZDB2_TableUndo_MaxBytes = 256 * 1024 * 1024;

var
  ZDB2_NULL_Data: array [WORD] of Byte;

procedure StoreToBlock(var store: TZDB2_Block_File; var block: TZDB2_Block); forward;
procedure BlockToStore(var block: TZDB2_Block; var store: TZDB2_Block_File); forward;

procedure StoreToBlock(var store: TZDB2_Block_File; var block: TZDB2_Block);
begin
  block.Position := store.Position;
  block.Size := store.Size;
  block.UsedSpace := store.UsedSpace;
  block.Prev := store.Prev;
  block.Next := store.Next;
end;

procedure BlockToStore(var block: TZDB2_Block; var store: TZDB2_Block_File);
begin
  store.Position := block.Position;
  store.Size := block.Size;
  store.UsedSpace := block.UsedSpace;
  store.Prev := block.Prev;
  store.Next := block.Next;
end;

function TZDB2_BlockPtrList.TotalBlockSize: Int64;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to Count - 1 do
      inc(Result, Items[i]^.UsedSpace);
end;

procedure TZDB2_BlockPtrList.Clean;
var
  i: Integer;
begin
  for i := 0 to Count - 1 do
      Dispose(Items[i]);
  inherited Clear;
end;

constructor TZDB2_Block_File_Data_Instance.Create;
begin
  inherited Create;
  Position := 0;
  NextPosition := 0;
  Count := 0;
  Chunk_Size := 0;
  SetLength(Buffer, 0);
  Last_Update_Head_MD5 := NULLMD5;
  Last_Update_Buffer_MD5 := NULLMD5;
  Last_Update_Encrypt_Buffer_Copy := TMem64.Create;
  Last_Update_Tail_MD5 := NULLMD5;
  Last_Update_Position := -1;
end;

destructor TZDB2_Block_File_Data_Instance.Destroy;
begin
  DisposeObject(Last_Update_Encrypt_Buffer_Copy);
  SetLength(Buffer, 0);
  inherited;
end;

function TZDB2_Block_File_Data_Instance.Read(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Position_: Int64; var Hnd_: TIOHnd): Boolean;
var
  head: TZDB2_Block_File_Header;
  Tail: TZDB2_Block_File_Tail;
  MD5___: TMD5;
begin
  Result := False;
  if not umlFileSeek(Hnd_, Position_) then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Read Seek error.');
      exit;
    end;
  if not umlBlockRead(Hnd_, head, SizeOf(TZDB2_Block_File_Header)) then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Read Header error.');
      exit;
    end;
  if Assigned(Cipher_) then
      Cipher_.Decrypt(@head, SizeOf(TZDB2_Block_File_Header));
  if head.Flag1 <> C_ZDB2_SpaceTableHead_1 then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Read verify SpaceTableHead1 error.');
      exit;
    end;
  if head.Flag2 <> C_ZDB2_SpaceTableHead_2 then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Read verify SpaceTableHead2 error.');
      exit;
    end;
  Count := head.Count;
  SetLength(Buffer, Count);
  if not umlBlockRead(Hnd_, Buffer[0], SizeOf(TZDB2_Block_File) * Count) then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Read Buffer error.');
      exit;
    end;
  Last_Update_Encrypt_Buffer_Copy.Size := SizeOf(TZDB2_Block_File) * Count;
  CopyPtr(@Buffer[0], Last_Update_Encrypt_Buffer_Copy.Memory, Last_Update_Encrypt_Buffer_Copy.Size);
  if Assigned(Cipher_) then
      Cipher_.Decrypt(@Buffer[0], SizeOf(TZDB2_Block_File) * Count);
  MD5___ := umlMD5(@Buffer[0], SizeOf(TZDB2_Block_File) * Count);
  if not umlMD5Compare(MD5___, head.MD5) then
    begin
      Sender.ErrorInfo(PFormat('TZDB2_Block_File_Data_Instance.Read verify Buffer md5 error. pos=%d count=%d file_size=%d',
        [Position_, Count, umlFileGetSize(Sender.FSpace_IOHnd^)]));
      exit;
    end;
  if not umlBlockRead(Hnd_, Tail, SizeOf(TZDB2_Block_File_Tail)) then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Read Tail error.');
      exit;
    end;
  if Assigned(Cipher_) then
      Cipher_.Decrypt(@Tail, SizeOf(TZDB2_Block_File_Tail));
  if Tail.Flag1 <> C_ZDB2_SpaceTableTail_1 then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Read verify Tail1 error.');
      exit;
    end;
  if Tail.Flag2 <> C_ZDB2_SpaceTableTail_2 then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Read verify Tail2 error.');
      exit;
    end;
  NextPosition := Tail.NextPosition;
  Position := Position_;
  Last_Update_Head_MD5 := umlMD5(@head, SizeOf(TZDB2_Block_File_Header));
  Last_Update_Buffer_MD5 := MD5___;
  Last_Update_Tail_MD5 := umlMD5(@Tail, SizeOf(TZDB2_Block_File_Tail));
  Last_Update_Position := Position_;
  Chunk_Size := SizeOf(TZDB2_Block_File_Header) + SizeOf(TZDB2_Block_File) * Count + SizeOf(TZDB2_Block_File_Tail);
  Result := True;
end;

function TZDB2_Block_File_Data_Instance.New_Chunk_Size(): Int64;
begin
  Result := SizeOf(TZDB2_Block_File_Header) + SizeOf(TZDB2_Block_File) * length(Buffer) +
    SizeOf(TZDB2_Block_File_Tail);
end;

function TZDB2_Block_File_Data_Instance.Will_Write(): Boolean;
var
  head: TZDB2_Block_File_Header;
  Tail: TZDB2_Block_File_Tail;
begin
  head.Flag1 := C_ZDB2_SpaceTableHead_1;
  head.Count := length(Buffer);
  head.MD5 := umlMD5(@Buffer[0], SizeOf(TZDB2_Block_File) * length(Buffer));
  head.Flag2 := C_ZDB2_SpaceTableHead_2;
  Tail.Flag1 := C_ZDB2_SpaceTableTail_1;
  Tail.NextPosition := NextPosition;
  Tail.Flag2 := C_ZDB2_SpaceTableTail_2;
  Result := not (umlCompareMD5(Last_Update_Head_MD5, umlMD5(@head, SizeOf(TZDB2_Block_File_Header))) and
    umlCompareMD5(Last_Update_Buffer_MD5, head.MD5) and
    umlCompareMD5(Last_Update_Tail_MD5, umlMD5(@Tail, SizeOf(TZDB2_Block_File_Tail))));
end;

function TZDB2_Block_File_Data_Instance.Write(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Position_: Int64; var Hnd_: TIOHnd): Boolean;
var
  head: TZDB2_Block_File_Header;
  tmp: TMem64;
  Tail: TZDB2_Block_File_Tail;
  Last_Update_Head_MD5_: TMD5;
  Last_Update_Buffer_MD5_: TMD5;
  Last_Update_Tail_MD5_: TMD5;
  bPos, buff_Pos, chunk_size: Int64;
begin
  Result := False;
  head.Flag1 := C_ZDB2_SpaceTableHead_1;
  head.Count := length(Buffer);
  head.MD5 := umlMD5(@Buffer[0], SizeOf(TZDB2_Block_File) * length(Buffer));
  head.Flag2 := C_ZDB2_SpaceTableHead_2;
  Tail.Flag1 := C_ZDB2_SpaceTableTail_1;
  Tail.NextPosition := NextPosition;
  Tail.Flag2 := C_ZDB2_SpaceTableTail_2;
  Last_Update_Head_MD5_ := umlMD5(@head, SizeOf(TZDB2_Block_File_Header));
  Last_Update_Buffer_MD5_ := head.MD5;
  Last_Update_Tail_MD5_ := umlMD5(@Tail, SizeOf(TZDB2_Block_File_Tail));
  if umlCompareMD5(Last_Update_Head_MD5, Last_Update_Head_MD5_) and
    umlCompareMD5(Last_Update_Buffer_MD5, Last_Update_Buffer_MD5_) and
    umlCompareMD5(Last_Update_Tail_MD5, Last_Update_Tail_MD5_) then
    begin
      Result := True;
      exit;
    end;
  if not umlFileSeek(Hnd_, Position_) then
    begin
      Sender.ErrorInfo(PFormat('TZDB2_Block_File_Data_Instance.Write Seek error. pos=%d size=%d ret=%d',
      [Position_, Hnd_.Size, Hnd_.Return]));
      exit;
    end;
  if Assigned(Cipher_) then
      Cipher_.Encrypt(@head, SizeOf(TZDB2_Block_File_Header));
  if not umlBlockWrite(Hnd_, head, SizeOf(TZDB2_Block_File_Header)) then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Write head error.');
      exit;
    end;
  tmp := TMem64.Create;
  tmp.Size := SizeOf(TZDB2_Block_File) * length(Buffer);
  if tmp.Size > 0 then
      CopyPtr(@Buffer[0], tmp.Memory, tmp.Size);
  if Assigned(Cipher_) then
      Cipher_.Encrypt(tmp.Memory, tmp.Size);
  { Incremental write: only the 4KB windows whose bytes differ from the copy taken
    at the same offset last time are written. The guard above is what makes it safe -
    the previous payload must be at this very offset and must fit in the device,
    otherwise the diff would be taken against a copy of some other chunk. }
  if (tmp.Size = Last_Update_Encrypt_Buffer_Copy.Size) and
    (Position_ = Last_Update_Position) and
    (Position_ + SizeOf(TZDB2_Block_File_Header) + tmp.Size <= Hnd_.Size) and
    (not Sender.FNo_Diff_Write) then
    begin
      bPos := Position_ + SizeOf(TZDB2_Block_File_Header);
      buff_Pos := 0;
      chunk_size := umlMax(tmp.Size div 100, $FFFF * 10);
      while buff_Pos + chunk_size < tmp.Size do
        begin
          if not CompareMemory(Last_Update_Encrypt_Buffer_Copy.PosAsPtr(buff_Pos), tmp.PosAsPtr(buff_Pos), chunk_size) then
            begin
              if not umlFileSeek(Hnd_, bPos + buff_Pos) then
                begin
                  Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Write Seek error.');
                  DisposeObject(tmp);
                  exit;
                end;
              if not umlBlockWrite(Hnd_, tmp.PosAsPtr(buff_Pos)^, chunk_size) then
                begin
                  Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Write Buffer error.');
                  DisposeObject(tmp);
                  exit;
                end;
            end;
          buff_Pos := buff_Pos + chunk_size;
        end;
      if tmp.Size > buff_Pos then
        begin
          if not CompareMemory(Last_Update_Encrypt_Buffer_Copy.PosAsPtr(buff_Pos), tmp.PosAsPtr(buff_Pos), tmp.Size - buff_Pos) then
            begin
              if not umlFileSeek(Hnd_, bPos + buff_Pos) then
                begin
                  Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Write Seek error.');
                  DisposeObject(tmp);
                  exit;
                end;
              if not umlBlockWrite(Hnd_, tmp.PosAsPtr(buff_Pos)^, tmp.Size - buff_Pos) then
                begin
                  Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Write Buffer error.');
                  DisposeObject(tmp);
                  exit;
                end;
            end;
          buff_Pos := tmp.Size;
        end;
      if not umlFileSeek(Hnd_, bPos + tmp.Size) then
        begin
          Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Write Seek error.');
          DisposeObject(tmp);
          exit;
        end;
    end
  else if not umlBlockWrite(Hnd_, tmp.Memory^, tmp.Size) then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Write Buffer error.');
      DisposeObject(tmp);
      exit;
    end;
  Last_Update_Encrypt_Buffer_Copy.SwapInstance(tmp);
  Last_Update_Encrypt_Buffer_Copy.Position := 0;
  DisposeObject(tmp);
  if Assigned(Cipher_) then
      Cipher_.Encrypt(@Tail, SizeOf(TZDB2_Block_File_Tail));
  if not umlBlockWrite(Hnd_, Tail, SizeOf(TZDB2_Block_File_Tail)) then
    begin
      Sender.ErrorInfo('TZDB2_Block_File_Data_Instance.Write tail error.');
      exit;
    end;
  Last_Update_Head_MD5 := Last_Update_Head_MD5_;
  Last_Update_Buffer_MD5 := Last_Update_Buffer_MD5_;
  Last_Update_Tail_MD5 := Last_Update_Tail_MD5_;
  Last_Update_Position := Position_;
  Chunk_Size := SizeOf(TZDB2_Block_File_Header) + SizeOf(TZDB2_Block_File) * length(Buffer) + SizeOf(TZDB2_Block_File_Tail);
  Result := True;
end;

procedure TZDB2_Block_File_Data_Instance.BuildBlockBuffer(var BlockBuffer_: TZDB2_BlockBuffer);
var
  i: Integer;
begin
  Position := 0;
  NextPosition := 0;
  Count := length(BlockBuffer_);
  SetLength(Buffer, Count);
  for i := 0 to Count - 1 do
      BlockToStore(BlockBuffer_[i], Buffer[i]);
end;

class function TZDB2_Block_File_Data_Instance.ComputeSize(BlockNum_: Integer): Int64;
begin
  Result := Int64(SizeOf(TZDB2_Block_File_Header)) + (Int64(SizeOf(TZDB2_Block_File)) * Int64(BlockNum_)) + Int64(SizeOf(TZDB2_Block_File_Tail));
end;

function TZDB2_Block_File_Data_Instance_List.BlockSum(): Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to Count - 1 do
      inc(Result, Items[i].Count);
end;

procedure TZDB2_Block_File_Data_Instance_List.ExtractToStoreBuffer(var Buffer: TZDB2_Block_File_Buffer);
var
  i, j, ID: Integer;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
begin
  SetLength(Buffer, BlockSum());
  ID := 0;
  for i := 0 to Count - 1 do
    begin
      Block_File_Data_Inst_ := Items[i];
      for j := 0 to Block_File_Data_Inst_.Count - 1 do
        begin
          Buffer[ID] := Block_File_Data_Inst_.Buffer[j];
          inc(ID);
        end;
    end;
end;

procedure TZDB2_Block_File_Data_Instance_List.ExtractToBlockBuffer(var Buffer: TZDB2_BlockBuffer; StartID_: Integer);
var
  i, j, ID: Integer;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
begin
  SetLength(Buffer, StartID_ + BlockSum());
  ID := StartID_;
  for i := 0 to Count - 1 do
    begin
      Block_File_Data_Inst_ := Items[i];
      for j := 0 to Block_File_Data_Inst_.Count - 1 do
        begin
          StoreToBlock(Block_File_Data_Inst_.Buffer[j], Buffer[ID]);
          Buffer[ID].ID := ID;
          inc(ID);
        end;
    end;
end;

procedure TZDB2_Block_File_Data_Instance_List.ExtractToBlockBuffer(var Buffer: TZDB2_BlockBuffer);
begin
  ExtractToBlockBuffer(Buffer, 0);
end;

function TZDB2_Block_File_Data_Instance_List.FillFromBlockBuffer(var Buffer: TZDB2_BlockBuffer; StartID_: Integer): Boolean;
var
  i, j, ID: Integer;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
begin
  Result := False;
  ID := StartID_;
  for i := 0 to Count - 1 do
    begin
      Block_File_Data_Inst_ := Items[i];
      if length(Block_File_Data_Inst_.Buffer) <> Block_File_Data_Inst_.Count then
          SetLength(Block_File_Data_Inst_.Buffer, Block_File_Data_Inst_.Count);
      for j := 0 to Block_File_Data_Inst_.Count - 1 do
        begin
          BlockToStore(Buffer[ID], Block_File_Data_Inst_.Buffer[j]);
          inc(ID);
        end;
    end;
  Result := True;
end;

function TZDB2_Block_File_Data_Instance_List.FillFromBlockBuffer(var Buffer: TZDB2_BlockBuffer): Boolean;
begin
  Result := FillFromBlockBuffer(Buffer, 0);
end;

function TZDB2_Block_File_Data_Instance_List.Read(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Position_: Int64; var Hnd_: TIOHnd): Boolean;
var
  Pos_: Int64;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
begin
  Clean;
  Result := False;
  Pos_ := Position_;
  while (Pos_ > 0) and (Pos_ < umlFileGetSize(Hnd_)) do
    begin
      Block_File_Data_Inst_ := TZDB2_Block_File_Data_Instance.Create;
      if Block_File_Data_Inst_.Read(Sender, Cipher_, Pos_, Hnd_) then
        begin
          Add(Block_File_Data_Inst_);
          Pos_ := Block_File_Data_Inst_.NextPosition;
          Result := True;
        end
      else
        begin
          DisposeObject(Block_File_Data_Inst_);
          Result := False;
          break;
        end;
    end;
end;

var
  ZDB2_Fault_Torn_Cache: Integer = -1;
  ZDB2_Fault_Torn_At: Integer = 0;
  ZDB2_WriteTable_Calls: Integer = 0;
  { Armed by the publish that decided on mode 5, consumed by the header write
    that follows it. Kept outside the publish because the crash has to land
    after Undo_Before_Write, which lives in WriteHeader. }
  ZDB2_Fault_Header_Mode: Integer = 0;

{ Test hook: ZDB2_FAULT_TORN="mode:count" emulates a crash at a chosen point of
  the count-th chain publish of this process. A publish is what a checkpoint
  does; a mirrored space publishes the mirror and then the live chain, so those
  count as two.

  The chain has been published copy-on-write since P0.3, so the injuries worth
  injecting are no longer "a chunk was half overwritten" but "the process died
  somewhere between appending the new chain and switching the header to it":

    mode 1  die before any byte is appended     - the store must reopen unchanged
    mode 2  die after the first new chunk       - the header still points at the
                                                  old chain, so the same
    mode 3  scribble the header, then die       - a half-written header that the
                                                  journal does not cover (it is
                                                  copied later, in WriteHeader);
                                                  the open must refuse instead of
                                                  serving a torn header
    mode 4  die after every chunk is appended
            and before the header switch        - the old chain is still complete
    mode 5  die inside WriteHeader, after the
            old header reached the journal      - reopening must replay the
                                                  journal and come back with the
                                                  rows of the previous checkpoint }
function ZDB2_Fault_Torn(): Integer;
var
  s: SystemString;
  p: Integer;
begin
  Result := 0;
  if ZDB2_Fault_Torn_Cache < 0 then
    begin
      ZDB2_Fault_Torn_Cache := 0;
      ZDB2_Fault_Torn_At := 0;
      s := SysUtils.GetEnvironmentVariable('ZDB2_FAULT_TORN');
      if s <> '' then
        begin
          p := pos(':', s);
          if p > 0 then
            begin
              ZDB2_Fault_Torn_Cache := StrToIntDef(Copy(s, 1, p - 1), 0);
              ZDB2_Fault_Torn_At := StrToIntDef(Copy(s, p + 1, length(s)), 0);
            end
          else
              ZDB2_Fault_Torn_Cache := StrToIntDef(s, 0);
        end;
    end;
  if ZDB2_Fault_Torn_Cache <= 0 then
      exit;
  inc(ZDB2_WriteTable_Calls);
  if (ZDB2_Fault_Torn_At > 0) and (ZDB2_WriteTable_Calls <> ZDB2_Fault_Torn_At) then
      exit;
  Result := ZDB2_Fault_Torn_Cache;
end;

{ One way to die, so the mode-agnostic part stays in one place. A real process
  death and not Halt: Halt still runs unit finalisation, and the destructor of
  the space would flush a clean table over the damage the hook just made. }
procedure ZDB2_Fault_Die(Code: Integer);
begin
{$IFDEF MSWINDOWS}
  ExitProcess(Code);
{$ELSE}
  Halt(Code);
{$ENDIF MSWINDOWS}
end;

function TZDB2_Block_File_Data_Instance_List.Write(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Position_: Int64; var Hnd_: TIOHnd): Boolean;
var
  i: Integer;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
begin
  Result := True;
  { P0.3: the chain is rewritten in place, so every chunk that is about to change is
    first copied into the undo journal. Those copies reach the device before the first
    byte of the table moves, which is what makes a torn checkpoint recoverable. }
  for i := 0 to Count - 1 do
    with Items[i] do
      if (Chunk_Size > 0) and (Position > 0) and Will_Write() then
        { cover the wider of the two: a chunk that grew would otherwise leave the
          bytes past its old end overwritten and unrecoverable }
        Sender.Undo_Before_Write(Position, umlMax(Chunk_Size, New_Chunk_Size()));
  { The crash injection lives in Publish, not here: the chain is published
    copy-on-write now, so this in-place writer is no longer on the checkpoint
    path, and a hook kept here would count publishes it is not part of. }
  for i := 0 to Count - 1 do
    begin
      Block_File_Data_Inst_ := Items[i];
      Result := Result and Block_File_Data_Inst_.Write(Sender, Cipher_, Block_File_Data_Inst_.Position, Hnd_);
    end;
end;

{ P0.3 stage 2 - copy-on-write publish.

  The chain used to be rewritten in place: the reader saw a new head with an old
  body, and an interrupted checkpoint left the whole table unreadable. Here every
  changed chunk is appended at the end of the file instead, the links are rebuilt
  over the new layout, and only the header is left to make the switch - one write,
  at the very end, from the previous chain to the new one.

  Nothing is unlinked: the old chunks stay exactly as they were, so a reader that
  comes back after a crash still finds the previous, fully consistent chain. The
  space they occupy is reclaimed by compaction, not by this path. }
function TZDB2_Block_File_Data_Instance_List.Publish(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; var Hnd_: TIOHnd): Boolean;
begin
  Result := Publish(Sender, Cipher_, -1, False, Hnd_);
end;

function TZDB2_Block_File_Data_Instance_List.Publish(Sender: TZDB2_Core_Space; Cipher_: IZDB2_Cipher; Target_: Int64; Force_: Boolean; var Hnd_: TIOHnd): Boolean;
var
  i: Integer;
  New_Pos: Int64;
  Changed: Boolean;
  Fault_Mode: Integer;
  Fault_Mem: TMem64;
begin
  Result := False;
  if Count = 0 then
    begin
      Result := True;
      exit;
    end;

  Changed := False;
  for i := 0 to Count - 1 do
    if Items[i].Will_Write() then
      begin
        Changed := True;
        break;
      end;

  { the second copy of a mirrored chain sees no pending change - the mirror already
    wrote it - so it has to be forced or it would silently write nothing and leave
    the header pointing back at the mirror }
  if Force_ then
      Changed := True;

  if Changed then
    begin
      Fault_Mode := ZDB2_Fault_Torn();
      { mode 1: the checkpoint dies before it appends anything }
      if Fault_Mode = 1 then
          ZDB2_Fault_Die(9);
      { mode 5 lands in the header write that follows this publish }
      if Fault_Mode = 5 then
          ZDB2_Fault_Header_Mode := 5;
      if Target_ >= 0 then
          New_Pos := Target_
      else
        begin
          { lay the new chain out past everything that is already on disk; the handle
            reports 0 for a freshly created database, so the current chunk extent has
            to be part of the bound or the copy would land on top of the header }
          New_Pos := umlMax(umlFileGetSize(Hnd_), Hnd_.Size);
          for i := 0 to Count - 1 do
            if Items[i].Position + umlMax(Items[i].Chunk_Size, Items[i].New_Chunk_Size()) > New_Pos then
                New_Pos := Items[i].Position + umlMax(Items[i].Chunk_Size, Items[i].New_Chunk_Size());
          if New_Pos < C_ZDB2_HeaderSize then
              New_Pos := C_ZDB2_HeaderSize;
        end;
      for i := 0 to Count - 1 do
        begin
          Items[i].Position := New_Pos;
          inc(New_Pos, Items[i].New_Chunk_Size());
        end;
      for i := 0 to Count - 2 do
          Items[i].NextPosition := Items[i + 1].Position;
      Items[Count - 1].NextPosition := 0;

      for i := 0 to Count - 1 do
        begin
          { the incremental writer skips a chunk whose MD5s still match; at a new
            position that would leave the space empty, so forget the old hashes }
          FillPtr(@Items[i].Last_Update_Head_MD5, SizeOf(TMD5), 0);
          FillPtr(@Items[i].Last_Update_Buffer_MD5, SizeOf(TMD5), 0);
          FillPtr(@Items[i].Last_Update_Tail_MD5, SizeOf(TMD5), 0);
          if not Items[i].Write(Sender, Cipher_, Items[i].Position, Hnd_) then
              exit;
          { mode 2: the first new chunk is on the device and the header still points
            at the old, untouched chain }
          if (Fault_Mode = 2) and (i = 0) then
            begin
              umlFileUpdate(Hnd_);
              ZDB2_Fault_Die(9);
            end;
        end;

      if Fault_Mode = 4 then
        begin
          { every chunk is appended, the switch has not happened - reopening has to
            find the previous chain and the previous row count }
          umlFileUpdate(Hnd_);
          ZDB2_Fault_Die(9);
        end;

      if Fault_Mode = 3 then
        begin
          { a half-written header: the new chain is complete but nothing points at
            it, and the journal has no copy of this header yet (that happens later,
            in WriteHeader), so the open has to notice the damage and refuse }
          umlFileSeek(Hnd_, 0);
          Fault_Mem := TMem64.Create;
          Fault_Mem.Size := C_ZDB2_HeaderSize;
          FillPtr(Fault_Mem.Memory, Fault_Mem.Size, 0);
          umlBlockWrite(Hnd_, Fault_Mem.Memory^, Fault_Mem.Size);
          DisposeObject(Fault_Mem);
          umlFileUpdate(Hnd_);
          ZDB2_Fault_Die(9);
        end;

      { the switch itself - WriteHeader runs after this returns }
      Sender.FHeader.Struct_Main := Items[0].Position;
    end
  else
    begin
      { nothing to publish, keep the chain where it is }
      Sender.FHeader.Struct_Main := Items[0].Position;
    end;
  Result := True;
end;

procedure TZDB2_Block_File_Data_Instance_List.Clean;
var
  i: Integer;
begin
  for i := 0 to Count - 1 do
      DisposeObject(Items[i]);
  inherited Clear;
end;

procedure TZDB2_Block_File_Data_Instance_List.Recycle_Memory;
var
  i: Integer;
begin
  for i := 0 to Count - 1 do
      SetLength(Items[i].Buffer, 0);
end;

procedure ZDB2_Undo_Log(const S: SystemString); forward;

constructor TZDB2_Table_Undo.Create;
begin
  inherited Create;
  New(FFile);
  InitIOHnd(FFile^);
  FOpen := False;
  FPath := '';
  FBytes := 0;
  FRestored := 0;
end;

destructor TZDB2_Table_Undo.Destroy;
begin
  { A journal left open here describes the pre-flush state of the table, so keep
    the file: the next Open replays it and gets a consistent table back. }
  if FOpen then
      umlFileClose(FFile^);
  Dispose(FFile);
  inherited;
end;

function TZDB2_Table_Undo.Get_Active: Boolean;
begin
  Result := FOpen;
end;

procedure TZDB2_Table_Undo.Bind(const FileName_: SystemString);
begin
  if FileName_ = '' then
      FPath := ''
  else
      FPath := FileName_ + C_ZDB2_TableUndo_Ext;
end;

procedure TZDB2_Table_Undo.Close_And_Delete();
begin
  if FOpen then
    begin
      umlFileClose(FFile^);
      FOpen := False;
    end;
  FBytes := 0;
  if (FPath <> '') and umlFileExists(FPath) then
      umlDeleteFile(FPath);
end;

function TZDB2_Table_Undo.Replay(var Hnd: TIOHnd): Integer;
var
  Rec: TZDB2_Table_Undo_Rec;
  m64: TMem64;
  ok: Boolean;
begin
  Result := 0;
  FRestored := 0;
  { A journal this object still holds open belongs to a batch that is being written
    right now by this very space: replaying it would undo the live checkpoint
    instead of a dead one. Only a journal left behind by a previous process is
    something to replay. }
  if FOpen then
      exit;
  if (FPath = '') or Hnd.IsOnlyRead then
      exit;
  if not umlFileExists(FPath) then
      exit;
  ok := True;
  m64 := TMem64.Create;
  try
    if not umlFileOpen(FPath, FFile^, True) then
        exit;
    FOpen := True;
    while ok and (umlFileGetSize(FFile^) - umlFileGetPOS(FFile^) >= SizeOf(Rec)) do
      begin
        if not umlBlockRead(FFile^, Rec, SizeOf(Rec)) then
          begin
            ok := False;
            break;
          end;
        if Rec.Flag <> C_ZDB2_TableUndo_Flag then
          begin
            ok := False;
            break;
          end;
        if (Rec.Size <= 0) or (Rec.Size > C_ZDB2_TableUndo_MaxBytes) or
          (umlFileGetSize(FFile^) - umlFileGetPOS(FFile^) < Rec.Size) then
          begin
            ok := False;
            break;
          end;
        m64.Size := Rec.Size;
        if not umlBlockRead(FFile^, m64.Memory^, Rec.Size) then
          begin
            ok := False;
            break;
          end;
        if umlCRC32(PByte(m64.Memory), Rec.Size) <> Rec.CRC then
          begin
            ok := False;
            break;
          end;
        if not umlFileSeek(Hnd, Rec.Target) then
          begin
            ok := False;
            break;
          end;
        if not umlBlockWrite(Hnd, m64.Memory^, Rec.Size) then
          begin
            ok := False;
            break;
          end;
        inc(Result);
      end;
  finally
    DisposeObject(m64);
  end;
  if Result > 0 then
      umlFileUpdate(Hnd);
  Close_And_Delete;
  FRestored := Result;
end;

function TZDB2_Table_Undo.Begin_Batch(Need_Bytes_: Int64): Boolean;
begin
  Result := False;
  if FPath = '' then
      exit;
  if (Need_Bytes_ <= 0) or (Need_Bytes_ > C_ZDB2_TableUndo_MaxBytes) then
      exit;
  Close_And_Delete;
  if not umlFileCreate(FPath, FFile^) then
      exit;
  FOpen := True;
  FBytes := 0;
  FWritePos := 0;
  ZDB2_Undo_Log('batch-begin ' + FPath);
  Result := True;
end;

function TZDB2_Table_Undo.Backup(var Hnd: TIOHnd; const Target_, Size_: Int64): Boolean;
var
  Rec: TZDB2_Table_Undo_Rec;
  m64: TMem64;
begin
  Result := False;
  if not FOpen then
      exit;
  { Target_ = 0 is the file header, which carries Struct_Main and the dirty flag -
    it has to be covered like any other region, so only Size_ is checked here }
  if (Size_ <= 0) or (Target_ < 0) then
      exit;
  m64 := TMem64.Create;
  try
    m64.Size := Size_;
    if not umlFileSeek(Hnd, Target_) then
        exit;
    if not umlBlockRead(Hnd, m64.Memory^, Size_) then
        exit;
    Rec.Flag := C_ZDB2_TableUndo_Flag;
    Rec.Size := Size_;
    Rec.Target := Target_;
    Rec.CRC := umlCRC32(PByte(m64.Memory), Size_);
    if not umlBlockWrite(FFile^, Rec, SizeOf(Rec)) then
        exit;
    if not umlBlockWrite(FFile^, m64.Memory^, Size_) then
        exit;
    inc(FWritePos, SizeOf(Rec) + Size_);
    inc(FBytes, SizeOf(Rec) + Size_);
    Result := True;
  finally
    DisposeObject(m64);
  end;
end;

procedure TZDB2_Table_Undo.Sync_Journal();
begin
  if not FOpen then
      exit;
  { umlFileUpdate pushes the bytes to the physical device (see P0.2) }
  umlFileUpdate(FFile^);
end;

procedure TZDB2_Table_Undo.Commit(var Hnd: TIOHnd);
begin
  if not FOpen then
      exit;
  { the table is on the device now, so the rollback copy is obsolete }
  umlFileUpdate(Hnd);
  ZDB2_Undo_Log('batch-commit bytes=' + IntToStr(FBytes));
  Close_And_Delete;
end;

procedure TZDB2_Table_Undo.Cancel_Batch();
begin
  ZDB2_Undo_Log('batch-cancel bytes=' + IntToStr(FBytes));
  Close_And_Delete;
end;

constructor TZDB2_Space_Planner.Create(Core_: TZDB2_Core_Space);
begin
  inherited Create;
  FCore := Core_;
  FStruct := TZDB2_Block_File_Data_Instance_List.Create;
  if FCore.FBlock_File_Data_Instance_List.Count > 0 then
    begin
      FCore.Flush;
    end
  else
    begin
      FCore.FHeader.Struct_Main := 0;
      FCore.WriteHeader;
    end;
  FWriteID := FCore.FBlockCount;
end;

destructor TZDB2_Space_Planner.Destroy;
begin
  Flush;
  FStruct.Clean;
  DisposeObject(FStruct);
  inherited;
end;

function TZDB2_Space_Planner.WriteStream(Stream_: TCore_Stream; BlockSize_: WORD; var SpaceHnd: TZDB2_BlockHandle): Boolean;
var
  BlockSize: WORD;
  Total_: Int64;
  n: Integer;
  BlockBuffer_: TZDB2_BlockBuffer;
  BlockID_: Integer;
  bakPos: Int64;
  SwapBuff_: Pointer;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
  i: Integer;
begin
  Result := False;
  SetLength(SpaceHnd, 0);
  if Stream_.Size <= 0 then
      exit;

  BlockSize := umlMax(BlockSize_, C_ZDB2_MinBlockSize);
  Total_ := Stream_.Size;
  n := Total_ div BlockSize;
  if Total_ mod BlockSize > 0 then
      inc(n);
  SetLength(BlockBuffer_, n);
  BlockID_ := 0;
  bakPos := Stream_.Position;
  Stream_.Position := 0;
  SwapBuff_ := System.GetMemory(BlockSize);
  try
    umlFileSeek(FCore.FSpace_IOHnd^, umlFileGetSize(FCore.FSpace_IOHnd^));

    while Total_ > 0 do
      begin
        if Total_ > BlockSize then
          begin
            if Stream_.Read(SwapBuff_^, BlockSize) <> BlockSize then
              begin
                FCore.ErrorInfo('TZDB2_Space_Planner.WriteStream Read error.');
                exit;
              end;
            BlockBuffer_[BlockID_].Position := umlFileGetPOS(FCore.FSpace_IOHnd^);
            BlockBuffer_[BlockID_].Size := BlockSize;
            BlockBuffer_[BlockID_].UsedSpace := BlockSize;
            BlockBuffer_[BlockID_].Prev := -1;
            BlockBuffer_[BlockID_].Next := -1;
            BlockBuffer_[BlockID_].ID := -1;
            FCore.DoEncrypt(SwapBuff_, BlockSize);
            if not umlBlockWrite(FCore.FSpace_IOHnd^, SwapBuff_^, BlockSize) then
              begin
                FCore.ErrorInfo('TZDB2_Space_Planner.WriteStream umlBlockWrite error.');
                exit;
              end;
            dec(Total_, BlockSize);
          end
        else
          begin
            if Stream_.Read(SwapBuff_^, Total_) <> Total_ then
              begin
                FCore.ErrorInfo('TZDB2_Space_Planner.WriteStream Read error.');
                exit;
              end;
            BlockBuffer_[BlockID_].Position := umlFileGetPOS(FCore.FSpace_IOHnd^);
            BlockBuffer_[BlockID_].Size := Total_;
            BlockBuffer_[BlockID_].UsedSpace := Total_;
            BlockBuffer_[BlockID_].Prev := -1;
            BlockBuffer_[BlockID_].Next := -1;
            BlockBuffer_[BlockID_].ID := -1;

            FCore.DoEncrypt(SwapBuff_, Total_);
            if not umlBlockWrite(FCore.FSpace_IOHnd^, SwapBuff_^, Total_) then
              begin
                FCore.ErrorInfo('TZDB2_Space_Planner.WriteStream umlBlockWrite error.');
                exit;
              end;
            Total_ := 0;
          end;
        inc(BlockID_);
        if Assigned(FCore.FOnProgress) then
            FCore.FOnProgress(n, BlockID_);
      end;

    Block_File_Data_Inst_ := TZDB2_Block_File_Data_Instance.Create;
    Block_File_Data_Inst_.BuildBlockBuffer(BlockBuffer_);
    FStruct.Add(Block_File_Data_Inst_);

    SetLength(SpaceHnd, n);
    for i := 0 to n - 1 do
        SpaceHnd[i] := FWriteID + i;
    inc(FWriteID, n);
    Result := True;
  finally
      System.FreeMemory(SwapBuff_);
  end;
end;

function TZDB2_Space_Planner.WriteStream(Stream_: TCore_Stream; BlockSize_: WORD; var ID: Integer): Boolean;
var
  SpaceHnd: TZDB2_BlockHandle;
begin
  Result := WriteStream(Stream_, BlockSize_, SpaceHnd);
  if length(SpaceHnd) > 0 then
      ID := SpaceHnd[0]
end;

function TZDB2_Space_Planner.WriteFile(FileName_: SystemString; BlockSize_: WORD; var SpaceHnd: TZDB2_BlockHandle): Boolean;
var
  fs: TCore_FileStream;
begin
  Result := False;
  if not umlFileExists(FileName_) then
      exit;
  try
    fs := TCore_FileStream.Create(FileName_, fmOpenRead or fmShareDenyNone);
    Result := WriteStream(fs, BlockSize_, SpaceHnd);
    DisposeObject(fs);
  except
  end;
end;

function TZDB2_Space_Planner.WriteFile(FileName_: SystemString; BlockSize_: WORD; var ID: Integer): Boolean;
var
  fs: TCore_FileStream;
begin
  Result := False;
  if not umlFileExists(FileName_) then
      exit;
  try
    fs := TCore_FileStream.Create(FileName_, fmOpenRead or fmShareDenyNone);
    Result := WriteStream(fs, BlockSize_, ID);
    DisposeObject(fs);
  except
  end;
end;

function TZDB2_Space_Planner.Flush: Boolean;
var
  i, j, k: Integer;
  New_Chunk: TZDB2_Block_File_Data_Instance;
  Start_ID, Total_: Integer;
begin
  Result := False;
  if FStruct.Count = 0 then
      exit(True);
  if FCore.FSpace_IOHnd^.IsOnlyRead then
    begin
      FCore.WarningInfo('TZDB2_Space_Planner.Flush: OnlyRead.');
      exit;
    end;

  k := FCore.FBlockCount;
  for i := 0 to FStruct.Count - 1 do
    begin
      with FStruct[i] do
        for j := 0 to Count - 1 do
          begin
            Buffer[j].Prev := if_(j = 0, -1, k - 1);
            Buffer[j].Next := if_(j = Count - 1, -1, k + 1);
            inc(k);
          end;
    end;

  Total_ := FStruct.BlockSum();
  if Total_ <= 0 then
    begin
      FStruct.Clean;
      exit(True);
    end;

  { The new records have to become part of the space map before the table is
    published, so they are appended to the in-memory block buffer and handed to the
    core as one more table chunk. The core then republishes the whole chain
    copy-on-write (WriteTable/Publish) and switches the header once, which is the
    only crash safe order: writing the chunk behind the core's back used to put it
    on top of the chain the header had just been pointed at, and the merged table
    was lost. }
  Start_ID := FCore.FBlockCount;
  New_Chunk := TZDB2_Block_File_Data_Instance.Create;
  FStruct.ExtractToStoreBuffer(New_Chunk.Buffer);
  New_Chunk.Count := length(New_Chunk.Buffer);
  New_Chunk.Position := 0;
  New_Chunk.NextPosition := 0;
  SetLength(FCore.FBlockBuffer, Start_ID + Total_);
  for i := 0 to Total_ - 1 do
    begin
      StoreToBlock(New_Chunk.Buffer[i], FCore.FBlockBuffer[Start_ID + i]);
      FCore.FBlockBuffer[Start_ID + i].ID := Start_ID + i;
    end;
  FCore.FBlock_File_Data_Instance_List.Add(New_Chunk);

  FCore.Flush;

  { Read the space back: this rebuilds the block map, the cache arrays and the
    statistics from what really reached the device, so a publish that went wrong is
    reported here instead of silently serving a table that is not on disk. }
  Result := FCore.Open;
  if not Result then
      FCore.ErrorInfo('TZDB2_Space_Planner.Flush: space table publish failed.');

  FStruct.Clean;
  FWriteID := FCore.FBlockCount;
end;

constructor TZDB2_CRC16.Create;
begin
  inherited Create;
  SetLength(CRC16Buffer, 0);
end;

destructor TZDB2_CRC16.Destroy;
begin
  SetLength(CRC16Buffer, 0);
  inherited Destroy;
end;

function TZDB2_CRC16.Build(Core_: TZDB2_Core_Space): Boolean;
var
  i: Integer;
  SwapBuff_: Pointer;
begin
  Result := False;
  SetLength(CRC16Buffer, Core_.FBlockCount);
  SwapBuff_ := System.GetMemory($FFFF);
  try
    for i := 0 to Core_.FBlockCount - 1 do
      with Core_.FBlockBuffer[i] do
        begin
          if UsedSpace = 0 then
              CRC16Buffer[i] := 0
          else if Core_.ReadCacheBlock(SwapBuff_, i) then
              CRC16Buffer[i] := umlCRC16(SwapBuff_, UsedSpace)
          else
            begin
              if not umlFileSeek(Core_.FSpace_IOHnd^, Core_.FBlockBuffer[i].Position) then
                begin
                  Core_.ErrorInfo('CRC16Build: umlFileSeek error.');
                  exit;
                end;
              if not umlBlockRead(Core_.FSpace_IOHnd^, SwapBuff_^, Core_.FBlockBuffer[i].UsedSpace) then
                begin
                  Core_.ErrorInfo('CRC16Build: umlBlockRead error.');
                  exit;
                end;
              Core_.DoDecrypt(SwapBuff_, UsedSpace);
              CRC16Buffer[i] := umlCRC16(SwapBuff_, UsedSpace);
            end;
          if Assigned(Core_.FOnProgress) then
              Core_.FOnProgress(Core_.FBlockCount, i);
        end;
    Result := True;
  finally
      System.FreeMemory(SwapBuff_);
  end;
end;

function TZDB2_CRC16.Build(Core_: TZDB2_Core_Space; Hnd: TZDB2_BlockHandle): Boolean;
var
  i: Integer;
  ID: Integer;
  SwapBuff_: Pointer;
begin
  Result := False;
  SetLength(CRC16Buffer, length(Hnd));
  SwapBuff_ := System.GetMemory($FFFF);
  try
    for i := 0 to length(Hnd) - 1 do
      begin
        ID := Hnd[i];
        with Core_.FBlockBuffer[ID] do
          begin
            if UsedSpace = 0 then
                CRC16Buffer[i] := 0
            else if Core_.ReadCacheBlock(SwapBuff_, ID) then
                CRC16Buffer[i] := umlCRC16(SwapBuff_, UsedSpace)
            else
              begin
                if not umlFileSeek(Core_.FSpace_IOHnd^, Core_.FBlockBuffer[ID].Position) then
                  begin
                    Core_.ErrorInfo('CRC16Build: umlFileSeek error.');
                    exit;
                  end;
                if not umlBlockRead(Core_.FSpace_IOHnd^, SwapBuff_^, Core_.FBlockBuffer[ID].UsedSpace) then
                  begin
                    Core_.ErrorInfo('CRC16Build: umlBlockRead error.');
                    exit;
                  end;
                Core_.DoDecrypt(SwapBuff_, UsedSpace);
                CRC16Buffer[i] := umlCRC16(SwapBuff_, UsedSpace);
              end;
            if Assigned(Core_.FOnProgress) then
                Core_.FOnProgress(length(Hnd), i);
          end;
      end;
    Result := True;
  finally
      System.FreeMemory(SwapBuff_);
  end;
end;

procedure TZDB2_CRC16.LoadFromStream(stream: TCore_Stream);
var
  num: Integer;
begin
  stream.Read(num, 4);
  SetLength(CRC16Buffer, num);
  if num > 0 then
      stream.Read(CRC16Buffer[0], num * 2);
end;

procedure TZDB2_CRC16.SaveToStream(stream: TCore_Stream);
var
  num: Integer;
begin
  num := length(CRC16Buffer);
  stream.Write(num, 4);
  if num > 0 then
      stream.Write(CRC16Buffer[0], length(CRC16Buffer) * 2);
end;

procedure TZDB2_CRC16.LoadFromFile(FileName_: SystemString);
var
  stream: TCore_Stream;
begin
  stream := TCore_FileStream.Create(FileName_, fmOpenRead or fmShareDenyNone);
  try
      LoadFromStream(stream);
  finally
      DisposeObject(stream);
  end;
end;

procedure TZDB2_CRC16.SaveToFile(FileName_: SystemString);
var
  stream: TCore_Stream;
begin
  stream := TCore_FileStream.Create(FileName_, fmCreate);
  try
      SaveToStream(stream);
  finally
      DisposeObject(stream);
  end;
end;

class function TZDB2_Cipher.GetCipherSecurity(CipherSecurityString_: U_String): TCipherSecurity;
var
  arry: TCipherSecurityArray;
  i: Integer;
  cs: TCipherSecurity;
begin
  arry := TCipher.AllCipher;
  cs := TCipherSecurity.csNone;
  for i := low(arry) to high(arry) do
    if CipherSecurityString_.Same(TCipher.CCipherSecurityName[arry[i]]) then
        cs := arry[i];
  Result := cs;
end;

constructor TZDB2_Cipher.Create(CipherSecurity_: TCipherSecurity; password_: U_String; Level_: Integer; Tail_, CBC_: Boolean);
begin
  inherited Create;
  FCipher_ := CreateCipherClassFromPassword(CipherSecurity_, password_);
  FCipher_.Level := Level_;
  FCipher_.ProcessTail := Tail_;
  FCipher_.CBC := CBC_;
end;

constructor TZDB2_Cipher.Create(CipherSecurityString_: U_String; password_: U_String; Level_: Integer; Tail_, CBC_: Boolean);
var
  arry: TCipherSecurityArray;
  i: Integer;
  cs: TCipherSecurity;
begin
  arry := TCipher.AllCipher;
  cs := TCipherSecurity.csNone;
  for i := low(arry) to high(arry) do
    if CipherSecurityString_.Same(TCipher.CCipherSecurityName[arry[i]]) then
        cs := arry[i];
  Create(cs, password_, Level_, Tail_, CBC_);
end;

destructor TZDB2_Cipher.Destroy;
begin
  DisposeObject(FCipher_);
  inherited Destroy;
end;

procedure TZDB2_Cipher.Encrypt(buff: Pointer; Size: NativeInt);
begin
  FCipher_.Encrypt(buff, Size);
end;

procedure TZDB2_Cipher.Decrypt(buff: Pointer; Size: NativeInt);
begin
  FCipher_.Decrypt(buff, Size);
end;

function TZDB2_Cipher.Get_CipherSecurity: TCipherSecurity;
begin
  Result := FCipher_.CipherSecurity;
end;

class procedure TZDB2_Cipher.Test;
var
  cs: TCipherSecurity;
  c: TZDB2_Cipher;
  s1, s2: U_String;
  buff: TBytes;
begin
  for cs in TCipher.AllCipher do
    begin
      c := TZDB2_Cipher.Create(cs, '123456', 1, True, True);
      s1 := 'hello world,1234567890';
      buff := s1.ANSI;
      c.Encrypt(@buff[0], length(buff));
      c.Decrypt(@buff[0], length(buff));
      s2.ANSI := buff;
      if s1.Same(s2) then
          DoStatus('TZDB2_Cipher test ok')
      else
          DoStatus('TZDB2_Cipher test error');
      DisposeObject(c);
    end;
end;

procedure TZDB2_SpaceState.Reset;
begin
  Physics := 0;
  FreeSpace := 0;
  Cache := 0;
  ReadNum := 0;
  ReadSize := 0;
  WriteNum := 0;
  WriteSize := 0;
end;

constructor TZDB2_Atom_SpaceState.Create;
var
  tmp: TZDB2_SpaceState;
begin
  tmp.Reset;
  inherited Create(tmp);
end;

procedure TZDB2_Core_Space_Info.DoFree(var Data: SystemString);
begin
  Data := '';
end;

procedure ZDB2_Trace(const S: SystemString); forward;
function ZDB2_Trace_On: Boolean; forward;

function TZDB2_Core_Space.Check_ReadCache(ID: Integer): Boolean;
var
  p: PZDB2_Block;
begin
  Result := False;
  p := @FBlockBuffer[ID];
  with FBlockWriteCache[p^.ID] do
      Result := (FUsedReadCache or FlushThisCacheToFile) and (p^.UsedSpace > 0) and (Mem <> nil);
end;

function TZDB2_Core_Space.ReadCacheBlock(buff: Pointer; ID: Integer): Boolean;
var
  p: PZDB2_Block;
begin
  Result := False;
  p := @FBlockBuffer[ID];
  with FBlockWriteCache[p^.ID] do
    if (FUsedReadCache or FlushThisCacheToFile) and (p^.UsedSpace > 0) and (Mem <> nil) then
      begin
        Mem.Position := 0;
        Mem.ReadPtr(buff, p^.UsedSpace);
        Mem.Position := 0;
        Result := True;
      end;
end;

function TZDB2_Core_Space.WriteCacheBlock(buff: Pointer; siz: Integer; ID: Integer; FlushThisCache_: Boolean): Boolean;
var
  p: PZDB2_Block;
begin
  Result := False;
  if not FUsedWriteCache then
      exit;
  p := @FBlockBuffer[ID];
  with FBlockWriteCache[ID] do
    begin
      if Mem = nil then
        begin
          Mem := TZDB2_Mem.Create;
          Mem.Size := p^.Size;
          FillPtr(Mem.Memory, p^.Size, 0);
          inc(FState.Cache, p^.Size);
        end;

      Mem.Position := 0;
      Mem.WritePtr(buff, siz);
      Mem.Position := 0;
      if FlushThisCache_ then
          p^.UsedSpace := siz;
      FlushThisCacheToFile := FlushThisCacheToFile or FlushThisCache_;
      if ZDB2_Trace_On then ZDB2_Trace(Format('cw id=%d siz=%d flush=%d used=%d pos=%d', [ID, siz, Ord(FlushThisCache_), p^.UsedSpace, p^.Position]));
    end;
  Result := True;
  if FState.Cache > FMaxCacheMemory then
      FlushCache();
end;

procedure TZDB2_Core_Space.DeleteCache(ID: Integer);
begin
  with FBlockWriteCache[ID] do
    begin
      if Mem <> nil then
        begin
          dec(FState.Cache, Mem.Size);
          DisposeObjectAndNil(Mem);
        end;
      FlushThisCacheToFile := False;
    end;
end;

procedure TZDB2_Core_Space.ClearCache;
var
  i: Int64;
begin
  i := 0;
  while i < length(FBlockWriteCache) do
    with FBlockWriteCache[i] do
      begin
        DisposeObjectAndNil(Mem);
        FlushThisCacheToFile := False;
        inc(i);
      end;
  FState.Cache := 0;
end;

var
  ZDB2_Undo_Log_File: Text;
  ZDB2_Undo_Log_State: Integer = 0;

{ Diagnostic sink for the undo journal, off unless ZDB2_UNDO_LOG names a file. }
procedure ZDB2_Undo_Log(const S: SystemString);
var
  fn: SystemString;
begin
  if ZDB2_Undo_Log_State = 0 then
    begin
      fn := SysUtils.GetEnvironmentVariable('ZDB2_UNDO_LOG');
      if fn = '' then
          ZDB2_Undo_Log_State := 2
      else
        begin
          AssignFile(ZDB2_Undo_Log_File, fn);
          try
            if FileExists(fn) then
                Append(ZDB2_Undo_Log_File)
            else
                Rewrite(ZDB2_Undo_Log_File);
            ZDB2_Undo_Log_State := 1;
          except
            ZDB2_Undo_Log_State := 2;
          end;
        end;
    end;
  if ZDB2_Undo_Log_State <> 1 then
      exit;
  try
    WriteLn(ZDB2_Undo_Log_File, S);
    Flush(ZDB2_Undo_Log_File);
  except
    ZDB2_Undo_Log_State := 2;
  end;
end;

var
  ZDB2_Trace_File: Text;
  ZDB2_Trace_State: Integer = 0;

{ Diagnostic sink for the write path, off unless ZDB2_TRACE names a file. Every line
  is flushed, because the interesting case is a process that never gets to close it. }
procedure ZDB2_Trace(const S: SystemString);
var
  fn: SystemString;
begin
  if ZDB2_Trace_State = 0 then
    begin
      fn := SysUtils.GetEnvironmentVariable('ZDB2_TRACE');
      if fn = '' then
          ZDB2_Trace_State := 2
      else
        begin
          AssignFile(ZDB2_Trace_File, fn);
          try
            if FileExists(fn) then
                Append(ZDB2_Trace_File)
            else
                Rewrite(ZDB2_Trace_File);
            ZDB2_Trace_State := 1;
          except
            ZDB2_Trace_State := 2;
          end;
        end;
    end;
  if ZDB2_Trace_State <> 1 then
      exit;
  try
    WriteLn(ZDB2_Trace_File, S);
    Flush(ZDB2_Trace_File);
  except
    ZDB2_Trace_State := 2;
  end;
end;

{ cheap gate: callers skip the Format when the sink is off, so the write path
  pays nothing in production }
function ZDB2_Trace_On: Boolean;
begin
  if ZDB2_Trace_State = 0 then
      ZDB2_Trace('');
  Result := ZDB2_Trace_State = 1;
end;

function TZDB2_Core_Space.Undo_Before_Write(const Position_, Size_: Int64): Boolean;
begin
  Result := True;
  if FSpace_IOHnd^.IsOnlyRead then
      exit;
  if (Position_ < 0) or (Size_ <= 0) then
      exit;
  { beyond the last durable checkpoint the bytes are free space, nothing to undo }
  if (FCommitted_Size > 0) and (Position_ + Size_ > FCommitted_Size) then
    begin
      ZDB2_Undo_Log(Format('skip-free pos=%d size=%d committed=%d', [Position_, Size_, FCommitted_Size]));
      exit;
    end;
  { A brand new space has no checkpoint at all, so FCommitted_Size says nothing and
    the header does not exist yet either - there is no older byte to preserve. Asking
    the journal to read past the end of the device fails the backup and leaves a
    useless side car behind, so treat "past the end of the device" as free space too. }
  if Position_ + Size_ > umlFileGetSize(FSpace_IOHnd^) then
    begin
      ZDB2_Undo_Log(Format('skip-eof pos=%d size=%d file=%d', [Position_, Size_, umlFileGetSize(FSpace_IOHnd^)]));
      exit;
    end;
  if not FUndo_Active then
    begin
      if not FTableUndo.Begin_Batch(C_ZDB2_TableUndo_MaxBytes) then
        begin
          ZDB2_Undo_Log(Format('skip-begin pos=%d size=%d', [Position_, Size_]));
          exit;
        end;
      FUndo_Active := True;
    end;
  if not FTableUndo.Backup(FSpace_IOHnd^, Position_, Size_) then
    begin
      ZDB2_Undo_Log(Format('skip-backup pos=%d size=%d', [Position_, Size_]));
      FTableUndo.Cancel_Batch;
      FUndo_Active := False;
      WarningInfo('Undo: journal write failed, checkpoint continues unprotected.');
      exit;
    end;
  { write ahead: the pre-image has to be on the device before the target changes }
  ZDB2_Undo_Log(Format('rec pos=%d size=%d', [Position_, Size_]));
  FTableUndo.Sync_Journal();
end;

procedure TZDB2_Core_Space.Undo_Commit();
begin
  if not FUndo_Active then
      exit;
  umlFileUpdate(FSpace_IOHnd^);
  FTableUndo.Commit(FSpace_IOHnd^);
  FUndo_Active := False;
  FCommitted_Size := umlFileGetSize(FSpace_IOHnd^);
end;

procedure TZDB2_Core_Space.FlushCache;
var
  i: Integer;
begin
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      WarningInfo('FlushCache: OnlyRead.');
      exit;
    end;

  i := 0;
  while i < FBlockCount do
    begin
      with FBlockBuffer[i], FBlockWriteCache[i] do
        if Mem <> nil then
          begin
            if FlushThisCacheToFile then
              begin
                if ZDB2_Trace_On then ZDB2_Trace(Format('fw id=%d pos=%d used=%d', [i, Position, UsedSpace]));
                Undo_Before_Write(Position, Size);
                if not umlFileSeek(FSpace_IOHnd^, Position) then
                  begin
                    ErrorInfo('FlushCache: umlFileSeek error.');
                    exit;
                  end;
                DoEncrypt(Mem.Memory, UsedSpace);
                if not umlBlockWrite(FSpace_IOHnd^, Mem.Memory^, UsedSpace) then
                  begin
                    ErrorInfo('FlushCache: umlBlockWrite error.');
                    exit;
                  end;
                FlushThisCacheToFile := False;
                if Size - UsedSpace > 0 then
                  if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, Size - UsedSpace) then
                    begin
                      ErrorInfo('FlushCache: umlBlockWrite error.');
                      exit;
                    end;
              end;
            DisposeObjectAndNil(Mem);
          end;
      inc(i);
    end;
  FState.Cache := 0;
end;

function TZDB2_Core_Space.Header_Is_Blank(): Boolean;
var
  i: Integer;
  p: PByte;
begin
  Result := True;
  p := PByte(@FHeader);
  for i := 0 to C_ZDB2_HeaderSize - 1 do
    if p[i] <> 0 then
        exit(False);
end;

function TZDB2_Core_Space.WriteHeader: Boolean;
begin
  Result := False;
  FHeader.Flag := C_ZDB2_FileHead;
  FHeader.Major := 2;
  FHeader.Minor := 0;
  { the header is the one place a torn write costs the whole database }
  Undo_Before_Write(0, C_ZDB2_HeaderSize);
  { mode 5: the journal holds the previous header and the new one never lands.
    The next Open has to replay the journal and come back with the rows of the
    previous checkpoint. }
  if ZDB2_Fault_Header_Mode = 5 then
    begin
      ZDB2_Fault_Header_Mode := 0;
      ZDB2_Fault_Die(9);
    end;
  { must come after the journal call: backing up the old header moves the handle }
  if not umlFileSeek(FSpace_IOHnd^, 0) then
    begin
      ErrorInfo('WriteHeader: umlFileSeek error.');
      exit;
    end;
  if not umlBlockWrite(FSpace_IOHnd^, FHeader, C_ZDB2_HeaderSize) then
    begin
      ErrorInfo('WriteHeader: umlBlockWrite Header error.');
      exit;
    end;
  Result := True;
end;

procedure TZDB2_Core_Space.Do_Modification();
begin
  FLast_Modification := GetTimeTick();
  if FSpace_IOHnd^.IsOnlyRead then
      exit;
  if FHeader.Modification then
      exit;
  FHeader.Modification := True;
  WriteHeader();
end;

{ P0.5c: a row id is allocated before its payload is written, so a kill in between
  leaves a block that the map claims is used and that is still all zeros on disk -
  the "ghost row". Only blocks appended since the last durable checkpoint can be in
  that state, and a real row always starts with its own header, so a cheap zero probe
  over those few blocks decides the question without touching the rest of the map. }
function TZDB2_Core_Space.WriteTable(): Boolean;
var
  Chain_Size, Slot_Start, Slot_End, Reuse_Pos: Int64;
  Mirrored, Any_Change, Live_On_Mirror: Boolean;
  i, used_n: Integer;
begin
  Result := False;
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      WarningInfo('WriteTable: OnlyRead.');
      exit;
    end;

  { P0.5c zero-probe removed: freeing a block at publish time is not safe while a
    writer can still be filling it, and it corrupted live databases. Ghost rows are
    therefore still a known, documented limitation (uncommitted batch only). }
  FBlock_File_Data_Instance_List.FillFromBlockBuffer(FBlockBuffer);
  used_n := 0;
  for i := 0 to length(FBlockBuffer) - 1 do
    if FBlockBuffer[i].UsedSpace > 0 then
        inc(used_n);
  if ZDB2_Trace_On then ZDB2_Trace(Format('pub begin used=%d blocks=%d size=%d', [used_n, length(FBlockBuffer), umlFileGetSize(FSpace_IOHnd^)]));
  { P0.3 stage 2: the chain goes out copy-on-write, and the header that points at it
    is written only after the new chunks are complete - so the switch from the old
    chain to the new one is a single header write, not a whole table rewrite }
  { P0.3c: the gap between the file header and the first block was reserved for the
    initial chain and never used again. Mirror the same chain there before publishing
    it to the end of the file: appending keeps the switch crash safe, the mirror keeps
    the table readable when the tail is lost (a truncated file still has this copy
    right behind the header). The mirror is written first, so a tear in it is covered
    by the previous end-of-file chain; the file chain is written second and becomes
    the one the header points at. }
  Chain_Size := 0;
  for i := 0 to FBlock_File_Data_Instance_List.Count - 1 do
      inc(Chain_Size, FBlock_File_Data_Instance_List[i].New_Chunk_Size());
  Slot_Start := C_ZDB2_HeaderSize;
  Slot_End := 0;
  if length(FBlockBuffer) > 0 then
      Slot_End := FBlockBuffer[0].Position;
  Mirrored := (Slot_End > Slot_Start) and (Chain_Size <= Slot_End - Slot_Start);
  { The mirror slot is a copy, never a home: a header that points at it would make the
    next mirror write an in-place overwrite of the live chain. It only ever points there
    after a recovery adopted the mirror, and that state has to be republished at once. }
  Live_On_Mirror := FHeader.Struct_Main < Slot_End;
  { P0.3b: the chain published last time is dead the moment this one is switched in -
    the mirror slot still holds a full copy, so a tear here is recoverable. Lay the
    new chain into that extent instead of appending, otherwise the file grows by
    Chain_Size on every checkpoint. Only when the mirror exists and the new chain
    actually fits; a bigger chain (more blocks) still appends.

    The extent to reuse is the one *two* generations old, never the one the header
    currently points at: writing in place over the live chain turns a torn write into
    a corrupt database that only the mirror can rescue, which is exactly the md5
    mismatch seen on reopen. Two alternating slots keep the switch copy-on-write. }
  Any_Change := False;
  for i := 0 to FBlock_File_Data_Instance_List.Count - 1 do
    if FBlock_File_Data_Instance_List[i].Will_Write() then
      begin
        Any_Change := True;
        break;
      end;
  if (not Any_Change) and (not Live_On_Mirror) then
    begin
      { Nothing to publish and the header already points at a complete chain: writing
        the chain again would only repaint live bytes. Refresh the header and leave. }
      if ZDB2_Trace_On then ZDB2_Trace('pub skip: no chunk changed');
      umlFileUpdate(FSpace_IOHnd^);
      Result := WriteHeader();
      exit;
    end;
  Reuse_Pos := -1;
  if Mirrored and (not FChain_Reuse_Disabled) then
    if (FPrev_Chain_Start > Slot_End) and (FPrev_Chain_Size >= Chain_Size) then
        Reuse_Pos := FPrev_Chain_Start;
  if ZDB2_Trace_On then
      ZDB2_Trace(Format('pub plan chain=%d mirrored=%d live_on_mirror=%d reuse=%d prev=%d/%d last=%d/%d slot=%d..%d',
      [Chain_Size, Ord(Mirrored), Ord(Live_On_Mirror), Reuse_Pos,
      FPrev_Chain_Start, FPrev_Chain_Size, FLast_Chain_Start, FLast_Chain_Size, Slot_Start, Slot_End]));
  if Mirrored then
    begin
      if not FBlock_File_Data_Instance_List.Publish(Self, FCipher, Slot_Start, True, FSpace_IOHnd^) then        begin
          ErrorInfo('WriteTable: write space table mirror error.');
          exit;
        end;
      { the mirror write leaves bytes in the handle's write buffer; the append that
        follows computes the end of file and seeks to it, and a buffered handle
        reports neither reliably until it is flushed }
      umlFileUpdate(FSpace_IOHnd^);
    end;
  if Reuse_Pos >= 0 then
    begin
      if not FBlock_File_Data_Instance_List.Publish(Self, FCipher, Reuse_Pos, True, FSpace_IOHnd^) then
        begin
          ErrorInfo('WriteTable: write space table error (reclaimed extent).');
          exit;
        end;
      inc(FChain_Reuse_Num);
    end
  else if not FBlock_File_Data_Instance_List.Publish(Self, FCipher, -1,
    Mirrored or Live_On_Mirror, FSpace_IOHnd^) then
    begin
      ErrorInfo('WriteTable: write BlockStoreDataStruct error.');
      exit;
    end;
  { the chunk appends are still sitting in the write buffer; the header seek has to
    see an idle handle or the small header write lands at the buffer's tail }
  umlFileUpdate(FSpace_IOHnd^);
  if not WriteHeader() then
      exit;
  { remember what the header now points at, so the next checkpoint can reclaim the
    extent before it. Only a real switch rotates the slots: a publish that left the
    chain where it was must not relabel the live extent as free. }
  if FBlock_File_Data_Instance_List.Count > 0 then
    if FBlock_File_Data_Instance_List[0].Position <> FLast_Chain_Start then
      begin
        FPrev_Chain_Start := FLast_Chain_Start;
        FPrev_Chain_Size := FLast_Chain_Size;
        FLast_Chain_Start := FBlock_File_Data_Instance_List[0].Position;
        FLast_Chain_Size := Chain_Size;
      end
    else
        FLast_Chain_Size := Chain_Size;
  { everything that existed at this point has been published: anything a later
    checkpoint finds used beyond this offset is a candidate for the P0.5c probe }
  Result := True;
end;

procedure TZDB2_Core_Space.PrepareCacheBlock();
var
  i: Integer;
begin
  ClearCache;
  FFreeSpaceIndexProbe := 0;
  FBlockCount := length(FBlockBuffer);
  SetLength(FBlockWriteCache, FBlockCount);
  FState.Reset;

  i := 0;
  while i < FBlockCount do
    with FBlockWriteCache[i] do
      begin
        Mem := nil;
        FlushThisCacheToFile := False;
        inc(i);
      end;
end;

function TZDB2_Core_Space.GetUserCustomHeader: PZDB2_UserCustomHeader;
begin
  Result := @FHeader.UserCustomHeader
end;

procedure TZDB2_Core_Space.SetMode(const Value: TZDB2_SpaceMode);
begin
  FMode := Value;
  case FMode of
    smBigData:
      begin
        FUsedReadCache := False;
        FUsedWriteCache := False;
      end;
    smNormal:
      begin
        FUsedReadCache := False;
        FUsedWriteCache := True;
      end;
    smFast:
      begin
        FUsedReadCache := True;
        FUsedWriteCache := True;
      end;
  end;
end;

procedure TZDB2_Core_Space.DoDecrypt(buff: Pointer; Size: NativeInt);
begin
  if (Size > 0) and Assigned(FCipher) then
      FCipher.Decrypt(buff, Size);
end;

procedure TZDB2_Core_Space.DoEncrypt(buff: Pointer; Size: NativeInt);
begin
  if (Size > 0) and Assigned(FCipher) then
      FCipher.Encrypt(buff, Size);
end;

function TZDB2_Core_Space.DoEncryptTemp(buff: Pointer; Size: NativeInt; BuffProtected_: Boolean): Pointer;
begin
  if (Size > 0) and Assigned(FCipher) then
    begin
      if BuffProtected_ then
        begin
          FCipherMem.Position := 0;
          FCipherMem.WritePtr(buff, Size);
          Result := FCipherMem.Memory;
        end
      else
          Result := buff;
      FCipher.Encrypt(Result, Size);
    end
  else
      Result := buff;
end;

function TZDB2_Core_Space.GetState: PZDB2_Core_SpaceState;
begin
  Result := @FState;
end;

class function TZDB2_Core_Space.CheckStream(stream: TCore_Stream; Cipher_: IZDB2_Cipher): Boolean;
var
  bak_pos: Int64;
  ioHnd: TIOHnd;
  tmp: TZDB2_Core_Space;
begin
  Result := False;
  bak_pos := stream.Position;
  InitIOHnd(ioHnd);
  if umlFileOpenAsStream('', stream, ioHnd, True) then
    begin
      tmp := TZDB2_Core_Space.Create(@ioHnd);
      tmp.Cipher := Cipher_;
      Result := tmp.Open;
      DisposeObject(tmp);
    end;
  stream.Position := bak_pos;
end;

class function TZDB2_Core_Space.CheckStream(stream: TCore_Stream; Cipher_: IZDB2_Cipher; Check_Fault_Shutdown_: Boolean): Boolean;
var
  bak_pos: Int64;
  ioHnd: TIOHnd;
  tmp: TZDB2_Core_Space;
begin
  Result := False;
  bak_pos := stream.Position;
  InitIOHnd(ioHnd);
  if umlFileOpenAsStream('', stream, ioHnd, True) then
    begin
      tmp := TZDB2_Core_Space.Create(@ioHnd);
      tmp.Cipher := Cipher_;
      Result := tmp.Open;
      if Check_Fault_Shutdown_ then
          { A space that has never been published reports Fault_Shutdown only
            because its first checkpoint still has to write a header; there was
            no shutdown to be unclean, so a brand new store must not be reported
            as a damaged one here. }
          Result := Result and ((not tmp.Fault_Shutdown) or tmp.Adopted_Empty);
      DisposeObject(tmp);
    end;
  stream.Position := bak_pos;
end;

class function TZDB2_Core_Space.Scan_Last_Chain(var Hnd: TIOHnd; out Pos_: Int64): Boolean;
var
  sz, p, np, body_size: Int64;
  nonempty: Int64;
  head: TZDB2_Block_File_Header;
  tail: TZDB2_Block_File_Tail;
  buf: TBytes;
  buf_start, got, i: Int64;
  ok: Boolean;
begin
  { Copy-on-write leaves every older chain intact, so the newest usable chain can be
    found by walking the file backwards over the space table magic. This is the last
    resort when the header itself was lost (truncated tail, zeroed header). }
  Result := False;
  Pos_ := -1;
  nonempty := -1;
  sz := umlFileGetSize(Hnd);
  if sz < C_ZDB2_HeaderSize + SizeOf(TZDB2_Block_File_Header) + SizeOf(TZDB2_Block_File_Tail) then
      exit;

  { -1 forces the first window to be read before the loop inspects any byte: the
    header sits at 271 inside the first megabyte, so starting at 0 left the window
    empty and every chain in it was skipped }
  buf_start := -1;
  SetLength(buf, 0);
  p := C_ZDB2_HeaderSize;
  while p + SizeOf(TZDB2_Block_File_Header) <= sz do
    begin
      if (p < buf_start) or (p + SizeOf(TZDB2_Block_File_Header) > buf_start + length(buf)) then
        begin
          buf_start := p;
          got := sz - buf_start;
          if got > 1024 * 1024 then
              got := 1024 * 1024;
          SetLength(buf, got);
          if not umlFileSeek(Hnd, buf_start) then
              exit;
          if (got > 0) and (not umlFileRead(Hnd, got, buf[0])) then
              exit;
        end;
      i := p - buf_start;
      if (buf[i] = $90) and (buf[i + 1] = $90) and (buf[i + 2] = $90) and (buf[i + 3] = $90) then
        begin
          FillPtr(@head, SizeOf(head), 0);
          if umlFileSeek(Hnd, p) and umlBlockRead(Hnd, head, SizeOf(head)) then
            if (head.Flag1 = C_ZDB2_SpaceTableHead_1) and (head.Flag2 = C_ZDB2_SpaceTableHead_2) and
              (head.Count >= 0) and (head.Count < 1000000) then
              begin
                body_size := SizeOf(TZDB2_Block_File_Header) + Int64(head.Count) * SizeOf(TZDB2_Block_File) +
                  SizeOf(TZDB2_Block_File_Tail);
                ok := (p + body_size <= sz);
                if ok then
                  begin
                    FillPtr(@tail, SizeOf(tail), 0);
                    ok := umlFileSeek(Hnd, p + body_size - SizeOf(TZDB2_Block_File_Tail)) and
                      umlBlockRead(Hnd, tail, SizeOf(TZDB2_Block_File_Tail)) and
                      (tail.Flag1 = C_ZDB2_SpaceTableTail_1) and (tail.Flag2 = C_ZDB2_SpaceTableTail_2);
                  end;
                { a space table can span several chunks; the first one fitting is not
                  enough, a truncated tail may have taken only the followers - walk the
                  chunk chain and refuse the candidate unless every link is inside the
                  file, otherwise Read would stop half way and the caller would treat
                  a partly readable table as a broken one }
                if ok then
                  begin
                    np := tail.NextPosition;
                    while ok and (np > 0) do
                      begin
                        if (np >= sz) or (np <= p) or
                          (np + SizeOf(TZDB2_Block_File_Header) > sz) then
                          begin
                            ok := False;
                            break;
                          end;
                        FillPtr(@head, SizeOf(head), 0);
                        if not (umlFileSeek(Hnd, np) and umlBlockRead(Hnd, head, SizeOf(TZDB2_Block_File_Header))) then
                          begin
                            ok := False;
                            break;
                          end;
                        if (head.Flag1 <> C_ZDB2_SpaceTableHead_1) or (head.Flag2 <> C_ZDB2_SpaceTableHead_2) or
                          (head.Count < 0) or (head.Count >= 1000000) then
                          begin
                            ok := False;
                            break;
                          end;
                        body_size := SizeOf(TZDB2_Block_File_Header) + Int64(head.Count) * SizeOf(TZDB2_Block_File) +
                          SizeOf(TZDB2_Block_File_Tail);
                        if np + body_size > sz then
                          begin
                            ok := False;
                            break;
                          end;
                        FillPtr(@tail, SizeOf(tail), 0);
                        if not (umlFileSeek(Hnd, np + body_size - SizeOf(TZDB2_Block_File_Tail)) and
                          umlBlockRead(Hnd, tail, SizeOf(TZDB2_Block_File_Tail))) then
                          begin
                            ok := False;
                            break;
                          end;
                        if (tail.Flag1 <> C_ZDB2_SpaceTableTail_1) or (tail.Flag2 <> C_ZDB2_SpaceTableTail_2) then
                          begin
                            ok := False;
                            break;
                          end;
                        np := tail.NextPosition;
                      end;
                  end;
                if ok then
                  begin
                    Pos_ := p;
                    Result := True;
                    if head.Count > 0 then
                        nonempty := p;
                    { skip the whole chunk, it cannot contain a nested head }
                    p := p + body_size;
                    SetLength(buf, 0);
                    buf_start := 0;
                    continue;
                  end;
              end;
        end;
      inc(p);
    end;
  { a zero-entry chain is a valid structure but a useless database: a file that
    holds data can also hold an empty generation left behind by an early publish,
    and it usually sits closer to the end than the real table. Prefer the newest
    non-empty chain, fall back to the newest one when the file really is empty. }
  if nonempty >= 0 then
      Pos_ := nonempty;
end;

class function TZDB2_Core_Space.Replay_Table_Journal(stream: TCore_Stream; const FileName_: SystemString;
  var Restored_: Integer): Boolean;
var
  bak_pos: Int64;
  ioHnd: TIOHnd;
  j: TZDB2_Table_Undo;
  hdr: TZDB2_FileHeader;
  salvage, sz: Int64;
  head: TZDB2_Block_File_Header;
  tail: TZDB2_Block_File_Tail;
  chain_ok: Boolean;
begin
  Result := False;
  Restored_ := 0;
  if (not Assigned(stream)) or (FileName_ = '') then
      exit;
  bak_pos := stream.Position;
  InitIOHnd(ioHnd);
  if umlFileCreateAsStream(FileName_, stream, ioHnd, False) then
    begin
      j := TZDB2_Table_Undo.Create;
      try
        j.Bind(FileName_);
        Restored_ := j.Replay(ioHnd);
        Result := Restored_ > 0;
      finally
        DisposeObject(j);
      end;

      { A crash can also take the header or the published chain with it (a truncated
        tail does exactly that). Copy-on-write keeps every older chain intact, so the
        header is repointed here - before CheckStream gets a chance to call the
        "data error -> remove the database" path. }
      sz := umlFileGetSize(ioHnd);
      FillPtr(@hdr, SizeOf(hdr), 0);
      if (sz >= C_ZDB2_HeaderSize) and umlFileSeek(ioHnd, 0) then
          umlBlockRead(ioHnd, hdr, C_ZDB2_HeaderSize);

      chain_ok := False;
      if (hdr.Flag = C_ZDB2_FileHead) and (hdr.Struct_Main >= C_ZDB2_HeaderSize) and
        (hdr.Struct_Main + SizeOf(TZDB2_Block_File_Header) + SizeOf(TZDB2_Block_File_Tail) <= sz) then
        begin
          chain_ok := umlFileSeek(ioHnd, hdr.Struct_Main) and
            umlBlockRead(ioHnd, head, SizeOf(head)) and
            (head.Flag1 = C_ZDB2_SpaceTableHead_1) and (head.Flag2 = C_ZDB2_SpaceTableHead_2) and
            (head.Count >= 0) and (head.Count < 1000000);
          if chain_ok then
            begin
              chain_ok := (hdr.Struct_Main + SizeOf(TZDB2_Block_File_Header) +
                Int64(head.Count) * SizeOf(TZDB2_Block_File) + SizeOf(TZDB2_Block_File_Tail) <= sz);
              if chain_ok then
                begin
                  chain_ok := umlFileSeek(ioHnd, hdr.Struct_Main + SizeOf(TZDB2_Block_File_Header) +
                    Int64(head.Count) * SizeOf(TZDB2_Block_File)) and
                    umlBlockRead(ioHnd, tail, SizeOf(tail)) and
                    (tail.Flag1 = C_ZDB2_SpaceTableTail_1) and (tail.Flag2 = C_ZDB2_SpaceTableTail_2);
                end;
            end;
        end;

      if not chain_ok then
        if Scan_Last_Chain(ioHnd, salvage) then
          begin
            if hdr.Flag <> C_ZDB2_FileHead then
                FillPtr(@hdr, SizeOf(hdr), 0);
            hdr.Flag := C_ZDB2_FileHead;
            hdr.Major := 2;
            hdr.Minor := 0;
            hdr.Struct_Main := salvage;
            hdr.Modification := True;
            if umlFileSeek(ioHnd, 0) then
              begin
                umlBlockWrite(ioHnd, hdr, C_ZDB2_HeaderSize);
                umlFileUpdate(ioHnd);
                Result := True;
                inc(Restored_, 0);
              end;
          end;
    end;
  stream.Position := bak_pos;
end;

{ The table journal is a side car file next to the database, so it only makes sense
  when the space really lives in a file. A memory or stream backed space carries a
  placeholder name ("Memory" for a TMS64) and writing "<placeholder>.tabundo" into
  the process working directory would be a side effect nobody asked for. }
function ZDB2_IOHnd_Is_File(const Hnd: TIOHnd): Boolean;
begin
  Result := Assigned(Hnd.Handle) and
    ((Hnd.Handle is TCore_FileStream) or (Hnd.Handle is TReliableFileStream));
end;

constructor TZDB2_Core_Space.Create(IOHnd_: PIOHnd);
begin
  inherited Create;
  FillPtr(@FHeader, C_ZDB2_HeaderSize, 0);
  FFault_Shutdown := False;
  FAdopted_Empty := False;
  FAutoCloseIOHnd := False;
  FAutoFreeIOHnd := False;
  FSpace_IOHnd := IOHnd_;
  FFreeSpaceIndexProbe := 0;
  FBlockCount := 0;
  SetLength(FBlockBuffer, 0);
  FBlock_File_Data_Instance_List := TZDB2_Block_File_Data_Instance_List.Create;
  FMaxCacheMemory := 1024 * 1024 * 32;
  FUsedReadCache := False;
  FUsedWriteCache := True;
  SetLength(FBlockWriteCache, 0);
  FMode := smNormal;
  FCipher := nil;
  FCipherMem := TMem64.Create;

  FState.Reset;

  FLast_Chain_Start := 0;
  FLast_Chain_Size := 0;
  FPrev_Chain_Start := 0;
  FPrev_Chain_Size := 0;
  FChain_Reuse_Num := 0;
  { A/B switches for the two space table optimisations, kept because a database in
    the field is the only place where their effect can be judged:
      ZDB2_NO_CHAIN_REUSE=1  publish a new chain extent every checkpoint (P0.3b off)
      ZDB2_NO_DIFF_WRITE=1   always rewrite a whole chunk instead of its changes }
  FChain_Reuse_Disabled := SysUtils.GetEnvironmentVariable('ZDB2_NO_CHAIN_REUSE') = '1';
  FNo_Diff_Write := SysUtils.GetEnvironmentVariable('ZDB2_NO_DIFF_WRITE') = '1';

  FLast_Modification := GetTimeTick();
  FLast_Error_Info := TZDB2_Core_Space_Error_Info.Create;
  FLast_Warning_Info := TZDB2_Core_Space_Warning_Info.Create;
  FOnProgress := nil;
  FOnNoSpace := nil;
  FUndo_Active := False;
  FCommitted_Size := 0;
  FRecovery_Logged := False;
  FTableUndo := TZDB2_Table_Undo.Create;
  if Assigned(FSpace_IOHnd) and ZDB2_IOHnd_Is_File(FSpace_IOHnd^) then
      FTableUndo.Bind(U_String(FSpace_IOHnd^.FileName));
end;

destructor TZDB2_Core_Space.Destroy;
begin
  if FHeader.Modification then
      Flush();

  SetLength(FBlockBuffer, 0);
  FBlock_File_Data_Instance_List.Clean;
  DisposeObject(FBlock_File_Data_Instance_List);
  ClearCache;
  SetLength(FBlockWriteCache, 0);
  DisposeObject(FCipherMem);

  if FAutoCloseIOHnd then
      umlFileClose(FSpace_IOHnd^);
  if FAutoFreeIOHnd then
    begin
      InitIOHnd(FSpace_IOHnd^);
      Dispose(FSpace_IOHnd);
    end;
  FCipher := nil;
  DisposeObject(FLast_Error_Info);
  DisposeObject(FLast_Warning_Info);
  DisposeObject(FTableUndo);
  if FRead_Swap_Buff <> nil then
    begin
      System.FreeMemory(FRead_Swap_Buff);
      FRead_Swap_Buff := nil;
    end;
  inherited Destroy;
end;

function TZDB2_Core_Space.Is_Modification: Boolean;
begin
  Result := FHeader.Modification;
end;

function TZDB2_Core_Space.Table_Undo_Restored: Integer;
begin
  Result := FTableUndo.Restored_Chunks;
end;

procedure TZDB2_Core_Space.ErrorInfo(const Text_: SystemString);
begin
  FLast_Error_Info.Add('ZDB2 Core failed - ' + Text_);
  DoStatus(FLast_Error_Info.Last^.Data);
end;

procedure TZDB2_Core_Space.WarningInfo(const Text_: SystemString);
begin
  FLast_Warning_Info.Add('ZDB2 Core warning - ' + Text_);
  DoStatus(FLast_Warning_Info.Last^.Data);
end;

procedure TZDB2_Core_Space.Flush;
begin
  if FSpace_IOHnd^.IsOnlyRead then
      exit;
  if FFault_Shutdown and (not FRecovery_Logged) then
    begin
      FRecovery_Logged := True;
      WarningInfo('Flush: database was not shut down cleanly, state republished.');
    end;
  FlushCache;
  umlFileUpdate(FSpace_IOHnd^);
  { P0.4: the dirty flag stays *set* while the table is being republished. Clearing it
    first, as this used to do, told the next reader the file was clean even when the
    publish never finished - a crash then looked like a clean shutdown. }
  WriteTable();
  umlFileUpdate(FSpace_IOHnd^);
  { the table is on the device now: this is the commit point of the checkpoint }
  FHeader.Modification := False;
  WriteHeader();
  { makes the clean header durable, then drops the undo journal - in that order }
  Undo_Commit();
  umlFileUpdate(FSpace_IOHnd^);
  { the window for the P0.5c zero probe: everything below this is a committed block }
  FCommitted_Size := umlFileGetSize(FSpace_IOHnd^);
end;

procedure TZDB2_Core_Space.Save;
begin
  Flush();
end;

function TZDB2_Core_Space.Open(): Boolean;
var
  num: Integer;
  salvage, old_main: Int64;
begin
  Result := False;
  FAdopted_Empty := False;
  FBlock_File_Data_Instance_List.Clean;
  FillPtr(@FHeader, C_ZDB2_HeaderSize, 0);
  if umlFileGetSize(FSpace_IOHnd^) < C_ZDB2_HeaderSize then
      exit;
  umlFileSeek(FSpace_IOHnd^, 0);
  umlBlockRead(FSpace_IOHnd^, FHeader, C_ZDB2_HeaderSize);
  if FHeader.Flag <> C_ZDB2_FileHead then
    begin
      { the header is the single point of failure of the format; copy-on-write keeps
        every older chain readable, so try to adopt the newest one instead of failing }
      if Scan_Last_Chain(FSpace_IOHnd^, salvage) then
        begin
          FillPtr(@FHeader, C_ZDB2_HeaderSize, 0);
          FHeader.Flag := C_ZDB2_FileHead;
          FHeader.Major := 2;
          FHeader.Minor := 0;
          FHeader.Struct_Main := salvage;
          FHeader.Modification := True;
          FFault_Shutdown := True;
          WarningInfo('Open: header was lost, newest intact space table chain adopted.');
        end
      else if Header_Is_Blank() then
        begin
          { A space file is created empty and only learns its header at the first
            checkpoint, so a crash - or a lost write buffer - before that leaves an
            all-zero header and no chain at all. That is a new table, not a damaged
            one: a chain, once appended, is never unlinked, so "no chain anywhere"
            can only mean "nothing was ever published". Refusing here made a table
            that had just been created unopenable, and the open path quarantined it. }
          FillPtr(@FHeader, C_ZDB2_HeaderSize, 0);
          FHeader.Flag := C_ZDB2_FileHead;
          FHeader.Major := 2;
          FHeader.Minor := 0;
          FHeader.Struct_Main := 0;
          { Modification makes the first checkpoint write this header out }
          FHeader.Modification := True;
          FFault_Shutdown := True;
          FAdopted_Empty := True;
          WarningInfo('Open: empty space without a header yet, first checkpoint will write one.');
        end
      else
        begin
          ErrorInfo('Open: header token error.');
          exit;
        end;
    end;
  { P0.3: a leftover rollback journal means the last flush never completed; put the
    previous table chunks back before reading the chain. }
  num := FTableUndo.Replay(FSpace_IOHnd^);
  if num > 0 then
      WarningInfo(PFormat('Open: space table rolled back from journal, %d chunk(s) restored.', [num]));
  if (FHeader.Major = 2) and (FHeader.Minor = 0) then
    begin
      FFault_Shutdown := FHeader.Modification;
      if num > 0 then
          FFault_Shutdown := True;
      if FFault_Shutdown then
          WarningInfo('Open: Fault Shutdown');
      if FHeader.Struct_Main >= C_ZDB2_HeaderSize then
        if not FBlock_File_Data_Instance_List.Read(Self, FCipher, FHeader.Struct_Main, FSpace_IOHnd^) then
          begin
            { the header points past the end: the published chain was in the tail that
              never reached the disk. The mirror written next to the header is the
              freshest copy by construction, so look there first and only then fall
              back to a full scan - a scan happily returns a stale empty generation
              that happens to sit nearer the end of the file. }
            old_main := FHeader.Struct_Main;
            if FBlock_File_Data_Instance_List.Read(Self, FCipher, C_ZDB2_HeaderSize, FSpace_IOHnd^) and
              (FBlock_File_Data_Instance_List.Count > 0) then
              begin
                FHeader.Struct_Main := C_ZDB2_HeaderSize;
                FHeader.Modification := True;
                FFault_Shutdown := True;
                WarningInfo(PFormat('Open: tail chain %d was lost, header mirror adopted (%d chunks).',
                  [old_main, FBlock_File_Data_Instance_List.Count]));
              end
            else if Scan_Last_Chain(FSpace_IOHnd^, salvage) and
              (salvage <> old_main) and
              FBlock_File_Data_Instance_List.Read(Self, FCipher, salvage, FSpace_IOHnd^) then
              begin
                FHeader.Struct_Main := salvage;
                FHeader.Modification := True;
                FFault_Shutdown := True;
                WarningInfo(PFormat('Open: tail chain %d was lost, older chain %d adopted (%d chunks).',
                  [old_main, salvage, FBlock_File_Data_Instance_List.Count]));
              end
            else
              begin
                ErrorInfo('Open: read BlockStoreDataStruct error.');
                exit;
              end;
          end;
      FBlock_File_Data_Instance_List.ExtractToBlockBuffer(FBlockBuffer);
      FBlock_File_Data_Instance_List.Recycle_Memory;
      { The rotation needs to know which extent the header points at, or the first
        checkpoint after an open could pick it as the "old" slot and overwrite the
        chain we are running on. }
      FLast_Chain_Start := FHeader.Struct_Main;
      FLast_Chain_Size := 0;
      for num := 0 to FBlock_File_Data_Instance_List.Count - 1 do
          inc(FLast_Chain_Size, FBlock_File_Data_Instance_List[num].New_Chunk_Size());
      FPrev_Chain_Start := 0;
      FPrev_Chain_Size := 0;
      PrepareCacheBlock();
      ScanSpace();
      { P0.4: the dirty flag is *not* cleared here any more. Clearing it on open told
        every later reader that the previous session ended cleanly, even when it had
        crashed; the flag now stays set until a flush really publishes a new table. }
      FCommitted_Size := umlFileGetSize(FSpace_IOHnd^);
      Result := True;
    end
  else
    begin
      ErrorInfo('Open: major/minor info error.');
      exit;
    end;
end;

procedure TZDB2_Core_Space.ScanSpace;
var
  i: Integer;
begin
  FFreeSpaceIndexProbe := FBlockCount;
  FState.Physics := 0;
  FState.FreeSpace := 0;
  i := 0;
  while i < FBlockCount do
    begin
      with FBlockBuffer[i] do
        begin
          inc(FState.Physics, Size);
          if UsedSpace = 0 then
            begin
              inc(FState.FreeSpace, Size);
              if i < FFreeSpaceIndexProbe then
                  FFreeSpaceIndexProbe := i;
            end;
        end;
      inc(i);
    end;
end;

procedure TZDB2_Core_Space.Header_Needs_Republish();
begin
  Do_Modification();
end;

function TZDB2_Core_Space.Used_Block_Count: Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to FBlockCount - 1 do
    if FBlockBuffer[i].UsedSpace > 0 then
        inc(Result);
end;

function ZDB2_Slot_Reserve_For(PhySpaceSize: Int64): Int64;
begin
  { only databases that are meant to grow get the extra head room; small test
    spaces keep their exact capacity, and a reserve larger than the space itself
    would make the block count negative }
  if PhySpaceSize >= 64 * 1024 * 1024 then
      Result := C_ZDB2_Slot_Reserve
  else
      Result := 0;
end;

function TZDB2_Core_Space.Fast_BuildSpace(PhySpaceSize: Int64; BlockSize_: WORD): Boolean;
var
  BlockSize: WORD;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
  headSiz: Int64;
  i: Integer;
  fp: Int64;
begin
  Result := False;
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('Fast_BuildSpace: OnlyRead.');
      exit;
    end;
  if not umlFileSeek(FSpace_IOHnd^, 0) then
    begin
      ErrorInfo('Fast_BuildSpace: umlFileSeek 0 error.');
      exit;
    end;
  FBlock_File_Data_Instance_List.Clean;
  BlockSize := umlMax(BlockSize_, C_ZDB2_MinBlockSize);
  headSiz := Int64(C_ZDB2_HeaderSize) + TZDB2_Block_File_Data_Instance.ComputeSize(PhySpaceSize div BlockSize) + ZDB2_Slot_Reserve_For(PhySpaceSize);
  SetLength(FBlockBuffer, (PhySpaceSize - headSiz) div BlockSize);
  PrepareCacheBlock();
  if not umlFileSetSize(FSpace_IOHnd^, headSiz + (Int64(BlockSize) * Int64(FBlockCount))) then
    begin
      ErrorInfo(PFormat('Fast_BuildSpace: umlFileSetSize %d error.', [headSiz + (Int64(BlockSize) * Int64(FBlockCount))]));
      exit;
    end;
  if not umlFileSeek(FSpace_IOHnd^, 0) then
    begin
      ErrorInfo('Fast_BuildSpace: umlFileSeek 0 error.');
      exit;
    end;
  fp := headSiz;
  i := 0;
  while i < FBlockCount do
    begin
      FBlockBuffer[i].Position := fp;
      FBlockBuffer[i].Size := BlockSize;
      FBlockBuffer[i].UsedSpace := 0;
      FBlockBuffer[i].Next := -1;
      FBlockBuffer[i].Prev := -1;
      FBlockBuffer[i].ID := i;
      inc(fp, BlockSize);
      inc(i);
    end;
  FHeader.Struct_Main := C_ZDB2_HeaderSize;
  Block_File_Data_Inst_ := TZDB2_Block_File_Data_Instance.Create;
  Block_File_Data_Inst_.BuildBlockBuffer(FBlockBuffer);
  Block_File_Data_Inst_.Position := FHeader.Struct_Main;
  Block_File_Data_Inst_.NextPosition := 0;
  FBlock_File_Data_Instance_List.Add(Block_File_Data_Inst_);
  WriteTable();
  ScanSpace();
  Do_Modification;
  Result := True;
end;

function TZDB2_Core_Space.Fast_AppendSpace(NewSpaceSize_: Int64; DestBlockSize_: WORD): Boolean;
var
  BlockSize: WORD;
  BlockNum_: Integer;
  tmp: TZDB2_BlockBuffer;
  headPos, headSiz: Int64;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
  fp: Int64;
  i: Integer;
begin
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('Fast_AppendSpace: OnlyRead.');
      Result := False;
      exit;
    end;
  if FBlock_File_Data_Instance_List.Count = 0 then
    begin
      Result := Fast_BuildSpace(NewSpaceSize_, DestBlockSize_);
      exit;
    end;
  Result := False;
  FlushCache;
  if not FBlock_File_Data_Instance_List.FillFromBlockBuffer(FBlockBuffer) then
    begin
      ErrorInfo('Fast_AppendSpace: FillFromBlockBuffer error.');
      exit;
    end;
  BlockSize := umlMax(DestBlockSize_, C_ZDB2_MinBlockSize);
  { divide by the size the blocks are really created with, never by the raw request:
    a request below the floor would otherwise make the count and the block size
    disagree, and a request of 0 divided by zero }
  BlockNum_ := NewSpaceSize_ div Int64(BlockSize);
  SetLength(tmp, BlockNum_);
  headPos := umlFileGetSize(FSpace_IOHnd^);
  headSiz := TZDB2_Block_File_Data_Instance.ComputeSize(length(tmp));
  if not umlFileSetSize(FSpace_IOHnd^, headPos + headSiz + (Int64(BlockSize) * Int64(BlockNum_))) then
    begin
      ErrorInfo(PFormat('Fast_AppendSpace: umlFileSetSize %d error.', [headPos + headSiz + (Int64(BlockSize) * Int64(BlockNum_))]));
      exit;
    end;
  if not umlFileSeek(FSpace_IOHnd^, headPos) then
    begin
      ErrorInfo(PFormat('Fast_AppendSpace: umlFileSeek %d error.', [headPos]));
      exit;
    end;
  fp := headPos + headSiz;
  i := 0;
  while i < length(tmp) do
    begin
      tmp[i].Position := fp;
      tmp[i].Size := BlockSize;
      tmp[i].UsedSpace := 0;
      tmp[i].Next := -1;
      tmp[i].Prev := -1;
      tmp[i].ID := i + FBlockCount;
      inc(fp, BlockSize);
      inc(i);
    end;
  Block_File_Data_Inst_ := TZDB2_Block_File_Data_Instance.Create;
  Block_File_Data_Inst_.BuildBlockBuffer(tmp);
  SetLength(tmp, 0);
  Block_File_Data_Inst_.Position := headPos;
  Block_File_Data_Inst_.NextPosition := 0;
  FBlock_File_Data_Instance_List.Last.NextPosition := headPos;
  FBlock_File_Data_Instance_List.Add(Block_File_Data_Inst_);
  FBlock_File_Data_Instance_List.ExtractToBlockBuffer(FBlockBuffer);
  PrepareCacheBlock();
  ScanSpace();
  Do_Modification;
  Result := True;
end;

function TZDB2_Core_Space.BuildSpace(PhySpaceSize: Int64; BlockSize_: WORD): Boolean;
var
  BlockSize: WORD;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
  headSiz: Int64;
  m64: TZDB2_Mem;
  i: Integer;
begin
  Result := False;
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('BuildSpace: OnlyRead.');
      exit;
    end;
  if not umlFileSeek(FSpace_IOHnd^, 0) then
    begin
      ErrorInfo('BuildSpace: umlFileSeek 0 error.');
      exit;
    end;
  FBlock_File_Data_Instance_List.Clean;
  BlockSize := umlMax(BlockSize_, C_ZDB2_MinBlockSize);
  headSiz := Int64(C_ZDB2_HeaderSize) + TZDB2_Block_File_Data_Instance.ComputeSize(PhySpaceSize div Int64(BlockSize)) + ZDB2_Slot_Reserve_For(PhySpaceSize);
  SetLength(FBlockBuffer, (PhySpaceSize - headSiz) div Int64(BlockSize));
  PrepareCacheBlock();
  m64 := TZDB2_Mem.Create;
  m64.Size := headSiz;
  m64.Position := 0;
  FillPtr(m64.Memory, m64.Size, 0);
  if not umlBlockWrite(FSpace_IOHnd^, m64.Memory^, m64.Size) then
    begin
      ErrorInfo('BuildSpace: umlBlockWrite zero head error.');
      exit;
    end;
  DisposeObject(m64);
  i := 0;
  while i < FBlockCount do
    begin
      FBlockBuffer[i].Position := umlFileGetPOS(FSpace_IOHnd^);
      FBlockBuffer[i].Size := BlockSize;
      FBlockBuffer[i].UsedSpace := 0;
      FBlockBuffer[i].Next := -1;
      FBlockBuffer[i].Prev := -1;
      FBlockBuffer[i].ID := i;
      if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, BlockSize) then
        begin
          ErrorInfo('BuildSpace: umlBlockWrite NullData error.');
          exit;
        end;
      inc(i);
      if Assigned(FOnProgress) then
          FOnProgress(FBlockCount, i);
    end;
  FHeader.Struct_Main := C_ZDB2_HeaderSize;
  Block_File_Data_Inst_ := TZDB2_Block_File_Data_Instance.Create;
  Block_File_Data_Inst_.BuildBlockBuffer(FBlockBuffer);
  Block_File_Data_Inst_.Position := FHeader.Struct_Main;
  Block_File_Data_Inst_.NextPosition := 0;
  FBlock_File_Data_Instance_List.Add(Block_File_Data_Inst_);
  WriteTable();
  ScanSpace();
  Do_Modification;
  Result := True;
end;

function TZDB2_Core_Space.AppendSpace(NewSpaceSize_: Int64; DestBlockSize_: WORD): Boolean;
var
  BlockSize: WORD;
  BlockNum_: Integer;
  tmp: TZDB2_BlockBuffer;
  headPos, headSiz: Int64;
  Block_File_Data_Inst_: TZDB2_Block_File_Data_Instance;
  m64: TZDB2_Mem;
  i: Integer;
begin
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('AppendSpace: OnlyRead.');
      Result := False;
      exit;
    end;
  if FBlock_File_Data_Instance_List.Count = 0 then
    begin
      Result := BuildSpace(NewSpaceSize_, DestBlockSize_);
      exit;
    end;
  Result := False;
  FlushCache;
  if not FBlock_File_Data_Instance_List.FillFromBlockBuffer(FBlockBuffer) then
    begin
      ErrorInfo('AppendSpace: FillFromBlockBuffer error.');
      exit;
    end;
  BlockSize := umlMax(DestBlockSize_, C_ZDB2_MinBlockSize);
  BlockNum_ := NewSpaceSize_ div Int64(BlockSize);
  SetLength(tmp, BlockNum_);
  headPos := umlFileGetSize(FSpace_IOHnd^);
  headSiz := TZDB2_Block_File_Data_Instance.ComputeSize(length(tmp));
  m64 := TZDB2_Mem.Create;
  m64.Size := headSiz;
  m64.Position := 0;
  FillPtr(m64.Memory, m64.Size, 0);
  if not umlFileSeek(FSpace_IOHnd^, headPos) then
    begin
      ErrorInfo('AppendSpace: umlFileSeek to tail error.');
      exit;
    end;
  if not umlBlockWrite(FSpace_IOHnd^, m64.Memory^, m64.Size) then
    begin
      ErrorInfo('AppendSpace: umlBlockWrite zero head error.');
      exit;
    end;
  DisposeObject(m64);
  i := 0;
  while i < length(tmp) do
    begin
      tmp[i].Position := umlFileGetPOS(FSpace_IOHnd^);
      tmp[i].Size := BlockSize;
      tmp[i].UsedSpace := 0;
      tmp[i].Next := -1;
      tmp[i].Prev := -1;
      tmp[i].ID := i + FBlockCount;
      if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, BlockSize) then
        begin
          ErrorInfo('AppendSpace: umlBlockWrite NullData error.');
          exit;
        end;
      inc(i);
      if Assigned(FOnProgress) then
          FOnProgress(length(tmp), i);
    end;
  Block_File_Data_Inst_ := TZDB2_Block_File_Data_Instance.Create;
  Block_File_Data_Inst_.BuildBlockBuffer(tmp);
  SetLength(tmp, 0);
  Block_File_Data_Inst_.Position := headPos;
  Block_File_Data_Inst_.NextPosition := 0;
  FBlock_File_Data_Instance_List.Last.NextPosition := headPos;
  FBlock_File_Data_Instance_List.Add(Block_File_Data_Inst_);
  FBlock_File_Data_Instance_List.ExtractToBlockBuffer(FBlockBuffer);
  PrepareCacheBlock();
  ScanSpace();
  Do_Modification;
  Result := True;
end;

function TZDB2_Core_Space.OptimizedSpaceTo(var Dest_IOHnd: TIOHnd): Boolean;
var
  dest_Header: TZDB2_FileHeader;
  dest_BlockBuffer: TZDB2_BlockBuffer;
  dest_StoreData: TZDB2_Block_File_Data_Instance;
  i: Integer;
  headSize, headPos_: Int64;
  m64: TZDB2_Mem;
  SwapBuff_: Pointer;
begin
  Result := False;
  dest_StoreData := nil;

  { The destination is a handle the caller owns; an unopened one used to crash
    on the first seek. A caller that forgot to create the file gets a refusal. }
  if not Dest_IOHnd.IsOpen then
    begin
      ErrorInfo('OptimizedSpaceTo: destination is not open.');
      exit;
    end;

  FlushCache;
  headSize := Int64(C_ZDB2_HeaderSize) + TZDB2_Block_File_Data_Instance.ComputeSize(FBlockCount);
  headPos_ := C_ZDB2_HeaderSize;

  m64 := TZDB2_Mem.Create;
  m64.Size := headSize;
  FillPtr(m64.Memory, m64.Size, 0);
  umlFileSeek(Dest_IOHnd, 0);
  umlBlockWrite(Dest_IOHnd, m64.Memory^, m64.Size);
  DisposeObject(m64);

  SetLength(dest_BlockBuffer, FBlockCount);
  SwapBuff_ := System.GetMemory($FFFF);
  try
    for i := 0 to FBlockCount - 1 do
      begin
        dest_BlockBuffer[i].Position := umlFileGetPOS(Dest_IOHnd);
        dest_BlockBuffer[i].Size := FBlockBuffer[i].Size;
        dest_BlockBuffer[i].UsedSpace := FBlockBuffer[i].UsedSpace;
        dest_BlockBuffer[i].Prev := FBlockBuffer[i].Prev;
        dest_BlockBuffer[i].Next := FBlockBuffer[i].Next;
        dest_BlockBuffer[i].ID := FBlockBuffer[i].ID;

        if not umlFileSeek(FSpace_IOHnd^, FBlockBuffer[i].Position) then
          begin
            ErrorInfo('OptimizedSpaceTo: umlFileSeek source error.');
            exit;
          end;
        if not umlBlockRead(FSpace_IOHnd^, SwapBuff_^, FBlockBuffer[i].Size) then
          begin
            ErrorInfo('OptimizedSpaceTo: umlBlockRead source error.');
            exit;
          end;
        if not umlBlockWrite(Dest_IOHnd, SwapBuff_^, dest_BlockBuffer[i].Size) then
          begin
            ErrorInfo('OptimizedSpaceTo: umlBlockWrite dest error.');
            exit;
          end;
        if Assigned(FOnProgress) then
            FOnProgress(FBlockCount, i);
      end;
    FillPtr(@dest_Header, C_ZDB2_HeaderSize, 0);
    dest_Header.Flag := C_ZDB2_FileHead;
    dest_Header.Major := 2;
    dest_Header.Minor := 0;
    dest_Header.Struct_Main := headPos_;
    { the custom header belongs to the caller, not to the layout: carry it across or
      a defragment silently erases whatever the upper layer keeps in it }
    dest_Header.UserCustomHeader := FHeader.UserCustomHeader;
    umlFileSeek(Dest_IOHnd, 0);
    umlBlockWrite(Dest_IOHnd, dest_Header, C_ZDB2_HeaderSize);

    dest_StoreData := TZDB2_Block_File_Data_Instance.Create;
    dest_StoreData.BuildBlockBuffer(dest_BlockBuffer);
    dest_StoreData.Position := headPos_;
    dest_StoreData.NextPosition := 0;
    dest_StoreData.Count := length(dest_StoreData.Buffer);
    dest_StoreData.Write(Self, FCipher, headPos_, Dest_IOHnd);
    Result := True;
  finally
    System.FreeMemory(SwapBuff_);
    SetLength(dest_BlockBuffer, 0);
    DisposeObject(dest_StoreData);
  end;
end;

function TZDB2_Core_Space.Check(ID_: Integer): Boolean;
var
  ID, i, num: Integer;
begin
  Result := False;

  if FBlockCount = 0 then
      exit;

  ID := ID_;
  if (ID < 0) or (ID >= FBlockCount) then
      exit;

  while FBlockBuffer[ID].Prev >= 0 do
    if (ID >= 0) and (ID < FBlockCount) and (FBlockBuffer[ID].UsedSpace > 0) then
        ID := FBlockBuffer[ID].Prev
    else
        exit;

  num := 0;
  i := ID;
  repeat
    if FBlockBuffer[i].UsedSpace = 0 then
        exit;
    inc(num);
    i := FBlockBuffer[i].Next;
    if (i < -1) or (i >= FBlockCount) then
        exit;
  until i < 0;

  Result := True;
end;

function TZDB2_Core_Space.Diag_Trace_On: Boolean;
begin
  Result := SysUtils.GetEnvironmentVariable('ZDB2_TRACE') <> '';
end;

function TZDB2_Core_Space.Payload_Present(ID_: Integer): Boolean;
var
  buff: array [0 .. 11] of Byte;
  p: Int64;
  i: Integer;
begin
  Result := False;
  if (ID_ < 0) or (ID_ >= FBlockCount) then
      exit;
  if FBlockBuffer[ID_].UsedSpace < SizeOf(buff) then
      exit;
  p := FBlockBuffer[ID_].Position;
  FillPtr(@buff[0], SizeOf(buff), 0);
  if not umlFileSeek(FSpace_IOHnd^, p) then
      exit;
  if not umlBlockRead(FSpace_IOHnd^, buff[0], SizeOf(buff)) then
      exit;
  { any non-zero byte means something was written here. Format-independent on purpose:
    rows start with their id + 'ZDBR', but the same space also holds sequence tables,
    headers and the catalog, so the test has to be "was this block ever written" and
    not "does it look like a row". A block that was allocated and never filled reads
    back as all zeros, which is exactly the ghost case. }
  Result := False;
  for i := 0 to SizeOf(buff) - 1 do
    if buff[i] <> 0 then
      begin
        Result := True;
        break;
      end;
end;

function TZDB2_Core_Space.GetSpaceHndID(ID_: Integer): Integer;
var
  ID, i, num: Integer;
begin
  Result := -1;

  if FBlockCount = 0 then
      exit;

  ID := ID_;
  if (ID < 0) or (ID >= FBlockCount) then
      exit;

  while FBlockBuffer[ID].Prev >= 0 do
    if (ID >= 0) and (ID < FBlockCount) and (FBlockBuffer[ID].UsedSpace > 0) then
        ID := FBlockBuffer[ID].Prev
    else
        exit;

  num := 0;
  i := ID;
  repeat
    if FBlockBuffer[i].UsedSpace = 0 then
        exit;
    inc(num);
    i := FBlockBuffer[i].Next;
    if (i < -1) or (i >= FBlockCount) then
        exit;
  until i < 0;

  Result := ID;
end;

function TZDB2_Core_Space.GetSpaceHnd(ID_: Integer): TZDB2_BlockHandle;
var
  ID, i, num: Integer;
begin
  SetLength(Result, 0);

  ID := ID_;
  if (ID < 0) or (ID >= BlockCount) then
      exit;

  while FBlockBuffer[ID].Prev >= 0 do
    if (ID >= 0) and (ID < FBlockCount) and (FBlockBuffer[ID].UsedSpace > 0) then
        ID := FBlockBuffer[ID].Prev
    else
        exit;

  num := 0;
  i := ID;
  repeat
    if FBlockBuffer[i].UsedSpace = 0 then
        exit;
    inc(num);
    i := FBlockBuffer[i].Next;
    if (i < -1) or (i >= FBlockCount) then
        exit;
  until i < 0;

  SetLength(Result, num);
  i := ID;
  num := 0;
  repeat
    Result[num] := i;
    inc(num);
    i := FBlockBuffer[i].Next;
  until i < 0;
end;

function TZDB2_Core_Space.GetSpaceHndAsText(ID_: Integer): U_String;
var
  Hnd: TZDB2_BlockHandle;
  i: Integer;
  buff_: U_String;
  m64: TMem64;
begin
  Hnd := GetSpaceHnd(ID_);
  m64 := TMem64.CustomCreate(1024);
  for i in Hnd do
    begin
      buff_ := if_(m64.Position > 0, ', ', '') + umlIntToStr(i);
      if buff_.L > 0 then
          m64.WritePtr(@buff_.buff[0], buff_.L * SystemCharSize);
    end;
  Result.L := m64.Size div SystemCharSize;
  if Result.L > 0 then
      CopyPtr(m64.Memory, @Result.buff[0], Result.L * SystemCharSize);
  SetLength(Hnd, 0);
  DisposeObject(m64);
  buff_ := '';
end;

function TZDB2_Core_Space.GetSpaceHndPtr(ID_: Integer): TZDB2_BlockPtrList;
var
  ID, i, num: Integer;
begin
  Result := nil;

  ID := ID_;
  if (ID < 0) or (ID >= BlockCount) then
      exit;

  while FBlockBuffer[ID].Prev >= 0 do
    if (ID >= 0) and (ID < FBlockCount) and (FBlockBuffer[ID].UsedSpace > 0) then
        ID := FBlockBuffer[ID].Prev
    else
        exit;

  num := 0;
  i := ID;
  repeat
    if FBlockBuffer[i].UsedSpace = 0 then
        exit;
    inc(num);
    i := FBlockBuffer[i].Next;
    if (i < -1) or (i >= FBlockCount) then
        exit;
  until i < 0;

  Result := TZDB2_BlockPtrList.Create;
  Result.Count := num;
  i := ID;
  num := 0;
  repeat
    Result[num] := @FBlockBuffer[i];
    inc(num);
    i := FBlockBuffer[i].Next;
  until i < 0;
end;

function TZDB2_Core_Space.CheckWriteSpace(Siz_: Int64): Boolean;
begin
  Result := CheckWriteSpace(Siz_, nil);
end;

function TZDB2_Core_Space.CheckWriteSpace(Siz_: Int64; Space_: TZDB2_BlockPtrList): Boolean;
var
  tmp: Int64;
  i: Integer;
begin
  if Space_ <> nil then
      Space_.Clear;
  Result := False;
  if Siz_ = 0 then
      exit;
  tmp := 0;
  i := FFreeSpaceIndexProbe;
  while (i < FBlockCount) and (tmp < Siz_) do
    with FBlockBuffer[i] do
      begin
        if UsedSpace = 0 then
          begin
            inc(tmp, Size);
            if Space_ <> nil then
                Space_.Add(@FBlockBuffer[i]);
          end;
        inc(i);
      end;
  Result := tmp >= Siz_;
end;

function TZDB2_Core_Space.GetWriteSpaceBlock(): Integer;
var
  i: Integer;
begin
  Result := -1;
  i := FFreeSpaceIndexProbe;
  while i < FBlockCount do
    with FBlockBuffer[i] do
      begin
        if UsedSpace = 0 then
          begin
            FFreeSpaceIndexProbe := i;
            Result := i;
            exit;
          end;
        inc(i);
      end;
end;

function TZDB2_Core_Space.Block_IO_Read(buff: Pointer; ID: Integer): WORD;
var
  p: PZDB2_Block;
begin
  Result := 0;
  if (ID < 0) or (ID >= FBlockCount) then
      exit;
  p := @FBlockBuffer[ID];
  if not ReadCacheBlock(buff, ID) then
    begin
      if not umlFileSeek(FSpace_IOHnd^, p^.Position) then
        begin
          ErrorInfo('Block_IO_Read: umlFileSeek error.');
          exit;
        end;
      if not umlBlockRead(FSpace_IOHnd^, buff^, p^.UsedSpace) then
        begin
          ErrorInfo('Block_IO_Read: umlBlockRead error.');
          exit;
        end;
      DoDecrypt(buff, FBlockBuffer[ID].UsedSpace);
      if FUsedReadCache then
          WriteCacheBlock(buff, p^.UsedSpace, ID, False);
    end;
  Result := p^.UsedSpace;
end;

function TZDB2_Core_Space.Block_IO_Write(buff: Pointer; ID: Integer): Boolean;
var
  p: PZDB2_Block;
begin
  Result := False;
  if (ID < 0) or (ID >= FBlockCount) then
      exit;

  Do_Modification;
  p := @FBlockBuffer[ID];
  if not WriteCacheBlock(buff, p^.UsedSpace, ID, True) then
    begin
      Undo_Before_Write(p^.Position, p^.Size);
      if not umlFileSeek(FSpace_IOHnd^, p^.Position) then
        begin
          ErrorInfo('Block_IO_Write: umlFileSeek Block error.');
          exit;
        end;
      if not umlBlockWrite(FSpace_IOHnd^, DoEncryptTemp(buff, p^.UsedSpace, True)^, p^.UsedSpace) then
        begin
          ErrorInfo('Block_IO_Write: umlBlockWrite Block error.');
          exit;
        end;
      if p^.Size - p^.UsedSpace > 0 then
        if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, p^.Size - p^.UsedSpace) then
          begin
            ErrorInfo('Block_IO_Write: umlBlockWrite (NULL) error.');
            exit;
          end;
    end;
  Result := True;
end;

function TZDB2_Core_Space.Block_IO_Custom_Read(buff: Pointer; ID, Block_Offset, Block_Read_Size: Integer): Boolean;
var
  p: PZDB2_Block;
  SwapBuff_: Pointer;
begin
  Result := False;
  if (ID < 0) or (ID >= FBlockCount) then
      exit;
  if Block_Read_Size <= 0 then
      exit;
  p := @FBlockBuffer[ID];
  if p^.UsedSpace = 0 then
      exit;
  if not umlInRange(Block_Offset, 0, p^.UsedSpace - 1) then
      exit;
  if not umlInRange(Block_Offset + Block_Read_Size, 0, p^.UsedSpace - 1) then
      exit;

  if Check_ReadCache(ID) or (Assigned(Cipher) and (Cipher.Get_CipherSecurity <> TCipherSecurity.csNone)) then
    begin
      SwapBuff_ := System.GetMemory(p^.UsedSpace);
      if Block_IO_Read(SwapBuff_, ID) = p^.UsedSpace then
          CopyPtr(GetOffset(SwapBuff_, Block_Offset), buff, Block_Read_Size);
      System.FreeMemory(SwapBuff_);
    end
  else
    begin
      if not umlFileSeek(FSpace_IOHnd^, p^.Position + Block_Offset) then
        begin
          ErrorInfo('Block_IO_Custom_Read: umlFileSeek error.');
          exit;
        end;
      if not umlBlockRead(FSpace_IOHnd^, buff^, Block_Read_Size) then
        begin
          ErrorInfo('Block_IO_Custom_Read: umlBlockRead error.');
          exit;
        end;
    end;
  Result := True;
end;

function TZDB2_Core_Space.WriteStream(Stream_: TCore_Stream; var SpaceHnd: TZDB2_BlockHandle): Boolean;
var
  Space_: TZDB2_BlockPtrList;
  tmp: Int64;
  i, j: Integer;
  n: TZDB2_BlockPtrList;
  retry: Boolean;
  SwapBuff_: Pointer;
  bakPos_: Int64;
begin
  Result := False;

  if Stream_.Size = 0 then
    begin
      ErrorInfo('WriteStream: Stream size 0.');
      exit;
    end;
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('WriteStream: OnlyRead.');
      exit;
    end;

  Space_ := TZDB2_BlockPtrList.Create;
  if not CheckWriteSpace(Stream_.Size, Space_) then
    begin
      DisposeObject(Space_);
      retry := False;
      if Assigned(FOnNoSpace) then
          FOnNoSpace(Self, Stream_.Size, retry);
      if retry then
          Result := WriteStream(Stream_, SpaceHnd)
      else
          ErrorInfo(PFormat('WriteStream: No Space. source: %d', [Stream_.Size]));
      exit;
    end;

  Do_Modification;

  SetLength(SpaceHnd, Space_.Count);
  if Space_.Count > 0 then
      if ZDB2_Trace_On then ZDB2_Trace(Format('alloc blocks=%d first=%d firstpos=%d last=%d', [Space_.Count, Space_[0]^.ID, Space_[0]^.Position, Space_[Space_.Count - 1]^.ID]));

  SwapBuff_ := System.GetMemory($FFFF);
  try
    tmp := Stream_.Size;
    bakPos_ := Stream_.Position;
    Stream_.Position := 0;
    i := 0;
    while i < Space_.Count do
      with Space_[i]^ do
        begin
          if tmp > Size then
            begin
              if Stream_.Read(SwapBuff_^, Size) <> Size then
                begin
                  ErrorInfo('WriteStream: read error.');
                  exit;
                end;
              UsedSpace := Size;
              if not WriteCacheBlock(SwapBuff_, Size, ID, True) then
                begin
                  Undo_Before_Write(Position, Size);
                  if not umlFileSeek(FSpace_IOHnd^, Position) then
                    begin
                      ErrorInfo('WriteStream: umlFileSeek Block error.');
                      exit;
                    end;
                  DoEncrypt(SwapBuff_, Size);
                  if not umlBlockWrite(FSpace_IOHnd^, SwapBuff_^, Size) then
                    begin
                      ErrorInfo('WriteStream: umlBlockWrite Block error.');
                      exit;
                    end;
                end;

              dec(FState.FreeSpace, Size);

              dec(tmp, Size);
              SpaceHnd[i] := ID;
              inc(i);
            end
          else
            begin
              if Stream_.Read(SwapBuff_^, tmp) <> tmp then
                begin
                  ErrorInfo('WriteStream: read tail error.');
                  exit;
                end;
              UsedSpace := tmp;
              if not WriteCacheBlock(SwapBuff_, tmp, ID, True) then
                begin
                  Undo_Before_Write(Position, Size);
                  if not umlFileSeek(FSpace_IOHnd^, Position) then
                    begin
                      ErrorInfo('WriteStream: umlFileSeek tail Block error.');
                      exit;
                    end;
                  DoEncrypt(SwapBuff_, tmp);
                  if not umlBlockWrite(FSpace_IOHnd^, SwapBuff_^, tmp) then
                    begin
                      ErrorInfo('WriteStream: umlBlockWrite tail Block error.');
                      exit;
                    end;
                  if Size - tmp > 0 then
                    if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, Size - tmp) then
                      begin
                        ErrorInfo('WriteStream: umlBlockWrite tail (NULL) error.');
                        exit;
                      end;
                end;

              dec(FState.FreeSpace, Size);

              SpaceHnd[i] := ID;
              inc(i);
              Result := True;
              break;
            end;
        end;
    Stream_.Position := bakPos_;
    DisposeObject(Space_);

    j := 0;
    FBlockBuffer[SpaceHnd[0]].Prev := -1;
    while j < length(SpaceHnd) do
      begin
        if j > 0 then
          begin
            FBlockBuffer[SpaceHnd[j - 1]].Next := SpaceHnd[j];
            FBlockBuffer[SpaceHnd[j]].Prev := SpaceHnd[j - 1];
          end;
        inc(j);
      end;
    FBlockBuffer[SpaceHnd[j - 1]].Next := -1;

    inc(FState.WriteNum);
    inc(FState.WriteSize, Stream_.Size);

    FFreeSpaceIndexProbe := FBlockCount;
    i := FBlockBuffer[SpaceHnd[j - 1]].ID + 1;
    while i < FBlockCount do
      with FBlockBuffer[i] do
        begin
          if UsedSpace = 0 then
            begin
              FFreeSpaceIndexProbe := i;
              break;
            end
          else
              inc(i);
        end;
  finally
      System.FreeMemory(SwapBuff_);
  end;
end;

function TZDB2_Core_Space.WriteStream(Stream_: TCore_Stream; var ID: Integer): Boolean;
var
  SpaceHnd: TZDB2_BlockHandle;
begin
  Result := WriteStream(Stream_, SpaceHnd);
  if Result then
      ID := SpaceHnd[0];
  SetLength(SpaceHnd, 0);
end;

function TZDB2_Core_Space.WriteData(buff: TZDB2_Mem; var SpaceHnd: TZDB2_BlockHandle; BuffProtected_: Boolean): Boolean;
var
  Space_: TZDB2_BlockPtrList;
  tmp: Int64;
  i, j: Integer;
  p: Pointer;
  n: TZDB2_BlockPtrList;
  retry: Boolean;
begin
  Result := False;

  { A nil buffer is a caller mistake, not a reason to take the process down:
    refuse it the same way an empty buffer is refused. }
  if buff = nil then
    begin
      ErrorInfo('WriteData: buff null error.');
      exit;
    end;

  if buff.Size = 0 then
    begin
      ErrorInfo('WriteData: buff size 0.');
      exit;
    end;

  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('WriteData: OnlyRead.');
      exit;
    end;

  Space_ := TZDB2_BlockPtrList.Create;
  if not CheckWriteSpace(buff.Size, Space_) then
    begin
      DisposeObject(Space_);
      retry := False;
      if Assigned(FOnNoSpace) then
          FOnNoSpace(Self, buff.Size, retry);
      if retry then
          Result := WriteData(buff, SpaceHnd, BuffProtected_)
      else
          ErrorInfo(PFormat('WriteData: No Space. source: %d', [buff.Size]));
      exit;
    end;

  Do_Modification;

  SetLength(SpaceHnd, Space_.Count);
  if Space_.Count > 0 then
      if ZDB2_Trace_On then ZDB2_Trace(Format('alloc blocks=%d first=%d firstpos=%d last=%d', [Space_.Count, Space_[0]^.ID, Space_[0]^.Position, Space_[Space_.Count - 1]^.ID]));

  tmp := buff.Size;
  p := buff.Memory;
  i := 0;
  while i < Space_.Count do
    with Space_[i]^ do
      begin
        if tmp > Size then
          begin
            UsedSpace := Size;
            if not WriteCacheBlock(p, Size, ID, True) then
              begin
                Undo_Before_Write(Position, Size);
                if not umlFileSeek(FSpace_IOHnd^, Position) then
                  begin
                    ErrorInfo('WriteData: umlFileSeek Block error.');
                    exit;
                  end;
                if not umlBlockWrite(FSpace_IOHnd^, DoEncryptTemp(p, Size, BuffProtected_)^, Size) then
                  begin
                    ErrorInfo('WriteData: umlBlockWrite Block error.');
                    exit;
                  end;
              end;

            dec(FState.FreeSpace, Size);

            dec(tmp, Size);
            p := GetOffset(p, Size);
            SpaceHnd[i] := ID;
            inc(i);
          end
        else
          begin
            UsedSpace := tmp;
            if not WriteCacheBlock(p, tmp, ID, True) then
              begin
                Undo_Before_Write(Position, Size);
                if not umlFileSeek(FSpace_IOHnd^, Position) then
                  begin
                    ErrorInfo('WriteData: umlFileSeek tail Block error.');
                    exit;
                  end;
                if not umlBlockWrite(FSpace_IOHnd^, DoEncryptTemp(p, tmp, BuffProtected_)^, tmp) then
                  begin
                    ErrorInfo('WriteData: umlBlockWrite tail Block error.');
                    exit;
                  end;
                if Size - tmp > 0 then
                  if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, Size - tmp) then
                    begin
                      ErrorInfo('WriteData: umlBlockWrite tail (NULL) error.');
                      exit;
                    end;
              end;

            dec(FState.FreeSpace, Size);

            SpaceHnd[i] := ID;
            inc(i);
            Result := True;
            break;
          end;
      end;

  DisposeObject(Space_);

  j := 0;
  FBlockBuffer[SpaceHnd[0]].Prev := -1;
  while j < length(SpaceHnd) do
    begin
      if j > 0 then
        begin
          FBlockBuffer[SpaceHnd[j - 1]].Next := SpaceHnd[j];
          FBlockBuffer[SpaceHnd[j]].Prev := SpaceHnd[j - 1];
        end;
      inc(j);
    end;
  FBlockBuffer[SpaceHnd[j - 1]].Next := -1;

  inc(FState.WriteNum);
  inc(FState.WriteSize, buff.Size);

  FFreeSpaceIndexProbe := FBlockCount;
  i := FBlockBuffer[SpaceHnd[j - 1]].ID + 1;
  while i < FBlockCount do
    with FBlockBuffer[i] do
      begin
        if UsedSpace = 0 then
          begin
            FFreeSpaceIndexProbe := i;
            break;
          end
        else
            inc(i);
      end;
  if ZDB2_Trace_On then ZDB2_Trace(Format('wd result=%d id=%d pos=%d size=%d', [Ord(Result), SpaceHnd[0], FBlockBuffer[SpaceHnd[0]].Position, buff.Size]));
end;

function TZDB2_Core_Space.WriteData(buff: TZDB2_Mem; var SpaceHnd: TZDB2_BlockHandle): Boolean;
begin
  Result := WriteData(buff, SpaceHnd, True);
end;

function TZDB2_Core_Space.WriteData(buff: TZDB2_Mem; var ID: Integer; BuffProtected_: Boolean): Boolean;
var
  SpaceHnd: TZDB2_BlockHandle;
begin
  Result := WriteData(buff, SpaceHnd, BuffProtected_);
  if Result then
      ID := SpaceHnd[0];
  SetLength(SpaceHnd, 0);
end;

function TZDB2_Core_Space.WriteData(buff: TZDB2_Mem; var ID: Integer): Boolean;
var
  SpaceHnd: TZDB2_BlockHandle;
begin
  Result := WriteData(buff, SpaceHnd);
  if Result then
      ID := SpaceHnd[0];
  SetLength(SpaceHnd, 0);
end;

function TZDB2_Core_Space.Write_Combine_Memory(const arry: TMS64_Array; var SpaceHnd: TZDB2_BlockHandle): Boolean;
var
  L: Integer;
  arry_Size: Int64;
  arry_index: Integer;
  arry_pos: Int64;
  function Do_Read_Arry_Data(const buffer_ptr: Pointer; const Count__: Int64): Int64;
  var
    LCount, R: Int64;
    p: Pointer;
  begin
    Result := 0;
    LCount := Count__;
    p := buffer_ptr;
    R := arry[arry_index].Size - arry_pos;
    while (arry_index < L) and (LCount > R) do
      begin
        CopyPtr(arry[arry_index].PosAsPtr(arry_pos), p, R);
        inc(Result, R);
        p := GetOffset(p, R);
        dec(LCount, R);
        inc(arry_index);
        arry_pos := 0;
        if arry_index < L then
            R := arry[arry_index].Size;
      end;
    if (arry_index < L) and (LCount <= R) then
      begin
        CopyPtr(arry[arry_index].PosAsPtr(arry_pos), p, LCount);
        inc(Result, LCount);
        p := GetOffset(p, LCount);
        inc(arry_pos, LCount);
        LCount := 0;
      end;
  end;

var
  Space_: TZDB2_BlockPtrList;
  tmp: Int64;
  i, j: Integer;
  n: TZDB2_BlockPtrList;
  retry: Boolean;
  SwapBuff_: Pointer;
  bakPos_: Int64;
begin
  Result := False;
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('Write_Combine_Memory: OnlyRead.');
      exit;
    end;

  L := length(arry);

  arry_Size := 0;
  for i := 0 to L - 1 do
      inc(arry_Size, arry[i].Size);
  arry_index := 0;
  arry_pos := 0;

  if arry_Size = 0 then
    begin
      ErrorInfo('Write_Combine_Memory: Stream size 0.');
      exit;
    end;

  Space_ := TZDB2_BlockPtrList.Create;
  if not CheckWriteSpace(arry_Size, Space_) then
    begin
      DisposeObject(Space_);
      retry := False;
      if Assigned(FOnNoSpace) then
          FOnNoSpace(Self, arry_Size, retry);
      if retry then
          Result := Write_Combine_Memory(arry, SpaceHnd)
      else
          ErrorInfo(PFormat('Write_Combine_Memory: No Space. source: %d', [arry_Size]));
      exit;
    end;

  Do_Modification;

  SetLength(SpaceHnd, Space_.Count);
  if Space_.Count > 0 then
      if ZDB2_Trace_On then ZDB2_Trace(Format('alloc blocks=%d first=%d firstpos=%d last=%d', [Space_.Count, Space_[0]^.ID, Space_[0]^.Position, Space_[Space_.Count - 1]^.ID]));

  SwapBuff_ := System.GetMemory($FFFF);
  try
    tmp := arry_Size;
    i := 0;
    while i < Space_.Count do
      with Space_[i]^ do
        begin
          if tmp > Size then
            begin
              if Do_Read_Arry_Data(SwapBuff_, Size) <> Size then
                begin
                  ErrorInfo('Write_Combine_Memory: read error.');
                  exit;
                end;
              UsedSpace := Size;
              if not WriteCacheBlock(SwapBuff_, Size, ID, True) then
                begin
                  Undo_Before_Write(Position, Size);
                  if not umlFileSeek(FSpace_IOHnd^, Position) then
                    begin
                      ErrorInfo('Write_Combine_Memory: umlFileSeek Block error.');
                      exit;
                    end;
                  DoEncrypt(SwapBuff_, Size);
                  if not umlBlockWrite(FSpace_IOHnd^, SwapBuff_^, Size) then
                    begin
                      ErrorInfo('Write_Combine_Memory: umlBlockWrite Block error.');
                      exit;
                    end;
                end;

              dec(FState.FreeSpace, Size);

              dec(tmp, Size);
              SpaceHnd[i] := ID;
              inc(i);
            end
          else
            begin
              if Do_Read_Arry_Data(SwapBuff_, tmp) <> tmp then
                begin
                  ErrorInfo('Write_Combine_Memory: read tail error.');
                  exit;
                end;
              UsedSpace := tmp;
              if not WriteCacheBlock(SwapBuff_, tmp, ID, True) then
                begin
                  Undo_Before_Write(Position, Size);
                  if not umlFileSeek(FSpace_IOHnd^, Position) then
                    begin
                      ErrorInfo('Write_Combine_Memory: umlFileSeek tail Block error.');
                      exit;
                    end;
                  DoEncrypt(SwapBuff_, tmp);
                  if not umlBlockWrite(FSpace_IOHnd^, SwapBuff_^, tmp) then
                    begin
                      ErrorInfo('Write_Combine_Memory: umlBlockWrite tail Block error.');
                      exit;
                    end;
                  if Size - tmp > 0 then
                    if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, Size - tmp) then
                      begin
                        ErrorInfo('Write_Combine_Memory: umlBlockWrite tail (NULL) error.');
                        exit;
                      end;
                end;

              dec(FState.FreeSpace, Size);

              SpaceHnd[i] := ID;
              inc(i);
              Result := True;
              break;
            end;
        end;
    DisposeObject(Space_);

    j := 0;
    FBlockBuffer[SpaceHnd[0]].Prev := -1;
    while j < length(SpaceHnd) do
      begin
        if j > 0 then
          begin
            FBlockBuffer[SpaceHnd[j - 1]].Next := SpaceHnd[j];
            FBlockBuffer[SpaceHnd[j]].Prev := SpaceHnd[j - 1];
          end;
        inc(j);
      end;
    FBlockBuffer[SpaceHnd[j - 1]].Next := -1;

    inc(FState.WriteNum);
    inc(FState.WriteSize, arry_Size);

    FFreeSpaceIndexProbe := FBlockCount;
    i := FBlockBuffer[SpaceHnd[j - 1]].ID + 1;
    while i < FBlockCount do
      with FBlockBuffer[i] do
        begin
          if UsedSpace = 0 then
            begin
              FFreeSpaceIndexProbe := i;
              break;
            end
          else
              inc(i);
        end;
  finally
      System.FreeMemory(SwapBuff_);
  end;
end;

function TZDB2_Core_Space.Write_Combine_Memory(const arry: TMS64_Array; var ID: Integer): Boolean;
var
  SpaceHnd: TZDB2_BlockHandle;
begin
  Result := Write_Combine_Memory(arry, SpaceHnd);
  if Result then
      ID := SpaceHnd[0];
  SetLength(SpaceHnd, 0);
end;

function TZDB2_Core_Space.Write_Combine_Memory(const arry: TMem64_Array; var SpaceHnd: TZDB2_BlockHandle): Boolean;
var
  L: Integer;
  arry_Size: Int64;
  arry_index: Integer;
  arry_pos: Int64;
  function Do_Read_Arry_Data(const buffer_ptr: Pointer; const Count__: Int64): Int64;
  var
    LCount, R: Int64;
    p: Pointer;
  begin
    Result := 0;
    LCount := Count__;
    p := buffer_ptr;
    R := arry[arry_index].Size - arry_pos;
    while (arry_index < L) and (LCount > R) do
      begin
        CopyPtr(arry[arry_index].PosAsPtr(arry_pos), p, R);
        inc(Result, R);
        p := GetOffset(p, R);
        dec(LCount, R);
        inc(arry_index);
        arry_pos := 0;
        if arry_index < L then
            R := arry[arry_index].Size;
      end;
    if (arry_index < L) and (LCount <= R) then
      begin
        CopyPtr(arry[arry_index].PosAsPtr(arry_pos), p, LCount);
        inc(Result, LCount);
        p := GetOffset(p, LCount);
        inc(arry_pos, LCount);
        LCount := 0;
      end;
  end;

var
  Space_: TZDB2_BlockPtrList;
  tmp: Int64;
  i, j: Integer;
  n: TZDB2_BlockPtrList;
  retry: Boolean;
  SwapBuff_: Pointer;
  bakPos_: Int64;
begin
  Result := False;
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('Write_Combine_Memory: OnlyRead.');
      exit;
    end;

  L := length(arry);

  arry_Size := 0;
  for i := 0 to L - 1 do
      inc(arry_Size, arry[i].Size);
  arry_index := 0;
  arry_pos := 0;

  if arry_Size = 0 then
    begin
      ErrorInfo('Write_Combine_Memory: Stream size 0.');
      exit;
    end;

  Space_ := TZDB2_BlockPtrList.Create;
  if not CheckWriteSpace(arry_Size, Space_) then
    begin
      DisposeObject(Space_);
      retry := False;
      if Assigned(FOnNoSpace) then
          FOnNoSpace(Self, arry_Size, retry);
      if retry then
          Result := Write_Combine_Memory(arry, SpaceHnd)
      else
          ErrorInfo(PFormat('Write_Combine_Memory: No Space. source: %d', [arry_Size]));
      exit;
    end;

  Do_Modification;

  SetLength(SpaceHnd, Space_.Count);
  if Space_.Count > 0 then
      if ZDB2_Trace_On then ZDB2_Trace(Format('alloc blocks=%d first=%d firstpos=%d last=%d', [Space_.Count, Space_[0]^.ID, Space_[0]^.Position, Space_[Space_.Count - 1]^.ID]));

  SwapBuff_ := System.GetMemory($FFFF);
  try
    tmp := arry_Size;
    i := 0;
    while i < Space_.Count do
      with Space_[i]^ do
        begin
          if tmp > Size then
            begin
              if Do_Read_Arry_Data(SwapBuff_, Size) <> Size then
                begin
                  ErrorInfo('Write_Combine_Memory: read error.');
                  exit;
                end;
              UsedSpace := Size;
              if not WriteCacheBlock(SwapBuff_, Size, ID, True) then
                begin
                  Undo_Before_Write(Position, Size);
                  if not umlFileSeek(FSpace_IOHnd^, Position) then
                    begin
                      ErrorInfo('Write_Combine_Memory: umlFileSeek Block error.');
                      exit;
                    end;
                  DoEncrypt(SwapBuff_, Size);
                  if not umlBlockWrite(FSpace_IOHnd^, SwapBuff_^, Size) then
                    begin
                      ErrorInfo('Write_Combine_Memory: umlBlockWrite Block error.');
                      exit;
                    end;
                end;

              dec(FState.FreeSpace, Size);

              dec(tmp, Size);
              SpaceHnd[i] := ID;
              inc(i);
            end
          else
            begin
              if Do_Read_Arry_Data(SwapBuff_, tmp) <> tmp then
                begin
                  ErrorInfo('Write_Combine_Memory: read tail error.');
                  exit;
                end;
              UsedSpace := tmp;
              if not WriteCacheBlock(SwapBuff_, tmp, ID, True) then
                begin
                  Undo_Before_Write(Position, Size);
                  if not umlFileSeek(FSpace_IOHnd^, Position) then
                    begin
                      ErrorInfo('Write_Combine_Memory: umlFileSeek tail Block error.');
                      exit;
                    end;
                  DoEncrypt(SwapBuff_, tmp);
                  if not umlBlockWrite(FSpace_IOHnd^, SwapBuff_^, tmp) then
                    begin
                      ErrorInfo('Write_Combine_Memory: umlBlockWrite tail Block error.');
                      exit;
                    end;
                  if Size - tmp > 0 then
                    if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, Size - tmp) then
                      begin
                        ErrorInfo('Write_Combine_Memory: umlBlockWrite tail (NULL) error.');
                        exit;
                      end;
                end;

              dec(FState.FreeSpace, Size);

              SpaceHnd[i] := ID;
              inc(i);
              Result := True;
              break;
            end;
        end;
    DisposeObject(Space_);

    j := 0;
    FBlockBuffer[SpaceHnd[0]].Prev := -1;
    while j < length(SpaceHnd) do
      begin
        if j > 0 then
          begin
            FBlockBuffer[SpaceHnd[j - 1]].Next := SpaceHnd[j];
            FBlockBuffer[SpaceHnd[j]].Prev := SpaceHnd[j - 1];
          end;
        inc(j);
      end;
    FBlockBuffer[SpaceHnd[j - 1]].Next := -1;

    inc(FState.WriteNum);
    inc(FState.WriteSize, arry_Size);

    FFreeSpaceIndexProbe := FBlockCount;
    i := FBlockBuffer[SpaceHnd[j - 1]].ID + 1;
    while i < FBlockCount do
      with FBlockBuffer[i] do
        begin
          if UsedSpace = 0 then
            begin
              FFreeSpaceIndexProbe := i;
              break;
            end
          else
              inc(i);
        end;
  finally
      System.FreeMemory(SwapBuff_);
  end;
end;

function TZDB2_Core_Space.Write_Combine_Memory(const arry: TMem64_Array; var ID: Integer): Boolean;
var
  SpaceHnd: TZDB2_BlockHandle;
begin
  Result := Write_Combine_Memory(arry, SpaceHnd);
  if Result then
      ID := SpaceHnd[0];
  SetLength(SpaceHnd, 0);
end;

function TZDB2_Core_Space.Write_Combine_Stream(const arry: TStream_Array; var SpaceHnd: TZDB2_BlockHandle): Boolean;
var
  L: Integer;
  arry_backup_pos: array of Int64;
  arry_Size: Int64;
  arry_index: Integer;
  arry_pos: Int64;
  function Do_Read_Arry_Data(const buffer_ptr: Pointer; const Count__: Int64): Int64;
  var
    LCount, R: Int64;
    p: Pointer;
  begin
    Result := 0;
    LCount := Count__;
    p := buffer_ptr;
    R := arry[arry_index].Size - arry_pos;
    while (arry_index < L) and (LCount > R) do
      begin
        arry[arry_index].Position := arry_pos;
        inc(Result, arry[arry_index].Read(p^, R));
        p := GetOffset(p, R);
        dec(LCount, R);
        inc(arry_index);
        arry_pos := 0;
        if arry_index < L then
            R := arry[arry_index].Size;
      end;
    if (arry_index < L) and (LCount <= R) then
      begin
        arry[arry_index].Position := arry_pos;
        inc(Result, arry[arry_index].Read(p^, LCount));
        p := GetOffset(p, LCount);
        inc(arry_pos, LCount);
        LCount := 0;
      end;
  end;

var
  Space_: TZDB2_BlockPtrList;
  tmp: Int64;
  i, j: Integer;
  n: TZDB2_BlockPtrList;
  retry: Boolean;
  SwapBuff_: Pointer;
  bakPos_: Int64;
begin
  Result := False;
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('Write_Combine_Stream: OnlyRead.');
      exit;
    end;

  L := length(arry);

  SetLength(arry_backup_pos, L);
  arry_Size := 0;
  for i := 0 to L - 1 do
    begin
      arry_backup_pos[i] := arry[i].Position;
      inc(arry_Size, arry[i].Size);
    end;
  arry_index := 0;
  arry_pos := 0;

  if arry_Size = 0 then
    begin
      ErrorInfo('Write_Combine_Stream: Stream size 0.');
      exit;
    end;

  Space_ := TZDB2_BlockPtrList.Create;
  if not CheckWriteSpace(arry_Size, Space_) then
    begin
      DisposeObject(Space_);
      retry := False;
      if Assigned(FOnNoSpace) then
          FOnNoSpace(Self, arry_Size, retry);
      if retry then
          Result := Write_Combine_Stream(arry, SpaceHnd)
      else
          ErrorInfo(PFormat('Write_Combine_Stream: No Space. source: %d', [arry_Size]));
      exit;
    end;

  Do_Modification;

  SetLength(SpaceHnd, Space_.Count);
  if Space_.Count > 0 then
      if ZDB2_Trace_On then ZDB2_Trace(Format('alloc blocks=%d first=%d firstpos=%d last=%d', [Space_.Count, Space_[0]^.ID, Space_[0]^.Position, Space_[Space_.Count - 1]^.ID]));

  SwapBuff_ := System.GetMemory($FFFF);
  try
    tmp := arry_Size;
    i := 0;
    while i < Space_.Count do
      with Space_[i]^ do
        begin
          if tmp > Size then
            begin
              if Do_Read_Arry_Data(SwapBuff_, Size) <> Size then
                begin
                  ErrorInfo('Write_Combine_Stream: read error.');
                  exit;
                end;
              UsedSpace := Size;
              if not WriteCacheBlock(SwapBuff_, Size, ID, True) then
                begin
                  Undo_Before_Write(Position, Size);
                  if not umlFileSeek(FSpace_IOHnd^, Position) then
                    begin
                      ErrorInfo('Write_Combine_Stream: umlFileSeek Block error.');
                      exit;
                    end;
                  DoEncrypt(SwapBuff_, Size);
                  if not umlBlockWrite(FSpace_IOHnd^, SwapBuff_^, Size) then
                    begin
                      ErrorInfo('Write_Combine_Stream: umlBlockWrite Block error.');
                      exit;
                    end;
                end;

              dec(FState.FreeSpace, Size);

              dec(tmp, Size);
              SpaceHnd[i] := ID;
              inc(i);
            end
          else
            begin
              if Do_Read_Arry_Data(SwapBuff_, tmp) <> tmp then
                begin
                  ErrorInfo('Write_Combine_Stream: read tail error.');
                  exit;
                end;
              UsedSpace := tmp;
              if not WriteCacheBlock(SwapBuff_, tmp, ID, True) then
                begin
                  Undo_Before_Write(Position, Size);
                  if not umlFileSeek(FSpace_IOHnd^, Position) then
                    begin
                      ErrorInfo('Write_Combine_Stream: umlFileSeek tail Block error.');
                      exit;
                    end;
                  DoEncrypt(SwapBuff_, tmp);
                  if not umlBlockWrite(FSpace_IOHnd^, SwapBuff_^, tmp) then
                    begin
                      ErrorInfo('Write_Combine_Stream: umlBlockWrite tail Block error.');
                      exit;
                    end;
                  if Size - tmp > 0 then
                    if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, Size - tmp) then
                      begin
                        ErrorInfo('Write_Combine_Stream: umlBlockWrite tail (NULL) error.');
                        exit;
                      end;
                end;

              dec(FState.FreeSpace, Size);

              SpaceHnd[i] := ID;
              inc(i);
              Result := True;
              break;
            end;
        end;
    for i := 0 to L - 1 do
        arry[i].Position := arry_backup_pos[i];
    DisposeObject(Space_);

    j := 0;
    FBlockBuffer[SpaceHnd[0]].Prev := -1;
    while j < length(SpaceHnd) do
      begin
        if j > 0 then
          begin
            FBlockBuffer[SpaceHnd[j - 1]].Next := SpaceHnd[j];
            FBlockBuffer[SpaceHnd[j]].Prev := SpaceHnd[j - 1];
          end;
        inc(j);
      end;
    FBlockBuffer[SpaceHnd[j - 1]].Next := -1;

    inc(FState.WriteNum);
    inc(FState.WriteSize, arry_Size);

    FFreeSpaceIndexProbe := FBlockCount;
    i := FBlockBuffer[SpaceHnd[j - 1]].ID + 1;
    while i < FBlockCount do
      with FBlockBuffer[i] do
        begin
          if UsedSpace = 0 then
            begin
              FFreeSpaceIndexProbe := i;
              break;
            end
          else
              inc(i);
        end;
  finally
      System.FreeMemory(SwapBuff_);
  end;
end;

function TZDB2_Core_Space.Write_Combine_Stream(const arry: TStream_Array; var ID: Integer): Boolean;
var
  SpaceHnd: TZDB2_BlockHandle;
begin
  Result := Write_Combine_Stream(arry, SpaceHnd);
  if Result then
      ID := SpaceHnd[0];
  SetLength(SpaceHnd, 0);
end;

function TZDB2_Core_Space.ReadStream(Stream_: TCore_Stream; SpaceHnd: TZDB2_BlockHandle): Boolean;
var
  i: Integer;
  Siz_: Int64;
  SwapBuff_: Pointer;
  bak_pos: Int64;
begin
  Result := False;

  if length(SpaceHnd) = 0 then
    begin
      ErrorInfo('ReadStream: SpaceHnd null error.');
      exit;
    end;

  bak_pos := Stream_.Position;

  i := 0;
  Siz_ := 0;
  while i < length(SpaceHnd) do
    with FBlockBuffer[SpaceHnd[i]] do
      begin
        inc(Siz_, UsedSpace);
        inc(i);
      end;

  if Siz_ = 0 then
      exit;

  i := 0;
  SwapBuff_ := System.GetMemory($FFFF);
  try
    while i < length(SpaceHnd) do
      with FBlockBuffer[SpaceHnd[i]] do
        begin
          if not ReadCacheBlock(SwapBuff_, ID) then
            begin
              if not umlFileSeek(FSpace_IOHnd^, Position) then
                begin
                  ErrorInfo('ReadStream: umlFileSeek error.');
                  exit;
                end;
              if not umlBlockRead(FSpace_IOHnd^, SwapBuff_^, UsedSpace) then
                begin
                  ErrorInfo('ReadStream: umlBlockRead error.');
                  exit;
                end;
              DoDecrypt(SwapBuff_, UsedSpace);
              if FUsedReadCache then
                  WriteCacheBlock(SwapBuff_, UsedSpace, ID, False);
            end;
          if Stream_.Write(SwapBuff_^, UsedSpace) <> UsedSpace then
            begin
              ErrorInfo('ReadStream: write error.');
              exit;
            end;
          inc(i);
        end;

    inc(FState.ReadNum);
    inc(FState.ReadSize, Siz_);
    Result := True;
    Stream_.Position := bak_pos;
  finally
      System.FreeMemory(SwapBuff_);
  end;
end;

function TZDB2_Core_Space.ReadStream(Stream_: TCore_Stream; ID: Integer): Boolean;
begin
  Result := ReadStream(Stream_, GetSpaceHnd(ID));
end;

function TZDB2_Core_Space.ReadData(buff: TZDB2_Mem; SpaceHnd: TZDB2_BlockHandle): Boolean;
var
  i: Integer;
  Siz_: Int64;
  p: Pointer;
  bak_pos: Int64;
begin
  Result := False;

  if buff = nil then
    begin
      ErrorInfo('ReadData: buff null error.');
      exit;
    end;

  if length(SpaceHnd) = 0 then
    begin
      ErrorInfo('ReadData: SpaceHnd null error.');
      exit;
    end;

  i := 0;
  Siz_ := 0;
  while i < length(SpaceHnd) do
    with FBlockBuffer[SpaceHnd[i]] do
      begin
        inc(Siz_, UsedSpace);
        inc(i);
      end;

  buff.Size := Siz_;

  if Siz_ = 0 then
      exit;

  bak_pos := buff.Position;

  i := 0;
  p := buff.Memory;
  while i < length(SpaceHnd) do
    with FBlockBuffer[SpaceHnd[i]] do
      begin
        if not ReadCacheBlock(p, ID) then
          begin
            if not umlFileSeek(FSpace_IOHnd^, Position) then
              begin
                ErrorInfo('ReadData: umlFileSeek error.');
                exit;
              end;
            if not umlBlockRead(FSpace_IOHnd^, p^, UsedSpace) then
              begin
                ErrorInfo('ReadData: umlBlockRead error.');
                exit;
              end;
            DoDecrypt(p, UsedSpace);
            if FUsedReadCache then
                WriteCacheBlock(p, UsedSpace, ID, False);
          end;
        p := GetOffset(p, UsedSpace);
        inc(i);
      end;

  inc(FState.ReadNum);
  inc(FState.ReadSize, Siz_);
  Result := True;
  buff.Position := bak_pos;
end;

function TZDB2_Core_Space.ReadData(buff: TZDB2_Mem; ID: Integer): Boolean;
begin
  Result := ReadData(buff, GetSpaceHnd(ID));
end;

function TZDB2_Core_Space.Compute_Data_Position(SpaceHnd: TZDB2_BlockHandle; const Pos_: Int64; var BlockID_: Integer; var BlockPos_: Int64): Boolean;
var
  L, i, ID: Integer;
  cp: Int64;
begin
  Result := False;
  if (Pos_ < 0) then
      exit;
  cp := 0;
  L := length(SpaceHnd);

  for i := 0 to L - 1 do
    begin
      ID := SpaceHnd[i];
      if (Pos_ >= cp) and (Pos_ <= cp + FBlockBuffer[ID].UsedSpace) then
        begin
          BlockPos_ := Pos_ - cp;
          BlockID_ := ID;
          Result := True;
          exit;
        end;
      inc(cp, FBlockBuffer[ID].UsedSpace);
    end;
end;

function TZDB2_Core_Space.Compute_Data_Range(SpaceHnd: TZDB2_BlockHandle; const Pos_, Size_: Int64; var Range_Space: TZDB2_ID_List; var BeginBlockPos_, EndBlockPos_: Int64): Boolean;
var
  L, i, j, ID: Integer;
  cp: Int64;
  ePos: Int64;
begin
  Result := False;
  if (Pos_ < 0) or (Size_ < 0) then
      exit;
  Range_Space.Clear;
  BeginBlockPos_ := 0;
  EndBlockPos_ := 0;
  cp := 0;
  ePos := Pos_ + Size_;
  L := length(SpaceHnd);

  for i := 0 to L - 1 do
    begin
      ID := SpaceHnd[i];
      if (Pos_ >= cp) and (Pos_ <= cp + FBlockBuffer[ID].UsedSpace) then
        begin
          BeginBlockPos_ := Pos_ - cp;
          for j := i to L - 1 do
            begin
              ID := SpaceHnd[j];
              Range_Space.Add(ID);
              if (ePos >= cp) and (ePos <= cp + FBlockBuffer[ID].UsedSpace) then
                begin
                  EndBlockPos_ := ePos - cp;
                  Result := True;
                  exit;
                end;
              inc(cp, FBlockBuffer[ID].UsedSpace);
            end;
          EndBlockPos_ := FBlockBuffer[SpaceHnd[L - 1]].UsedSpace;
          Result := True;
          exit;
        end;
      inc(cp, FBlockBuffer[ID].UsedSpace);
    end;
end;

function TZDB2_Core_Space.Read_Position(Stream_: TCore_Stream; SpaceHnd: TZDB2_BlockHandle; Begin_Position, Read_Size: Int64): Int64;
var
  Range_Space: TZDB2_ID_List;
  BeginBlockPos_, EndBlockPos_: Int64;
  i: Integer;
  Siz_: Int64;
  SwapBuff_: Pointer;
  bak_: Int64;
begin
  Result := 0;

  if Stream_ = nil then
    begin
      ErrorInfo('Read_Position: stream null error.');
      exit;
    end;

  if Read_Size <= 0 then
      exit;

  if length(SpaceHnd) = 0 then
    begin
      ErrorInfo('Read_Position: SpaceHnd null error.');
      exit;
    end;

  Range_Space := TZDB2_ID_List.Create;
  if Compute_Data_Range(SpaceHnd, Begin_Position, Read_Size, Range_Space, BeginBlockPos_, EndBlockPos_) then
    begin
      bak_ := Stream_.Position;
      { Reuse the space's one block buffer: this call used to allocate and free 64KB
        per read, which is the single largest cost of reading a 56 byte row header
        (a table open does one such read per row). }
      if FRead_Swap_Buff = nil then
          FRead_Swap_Buff := System.GetMemory($FFFF);
      SwapBuff_ := FRead_Swap_Buff;
      try
        if Range_Space.Count > 1 then
          begin
            with FBlockBuffer[Range_Space.First] do
              begin
                if not ReadCacheBlock(SwapBuff_, ID) then
                  begin
                    if not umlFileSeek(FSpace_IOHnd^, Position) then
                      begin
                        ErrorInfo('Read_Position: umlFileSeek error.');
                        exit;
                      end;
                    if not umlBlockRead(FSpace_IOHnd^, SwapBuff_^, UsedSpace) then
                      begin
                        ErrorInfo('Read_Position: umlBlockRead error.');
                        exit;
                      end;
                    DoDecrypt(SwapBuff_, UsedSpace);
                    if FUsedReadCache then
                        WriteCacheBlock(SwapBuff_, UsedSpace, ID, False);
                  end;
                if Stream_.Write(GetOffset(SwapBuff_, BeginBlockPos_)^, UsedSpace - BeginBlockPos_) <> UsedSpace - BeginBlockPos_ then
                  begin
                    ErrorInfo('Read_Position: write error.');
                    exit;
                  end;
                inc(Result, UsedSpace - BeginBlockPos_);
              end;

            i := 1;
            while i < Range_Space.Count - 1 do
              with FBlockBuffer[Range_Space[i]] do
                begin
                  if not ReadCacheBlock(SwapBuff_, ID) then
                    begin
                      if not umlFileSeek(FSpace_IOHnd^, Position) then
                        begin
                          ErrorInfo('Read_Position: umlFileSeek error.');
                          exit;
                        end;
                      if not umlBlockRead(FSpace_IOHnd^, SwapBuff_^, UsedSpace) then
                        begin
                          ErrorInfo('Read_Position: umlBlockRead error.');
                          exit;
                        end;
                      DoDecrypt(SwapBuff_, UsedSpace);
                      if FUsedReadCache then
                          WriteCacheBlock(SwapBuff_, UsedSpace, ID, False);
                    end;
                  if Stream_.Write(SwapBuff_^, UsedSpace) <> UsedSpace then
                    begin
                      ErrorInfo('Read_Position: write error.');
                      exit;
                    end;
                  inc(Result, UsedSpace);
                  inc(i);
                end;

            with FBlockBuffer[Range_Space.Last] do
              begin
                if not ReadCacheBlock(SwapBuff_, ID) then
                  begin
                    if not umlFileSeek(FSpace_IOHnd^, Position) then
                      begin
                        ErrorInfo('Read_Position: umlFileSeek error.');
                        exit;
                      end;
                    if not umlBlockRead(FSpace_IOHnd^, SwapBuff_^, UsedSpace) then
                      begin
                        ErrorInfo('Read_Position: umlBlockRead error.');
                        exit;
                      end;
                    DoDecrypt(SwapBuff_, UsedSpace);
                    if FUsedReadCache then
                        WriteCacheBlock(SwapBuff_, UsedSpace, ID, False);
                  end;
                if Stream_.Write(SwapBuff_^, EndBlockPos_) <> EndBlockPos_ then
                  begin
                    ErrorInfo('Read_Position: write error.');
                    exit;
                  end;
                inc(Result, EndBlockPos_);
              end;
          end
        else if Range_Space.Count > 0 then
          begin
            with FBlockBuffer[Range_Space.First] do
              begin
                if not ReadCacheBlock(SwapBuff_, ID) then
                  begin
                    if not umlFileSeek(FSpace_IOHnd^, Position) then
                      begin
                        ErrorInfo('Read_Position: umlFileSeek error.');
                        exit;
                      end;
                    if not umlBlockRead(FSpace_IOHnd^, SwapBuff_^, UsedSpace) then
                      begin
                        ErrorInfo('Read_Position: umlBlockRead error.');
                        exit;
                      end;
                    DoDecrypt(SwapBuff_, UsedSpace);
                    if FUsedReadCache then
                        WriteCacheBlock(SwapBuff_, UsedSpace, ID, False);
                  end;
                if Stream_.Write(GetOffset(SwapBuff_, BeginBlockPos_)^, EndBlockPos_ - BeginBlockPos_) <> EndBlockPos_ - BeginBlockPos_ then
                  begin
                    ErrorInfo('Read_Position: write error.');
                    exit;
                  end;
                inc(Result, EndBlockPos_ - BeginBlockPos_);
              end;
          end
        else
          begin
            ErrorInfo('Read_Position: SearchDataRange return Range_Space is NULL.');
            exit;
          end;

        inc(FState.ReadNum);
        inc(FState.ReadSize, Result);
        Stream_.Position := bak_;
      finally
        { The buffer belongs to the space, not to this call. }
        DisposeObject(Range_Space);
      end;
    end
  else
      DisposeObject(Range_Space);
end;

function TZDB2_Core_Space.Read_Position(Stream_: TCore_Stream; ID: Integer; Begin_Position, Read_Size: Int64): Int64;
begin
  Result := Read_Position(Stream_, GetSpaceHnd(ID), Begin_Position, Read_Size);
end;

function TZDB2_Core_Space.ComputeMD5(SpaceHnd: TZDB2_BlockHandle; var MD5: TMD5): Boolean;
var
  i: Integer;
  Siz_: Int64;
  SwapBuff_: Pointer;
  MD5_Tool: TMD5_Tool;
begin
  Result := False;

  if length(SpaceHnd) = 0 then
    begin
      ErrorInfo('ReadStream: SpaceHnd null error.');
      exit;
    end;

  i := 0;
  Siz_ := 0;
  while i < length(SpaceHnd) do
    with FBlockBuffer[SpaceHnd[i]] do
      begin
        inc(Siz_, UsedSpace);
        inc(i);
      end;

  if Siz_ = 0 then
      exit;

  i := 0;
  MD5_Tool := TMD5_Tool.Create;
  SwapBuff_ := System.GetMemory($FFFF);
  try
    while i < length(SpaceHnd) do
      with FBlockBuffer[SpaceHnd[i]] do
        begin
          if not ReadCacheBlock(SwapBuff_, ID) then
            begin
              if not umlFileSeek(FSpace_IOHnd^, Position) then
                begin
                  ErrorInfo('ComputeMD5: umlFileSeek error.');
                  exit;
                end;
              if not umlBlockRead(FSpace_IOHnd^, SwapBuff_^, UsedSpace) then
                begin
                  ErrorInfo('ComputeMD5: umlBlockRead error.');
                  exit;
                end;
              DoDecrypt(SwapBuff_, UsedSpace);
              if FUsedReadCache then
                  WriteCacheBlock(SwapBuff_, UsedSpace, ID, False);
            end;
          MD5_Tool.Update(SwapBuff_, UsedSpace);
          inc(i);
        end;

    MD5 := MD5_Tool.FinalizeMD5;
    inc(FState.ReadNum);
    inc(FState.ReadSize, Siz_);
    Result := True;
  finally
    System.FreeMemory(SwapBuff_);
    DisposeObject(MD5_Tool);
  end;
end;

function TZDB2_Core_Space.ComputeMD5(ID: Integer; var MD5: TMD5): Boolean;
begin
  Result := ComputeMD5(GetSpaceHnd(ID), MD5);
end;

function TZDB2_Core_Space.RemoveData(SpaceHnd: TZDB2_BlockHandle; SafeClean_: Boolean): Boolean;
var
  i: Integer;
begin
  if FSpace_IOHnd^.IsOnlyRead then
    begin
      ErrorInfo('RemoveData: OnlyRead.');
      Result := False;
      exit;
    end;
  Result := (length(SpaceHnd) > 0) and Check(SpaceHnd[0]);
  i := 0;
  while i < length(SpaceHnd) do
    with FBlockBuffer[SpaceHnd[i]] do
      begin
        DeleteCache(ID);
        UsedSpace := 0;
        Prev := -1;
        Next := -1;

        if ID < FFreeSpaceIndexProbe then
            FFreeSpaceIndexProbe := ID;
        inc(FState.FreeSpace, Size);

        if SafeClean_ then
          begin
            Undo_Before_Write(Position, Size);
            if not umlFileSeek(FSpace_IOHnd^, Position) then
              begin
                ErrorInfo('RemoveData: umlFileSeek error.');
                exit;
              end;
            if not umlBlockWrite(FSpace_IOHnd^, ZDB2_NULL_Data, Size) then
              begin
                ErrorInfo('RemoveData: umlBlockWrite error.');
                exit;
              end;
          end;

        inc(i);
      end;
  Do_Modification;
end;

function TZDB2_Core_Space.RemoveData(ID: Integer; SafeClean_: Boolean): Boolean;
begin
  Result := RemoveData(GetSpaceHnd(ID), SafeClean_);
end;

function TZDB2_Core_Space.GetDataSize(SpaceHnd: TZDB2_BlockHandle): Int64;
var
  i: Integer;
begin
  Result := 0;
  i := 0;
  while i < length(SpaceHnd) do
    with FBlockBuffer[SpaceHnd[i]] do
      begin
        inc(Result, UsedSpace);
        inc(i);
      end;
end;

function TZDB2_Core_Space.GetDataSize(ID: Integer): Int64;
begin
  Result := GetDataSize(GetSpaceHnd(ID));
end;

function TZDB2_Core_Space.GetDataPhysics(SpaceHnd: TZDB2_BlockHandle): Int64;
var
  i: Integer;
begin
  Result := 0;
  i := 0;
  while i < length(SpaceHnd) do
    with FBlockBuffer[SpaceHnd[i]] do
      begin
        inc(Result, Size);
        inc(i);
      end;
end;

function TZDB2_Core_Space.GetDataPhysics(ID: Integer): Int64;
begin
  Result := GetDataPhysics(GetSpaceHnd(ID));
end;

function TZDB2_Core_Space.BuildTableID: TZDB2_BlockHandle;
var
  i, j: Integer;
  LBuff: array of Boolean;
  tmp: TZDB2_BlockHandle;
  L: TZDB2_ID_List;
begin
  SetLength(LBuff, FBlockCount);
  L := TZDB2_ID_List.Create;
  try
    for i := 0 to FBlockCount - 1 do
      if (not LBuff[i]) and (FBlockBuffer[i].UsedSpace > 0) then
        begin
          tmp := GetSpaceHnd(FBlockBuffer[i].ID);
          for j := 0 to length(tmp) - 1 do
              LBuff[tmp[j]] := True;
          L.Add(tmp[0]);
        end;
    SetLength(Result, L.Count);
    for i := 0 to L.Count - 1 do
        Result[i] := L[i];
  except
      SetLength(Result, 0);
  end;
  DisposeObject(L);
  SetLength(LBuff, 0);
end;

procedure TZDB2_Core_Space.Format_Space();
var
  i: Integer;
begin
  FillPtr(@FHeader.UserCustomHeader, SizeOf(TZDB2_UserCustomHeader), 0);
  for i := 0 to FBlockCount - 1 do
    begin
      FBlockBuffer[i].UsedSpace := 0;
      FBlockBuffer[i].Next := -1;
      FBlockBuffer[i].Prev := -1;
      FBlockBuffer[i].ID := i;
    end;
  Do_Modification;
end;

procedure TZDB2_Core_Space.DoProgress(Total_, current_: Integer);
begin
  if Assigned(FOnProgress) then
      FOnProgress(Total_, current_);
end;

class function TZDB2_Core_Space.Combine_Handle(hnd1, hnd2: TZDB2_BlockHandle): TZDB2_BlockHandle;
var
  i, j: Integer;
begin
  SetLength(Result, length(hnd1) + length(hnd2));
  j := 0;
  for i := low(hnd1) to high(hnd1) do
    begin
      Result[j] := hnd1[i];
      inc(j);
    end;
  for i := low(hnd2) to high(hnd2) do
    begin
      Result[j] := hnd2[i];
      inc(j);
    end;
end;

class function TZDB2_Core_Space.Combine_Handle(L1, L2: TZDB2_ID_List): TZDB2_BlockHandle;
var
  i, j: Integer;
begin
  SetLength(Result, L1.Count + L2.Count);
  j := 0;
  for i := 0 to L1.Count - 1 do
    begin
      Result[j] := L1[i];
      inc(j);
    end;
  for i := 0 to L2.Count - 1 do
    begin
      Result[j] := L2[i];
      inc(j);
    end;
end;

class function TZDB2_Core_Space.Get_Handle(Hnd: TZDB2_BlockHandle): TZDB2_BlockHandle;
var
  i: Integer;
begin
  SetLength(Result, length(Hnd));
  for i := low(Hnd) to high(Hnd) do
      Result[i] := Hnd[i];
end;

class function TZDB2_Core_Space.Get_Handle(L: TZDB2_ID_List): TZDB2_BlockHandle;
var
  i: Integer;
begin
  SetLength(Result, L.Count);
  for i := 0 to L.Count - 1 do
      Result[i] := L[i];
end;

class function TZDB2_Core_Space.Get_Handle(L: TZDB2_ID_Pool): TZDB2_BlockHandle;
begin
  SetLength(Result, L.num);
  if L.num > 0 then
    with L.Repeat_ do
      repeat
          Result[I__] := queue^.Data;
      until not Next;
end;

class procedure TZDB2_Core_Space.Test;
type
  TTest_ = record
    Data: TMS64;
    sMD5: TMD5;
    db1hnd, db2hnd: TZDB2_BlockHandle;
  end;

  PTest_ = ^TTest_;

  TTestList_ = TGenericsList<PTest_>;

var
  Cipher_: TZDB2_Cipher;
  TestArry: array [0 .. 5] of TTest_;
  testList: TTestList_;
  p: PTest_;
  hnd1, hnd2: TIOHnd;
  db1, db2: TZDB2_Core_Space;
  db1_place: TZDB2_Space_Planner;
  hnd1_1, hnd2_2: TIOHnd;
  db1_1, db2_2: TZDB2_Core_Space;
  i: Integer;
  db1_crc16: TZDB2_CRC16;
  db1Hnd_, db2Hnd_: TZDB2_BlockHandle;
begin
  Cipher_ := TZDB2_Cipher.Create(TCipherSecurity.csRijndael, 'hello world.', 1, False, True);

  testList := TTestList_.Create;

  InitIOHnd(hnd1);
  umlFileCreateAsMemory(hnd1);
  hnd1.Cache.UsedWriteCache := True;
  hnd1.Cache.UsedReadCache := True;

  InitIOHnd(hnd2);
  umlFileCreateAsMemory(hnd2);
  hnd2.Cache.UsedWriteCache := True;
  hnd2.Cache.UsedReadCache := True;

  db1 := TZDB2_Core_Space.Create(@hnd1);
  db1.AutoCloseIOHnd := True;
  db1.Cipher := Cipher_;
  db1_place := TZDB2_Space_Planner.Create(db1);

  db2 := TZDB2_Core_Space.Create(@hnd2);
  db2.Cipher := Cipher_;
  for i := 1 to 15 do
      db2.AppendSpace(1 * 1024 * 1024, 512);
  db2.AutoCloseIOHnd := True;

  for i := 0 to length(TestArry) - 1 do
    begin
      SetMT19937Seed(i);
      TestArry[i].Data := TMS64.Create;
      TestArry[i].Data.Size := 1024 * 16 + 1024 * 1024;
      MT19937Rand32(MaxInt, TestArry[i].Data.Memory, TestArry[i].Data.Size div 4);
      TestArry[i].sMD5 := umlStreamMD5(TestArry[i].Data);

      if db1_place.WriteStream(TestArry[i].Data, 1024, TestArry[i].db1hnd) then
          DoStatus('write TestArry[%d] ok', [i])
      else
          DoStatus('write TestArry[%d] failed', [i]);

      if db2.WriteStream(TestArry[i].Data, TestArry[i].db2hnd) then
          DoStatus('write TestArry[%d] ok', [i])
      else
          DoStatus('write TestArry[%d] failed', [i]);
      testList.Add(@TestArry[i]);
    end;

  db1_place.Flush;
  DisposeObject(db1_place);
  db1.Flush;

  db1Hnd_ := db1.BuildTableID;
  if length(db1Hnd_) = length(TestArry) then
    begin
      for i := 0 to length(TestArry) - 1 do
        begin
          if TestArry[i].db1hnd[0] = db1Hnd_[i] then
              DoStatus('BuildTableID verify successed!!', [])
          else
              DoStatus('BuildTableID verify error!!', []);
        end
    end
  else
      DoStatus('BuildTableID error!!', []);

  db2Hnd_ := db2.BuildTableID;
  if length(db2Hnd_) = length(TestArry) then
    begin
      for i := 0 to length(TestArry) - 1 do
        begin
          if TestArry[i].db2hnd[0] = db2Hnd_[i] then
              DoStatus('BuildTableID verify successed!!', [])
          else
              DoStatus('BuildTableID verify error!!', []);
        end
    end
  else
      DoStatus('BuildTableID error!!', []);

  db1_crc16 := TZDB2_CRC16.Create;
  db1_crc16.Build(db1);
  DisposeObject(db1_crc16);

  InitIOHnd(hnd1_1);
  umlFileCreateAsMemory(hnd1_1);
  if db1.OptimizedSpaceTo(hnd1_1) then
      DoStatus('optmized space test ok.')
  else
      DoStatus('optmized space test error.');
  db1_1 := TZDB2_Core_Space.Create(@hnd1_1);
  db1_1.Cipher := Cipher_;
  db1_1.AutoCloseIOHnd := True;
  db1_1.Open;

  InitIOHnd(hnd2_2);
  umlFileCreateAsMemory(hnd2_2);
  if db2.OptimizedSpaceTo(hnd2_2) then
      DoStatus('optmized space test ok.')
  else
      DoStatus('optmized space test error.');
  db2_2 := TZDB2_Core_Space.Create(@hnd2_2);
  db2_2.Cipher := Cipher_;
  db2_2.AutoCloseIOHnd := True;
  db2_2.Open;

  for i := 0 to testList.Count - 1 do
    begin
      p := testList[i];
      p^.Data.Clear;

      if db1.ReadStream(p^.Data, p^.db1hnd[0]) then
          DoStatus('read test ok')
      else
          DoStatus('read test failed');

      if umlCompareMD5(umlStreamMD5(p^.Data), p^.sMD5) then
          DoStatus('md5 verify ok')
      else
          DoStatus('md5 verify failed');

      if db1.RemoveData(p^.db1hnd, True) then
          DoStatus('remove test ok')
      else
          DoStatus('remove test failed');

      p^.Data.Clear;
      if db2.ReadStream(p^.Data, p^.db2hnd) then
          DoStatus('read test ok')
      else
          DoStatus('read test failed');

      if umlCompareMD5(umlStreamMD5(p^.Data), p^.sMD5) then
          DoStatus('md5 verify ok')
      else
          DoStatus('md5 verify failed');

      if db2.RemoveData(p^.db2hnd, True) then
          DoStatus('remove test ok')
      else
          DoStatus('remove test failed');
    end;

  for i := 0 to testList.Count - 1 do
    begin
      p := testList[i];
      p^.Data.Clear;
      if db1_1.ReadStream(p^.Data, p^.db1hnd) then
          DoStatus('read test ok')
      else
          DoStatus('read test failed');

      if umlCompareMD5(umlStreamMD5(p^.Data), p^.sMD5) then
          DoStatus('md5 verify ok')
      else
          DoStatus('md5 verify failed');

      if db1_1.RemoveData(p^.db1hnd, True) then
          DoStatus('remove test ok')
      else
          DoStatus('remove test failed');

      p^.Data.Clear;
      if db2_2.ReadStream(p^.Data, p^.db2hnd) then
          DoStatus('read test ok')
      else
          DoStatus('read test failed');

      if umlCompareMD5(umlStreamMD5(p^.Data), p^.sMD5) then
          DoStatus('md5 verify ok')
      else
          DoStatus('md5 verify failed');

      if db2_2.RemoveData(p^.db2hnd, True) then
          DoStatus('remove test ok')
      else
          DoStatus('remove test failed');
    end;

  DisposeObject([db1, db2, db1_1, db2_2]);
  for i := 0 to length(TestArry) - 1 do
    begin
      TestArry[i].Data.Free;
      SetLength(TestArry[i].db1hnd, 0);
      SetLength(TestArry[i].db2hnd, 0);
    end;
  DisposeObject(testList);
  DisposeObject(Cipher_);
end;

class procedure TZDB2_Core_Space.Test_Cache;
var
  sour: TMS64;
  hnd1: TIOHnd;
  space1: TZDB2_Core_Space;
  ID: Integer;
  id_buff: TZDB2_BlockHandle;
  tmp: TMS64;
begin
  sour := TMS64.Create;
  sour.Size := 1024 * 1024 * 2;
  MT19937Rand32(MaxInt, sour.Memory, sour.Size div 4);

  DoStatus('sour md5:%s', [umlMD5ToStr(sour.ToMD5).Text]);

  InitIOHnd(hnd1);
  umlFileCreateAsMemory(hnd1);

  space1 := TZDB2_Core_Space.Create(@hnd1);
  space1.AutoCloseIOHnd := True;
  space1.MaxCacheMemory := 1024 * 1024;
  space1.BuildSpace(8 * 1024 * 1024, 1536);
  space1.WriteStream(sour, id_buff);
  space1.FlushCache;

  tmp := TMS64.Create;
  space1.ReadStream(tmp, id_buff);
  DoStatus('read md5:%s', [umlMD5ToStr(tmp.ToMD5).Text]);

  DisposeObject(space1);
  SetLength(id_buff, 0);
end;

class procedure TZDB2_Core_Space.Test_Read_Position;
var
  Cipher_: TZDB2_Cipher;
  Hnd: TIOHnd;
  db: TZDB2_Core_Space;

  procedure Do_Test_Rand_Read();
  var
    m64, tmp: TMS64;
    ID: Integer;
    i: Integer;
    bPos, siz: Int64;
  begin
    m64 := TMS64.Create;
    m64.Size := umlRR(1024, 128 * 1024);
    TMT19937.Rand32(MaxInt, m64.Memory, m64.Size shr 2);

    if db.WriteStream(m64, ID) then
      begin
        for i := 1 to 100 do
          begin
            bPos := umlRR(0, m64.Size - 8192);
            siz := umlRR(1, 8192);
            if (bPos > 0) and (siz > 0) then
              begin
                tmp := TMS64.CustomCreate(8192);
                if db.Read_Position(tmp, ID, bPos, siz) <> siz then
                  begin
                    DoStatus('test read position failed!');
                  end
                else if not CompareMemory(tmp.Memory, m64.PosAsPtr(bPos), tmp.Size) then
                    DoStatus('test read position Data failed!');
                DisposeObject(tmp);
              end;
          end;
      end;

    DisposeObject(m64);
  end;

  procedure Do_Run_Test();
  var
    i: Integer;
  begin
    for i := 1 to 1000 do
        Do_Test_Rand_Read();
  end;

begin
  Cipher_ := TZDB2_Cipher.Create(TCipherSecurity.csAES128, 'hello world.', 1, False, True);
  InitIOHnd(Hnd);
  umlFileCreateAsMemory(Hnd);
  Hnd.Cache.UsedWriteCache := True;
  Hnd.Cache.UsedReadCache := True;

  db := TZDB2_Core_Space.Create(@Hnd);
  db.Cipher := Cipher_;
  db.AutoCloseIOHnd := True;
  db.Mode := smBigData;
  db.Fast_BuildSpace(1024 * 1024 * 500, 999);
  db.Save();

  Do_Run_Test();

  DisposeObject(db);
  DisposeObject(Cipher_);
end;

class procedure TZDB2_Core_Space.Test_Write_Combine();
var
  origin_mem: TMem64;
  Cipher_: TZDB2_Cipher;
  Hnd: TIOHnd;
  db: TZDB2_Core_Space;

  procedure Do_Test_Write_From_origin_1;
  var
    passed: Integer;
    arry_num: Integer;
    arry: TMS64_Array;
    i: Integer;
    bPos, p, p_siz, total: Int64;
    ID: Integer;
    tmp: TMS64;
  begin
    for passed := 1 to 100 do
      begin
        arry_num := umlRR(10, 100);
        SetLength(arry, arry_num);
        bPos := umlRR(0, 32 * 1024 * 1024);
        p := bPos;
        total := 0;
        for i := 0 to arry_num - 1 do
          begin
            arry[i] := TMS64.Create;
            p_siz := umlRR(1536, 16384);
            arry[i].Mapping(origin_mem.PosAsPtr(p), p_siz);
            inc(p, p_siz);
            inc(total, p_siz);
          end;

        if not db.Write_Combine_Memory(arry, ID) then
            DoStatus('Test Write_Combine_Memory failed!')
        else
          begin
            tmp := TMS64.CustomCreate(1024 * 1024);
            if db.ReadStream(tmp, ID) then
              begin
                if not CompareMemory(origin_mem.PosAsPtr(bPos), tmp.Memory, tmp.Size) then
                  begin
                    DoStatus('Test Write_Combine_Memory data error!')
                  end;
              end
            else
              begin
                DoStatus('Test Write_Combine_Memory read failed!');
              end;
            DisposeObject(tmp);
            db.RemoveData(ID, False);
          end;

        for i := 0 to arry_num - 1 do
          begin
            DisposeObjectAndNil(arry[i]);
          end;
      end;
  end;

  procedure Do_Test_Write_From_origin_2;
  var
    passed: Integer;
    arry_num: Integer;
    arry: TMem64_Array;
    i: Integer;
    bPos, p, p_siz, total: Int64;
    ID: Integer;
    tmp: TMem64;
  begin
    for passed := 1 to 100 do
      begin
        arry_num := umlRR(10, 100);
        SetLength(arry, arry_num);
        bPos := umlRR(0, 32 * 1024 * 1024);
        p := bPos;
        total := 0;
        for i := 0 to arry_num - 1 do
          begin
            arry[i] := TMem64.Create;
            p_siz := umlRR(1536, 16384);
            arry[i].Mapping(origin_mem.PosAsPtr(p), p_siz);
            inc(p, p_siz);
            inc(total, p_siz);
          end;

        if not db.Write_Combine_Memory(arry, ID) then
            DoStatus('Test Write_Combine_Memory failed!')
        else
          begin
            tmp := TMem64.CustomCreate(1024 * 1024);
            if db.ReadData(tmp, ID) then
              begin
                if not CompareMemory(origin_mem.PosAsPtr(bPos), tmp.Memory, tmp.Size) then
                  begin
                    DoStatus('Test Write_Combine_Memory data error!')
                  end;
              end
            else
              begin
                DoStatus('Test Write_Combine_Memory read failed!');
              end;
            DisposeObject(tmp);
            db.RemoveData(ID, False);
          end;

        for i := 0 to arry_num - 1 do
          begin
            DisposeObjectAndNil(arry[i]);
          end;
      end;
  end;

  procedure Do_Test_Write_From_origin_3;
  var
    passed: Integer;
    arry_num: Integer;
    arry: TStream_Array;
    i: Integer;
    bPos, p, p_siz, total: Int64;
    ID: Integer;
    tmp: TMS64;
  begin
    for passed := 1 to 100 do
      begin
        arry_num := umlRR(10, 100);
        SetLength(arry, arry_num);
        bPos := umlRR(0, 32 * 1024 * 1024);
        p := bPos;
        total := 0;
        for i := 0 to arry_num - 1 do
          begin
            arry[i] := TMS64.Create;
            p_siz := umlRR(1536, 16384);
            TMS64(arry[i]).Mapping(origin_mem.PosAsPtr(p), p_siz);
            inc(p, p_siz);
            inc(total, p_siz);
          end;

        if not db.Write_Combine_Stream(arry, ID) then
            DoStatus('Test Write_Combine_Stream failed!')
        else
          begin
            tmp := TMS64.CustomCreate(1024 * 1024);
            if db.ReadStream(tmp, ID) then
              begin
                if not CompareMemory(origin_mem.PosAsPtr(bPos), tmp.Memory, tmp.Size) then
                  begin
                    DoStatus('Test Write_Combine_Memory data error!')
                  end;
              end
            else
              begin
                DoStatus('Test Write_Combine_Memory read failed!');
              end;
            DisposeObject(tmp);
            db.RemoveData(ID, False);
          end;

        for i := 0 to arry_num - 1 do
          begin
            DisposeObjectAndNil(arry[i]);
          end;
      end;
  end;

begin
  origin_mem := TMem64.Create;
  origin_mem.Size := 64 * 1024 * 1024;
  TMT19937.Rand32(MaxInt, origin_mem.Memory, origin_mem.Size shr 2);

  Cipher_ := TZDB2_Cipher.Create(TCipherSecurity.csAES128, 'hello world.', 1, False, True);
  InitIOHnd(Hnd);
  umlFileCreateAsMemory(Hnd);
  Hnd.Cache.UsedWriteCache := True;
  Hnd.Cache.UsedReadCache := True;

  db := TZDB2_Core_Space.Create(@Hnd);
  db.Cipher := Cipher_;
  db.AutoCloseIOHnd := True;
  db.Mode := smBigData;
  db.Fast_BuildSpace(1024 * 1024 * 500, 999);
  db.Save();

  Do_Test_Write_From_origin_1();
  Do_Test_Write_From_origin_2();
  Do_Test_Write_From_origin_3();

  DisposeObject(db);
  DisposeObject(Cipher_);

  DisposeObject(origin_mem);
end;

{$Region 'engine deferred free'}

procedure ZDB2_Delay_Free_Object(Obj: TCore_Object; Delay_MS_: Integer);
begin
  if Obj = nil then
      exit;
  { The queue belongs to Z.Notify and the drain is started by the engine, not by
    this kernel: a GUI host pumps its own main loop, and a headless host gets the
    engine's drain thread (see TZDB2_Th_Engine.Create). This unit only posts, so
    linking the raw space layer costs no scheduler thread. }
  if Delay_MS_ < 0 then
      Delay_MS_ := 0;
  DelayFreeObj(Delay_MS_ / 1000, Obj);
end;

{$EndRegion 'engine deferred free'}

{$Region 'timer resolution'}

{$IFDEF MSWINDOWS}
var
  ZDB2_Timer_Resolution_Ref: Integer = 0;
{$ENDIF MSWINDOWS}

procedure ZDB2_Timer_Resolution_Acquire;
begin
{$IFDEF MSWINDOWS}
  if SysUtils.GetEnvironmentVariable('ZDB2_NO_TIMER_RESOLUTION') = '1' then
      exit;
  if AtomInc(ZDB2_Timer_Resolution_Ref) = 1 then
      timeBeginPeriod(1);
{$ENDIF MSWINDOWS}
end;

procedure ZDB2_Timer_Resolution_Release;
begin
{$IFDEF MSWINDOWS}
  if ZDB2_Timer_Resolution_Ref <= 0 then
      exit;
  if AtomDec(ZDB2_Timer_Resolution_Ref) = 0 then
      timeEndPeriod(1);
{$ENDIF MSWINDOWS}
end;

{$EndRegion 'timer resolution'}

initialization

FillPtr(@ZDB2_NULL_Data, $FFFF, 0);

finalization

end.

