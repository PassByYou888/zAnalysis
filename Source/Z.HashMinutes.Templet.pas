{ ****************************************************************************** }
{ * Generic Minutes hash Library                                               * }
{ ****************************************************************************** }
unit Z.HashMinutes.Templet;

{$DEFINE FPC_DELPHI_MODE}
{$I Z.Define.inc}

interface

uses SysUtils, DateUtils,
{$IFDEF FPC}
  Z.FPC.GenericList,
{$ENDIF FPC}
  Z.Core,
  Z.Status, Z.PascalStrings, Z.UPascalStrings, Z.UnicodeMixedLib, Z.ListEngine, Z.Geometry2D;

type
  // T_: only be a unique value, such as pointer or object, if using constant or variable T_ not be able to match search successfully.
  // TMinutes_Buffer_Pool is Thread safe
  TMinutes_Buffer_Pool<T_> = class(TBig_Hash_Pair_Pool < TDateTime, TBig_Hash_Pair_Pool < T_, TObject >> )
  public type
    TMK = record // minute key tool
      data: array [0 .. 4] of Word;
      procedure Init(T_: TDateTime);
      function ToHash: THash;
      function Compare(var key: TMK): Boolean;
      function To_Span_Time: TDateTime;
    end;

    TTime_Hash_Pool = TBig_Hash_Pair_Pool<T_, TObject>;

    TTime_Hash_Pool__ = class(TTime_Hash_Pool)
    private
      Span_Time: TDateTime;
    end;

    TTime_List = TBigList<T_>;
    TTime_Data_L_ = TBigList<TTime_Hash_Pool>;
    TDateTime_L = TBigList<TDateTime>;

    TTime_Data_L = class(TTime_Data_L_)
    public
      Span_Time_L: TDateTime_L;
      constructor Create;
      destructor Destroy; override;
    end;

    TTime_Data_Pool = TBig_Hash_Pair_Pool<T_, TTime_Data_L>;

    TSearch_Filter_C = function(var data: T_): Boolean;
    TSearch_Filter_M = function(var data: T_): Boolean of object;
{$IFDEF FPC}
    TSearch_Filter_P = function(var data: T_): Boolean is nested;
{$ELSE FPC}
    TSearch_Filter_P = reference to function(var data: T_): Boolean;
{$ENDIF FPC}
  private
    FCritical: TCritical;
    FTime_Data_Pool: TTime_Data_Pool;
    FLevel_2_Hash_Size: Integer;
    procedure Do_Time_Data_Pool_Free(var key: T_; var Value: TTime_Data_L);
    function Get_Or_Create_Pool(const Key_: TDateTime): TTime_Hash_Pool;
    function Get_Pool(const Key_: TDateTime): TTime_Hash_Pool;
    procedure Do_Remove_DT_Obj(DT: TDateTime; Value: T_);
  public
    property Critical: TCritical read FCritical;
    property Time_Data_Pool: TTime_Data_Pool read FTime_Data_Pool;
    property Level_2_Hash_Size: Integer read FLevel_2_Hash_Size write FLevel_2_Hash_Size;
    constructor Create(const HashSize_: Integer);
    destructor Destroy; override;
    procedure Clear;
    function Get_Key_Hash(const Key_: TDateTime): THash; override;
    function Compare_Key(const Key_1, Key_2: TDateTime): Boolean; override;
    procedure DoFree(var key: TDateTime; var Value: TTime_Hash_Pool); override;
    procedure Add_Span(const bDT_, eDT_: TDateTime; Value: T_); overload;
    procedure Add_Span(L_: Boolean; DT: TDateTime; Value: T_); overload;
    procedure Add_Span(DT: TDateTime; Value: T_); overload;
    procedure Remove_Span(Value: T_);
    function Get_Span_Num(Value: T_): Int64;
    procedure Sort_By_Span;
    function Search_Span(const bDT_, eDT_: TDateTime): TTime_List; overload;
    function Search_Span(DT: TDateTime): TTime_List; overload;
    function Search_Span_And_Filter_C(const bDT_, eDT_: TDateTime; OnFilter: TSearch_Filter_C): TTime_List;
    function Search_Span_And_Filter_M(const bDT_, eDT_: TDateTime; OnFilter: TSearch_Filter_M): TTime_List;
    function Search_Span_And_Filter_P(const bDT_, eDT_: TDateTime; OnFilter: TSearch_Filter_P): TTime_List;
    function Total: NativeInt; // user instance num
    function Buffered_Time_Num: NativeInt;
  end;

procedure Test_TMinutes_Buffer_Pool;

implementation

procedure TMinutes_Buffer_Pool<T_>.TMK.Init(T_: TDateTime);
var
  Sec, MSec: Word;
begin
  DecodeDate(T_, data[0], data[1], data[2]);
  DecodeTime(T_, data[3], data[4], Sec, MSec);
end;

function TMinutes_Buffer_Pool<T_>.TMK.ToHash: THash;
begin
  Result := Get_CRC32(@data[0], 10);
end;

function TMinutes_Buffer_Pool<T_>.TMK.Compare(var key: TMK): Boolean;
begin
  Result := CompareMemory(@data[0], @key.data[0], 10);
end;

function TMinutes_Buffer_Pool<T_>.TMK.To_Span_Time: TDateTime;
begin
  Result := EncodeDateTime(data[0], data[1], data[2], data[3], data[4], 0, 0);
end;

constructor TMinutes_Buffer_Pool<T_>.TTime_Data_L.Create;
begin
  inherited Create;
  Span_Time_L := TDateTime_L.Create;
end;

destructor TMinutes_Buffer_Pool<T_>.TTime_Data_L.Destroy;
begin
  DisposeObject(Span_Time_L);
  inherited Destroy;
end;

procedure TMinutes_Buffer_Pool<T_>.Do_Time_Data_Pool_Free(var key: T_; var Value: TTime_Data_L);
begin
  DisposeObjectAndNil(Value);
end;

function TMinutes_Buffer_Pool<T_>.Get_Or_Create_Pool(const Key_: TDateTime): TTime_Hash_Pool;
var
  k: TMK;
begin
  Result := Key_Value[Key_];
  if Result = nil then
    begin
      Result := TTime_Hash_Pool__.Create(FLevel_2_Hash_Size, Self);
      Add(Key_, Result, False);
      k.Init(Key_);
      TTime_Hash_Pool__(Result).Span_Time := k.To_Span_Time;
    end;
end;

function TMinutes_Buffer_Pool<T_>.Get_Pool(const Key_: TDateTime): TTime_Hash_Pool;
begin
  Result := Key_Value[Key_];
end;

procedure TMinutes_Buffer_Pool<T_>.Do_Remove_DT_Obj(DT: TDateTime; Value: T_);
var
  obj: TTime_Hash_Pool;
begin
  obj := Get_Key_Value(DT);
  if obj = nil then
    begin
      Delete(DT);
      exit;
    end;
  obj.Critical__.Lock;
  obj.Delete(Value);
  obj.Critical__.UnLock;
  if obj.Num <= 0 then
      Delete(DT);
end;

constructor TMinutes_Buffer_Pool<T_>.Create(const HashSize_: Integer);
begin
  inherited Create(HashSize_, nil);
  FCritical := TCritical.Create(ClassName + '.Critical');
  FTime_Data_Pool := TTime_Data_Pool.Create(HashSize_, nil);
  FTime_Data_Pool.OnFree := Do_Time_Data_Pool_Free;
  FLevel_2_Hash_Size := $FF;
end;

destructor TMinutes_Buffer_Pool<T_>.Destroy;
begin
  DisposeObject(FTime_Data_Pool);
  DisposeObjectAndNil(FCritical);
  inherited Destroy;
end;

procedure TMinutes_Buffer_Pool<T_>.Clear;
begin
  FCritical.Lock;
  try
    FTime_Data_Pool.Clear;
    inherited Clear;
  finally
      FCritical.UnLock;
  end;
end;

function TMinutes_Buffer_Pool<T_>.Get_Key_Hash(const Key_: TDateTime): THash;
var
  k: TMK;
begin
  k.Init(Key_);
  Result := k.ToHash;
end;

function TMinutes_Buffer_Pool<T_>.Compare_Key(const Key_1, Key_2: TDateTime): Boolean;
var
  k1, k2: TMK;
begin
  k1.Init(Key_1);
  k2.Init(Key_2);
  Result := k1.Compare(k2);
end;

procedure TMinutes_Buffer_Pool<T_>.DoFree(var key: TDateTime; var Value: TTime_Hash_Pool);
begin
  DisposeObjectAndNil(Value);
  inherited DoFree(key, Value);
end;

procedure TMinutes_Buffer_Pool<T_>.Add_Span(const bDT_, eDT_: TDateTime; Value: T_);
var
  bDT, eDT: TDateTime;
  tmp: TDateTime;
begin
  bDT := bDT_;
  eDT := eDT_;
  if CompareDateTime(bDT, eDT) > 0 then
      TSwap<TDateTime>.Do_(bDT, eDT);

  tmp := bDT;
  Add_Span(True, tmp, Value);
  tmp := IncMinute(tmp);
  while CompareDateTime(tmp, eDT) <= 0 do
    begin
      Add_Span(True, tmp, Value);
      tmp := IncMinute(tmp);
    end;
end;

procedure TMinutes_Buffer_Pool<T_>.Add_Span(L_: Boolean; DT: TDateTime; Value: T_);
var
  obj: TTime_Hash_Pool;
  obj2: TTime_Data_L;
begin
  if L_ then
      FCritical.Lock;
  try
      obj := Get_Or_Create_Pool(DT);
  finally
    if L_ then
        FCritical.UnLock;
  end;

  obj.Critical__.Lock;
  try
    if not obj.Exists_Key(Value) then
      begin
        obj.Add(Value, Self, False);
        obj2 := FTime_Data_Pool.Key_Value[Value];
        if obj2 = nil then
          begin
            obj2 := TTime_Data_L.Create;
            FTime_Data_Pool.Add(Value, obj2, False);
          end;
        obj2.Span_Time_L.Add(DT);
        obj2.Add(obj);
      end;
  finally
      obj.Critical__.UnLock;
  end;
end;

procedure TMinutes_Buffer_Pool<T_>.Add_Span(DT: TDateTime; Value: T_);
begin
  Add_Span(True, DT, Value);
end;

procedure TMinutes_Buffer_Pool<T_>.Remove_Span(Value: T_);
var
  obj2: TTime_Data_L;
begin
  FCritical.Lock;
  try
    obj2 := FTime_Data_Pool.Key_Value[Value];
    if obj2 = nil then
      begin
        if Num > 0 then
          with repeat_ do
            repeat
              queue^.data^.data.Second.Critical__.Lock;
              queue^.data^.data.Second.Delete(Value);
              queue^.data^.data.Second.Critical__.UnLock;
            until not Next;
      end
    else
      begin
        // remove queue
        if obj2.Num > 0 then
          begin
            with obj2.repeat_ do
              repeat
                queue^.data.Critical__.Lock;
                queue^.data.Delete(Value);
                queue^.data.Critical__.UnLock;
                if queue^.data.Num <= 0 then
                  begin
                    queue^.data.Clear;
                    Discard;
                  end;
              until not Next;
          end;
        // remove primary key
        if obj2.Span_Time_L.Num > 0 then
          with obj2.Span_Time_L.repeat_ do
            repeat
                Do_Remove_DT_Obj(queue^.data, Value);
            until not Next;
        // remove link
        FTime_Data_Pool.Delete(Value);
      end;
  finally
      FCritical.UnLock;
  end;
end;

function TMinutes_Buffer_Pool<T_>.Get_Span_Num(Value: T_): Int64;
var
  obj2: TTime_Data_L;
begin
  Result := 0;
  FCritical.Lock;
  try
    obj2 := FTime_Data_Pool.Key_Value[Value];
    if obj2 <> nil then
        Result := obj2.Num
    else
        Result := 0;
  finally
      FCritical.UnLock;
  end;
end;

procedure TMinutes_Buffer_Pool<T_>.Sort_By_Span;
{$IFDEF FPC}
  function Do_Run_FPC_Sort_(var L, R: TTime_Hash_Pool): Integer;
  begin
    Result := CompareDateTime(TTime_Hash_Pool__(L).Span_Time, TTime_Hash_Pool__(R).Span_Time);
  end;
{$ENDIF FPC}


begin
  FCritical.Lock;
  try
{$IFDEF FPC}
    Sort_Value_P(Do_Run_FPC_Sort_);
{$ELSE FPC}
    Sort_Value_P(function(var L, R: TTime_Hash_Pool): Integer
      begin
        Result := CompareDateTime(TTime_Hash_Pool__(L).Span_Time, TTime_Hash_Pool__(R).Span_Time);
      end);
{$ENDIF FPC}
  finally
      FCritical.UnLock;
  end;
end;

function TMinutes_Buffer_Pool<T_>.Search_Span(const bDT_, eDT_: TDateTime): TTime_List;
var
  bDT, eDT: TDateTime;
  tmp: TDateTime;
  obj: TTime_Hash_Pool;
  swap_obj: TTime_Hash_Pool;
begin
  bDT := bDT_;
  eDT := eDT_;
  if CompareDateTime(bDT, eDT) > 0 then
      TSwap<TDateTime>.Do_(bDT, eDT);

  Result := TTime_List.Create;
  swap_obj := TTime_Hash_Pool.Create($FFFF, Self);

  try
    tmp := bDT;
    FCritical.Lock;
    obj := Get_Pool(tmp);
    FCritical.UnLock;
    if obj <> nil then
      begin
        if obj.Num > 0 then
          begin
            obj.Critical__.Lock;
            with obj.repeat_ do
              repeat
                if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                    swap_obj.Add(queue^.data^.data.Primary, Self, False);
              until not Next;
            obj.Critical__.UnLock;
          end;
      end;

    while CompareDateTime(tmp, eDT) <= 0 do
      begin
        FCritical.Lock;
        obj := Get_Pool(tmp);
        FCritical.UnLock;
        if obj <> nil then
          begin
            if obj.Num > 0 then
              begin
                obj.Critical__.Lock;
                with obj.repeat_ do
                  repeat
                    if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                        swap_obj.Add(queue^.data^.data.Primary, Self, True);
                  until not Next;
                obj.Critical__.UnLock;
              end;
          end;
        tmp := IncMinute(tmp);
      end;

    tmp := eDT;
    FCritical.Lock;
    obj := Get_Pool(tmp);
    FCritical.UnLock;
    if obj <> nil then
      begin
        if obj.Num > 0 then
          begin
            obj.Critical__.Lock;
            with obj.repeat_ do
              repeat
                if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                    swap_obj.Add(queue^.data^.data.Primary, Self, True);
              until not Next;
            obj.Critical__.UnLock;
          end;
      end;

    if swap_obj.Num > 0 then
      with swap_obj.repeat_ do
        repeat
            Result.Add(queue^.data^.data.Primary);
        until not Next;
  except
  end;

  DisposeObject(swap_obj);
end;

function TMinutes_Buffer_Pool<T_>.Search_Span(DT: TDateTime): TTime_List;
var
  tmp: TDateTime;
  obj: TTime_Hash_Pool;
begin
  Result := TTime_List.Create;
  FCritical.Lock;
  obj := Get_Pool(DT);
  FCritical.UnLock;
  if obj <> nil then
    begin
      if obj.Num > 0 then
        begin
          obj.Critical__.Lock;
          with obj.repeat_ do
            repeat
                Result.Add(queue^.data^.data.Primary);
            until not Next;
          obj.Critical__.UnLock;
        end;
    end;
end;

function TMinutes_Buffer_Pool<T_>.Search_Span_And_Filter_C(const bDT_, eDT_: TDateTime; OnFilter: TSearch_Filter_C): TTime_List;
var
  bDT, eDT: TDateTime;
  tmp: TDateTime;
  obj: TTime_Hash_Pool;
  swap_obj: TTime_Hash_Pool;
begin
  bDT := bDT_;
  eDT := eDT_;
  if CompareDateTime(bDT, eDT) > 0 then
      TSwap<TDateTime>.Do_(bDT, eDT);

  Result := TTime_List.Create;
  swap_obj := TTime_Hash_Pool.Create($FFFF, Self);

  try
    tmp := bDT;
    FCritical.Lock;
    obj := Get_Pool(tmp);
    FCritical.UnLock;
    if obj <> nil then
      begin
        if obj.Num > 0 then
          begin
            obj.Critical__.Lock;
            with obj.repeat_ do
              repeat
                if OnFilter(queue^.data^.data.Primary) then
                  if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                      swap_obj.Add(queue^.data^.data.Primary, Self, False);
              until not Next;
            obj.Critical__.UnLock;
          end;
      end;

    while CompareDateTime(tmp, eDT) <= 0 do
      begin
        FCritical.Lock;
        obj := Get_Pool(tmp);
        FCritical.UnLock;
        if obj <> nil then
          begin
            obj.Critical__.Lock;
            if obj.Num > 0 then
              begin
                with obj.repeat_ do
                  repeat
                    if OnFilter(queue^.data^.data.Primary) then
                      if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                          swap_obj.Add(queue^.data^.data.Primary, Self, True);
                  until not Next;
                obj.Critical__.UnLock;
              end;
          end;
        tmp := IncMinute(tmp);
      end;

    tmp := eDT;
    FCritical.Lock;
    obj := Get_Pool(tmp);
    FCritical.UnLock;
    if obj <> nil then
      begin
        if obj.Num > 0 then
          begin
            obj.Critical__.Lock;
            with obj.repeat_ do
              repeat
                if OnFilter(queue^.data^.data.Primary) then
                  if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                      swap_obj.Add(queue^.data^.data.Primary, Self, True);
              until not Next;
            obj.Critical__.UnLock;
          end;
      end;

    if swap_obj.Num > 0 then
      with swap_obj.repeat_ do
        repeat
            Result.Add(queue^.data^.data.Primary);
        until not Next;
  except
  end;

  DisposeObject(swap_obj);
end;

function TMinutes_Buffer_Pool<T_>.Search_Span_And_Filter_M(const bDT_, eDT_: TDateTime; OnFilter: TSearch_Filter_M): TTime_List;
var
  bDT, eDT: TDateTime;
  tmp: TDateTime;
  obj: TTime_Hash_Pool;
  swap_obj: TTime_Hash_Pool;
begin
  bDT := bDT_;
  eDT := eDT_;
  if CompareDateTime(bDT, eDT) > 0 then
      TSwap<TDateTime>.Do_(bDT, eDT);

  Result := TTime_List.Create;
  swap_obj := TTime_Hash_Pool.Create($FFFF, Self);

  try
    tmp := bDT;
    FCritical.Lock;
    obj := Get_Pool(tmp);
    FCritical.UnLock;
    if obj <> nil then
      begin
        if obj.Num > 0 then
          begin
            obj.Critical__.Lock;
            with obj.repeat_ do
              repeat
                if OnFilter(queue^.data^.data.Primary) then
                  if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                      swap_obj.Add(queue^.data^.data.Primary, Self, False);
              until not Next;
            obj.Critical__.UnLock;
          end;
      end;

    while CompareDateTime(tmp, eDT) <= 0 do
      begin
        FCritical.Lock;
        obj := Get_Pool(tmp);
        FCritical.UnLock;
        if obj <> nil then
          begin
            obj.Critical__.Lock;
            if obj.Num > 0 then
              begin
                with obj.repeat_ do
                  repeat
                    if OnFilter(queue^.data^.data.Primary) then
                      if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                          swap_obj.Add(queue^.data^.data.Primary, Self, True);
                  until not Next;
                obj.Critical__.UnLock;
              end;
          end;
        tmp := IncMinute(tmp);
      end;

    tmp := eDT;
    FCritical.Lock;
    obj := Get_Pool(tmp);
    FCritical.UnLock;
    if obj <> nil then
      begin
        if obj.Num > 0 then
          begin
            obj.Critical__.Lock;
            with obj.repeat_ do
              repeat
                if OnFilter(queue^.data^.data.Primary) then
                  if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                      swap_obj.Add(queue^.data^.data.Primary, Self, True);
              until not Next;
            obj.Critical__.UnLock;
          end;
      end;

    if swap_obj.Num > 0 then
      with swap_obj.repeat_ do
        repeat
            Result.Add(queue^.data^.data.Primary);
        until not Next;
  except
  end;

  DisposeObject(swap_obj);
end;

function TMinutes_Buffer_Pool<T_>.Search_Span_And_Filter_P(const bDT_, eDT_: TDateTime; OnFilter: TSearch_Filter_P): TTime_List;
var
  bDT, eDT: TDateTime;
  tmp: TDateTime;
  obj: TTime_Hash_Pool;
  swap_obj: TTime_Hash_Pool;
begin
  bDT := bDT_;
  eDT := eDT_;
  if CompareDateTime(bDT, eDT) > 0 then
      TSwap<TDateTime>.Do_(bDT, eDT);

  Result := TTime_List.Create;
  swap_obj := TTime_Hash_Pool.Create($FFFF, Self);

  try
    tmp := bDT;
    FCritical.Lock;
    obj := Get_Pool(tmp);
    FCritical.UnLock;
    if obj <> nil then
      begin
        if obj.Num > 0 then
          begin
            obj.Critical__.Lock;
            with obj.repeat_ do
              repeat
                if OnFilter(queue^.data^.data.Primary) then
                  if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                      swap_obj.Add(queue^.data^.data.Primary, Self, False);
              until not Next;
            obj.Critical__.UnLock;
          end;
      end;

    while CompareDateTime(tmp, eDT) <= 0 do
      begin
        FCritical.Lock;
        obj := Get_Pool(tmp);
        FCritical.UnLock;
        if obj <> nil then
          begin
            obj.Critical__.Lock;
            if obj.Num > 0 then
              begin
                with obj.repeat_ do
                  repeat
                    if OnFilter(queue^.data^.data.Primary) then
                      if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                          swap_obj.Add(queue^.data^.data.Primary, Self, True);
                  until not Next;
                obj.Critical__.UnLock;
              end;
          end;
        tmp := IncMinute(tmp);
      end;

    tmp := eDT;
    FCritical.Lock;
    obj := Get_Pool(tmp);
    FCritical.UnLock;
    if obj <> nil then
      begin
        if obj.Num > 0 then
          begin
            obj.Critical__.Lock;
            with obj.repeat_ do
              repeat
                if OnFilter(queue^.data^.data.Primary) then
                  if not swap_obj.Exists_Key(queue^.data^.data.Primary) then
                      swap_obj.Add(queue^.data^.data.Primary, Self, True);
              until not Next;
            obj.Critical__.UnLock;
          end;
      end;

    if swap_obj.Num > 0 then
      with swap_obj.repeat_ do
        repeat
            Result.Add(queue^.data^.data.Primary);
        until not Next;
  except
  end;

  DisposeObject(swap_obj);
end;

function TMinutes_Buffer_Pool<T_>.Total: NativeInt;
begin
  Result := FTime_Data_Pool.Num;
end;

function TMinutes_Buffer_Pool<T_>.Buffered_Time_Num: NativeInt;
begin
  Result := 0;
  Critical.Lock;
  if Num > 0 then
    with repeat_ do
      repeat
          inc(Result, queue^.data^.data.Second.Num);
      until not Next;
  Critical.UnLock;
end;

procedure Test_TMinutes_Buffer_Pool;
type
  T_ = TMinutes_Buffer_Pool<PDateTime>;
var
  m: T_;
  i: Integer;
  L, tmp: T_.TTime_List;
  p: PDateTime;
  bDT, eDT: TDateTime;
  tk: TTimeTick;
begin
  m := T_.Create($FFFF);
  L := T_.TTime_List.Create;

  tk := GetTimeTick;

  bDT := umlDT('2009-10-6 1:30:34.000');
  eDT := umlDT('2009-10-6 2:31:34.000');
  new(p);
  p^ := bDT;
  L.Add(p);
  m.Add_Span(bDT, eDT, p);

  bDT := umlDT('2013-11-14 1:30:34.000');
  eDT := umlDT('2013-11-14 2:31:34.000');
  new(p);
  p^ := bDT;
  L.Add(p);
  m.Add_Span(bDT, eDT, p);

  for i := 0 to 10 * 10000 - 1 do // test 1000*10000=40 second.
    begin
      bDT := IncMinute(umlNow, umlRR(-1000000, 1000000));
      eDT := IncMinute(bDT, umlRR(-10, 10));
      new(p);
      p^ := bDT;
      L.Add(p);
      m.Add_Span(bDT, eDT, p);
    end;

  DoStatus('hash build time:%dms', [GetTimeTick - tk]);

  m.Sort_By_Span;

  bDT := umlDT('2009-10-6 1:30:34.000');
  eDT := umlDT('2009-10-6 2:31:34.000');
  tmp := m.Search_Span(bDT, eDT);
  DisposeObject(tmp);

  bDT := umlDT('2013-11-14 1:30:34.000');
  eDT := umlDT('2013-11-14 2:31:34.000');
  tmp := m.Search_Span(bDT, eDT);
  DisposeObject(tmp);

  m.Remove_Span(L.First^.data);

  bDT := umlDT('2009-10-6 1:30:34.000');
  eDT := umlDT('2009-10-6 2:31:34.000');
  tmp := m.Search_Span(bDT, eDT);
  DisposeObject(tmp);

  with L.repeat_ do
    repeat
        m.Get_Span_Num(queue^.data);
    until not Next;

  with L.repeat_ do
    repeat
        m.Remove_Span(queue^.data);
    until not Next;

  DisposeObject(m);

  with L.repeat_ do
    repeat
        dispose(queue^.data);
    until not Next;
  L.Clear;
  DisposeObject(L);
end;

end.
