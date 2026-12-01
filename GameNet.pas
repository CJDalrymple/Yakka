//  The MIT License (MIT)

//  Chess Engine Yakka
//  Copyright (c) 2026 Christopher Crone

//  Permission is hereby granted, free of charge, to any person obtaining a copy
//  of this software and associated documentation files (the "Software"), to deal
//  in the Software without restriction, including without limitation the rights
//  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
//  copies of the Software, and to permit persons to whom the Software is
//  furnished to do so, subject to the following conditions:

//  The above copyright notice and this permission notice shall be included in all
//  copies or substantial portions of the Software.

//  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
//  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
//  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
//  AUTHOR OR COPYRIGHT HOLDER BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
//  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
//  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
//  SOFTWARE.


unit GameNet;

interface

uses
  Winapi.Windows, System.Classes, System.SysUtils, System.Math, Common, GameDef, EndGame, CPU_Info;

const

  NNUE_QA = 255;                                              //  feature weights and bias : float x 255
  NNUE_QB = 512;                                              //  output weights : float x 512
  NNUE_SqShift = 2;                                           //  the eval squares each activation, then drops 2 bits so the square fits int16

  NNUE_OutputScale = 400;                                     //  eval in cp = 400 x the net's raw output
  NNUE_SqMax = (255 * 255) shr 2;                             //  16,256 : the largest square after the shift
  NNUE_OutDivisor = 255 * 255 * (512 shr 2);                  //  8,323,200 : raw output = (kernel sum + output bias) / 8,323,200
  NNUE_ScoreDivisor = NNUE_OutDivisor div NNUE_OutputScale;   //  20,808 : (x * 400) div 8,323,200 = x div 20,808

type
  TNetArchType = (nt_unknown, _768→896x2→1);

const
  NetArchName : array[0..1] of string = ('Unknown', '768→896x2→1');

const
  NetType = _768→896x2→1;

  Attribute_Count = 768;
  InputLayerWidth = 896;
  Accumulator_Width = 1792;

  Buckets = 6;
  BucketLookup : array[0..31] of integer = (0, 0, 1, 1, 2, 2, 3, 3, 3, 3, 4, 4, 4, 5, 5, 5,
                                            5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5);

type
  TNetInt = Int16;

  TAccumulator = array[0..Accumulator_Width-1] of TNetInt;
  PAccumulator = ^TAccumulator;

  TAlignableAccumulator = array[0..Accumulator_Width-1 + 63] of TNetInt;

  T_GetBias_asm = procedure(dest, IndexAdd : PInteger; colour : integer);
  T_Add_asm = procedure(dest, IndexAdd : PInteger; colour : integer);

  T_UpdateMove_asm = procedure(source, dest, IndexAdd, IndexSub : PInteger; colour : integer);
  T_UpdateCapture_asm = procedure(source, dest, IndexAdd, IndexSub1, IndexSub2 : PInteger; colour : integer);
  T_UpdateSelf_asm = procedure(source, IndexAdd, IndexSub : PInteger; colour : integer);

  T_GetEval_asm = function(source, weights : PInteger; colour : integer) : Int64;


type
  T_EvalHash_Table = record
    const
      TableSize = $40000;             // 2^18       = 262,144 slots
      TableMask = TableSize - 1 ;     // 2^18 - 1
      TagMask   = UInt64($FFFFFFFFFFFF0000);

    var
      Table : Array[0..TableSize-1] of UInt64;

    function RetrieveScore(HashCode : UInt64; var score : integer) : boolean;
    procedure StoreScore(HashCode : UInt64; score : integer);
    procedure Clear;
    end;


type
  TGameNet = record

  type
    TWeights = array[0..Attribute_Count * InputLayerWidth - 1] of TNetInt;
    PWeights = ^TWeights;

    TBias = array[0..InputLayerWidth - 1] of TNetInt;
    PBias = ^TBias;

    TOutputWeights = array[0..buckets * Accumulator_Width - 1] of TNetInt;
    POutputWeights = ^TOutputWeights;

    TOutputBias = array[0..buckets - 1] of Int32;
    POutputBias = ^TOutputBias;

  const
    NetBodySize : int64 = SizeOf(TWeights) + SizeOf(TBias) + SizeOf(TOutputWeights) + SizeOf(TOutputBias);

  var
    Weights : PWeights;
    Bias : PBias;

    OutputWeights : POutputWeights;
    OutputBias : POutputBias;

    Hash : UInt64;

    IsLoaded : boolean;

    UID_ThisNet : UInt64;
    UID_Gate : UInt64;

  public
    class operator Initialize (out x: TGameNet);
    class operator Finalize(var x: TGameNet);

    function LoadFromResource(const ResourceIdentifier : string) : boolean;
    function LoadFromFile(const FileName : string) : boolean;

    function NetFileSizeOK(Size : int64) : boolean;
    function NetSizeErrorStr(Size : int64) : string;
    function NetWidthFromSize(Size : int64) : integer;

    function ValuesFitKernels(const Source : string) : boolean;
    function ReadUID(Stream : TStream) : boolean;

    procedure RefreshAccumulator(Accumulator : PAccumulator; const Board : TBoard);
    procedure UpdateAccumulator(SourceAccumulator, DestAccumulator : PAccumulator; Move : TMove; const Board : TBoard);

    function  ScoreFromAccumulator(Accumulator : PAccumulator; colour, pieceCount : integer) : integer;
    function  Score(const Board : TBoard) : integer;
    end;


// ================== Mixture of experts =======================================

const
  MaxExperts = 8;
  Gate_Inputs = 768;
  Gate_FT = 128;                  //  per perspective
  Gate_In = 2 * Gate_FT;          //  side to move first, then the opponent
  Gate_Hidden = 32;

type
  TSingleArray = array of single;


type
  TGateHeader = packed record
    Magic   : Int32;
    Version : Int32;
    Experts : Int32;
    Inputs  : Int32;
    FT      : Int32;
    Hidden  : Int32;
  end;


type
  TGateNet = record
    ExpertCount : integer;        //  0 = not loaded, then SelectNet always answers 0
    UID_ThisNet : UInt64;
    Expert_UID : array[0..MaxExperts - 1] of UInt64;

    FT_Weights : TSingleArray;    //  Gate_Inputs x Gate_FT, one row per feature
    FT_Bias : TSingleArray;       //  Gate_FT
    Weights1 : TSingleArray;      //  Gate_Hidden x Gate_In, one row per hidden unit
    Bias1 : TSingleArray;         //  Gate_Hidden
    Weights2 : TSingleArray;      //  ExpertCount x Gate_Hidden, one row per expert
    Bias2 : TSingleArray;         //  ExpertCount

    function LoadFromResource(const ResourceIdentifier : string) : boolean;
    function SelectNet(const Board : TBoard) : integer;
    end;

const
  NetUID_Size = 24;
  NetUID_Magic   = $4449554E;
  NetUID_Version = 2;


type
  TNetUID = packed record
    Magic : UInt32;
    Version : UInt32;
    UID_ThisNet : UInt64;
    UID_Gate : UInt64;
    end;


function ScoreFromAccumulator(Accumulator : PAccumulator; const Board : TBoard) : integer;
procedure Update_Accumulator(SourceAccumulator, DestAccumulator : PAccumulator; Move : TMove; const Board : TBoard);
procedure Refresh_Accumulator(Accummulator : PAccumulator; const Board : TBoard);

var
  Gate_Net : TGateNet;
  Game_Nets : array[0..MaxExperts - 1] of TGameNet;
  MoE_Active : boolean;
  MoE_Status : string;

  Game_Net : ^TGameNet;
  NetLoaded : boolean;
  Net_LoadError : string;

  GetBias_asm : T_GetBias_asm;
  Add_asm : T_Add_asm;

  UpdateMove_asm : T_UpdateMove_asm;
  UpdateCapture_asm : T_UpdateCapture_asm;
  UpdateSelf_asm : T_UpdateSelf_asm;

  GetEval_asm : T_GetEval_asm;
  EvalHashTable : T_EvalHash_Table;

implementation

{$CODEALIGN 16}

uses
  Search;


// ================= Eval Hash ==================================================

// score [-32767..32767]


procedure T_EvalHash_Table.StoreScore(HashCode : UInt64; Score : integer);
  begin
  Table[HashCode and TableMask] := (HashCode and TagMask) or UInt64(Score + 32768);
  end;


function T_EvalHash_Table.RetrieveScore(HashCode : UInt64; var score : integer) : boolean;
  var
    entry : UInt64;

  begin
  entry := Table[HashCode and TableMask];
  result := ((entry xor HashCode) and TagMask) = 0;
  if result then
    score := integer(entry and $FFFF) - 32768;
  end;


procedure T_EvalHash_Table.Clear;
  begin
  FillChar(Table, SizeOf(Table), 0);
  end;


// ============================= AVX2 ==========================================

procedure GetBias_asm_AVX2(dest, IndexAdd : PInteger; colour : integer);
  asm
  .NOFRAME

  movzx r8, r8b
  imul r8, InputLayerWidth * 2      // if colour = black (1) then r8 = InputLayerWidth * 2, else if white (0) then r8 = 0
  add rcx, r8
  xor r11, r11                      //  r11 = 0

  @loop1:
  vmovdqa ymm0, [rdx+r11]           //  Load Bias
  vmovdqa [rcx+r11], ymm0           //  Save to Self

  add r11, 32
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


procedure Add_asm_AVX2(dest, IndexAdd : PInteger; colour : integer);
  asm
  .NOFRAME

  movzx r8, r8b
  imul r8, InputLayerWidth * 2      // if colour = black (1) then r8 = InputLayerWidth * 2, else if white (0) then r8 = 0
  add rcx, r8
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa ymm0, [rcx+r11]           //  Load Self
  vpaddw  ymm0, ymm0, [rdx+r11]     //  Add
  vmovdqa [rcx+r11], ymm0           //  Save Self

  add r11, 32
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


procedure UpdateMove_asm_AVX2(source, dest, IndexAdd, IndexSub : PInteger; colour : integer);
  asm
  .NOFRAME

  mov r10d, colour
  imul r10, InputLayerWidth * 2     // if colour = black (1) then r10 = InputLayerWidth * 2, else if white (0) then r10 = 0
  add rcx, r10
  add rdx, r10
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa ymm0, [rcx+r11]           //  Load from Self as source
  vpaddw  ymm0, ymm0, [r8+r11]      //  Add
  vpsubw  ymm0, ymm0, [r9+r11]      //  Sub
  vmovdqa [rdx+r11], ymm0           //  Save to Dest

  add r11, 32
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


procedure UpdateCapture_asm_AVX2(source, dest, IndexAdd, IndexSub1, IndexSub2 : PInteger; colour : integer);
  asm
  .NOFRAME

  mov r11d, colour
  mov r10, IndexSub2

  imul r11, InputLayerWidth * 2     // if colour = black (1) then r11 = InputLayerWidth * 2, else if white (0) then r11 = 0
  add rcx, r11
  add rdx, r11
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa ymm0, [rcx+r11]           //  Load from Self as source
  vpaddw  ymm0, ymm0, [r8+r11]      //  Add
  vpsubw  ymm0, ymm0, [r9+r11]      //  Sub
  vpsubw  ymm0, ymm0, [r10+r11]     //  Sub
  vmovdqa [rdx+r11], ymm0           //  Save to Dest

  add r11, 32
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


procedure UpdateSelf_asm_AVX2(source, IndexAdd, IndexSub : PInteger; colour : integer);
  asm
  .NOFRAME

  movzx r9, r9b
  imul r9, InputLayerWidth * 2      // if colour = black (1) then r9 = InputLayerWidth * 2, else if white (0) then r9 = 0
  add rcx, r9
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa ymm0, [rcx+r11]           //  Load Self
  vpaddw  ymm0, ymm0, [rdx+r11]     //  Add
  vpsubw  ymm0, ymm0, [r8+r11]      //  Sub
  vmovdqa [rcx+r11], ymm0           //  Save Self

  add r11, 32
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


function GetEval_asm_AVX2(source, weights : PInteger; colour : integer) : Int64;
  const
    ceiling : word = 255;

  asm
  .NOFRAME

  test r8d, r8d
  jnz @BTP

  @WTP:
  mov r9, rcx
  add r9, InputLayerWidth * 2
  mov r10, rdx
  add r10, InputLayerWidth * 2
  jmp @start

  @BTP:
  mov r9, rcx
  add rcx, InputLayerWidth * 2
  mov r10, rdx
  add r10, InputLayerWidth * 2

  @start:
  xor r8, r8                         //  r8 = 0

  vpxor ymm0, ymm0, ymm0             //  zero the accummulator
  vpxor ymm5, ymm5, ymm5             //  zero the accummulator
  vpxor ymm3, ymm3, ymm3             //  zero the floor

  vpbroadcastw ymm4, ceiling         //  255

  @loop1:
                                     //  STP accumulator
  vpmaxsw  ymm1, ymm3, [rcx+r8]      //  Load and perform ReLU  i.e. if B < 0 then B = 0, 16 Int16 at a time
  vpminsw  ymm1, ymm1, ymm4          //  clamp to 255
  vpmullw  ymm1, ymm1, ymm1          //  square the result   i.e. SCReLU activation
  vpsrlw   ymm1, ymm1, 2             //  divide by 4
  vpmaddwd ymm2, ymm1, [rdx+r8]      //  Calculate D = B x C, 16 Int16 at a time
  vpaddd   ymm0, ymm0, ymm2          //  add result to accumulator

                                     //  OTP accumulator
  vpmaxsw  ymm1, ymm3, [r9+r8]       //  Load and perform ReLU  i.e. if B < 0 then B = 0, 16 Int16 at a time
  vpminsw  ymm1, ymm1, ymm4          //  clamp to 255
  vpmullw  ymm1, ymm1, ymm1          //  square the result   i.e. SCReLU activation
  vpsrlw   ymm1, ymm1, 2             //  divide by 4
  vpmaddwd ymm2, ymm1, [r10+r8]      //  Calculate D = B x C, 16 Int16 at a time
  vpaddd   ymm5, ymm5, ymm2          //  add result to accumulator

  add r8, 32
  cmp r8, InputLayerWidth * 2
  jl  @loop1

  vextracti128 xmm1, ymm0, 1
  vpmovsxdq    ymm0, xmm0
  vpmovsxdq    ymm1, xmm1
  vpaddq       ymm0, ymm0, ymm1

  vextracti128 xmm1, ymm5, 1
  vpmovsxdq    ymm2, xmm5
  vpmovsxdq    ymm1, xmm1
  vpaddq       ymm0, ymm0, ymm2
  vpaddq       ymm0, ymm0, ymm1

  vextracti128 xmm1, ymm0, 1
  vpaddq       xmm0, xmm0, xmm1
  vpshufd      xmm1, xmm0, $4E
  vpaddq       xmm0, xmm0, xmm1

  vzeroupper
  movq rax, xmm0
  end;

// =========================== AVX-512BW =======================================

procedure GetBias_asm_AVX512(dest, IndexAdd : PInteger; colour : integer);
  asm
  .NOFRAME

  movzx r8, r8b
  imul r8, InputLayerWidth * 2      // if colour = black (1) then r8 = InputLayerWidth * 2, else if white (0) then r8 = 0
  add rcx, r8
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa32 zmm0, [rdx+r11]         //  Load Bias
  vmovdqa32 [rcx+r11], zmm0         //  Save to Self

  add r11, 64
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


procedure Add_asm_AVX512(dest, IndexAdd : PInteger; colour : integer);
  asm
  .NOFRAME

  movzx r8, r8b
  imul r8, InputLayerWidth * 2      // if colour = black (1) then r8 = InputLayerWidth * 2, else if white (0) then r8 = 0
  add rcx, r8
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa32 zmm0, [rcx+r11]         //  Load Self
  vpaddw    zmm0, zmm0, [rdx+r11]   //  Add
  vmovdqa32 [rcx+r11], zmm0         //  Save Self

  add r11, 64
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


procedure UpdateMove_asm_AVX512(source, dest, IndexAdd, IndexSub : PInteger; colour : integer);
  asm
  .NOFRAME

  mov r10d, colour
  imul r10, InputLayerWidth * 2     // if colour = black (1) then r10 = InputLayerWidth * 2, else if white (0) then r10 = 0
  add rcx, r10
  add rdx, r10
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa32 zmm0, [rcx+r11]         //  Load from Self as source
  vpaddw    zmm0, zmm0, [r8+r11]    //  Add
  vpsubw    zmm0, zmm0, [r9+r11]    //  Sub
  vmovdqa32 [rdx+r11], zmm0         //  Save to Dest

  add r11, 64
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


procedure UpdateCapture_asm_AVX512(source, dest, IndexAdd, IndexSub1, IndexSub2 : PInteger; colour : integer);
  asm
  .NOFRAME

  mov r11d, colour
  mov r10, IndexSub2

  imul r11, InputLayerWidth * 2     // if colour = black (1) then r11 = InputLayerWidth * 2, else if white (0) then r11 = 0
  add rcx, r11
  add rdx, r11
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa32 zmm0, [rcx+r11]         //  Load from Self as source
  vpaddw    zmm0, zmm0, [r8+r11]    //  Add
  vpsubw    zmm0, zmm0, [r9+r11]    //  Sub
  vpsubw    zmm0, zmm0, [r10+r11]   //  Sub
  vmovdqa32 [rdx+r11], zmm0         //  Save to Dest

  add r11, 64
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


procedure UpdateSelf_asm_AVX512(source, IndexAdd, IndexSub : PInteger; colour : integer);
  asm
  .NOFRAME

  movzx r9, r9b
  imul r9, InputLayerWidth * 2      // if colour = black (1) then r11 = InputLayerWidth * 2, else if white (0) then r11 = 0
  add rcx, r9
  xor r11, r11                      // r11 = 0

  @loop1:
  vmovdqa32 zmm0, [rcx+r11]         //  Load Self
  vpaddw    zmm0, zmm0, [rdx+r11]   //  Add
  vpsubw    zmm0, zmm0, [r8+r11]    //  Sub
  vmovdqa32 [rcx+r11], zmm0         //  Save Self

  add r11, 64
  cmp r11, InputLayerWidth * 2
  jl  @loop1

  vzeroupper
  end;


function GetEval_asm_AVX512(source, weights : PInteger; colour : integer) : Int64;
  const
    ceiling : word = 255;

  asm
  .NOFRAME

  test r8d, r8d
  jnz @BTP

  @WTP:
  mov r9, rcx
  add r9, InputLayerWidth * 2
  mov r10, rdx
  add r10, InputLayerWidth * 2
  jmp @start

  @BTP:
  mov r9, rcx
  add rcx, InputLayerWidth * 2
  mov r10, rdx
  add r10, InputLayerWidth * 2

  @start:
  xor r8, r8                         // r8 = 0

  vpxord zmm0, zmm0, zmm0            // zero the accummulator
  vpxord zmm5, zmm5, zmm5            // zero the accummulator
  vpxord zmm3, zmm3, zmm3            // zero the floor

  vpbroadcastw zmm4, ceiling         //  255

  @loop1:
                                     //  STP accumulator
  vpmaxsw  zmm1, zmm3, [rcx+r8]      //  Load and perform ReLU  i.e. if B < 0 then B = 0, 32 Int16 at a time
  vpminsw  zmm1, zmm1, zmm4          //  clamp to 255
  vpmullw  zmm1, zmm1, zmm1          //  square the result   i.e. SCReLU activation
  vpsrlw   zmm1, zmm1, 2             //  divide by 4
  vpmaddwd zmm2, zmm1, [rdx+r8]      //  Calculate D = B x C, 32 Int16 at a time
  vpaddd   zmm0, zmm0, zmm2          //  add result to accumulator

                                     //  OTP accumulator
  vpmaxsw  zmm1, zmm3, [r9+r8]       //  Load and perform ReLU  i.e. if B < 0 then B = 0, 32 Int16 at a time
  vpminsw  zmm1, zmm1, zmm4          //  clamp to 255
  vpmullw  zmm1, zmm1, zmm1          //  square the result   i.e. SCReLU activation
  vpsrlw   zmm1, zmm1, 2             //  divide by 4
  vpmaddwd zmm2, zmm1, [r10+r8]      //  Calculate D = B x C, 32 Int16 at a time
  vpaddd   zmm5, zmm5, zmm2          //  add result to accumulator

  add r8, 64
  cmp r8, InputLayerWidth * 2
  jl  @loop1

  vpmovsxdq     zmm1, ymm0
  vextracti64x4 ymm0, zmm0, 1
  vpmovsxdq     zmm0, ymm0
  vpaddq        zmm0, zmm0, zmm1

  vpmovsxdq     zmm1, ymm5
  vextracti64x4 ymm5, zmm5, 1
  vpmovsxdq     zmm5, ymm5
  vpaddq        zmm0, zmm0, zmm1
  vpaddq        zmm0, zmm0, zmm5

  vextracti64x4 ymm1, zmm0, 1
  vpaddq        ymm0, ymm0, ymm1
  vextracti128  xmm1, ymm0, 1
  vpaddq        xmm0, xmm0, xmm1
  vpshufd       xmm1, xmm0, $4E
  vpaddq        xmm0, xmm0, xmm1

  vzeroupper
  movq rax, xmm0
  end;


// ================== TGame_Net ================================================

class operator TGameNet.Initialize(out x: TGameNet);
  var
    PRNG : TPRNG;

  begin
  x.Hash := PRNG.Rand64;
  x.IsLoaded := false;

  x.UID_ThisNet := 0;
  x.UID_Gate := 0;

  x.Weights := PWeights(_aligned_malloc(SizeOf(TWeights), 64));
  x.Bias := PBias(_aligned_malloc(SizeOf(TBias), 64));
  x.OutputWeights := POutputWeights(_aligned_malloc(SizeOf(TOutputWeights), 64));
  x.OutputBias := POutputBias(_aligned_malloc(SizeOf(TOutputBias), 64));
  end;


class operator TGameNet.Finalize(var x: TGameNet);
  begin
  _aligned_free(x.Weights);
  _aligned_free(x.Bias);
  _aligned_free(x.OutputWeights);
  _aligned_free(x.OutputBias);
  end;


function TGameNet.NetWidthFromSize(Size : int64) : integer;
  const
    Per  = SizeOf(TNetInt) * (Attribute_Count + 1 + 2 * Buckets);
    Tail = 4 * Buckets;

  var
    Body : int64;

  begin
  result := 0;
  Body := Size;
  if ((Body - Tail) mod Per) <> 0 then
    Body := Size - NetUID_Size;
  if ((Body - Tail) mod Per) <> 0 then
    exit;
  Body := (Body - Tail) div Per;
  if (Body > 0) and (Body <= 4096) then
    result := Body;
  end;


function TGameNet.NetFileSizeOK(Size : int64) : boolean;
  begin
  result := (Size = NetBodySize) or (Size = NetBodySize + NetUID_Size);
  end;


function TGameNet.NetSizeErrorStr(Size : int64) : string;
  var
    w : integer;

  begin
  w := NetWidthFromSize(Size);

  result := 'net size mismatch : int16 768x' + IntToStr(InputLayerWidth) + 'x2 expected, ';

  if w = 0 then
    result := result + IntToStr(Size) + ' bytes found, not a known architecture'
   else
    begin
    result := result + 'int16 768x' + IntToStr(w) + 'x2';
    if not odd(w) then
      result := result + ' or int32 768x' + IntToStr(w div 2) + 'x2';

    result := result + ' found';
    end;
  end;


function TGameNet.ValuesFitKernels(const Source : string) : boolean;
  var
    i, MaxW, MaxB, MaxO : integer;

  begin
  MaxW := 0;
  for i := 0 to High(Weights^) do
    MaxW := Max(MaxW, abs(Weights^[i]));

  MaxB := 0;
  for i := 0 to High(Bias^) do
    MaxB := Max(MaxB, abs(Bias^[i]));

  MaxO := 0;
  for i := 0 to High(OutputWeights^) do
    MaxO := Max(MaxO, abs(OutputWeights^[i]));

  result := false;

  if MaxB + 32 * MaxW > 32767 then
    Net_LoadError := Source + ' : FT values too large for the int16 accumulator (bias ' + IntToStr(MaxB) +
                     ' + 32 x weight ' + IntToStr(MaxW) + ' > 32767)'
   else if Int64(InputLayerWidth div 16) * 2 * NNUE_SqMax * MaxO > MaxInt then
    Net_LoadError := Source + ' : output weight ' + IntToStr(MaxO) + ' too large for the eval''s int32 lanes'
   else
    result := true;
  end;


function TGameNet.ReadUID(Stream : TStream) : boolean;
  var
    Trailer : TNetUID;

  begin
  UID_ThisNet := 0;
  UID_Gate := 0;

  result := false;
  if Stream.Size = NetBodySize then
    exit;

  Stream.ReadBuffer(Trailer, SizeOf(Trailer));
  if (Trailer.Magic <> NetUID_Magic) or (Trailer.Version <> NetUID_Version) or (Trailer.UID_ThisNet = 0) then
    exit;

  UID_ThisNet := Trailer.UID_ThisNet;
  UID_Gate := Trailer.UID_Gate;
  result := true;
  end;


function TGameNet.LoadFromResource(const ResourceIdentifier : string) : boolean;
  var
    Stream: TResourceStream;

  begin
  result := false;
  IsLoaded := false;

  if FindResource(HInstance, PChar(ResourceIdentifier), RT_RCDATA) = 0 then
    begin
    Net_LoadError := 'resource ''' + ResourceIdentifier + ''' is not in the exe';
    exit;
    end;

  Stream := TResourceStream.Create(HInstance, ResourceIdentifier, RT_RCDATA);

    try
    if not NetFileSizeOK(Stream.Size) then
      begin
      Net_LoadError := NetSizeErrorStr(Stream.Size);
      exit;
      end;

    stream.Read(weights[0], length(weights^) * SizeOf(TNetInt));
    stream.Read(Bias[0], length(Bias^) * SizeOf(TNetInt));

    stream.Read(OutputWeights[0], length(OutputWeights^) * SizeOf(TNetInt));
    stream.Read(OutputBias[0], length(OutputBias^) * sizeof(Int32));

    if (not ReadUID(Stream)) and (Stream.Size <> NetBodySize) then
      begin
      Net_LoadError := 'resource ''' + ResourceIdentifier + ''' has an invalid UID trailer';
      exit;
      end;

    if not ValuesFitKernels('resource ''' + ResourceIdentifier + '''') then
      exit;

    result := true;
    IsLoaded := true;

    finally
    Stream.Free;
    end
  end;


function TGameNet.LoadFromFile(const Filename : string) : boolean;
  var
    Stream: TMemoryStream;

  begin
  result := false;
  IsLoaded := false;

  Stream := TMemoryStream.Create;
    try
      try
      Stream.LoadFromFile(Filename);

      if not NetFileSizeOK(Stream.Size) then
        begin
        Net_LoadError := NetSizeErrorStr(Stream.Size);
        exit;
        end;

      stream.ReadBuffer(weights[0], length(weights^) * SizeOf(TNetInt));
      stream.ReadBuffer(Bias[0], length(Bias^) * SizeOf(TNetInt));

      stream.ReadBuffer(OutputWeights[0], length(OutputWeights^) * SizeOf(TNetInt));
      stream.ReadBuffer(OutputBias[0], length(OutputBias^) * sizeof(Int32));

      if (not ReadUID(Stream)) and (Stream.Size <> NetBodySize) then
        begin
        Net_LoadError := '''' + ExtractFileName(Filename) + ''' has an invalid UID trailer';
        exit;
        end;

      if not ValuesFitKernels('''' + ExtractFileName(Filename) + '''') then
        exit;

      result := true;
      IsLoaded := true;
      except
      result := false;
      end;
    finally
    Stream.Free;
    end
  end;


procedure TGameNet.RefreshAccumulator(Accumulator : PAccumulator; const Board : TBoard);
  var
    index_W, index_B : int64;
    Pegs : UInt64;
    Cell : integer;

  begin
  GetBias_asm(@Accumulator[0], @Bias[0], white);
  GetBias_asm(@Accumulator[0], @Bias[0], black);

  Pegs := Board.WhitePegs and Board.Pawns;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := ( (pawn-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.WhitePegs and Board.Knights;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := ( (knight-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.WhitePegs and Board.Bishops;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := ( (bishop-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.WhitePegs and Board.Rooks;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := ( (rook-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.WhitePegs and Board.Queens;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := ( (queen-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.WhitePegs and Board.Kings;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := ( (king-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;


  Pegs := Board.BlackPegs and Board.Pawns;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := (Black * 384 + (pawn-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.BlackPegs and Board.Knights;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := (Black * 384 + (knight-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.BlackPegs and Board.Bishops;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := (Black * 384 + (bishop-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.BlackPegs and Board.Rooks;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := (Black * 384 + (rook-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.BlackPegs and Board.Queens;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := (Black * 384 + (queen-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;

  Pegs := Board.BlackPegs and Board.Kings;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_W := (Black * 384 + (king-1) * 64 + Cell) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_W], white);
    end;


  Pegs := Board.WhitePegs and Board.Pawns;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := (Black * 384 + (pawn-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.WhitePegs and Board.Knights;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := (Black * 384 + (knight-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.WhitePegs and Board.Bishops;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := (Black * 384 + (bishop-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.WhitePegs and Board.Rooks;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := (Black * 384 + (rook-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.WhitePegs and Board.Queens;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := (Black * 384 + (queen-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.WhitePegs and Board.Kings;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := (Black * 384 + (king-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;


  Pegs := Board.BlackPegs and Board.Pawns;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := ( (pawn-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.BlackPegs and Board.Knights;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := ( (knight-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.BlackPegs and Board.Bishops;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := ( (bishop-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.BlackPegs and Board.Rooks;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := ( (rook-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.BlackPegs and Board.Queens;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := ( (queen-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;

  Pegs := Board.BlackPegs and Board.Kings;
  while Pegs <> 0 do
    begin
    Cell := PopLowBit(Pegs);
    index_B := ( (king-1) * 64 + (Cell xor 56)) * InputLayerWidth;
    Add_asm(@Accumulator[0], @Weights[index_B], black);
    end;
  end;


procedure TGameNet.UpdateAccumulator(SourceAccumulator, DestAccumulator : PAccumulator; Move : TMove; const Board : TBoard);
  var
    index_Add1, index_Sub1, index_Sub2 : integer;
    Source, Dest, Piece, CapturedPiece, PromotionPiece, epCell, TempSource, TempDest : integer;
    ColourOffset, PieceOffset, CapturedOffset, PromotionOffset : integer;

  begin
  Piece := (Move shr 12) and $F;
  Source :=  Move and $3F;
  Dest :=  (Move shr 6) and $3F;

  CapturedPiece := (Move shr 16) and $F;
  PromotionPiece := (Move shr 20) and $F;
  epCell := (Move shr 30) and $3F;

  ColourOffset :=  (1-Board.ToPlay) * 384;

  // captured piece
  if CapturedPiece <> 0 then  // deducts captured piece values from accumulator
    begin
    TempDest := Dest;

    if (CapturedPiece = pawn) and (epCell = Dest) then
      begin
      if Board.ToPlay = Black then
        TempDest := Dest + 8
       else
        TempDest := Dest - 8;
      end;

    PieceOffset := (Piece - 1) * 64;
    CapturedOffset := (CapturedPiece - 1) * 64;

    index_Sub1 := (ColourOffset + PieceOffset + source) * InputLayerWidth;
    index_Add1 := (ColourOffset + PieceOffset + dest) * InputLayerWidth;
    index_Sub2 := ((384 - ColourOffset) + CapturedOffset + TempDest) * InputLayerWidth;
    UpdateCapture_asm(@SourceAccumulator[0], @DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], @Weights[index_Sub2], white);

    index_Sub1 := ((384 - ColourOffset) + PieceOffset + (source xor 56)) * InputLayerWidth;
    index_Add1 := ((384 - ColourOffset) + PieceOffset + (dest xor 56)) * InputLayerWidth;
    index_Sub2 := (ColourOffset + CapturedOffset + (TempDest xor 56)) * InputLayerWidth;
    UpdateCapture_asm(@SourceAccumulator[0], @DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], @Weights[index_Sub2], black);
    end
   else
    begin
    PieceOffset := (Piece - 1) * 64;

    index_Sub1 := (ColourOffset + PieceOffset + source) * InputLayerWidth;
    index_Add1 := (ColourOffset + PieceOffset + dest) * InputLayerWidth;
    UpdateMove_asm(@SourceAccumulator[0], @DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], white);

    index_Sub1 := ((384 - ColourOffset) + PieceOffset + (source xor 56)) * InputLayerWidth;
    index_Add1 := ((384 - ColourOffset) + PieceOffset + (dest xor 56)) * InputLayerWidth;
    UpdateMove_asm(@SourceAccumulator[0], @DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], black);
    end;

  // promotion piece
  if PromotionPiece <> 0 then // add promotion piece & deduct pawn from accummulator
    begin
    PieceOffset := (Pawn - 1) * 64;
    PromotionOffset := (PromotionPiece - 1) * 64;

    index_Sub1 := (ColourOffset + PieceOffset + Dest) * InputLayerWidth;
    index_Add1 := (ColourOffset + PromotionOffset + Dest) * InputLayerWidth;
    UpdateSelf_asm(@DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], white);

    index_Sub1 := ((384 - ColourOffset) + PieceOffset + (Dest xor 56)) * InputLayerWidth;
    index_Add1 := ((384 - ColourOffset) + PromotionOffset + (Dest xor 56)) * InputLayerWidth;
    UpdateSelf_asm(@DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], black);
    end;

  // castling move
  if (Piece = King) then
    begin
    if (Dest - Source = 2) then    // King Side Castle, adjust rook
      begin
      TempDest := Dest - 1;
      TempSource := Source + 3;
      PieceOffset := (Rook - 1) * 64;

      index_Sub1 := (ColourOffset + PieceOffset + TempSource) * InputLayerWidth;
      index_Add1 := (ColourOffset + PieceOffset + TempDest) * InputLayerWidth;
      UpdateSelf_asm(@DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], white);

      index_Sub1 := ((384 - ColourOffset) + PieceOffset + (TempSource xor 56)) * InputLayerWidth;
      index_Add1 := ((384 - ColourOffset) + PieceOffset + (TempDest xor 56)) * InputLayerWidth;
      UpdateSelf_asm(@DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], black);
      end

    else if (Dest - Source = -2) then   // Queen Side Castle, adjust rook
      begin
      TempDest := Dest + 1;
      TempSource := Source - 4;
      PieceOffset := (Rook - 1) * 64;

      index_Sub1 := (ColourOffset + PieceOffset + TempSource) * InputLayerWidth;
      index_Add1 := (ColourOffset + PieceOffset + TempDest) * InputLayerWidth;
      UpdateSelf_asm(@DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], white);

      index_Sub1 := ((384 - ColourOffset) + PieceOffset + (TempSource xor 56)) * InputLayerWidth;
      index_Add1 := ((384 - ColourOffset) + PieceOffset + (TempDest xor 56)) * InputLayerWidth;
      UpdateSelf_asm(@DestAccumulator[0], @Weights[index_Add1], @Weights[index_Sub1], black);
      end;
    end;
  end;


function  TGameNet.ScoreFromAccumulator(Accumulator : PAccumulator; colour, piececount : integer) : integer;
  var
    bucket, index : integer;

  begin
  if not IsLoaded then
    exit(InvalidScore);

  bucket := bucketLookup[pieceCount];
  index := bucket * Accumulator_Width;

  result := integer((GetEval_asm(PInteger(Accumulator), @OutputWeights[index], colour) + OutputBias[bucket]) div NNUE_ScoreDivisor);

  result := min(result, TB_WinCutoff - MaxSearchPly * 2);
  result := max(result, -TB_WinCutoff + MaxSearchPly * 2);
  end;


function TGameNet.Score(const Board : TBoard) : integer;
  var
    Alignable_Accumulator : TAlignableAccumulator;
    Accumulator : PAccumulator;
    pieceCount : integer;

  begin
  if not IsLoaded then
    exit(InvalidScore);

  Accumulator := PAccumulator(((NativeUInt(@Alignable_Accumulator) + 63) and not 63));

  RefreshAccumulator(Accumulator, Board);
  pieceCount := bitcount(Board.Queens or Board.Rooks or Board.Bishops or Board.Knights);
  result := ScoreFromAccumulator(Accumulator, Board.ToPlay, pieceCount);                    // from P.O.V. of side to play
  end;


function ScoreFromAccumulator(Accumulator : PAccumulator; const Board : TBoard) : integer;
  var
    EndGameIndex : integer;
    EvalFunction : TEvalFunction;
    pieceCount : integer;
    Hash : UInt64;

  begin
  if (Game_Net = nil) or (Game_Net.IsLoaded = false) then
    exit(InvalidScore);

  Hash := Board.Hash xor Board.HalfMoveHash xor Game_Net.Hash;

  if EvalHashTable.RetrieveScore(Hash, result) = false then
    begin
    pieceCount := bitcount(Board.Queens or Board.Rooks or Board.Bishops or Board.Knights);
    result := Game_Net.ScoreFromAccumulator(Accumulator, Board.ToPlay, pieceCount);

    if bitcount(Board.WhitePegs or Board.BlackPegs) <= 5 then
      begin
      EndGameIndex := IndexFromBoard(Board);
      EvalFunction := EndGameLookup[EndGameIndex];

      if assigned(EvalFunction) then
        result := EvalFunction(Board, result);
      end;

    if Board.HalfCount > Board.HalfMoveReductionCutoff then
      result := result * max (0, 65 + Board.HalfMoveReductionCutoff - Board.HalfCount) div 64;

    result := min(result, TB_WinCutoff - MaxSearchPly * 2);
    result := max(result, -TB_WinCutoff + MaxSearchPly * 2);

    EvalHashTable.StoreScore(Hash, result);
    end;

  end;


procedure Update_Accumulator(SourceAccumulator, DestAccumulator : PAccumulator; Move : TMove; const Board : TBoard);
  begin
  Game_Net.UpdateAccumulator(SourceAccumulator, DestAccumulator, Move, Board);
  end;


procedure Refresh_Accumulator(Accummulator : PAccumulator; const Board : TBoard);
  begin
  Game_Net.RefreshAccumulator(Accummulator, Board);
  end;


// ================== TGate_Net ================================================

function TGateNet.LoadFromResource(const ResourceIdentifier : string) : boolean;
  const
    Gate_FileMagic = $45544147;
    Gate_FileVersion = 2;

  var
    Stream : TResourceStream;
    Header : TGateHeader;
    Tail : array[0..MaxExperts] of UInt64;
    Expected : Int64;
    expert : integer;

  begin
  result := false;
  ExpertCount := 0;

  if FindResource(HInstance, PChar(ResourceIdentifier), RT_RCDATA) = 0 then
    exit;

  Stream := TResourceStream.Create(HInstance, ResourceIdentifier, RT_RCDATA);

    try
    if Stream.Size < SizeOf(Header) then
      exit;
    Stream.ReadBuffer(Header, SizeOf(Header));

    if (Header.Magic <> Gate_FileMagic) or (Header.Version <> Gate_FileVersion) or
       (Header.Experts < 1) or (Header.Experts > MaxExperts) or
       (Header.Inputs <> Gate_Inputs) or (Header.FT <> Gate_FT) or (Header.Hidden <> Gate_Hidden) then
      exit;

    Expected := SizeOf(Header) + int64(Header.Experts + 1) * SizeOf(UInt64) +
                SizeOf(single) * (int64(Gate_Inputs) * Gate_FT + Gate_FT +
                Gate_Hidden * Gate_In + Gate_Hidden + Header.Experts * Gate_Hidden + Header.Experts);

    if Stream.Size <> Expected then
      exit;

    FillChar(Tail, SizeOf(Tail), 0);
    Stream.ReadBuffer(Tail, (Header.Experts + 1) * SizeOf(UInt64));
    UID_ThisNet := Tail[0];
    for expert := 0 to MaxExperts - 1 do
      Expert_UID[expert] := Tail[expert + 1];

    if UID_ThisNet = 0 then
      exit;

    SetLength(FT_Weights, Gate_Inputs * Gate_FT);
    SetLength(FT_Bias, Gate_FT);
    SetLength(Weights1, Gate_Hidden * Gate_In);
    SetLength(Bias1, Gate_Hidden);
    SetLength(Weights2, Header.Experts * Gate_Hidden);
    SetLength(Bias2, Header.Experts);

    Stream.ReadBuffer(FT_Weights[0], Gate_Inputs * Gate_FT * SizeOf(single));
    Stream.ReadBuffer(FT_Bias[0], Gate_FT * SizeOf(single));
    Stream.ReadBuffer(Weights1[0], Gate_Hidden * Gate_In * SizeOf(single));
    Stream.ReadBuffer(Bias1[0], Gate_Hidden * SizeOf(single));
    Stream.ReadBuffer(Weights2[0], Header.Experts * Gate_Hidden * SizeOf(single));
    Stream.ReadBuffer(Bias2[0], Header.Experts * SizeOf(single));

    ExpertCount := Header.Experts;
    result := true;

    finally
    Stream.Free;
    end;
  end;


function TGateNet.SelectNet(const Board : TBoard) : integer;
  var
    GateInput : array[0..Gate_In - 1] of single;
    Hidden1 : array[0..Gate_Hidden - 1] of single;
    StmOff, OppOff, j, i, expert : integer;
    sum, best : single;

  procedure AddRow(Offset, Row : integer);
    var
      i : integer;

    begin
    for i := 0 to Gate_FT - 1 do
      GateInput[Offset + i] := GateInput[Offset + i] + FT_Weights[Row * Gate_FT + i];
    end;

  procedure AddPieces(Pegs : UInt64; colour, piece : integer);
    var
      cell : integer;

    begin
    while Pegs <> 0 do
      begin
      cell := PopLowBit(Pegs);
      AddRow(StmOff, colour * 384 + (piece - 1) * 64 + cell);                    //  white's view
      AddRow(OppOff, (1 - colour) * 384 + (piece - 1) * 64 + (cell xor 56));     //  black's view
      end;
    end;

  begin
  result := 0;
  if ExpertCount = 0 then
    exit;

  if Board.ToPlay = white then
    begin
    StmOff := 0;
    OppOff := Gate_FT;
    end
   else
    begin
    StmOff := Gate_FT;
    OppOff := 0;
    end;

  for j := 0 to Gate_FT - 1 do
    begin
    GateInput[j] := FT_Bias[j];
    GateInput[Gate_FT + j] := FT_Bias[j];
    end;

  AddPieces(Board.WhitePegs and Board.Pawns,   white, pawn);
  AddPieces(Board.WhitePegs and Board.Knights, white, knight);
  AddPieces(Board.WhitePegs and Board.Bishops, white, bishop);
  AddPieces(Board.WhitePegs and Board.Rooks,   white, rook);
  AddPieces(Board.WhitePegs and Board.Queens,  white, queen);
  AddPieces(Board.WhitePegs and Board.Kings,   white, king);
  AddPieces(Board.BlackPegs and Board.Pawns,   black, pawn);
  AddPieces(Board.BlackPegs and Board.Knights, black, knight);
  AddPieces(Board.BlackPegs and Board.Bishops, black, bishop);
  AddPieces(Board.BlackPegs and Board.Rooks,   black, rook);
  AddPieces(Board.BlackPegs and Board.Queens,  black, queen);
  AddPieces(Board.BlackPegs and Board.Kings,   black, king);

  for j := 0 to Gate_In - 1 do     //  ReLU
    if GateInput[j] < 0 then
      GateInput[j] := 0;

  for i := 0 to Gate_Hidden - 1 do
    begin
    sum := Bias1[i];
    for j := 0 to Gate_In - 1 do
      sum := sum + Weights1[i * Gate_In + j] * GateInput[j];
    if sum < 0 then
      sum := 0;
    Hidden1[i] := sum;
    end;

  best := -MaxSingle;
  for expert := 0 to ExpertCount - 1 do
    begin
    sum := Bias2[expert];
    for j := 0 to Gate_Hidden - 1 do
      sum := sum + Weights2[expert * Gate_Hidden + j] * Hidden1[j];
    if sum > best then
      begin
      best := sum;
      result := expert;
      end;
    end;
  end;


// ====================== NNUE functions =======================================

function Load_GameNets : boolean;
  const
    ExpertResource : array[0..MaxExperts - 1] of string =
      ('_MoE_e1', '_MoE_e2', '_MoE_e3', '_MoE_e4', '_MoE_e5', '_MoE_e6', '_MoE_e7', '_MoE_e8');

    SingleNetResource = '_768x896_x2_int16';

  var
    expert : integer;

  begin
  if not Gate_Net.LoadFromResource('_MoE_gate') then
    begin
    Gate_Net.ExpertCount := 0;
    MoE_Active := false;
    MoE_Status := 'not loaded - running the single net';
    result := Game_Nets[0].LoadFromResource(SingleNetResource);
    Game_Net := @Game_Nets[0];
    exit;
    end;

  result := true;
  MoE_Status := 'gate + ' + IntToStr(Gate_Net.ExpertCount) + ' experts, gate ID = $' +
                IntToHex(Int64(Gate_Net.UID_ThisNet), 16);

  for expert := 0 to Gate_Net.ExpertCount - 1 do
    begin
    if not Game_Nets[expert].LoadFromResource(ExpertResource[expert]) then
      begin
      result := false;
      MoE_Status := 'expert ' + IntToStr(expert + 1) + ' : ' + Net_LoadError;
      break;
      end;

    if Game_Nets[expert].UID_ThisNet = 0 then
      begin
      result := false;
      MoE_Status := 'expert ' + IntToStr(expert + 1) + ' is missing UID';
      break;
      end;

    if Game_Nets[expert].UID_Gate <> Gate_Net.UID_ThisNet then
      begin
      result := false;
      MoE_Status := 'expert $' + IntToHex(Int64(Game_Nets[expert].UID_ThisNet), 16) + ' was trained with different gate : $' +
                    IntToHex(Int64(Game_Nets[expert].UID_Gate), 16);
      break;
      end;

    if Game_Nets[expert].UID_ThisNet <> Gate_Net.Expert_UID[expert] then
      begin
      result := false;
      MoE_Status := 'slot #' +  IntToStr(expert + 1) + ' contains wrong expert $' + IntToHex(Int64(Game_Nets[expert].UID_ThisNet), 16);
      break;
      end;
    end;

  MoE_Active := result;
  Game_Net := @Game_Nets[0];
  end;


Initialization

  EvalHashTable.Clear;
  NetLoaded := Load_GameNets;

  if not NetLoaded then
    begin
    FillChar(Game_Net.Weights^, SizeOf(Game_Net.Weights^), 0);
    FillChar(Game_Net.Bias^, SizeOf(Game_Net.Bias^), 0);
    FillChar(Game_Net.OutputWeights^, SizeOf(Game_Net.OutputWeights^), 0);
    FillChar(Game_Net.OutputBias^, SizeOf(Game_Net.OutputBias^), 0);
    end;


  if Detect_x86_64_level >= 4 then
    begin
    GetBias_asm := GetBias_asm_AVX512;
    Add_asm := Add_asm_AVX512;

    UpdateMove_asm := UpdateMove_asm_AVX512;
    UpdateCapture_asm := UpdateCapture_asm_AVX512;
    UpdateSelf_asm := UpdateSelf_asm_AVX512;

    GetEval_asm := GetEval_asm_AVX512;
    end
   else
    begin
    GetBias_asm := GetBias_asm_AVX2;
    Add_asm := Add_asm_AVX2;

    UpdateMove_asm := UpdateMove_asm_AVX2;
    UpdateCapture_asm := UpdateCapture_asm_AVX2;
    UpdateSelf_asm := UpdateSelf_asm_AVX2;

    GetEval_asm := GetEval_asm_AVX2;
    end;


end.
