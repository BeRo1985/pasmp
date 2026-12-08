program parallelforjobs;
{$ifdef fpc}
 {$mode delphi}
{$endif}
{$ifdef MSWINDOWS}
 {$apptype console}
{$endif}

uses {$if defined(fpc) and defined(unix)}cthreads,{$ifend}
     SysUtils,PasMP;

const Rounds=1000;

type TProbe=class
      private
       fVisits:array[0..6] of TPasMPInt32;
      public
       procedure Visit(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;
                       const aFirst,aLast:TPasMPNativeInt);
       procedure Run(const aPool:TPasMP);
     end;

procedure TProbe.Visit(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;
                       const aFirst,aLast:TPasMPNativeInt);
var Index:TPasMPNativeInt;
begin
 for Index:=aFirst to aLast do begin
  inc(fVisits[Index]);
 end;
end;

procedure TProbe.Run(const aPool:TPasMP);
var Round,Index:TPasMPInt32;
begin

 // Reuse both root and child jobs to exercise the inline payload and the allocator's free list.
 for Round:=1 to Rounds do begin
  aPool.Invoke(aPool.ParallelFor(nil,0,high(fVisits),Visit,1,PasMPDefaultDepth,nil,0,0,0,true));
 end;

 for Index:=0 to high(fVisits) do begin
  if fVisits[Index]<>Rounds then begin
   raise Exception.CreateFmt('Index %d visited %d times, expected %d',[Index,fVisits[Index],Rounds]);
  end;
 end;

end;

var Pool:TPasMP;
    Probe:TProbe;
begin

 Pool:=TPasMP.Create(8);
 try
  Probe:=TProbe.Create;
  try
   Probe.Run(Pool);
  finally
   Probe.Free;
  end;
 finally
  Pool.Free;
 end;

 writeln('PASS ',Rounds,' parallel jobs and all work items');

end.
