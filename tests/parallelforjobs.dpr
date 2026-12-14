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
       fStarts:array[0..36] of TPasMPInt32;
       fLengths:array[0..36] of TPasMPInt32;
      public
       procedure Visit(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;
                       const aFirst,aLast:TPasMPNativeInt);
       procedure Run(const aPool:TPasMP);
       procedure StaticVisit(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;
                             const aFirst,aLast:TPasMPNativeInt);
       procedure CheckRanges(const aPool:TPasMP);
     end;

procedure TProbe.Visit(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;
                       const aFirst,aLast:TPasMPNativeInt);
var Index:TPasMPNativeInt;
begin
 for Index:=aFirst to aLast do begin
  inc(fVisits[Index]);
 end;
end;

procedure TProbe.StaticVisit(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;
                             const aFirst,aLast:TPasMPNativeInt);
begin
 if (aData=pointer(self)) and (aFirst>=17) and (aFirst<54) then begin
  TPasMPInterlocked.Increment(fStarts[aFirst-17]);
  fLengths[aFirst-17]:=(aLast-aFirst)+1;
 end;
end;

procedure VisitRange(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;
                     const aFirst,aLast:TPasMPNativeInt);
begin
 TProbe(aData).StaticVisit(aJob,aThreadIndex,aData,aFirst,aLast);
end;

procedure TProbe.CheckRanges(const aPool:TPasMP);
var Index,Round,Parts,Size,Next:TPasMPInt32;
begin

 // Both callback forms must publish the same nonzero-based ranges before returning.
 for Round:=1 to Rounds do begin
  aPool.ParallelForStatic(self,17,53,StaticVisit);
  aPool.ParallelForStatic(self,17,53,VisitRange);
  aPool.ParallelForStatic(self,17,16,VisitRange);
 end;

 Parts:=aPool.CountJobWorkerThreads;
 if (4*Parts)<=37 then begin
  Parts:=4*Parts;
 end;
 Next:=0;
 for Index:=0 to Parts-1 do begin
  Size:=37 div Parts;
  if Index<(37 mod Parts) then begin
   inc(Size);
  end;
  if (fStarts[Next]<>(2*Rounds)) or (fLengths[Next]<>Size) then begin
   raise Exception.CreateFmt('Invalid static range at %d, count %d size %d',[Next,fStarts[Next],fLengths[Next]]);
  end;
  inc(Next,Size);
 end;

 // A large minimum keeps the tail in the single range.
 aPool.ParallelForStatic(self,17,53,StaticVisit,40);
 if (fStarts[0]<>((2*Rounds)+1)) or (fLengths[0]<>37) then begin
  raise Exception.Create('Invalid unsplit static range');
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
   Probe.CheckRanges(Pool);
  finally
   Probe.Free;
  end;
 finally
  Pool.Free;
 end;

 writeln('PASS ',Rounds,' parallel jobs and balanced static ranges');

end.
