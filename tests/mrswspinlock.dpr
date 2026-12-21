// Both spin lock overloads must preserve existing readers and writers when a write attempt fails.
program mrswspinlock;
{$ifdef fpc}
 {$mode delphi}
{$endif}
{$ifdef MSWINDOWS}
 {$apptype console}
{$endif}

uses {$if defined(fpc) and defined(unix)}cthreads,{$ifend}
     SysUtils,PasMP;

// The first failed check identifies the lock operation that broke the expected sequence.
procedure Check(const aCondition:boolean;const aMessage:string);
begin
 if not aCondition then begin
  raise Exception.Create(aMessage);
 end;
end;

// The instance must remain readable after a failed write attempt.
procedure TestInstance;
var Lock:TPasMPMultipleReaderSingleWriterSpinLock;
begin
 Lock:=TPasMPMultipleReaderSingleWriterSpinLock.Create;
 try
  Lock.AcquireRead;
  Check(not Lock.TryAcquireWrite,'Instance accepted a writer with one reader');
  Check(Lock.TryAcquireRead,'Instance blocked a second reader');
  Check(not Lock.TryAcquireWrite,'Instance accepted a writer with two readers');
  Lock.ReleaseRead;
  Lock.ReleaseRead;

  // Only the first writer can acquire the free lock.
  Check(Lock.TryAcquireWrite,'Instance blocked a writer after both readers left');
  Check(not Lock.TryAcquireWrite,'Instance accepted a second writer');
  Check(not Lock.TryAcquireRead,'Instance accepted a reader during a write');
  Lock.ReleaseWrite;
 finally
  Lock.Free;
 end;
end;

// The class methods expose the reader count and writer bit directly.
procedure TestLockState;
var LockState:TPasMPInt32;
begin
 LockState:=0;
 TPasMPMultipleReaderSingleWriterSpinLock.AcquireRead(LockState);
 Check(not TPasMPMultipleReaderSingleWriterSpinLock.TryAcquireWrite(LockState),'Writer displaced a reader');
 Check(LockState=2,'Failed write changed the reader count');
 TPasMPMultipleReaderSingleWriterSpinLock.ReleaseRead(LockState);
 Check(LockState=0,'Reader did not release the lock');

 // A failed second attempt must leave the writer bit set.
 Check(TPasMPMultipleReaderSingleWriterSpinLock.TryAcquireWrite(LockState),'Writer could not acquire the free lock');
 Check(LockState=1,'Writer did not set the writer bit');
 Check(not TPasMPMultipleReaderSingleWriterSpinLock.TryAcquireWrite(LockState),'Second writer acquired the lock');
 Check(LockState=1,'Failed write cleared the writer bit');
 TPasMPMultipleReaderSingleWriterSpinLock.ReleaseWrite(LockState);
 Check(LockState=0,'Writer did not release the lock');
end;

begin
 TestInstance;
 TestLockState;
 writeln('PASS spin lock write attempts for both overloads');
end.
