\ The task control block and the offsets the engine's task entry loads from it,
\ shared by the engine and the TASK library.
package TASK-ABI
public

0 constant EMPTY
1 constant CONSTRUCTED
2 constant RUNNING
3 constant DONE
4 constant HALT-REQ

private
BEGIN-STRUCTURE SEMAPHORE-SIZE
public
   dup constant SEM-GUARD-OFF
private
   CELL +FIELD SEM.GUARD
public
   dup constant SEM-OBJ-OFF
private
   \ Linux sem_t or Darwin Mach port storage.
   $20 +FIELD SEM.OBJ
END-STRUCTURE

public
SEMAPHORE-SIZE constant SEMAPHORE-BYTES

private
BEGIN-STRUCTURE TCB-SIZE
public
   CELL +FIELD TCB.SIZE
   dup constant XT-OFF
   CELL +FIELD TCB.XT-CELL
   CELL +FIELD TCB.THREAD
   dup constant STACK-OFF
   PTR-FIELD: TCB.STACK
   CELL +FIELD TCB.STACK-U
   dup constant REGION-OFF
   PTR-FIELD: TCB.REGION
   dup constant REGION-U-OFF
   CELL +FIELD TCB.REGION-U
   dup constant DBASE-OFF
   CELL +FIELD TCB.DBASE
   dup constant NDICT-OFF
   CELL +FIELD TCB.NDICT
   dup constant CP-OFF
   CELL +FIELD TCB.CP
   dup constant STATUS-OFF
   CELL +FIELD TCB.STATUS
   CELL +FIELD TCB.STOP
   CELL +FIELD TCB.RET
   CELL +FIELD TCB.USER-XT-CELL
   \ The one cell a run whose quotation takes one is started with.
   CELL +FIELD TCB.ARG-CELL
   PTR-FIELD: TCB.RSTACK
   CELL +FIELD TCB.RSTACK-U
   PTR-FIELD: TCB.LSTACK
   CELL +FIELD TCB.LSTACK-U
   CELL +FIELD TCB.THROW
   \ The task's own wake-up semaphore, and the hint cell beside it
   \ (src/lib/task.f's park machine).
   dup constant PARK-OFF
   SEMAPHORE-BYTES +FIELD TCB.PARK
   CELL +FIELD TCB.HINT
   \ The task's queue: its epoll descriptor in the low 32 bits and its wake
   \ eventfd in the high 32, 0 for none, -1 for none with a wake owed to it
   \ (src/lib/task.f's queue machine). Closed when its run is released.
   dup constant QUEUE-OFF
   CELL +FIELD TCB.QUEUE
   \ The QUEUE-WAKEs in flight on the queue; its close waits until none are.
   dup constant WAKERS-OFF
   CELL +FIELD TCB.WAKERS
   CELL +FIELD TCB.RESULT
   CELL +FIELD TCB.RESULT-SET
   \ 1 once a thread has claimed the run's release, else 0.
   CELL +FIELD TCB.RELEASER
   \ The head of the task's declared cleanups: 0 for none, else the entry plus one.
   dup constant EXIT-SLOT-OFF
   CELL +FIELD TCB.EXIT-SLOT
   SEMAPHORE-BYTES +FIELD TCB.DONE
   \ The head of its run cleanups, the same way.
   CELL +FIELD TCB.EXIT-RUN
END-STRUCTURE

TCB-SIZE constant TCB-BYTES

;package
