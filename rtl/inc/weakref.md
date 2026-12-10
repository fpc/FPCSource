# Weak interface references: design

A field or variable of a COM interface type marked `[Weak]` does not keep its object alive,
and is cleared once that object is destroyed.

This file describes how the RTL does that (`rtl/inc/weakref.inc`). 

## The pieces

**The block.** For each object that is weakly referenced, and for each interface pointer of that object that is stored in a weak reference,
there is one small block on the heap. It holds the following information:
- `Target`: the interface pointer, or nil once the object is gone;
- `Instance`: the object, or nil once it is gone;
- `WeakCount`: how many weak references use the block;
- `Next`: the next block of the same object.

**The weak field.** A `[Weak]` field or variable holds a pointer to a block, or nil.
It is still one pointer in size - but no longer holds the interface pointer directly.

**The object.** Every `TObject` already has a hidden pointer slot for its monitor
(`_MonitorData`).
When an object is first weakly referenced, that slot is changed to point to a small
side record holding two things:
the old monitor data, and the list of the object's blocks.
The lowest bit of the slot is set to show that the slot now points to a side record.
`TMonitor` ignores that bit, so locking still works.

Objects that are never weakly referenced are not changed at all.

## What happens when

**Storing an interface in a weak field.**

2. 1. The RTL asks the interface for its object.
2. It looks in the object's list for a block with the same interface pointer and adds one to its count.
3. If there is no such block, it creates one and puts it in the list. 
   If the object has no side record yet, it creates that first.
4. The block the field named before loses one count.

**Copying a record or object that has a weak field.**

The copy names the same block, and the block's count goes up by one. Nothing else is recorded.

**Finalizing or overwriting a weak field.**

The block's count goes down by one.
When it reaches zero, the block is taken out of its object's list (if the object still exists) and freed.

**Reading a weak field.**
The compiler reads the block's `Target`, or nil if the field has no block.
The result is used like any other interface value: assigning it to an ordinary variable counts that variable as usual.

**Destroying the object.**
`TObject.CleanupInstance` checks the lowest bit of the hidden slot.
If it is set, the RTL sets `Target` and `Instance` to nil in each of the object's blocks,
puts the old monitor data back, and frees the side record.
The blocks stay as long as fields still point to them, and from then on those fields read nil.

## Locking

One global lock protects the block lists: creating a block, taking a block out of a list,
and clearing the blocks when an object is destroyed.
Reading a field and changing a count do not take the lock: counts are changed with atomic instructions.
A block whose count has reached zero is never reused, so exactly one thread frees it.

## Consequences

- **Moving memory is safe.** Records with weak fields can be moved as raw bytes 
  (`Move`, sorting, growing a dynamic array, the generic containers). 
  The block does not care where the field is.
- **Fields hold a block, not an interface.** Code that looks at the field's bytes directly 
   (`@Field`, `absolute`, untyped parameters, assembler) sees the block pointer.
   The RTTI routines (`GetInterfaceProp`, `SetInterfaceProp`, the raw variants, `TRttiField`, `TRttiProperty`) know about this and go through the block.
- **Interfaces without a Pascal object** (for example a foreign COM object) get a block that is never linked to an object. 
   The field never reads nil for them.
- **Threads.** As in Delphi, reading a weak field while another thread destroys its object is not safe.
- **Platforms.** Weak references need the monitor slot. On targets without monitor support, `[Weak]` on an interface reference is a compile error.
