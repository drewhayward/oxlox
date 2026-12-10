use std::cell::RefCell;
use std::fmt::Debug;
use std::{
    cell::{Ref, RefMut},
    ptr::NonNull,
};

/// Stub trait for now which will define what an entry needs to provide to the heap to allow
/// collection, tracing etc.
trait GcManaged {}

/// A heap allocation owned by [GcHeap].
///
/// See [GcHeap] for more information
#[derive(Debug)]
struct GcEntry<T> {
    value: RefCell<T>,
}

impl<T> GcManaged for GcEntry<T> {}

/// A handle to a heap allocation containing a value of type `T`.
///
/// Uses RefCell to safely manage access, [GcHeap] is responsible for dropping the underlying
/// object
#[derive(Debug)]
pub struct Gc<T> {
    entry: NonNull<GcEntry<T>>,
}

impl<T> Gc<T> {
    /// Obtain a [Ref] to the underlying GC object
    pub fn borrow(&self) -> Ref<'_, T> {
        // SAFETY
        // GcHeap enforces that an entry will remain valid until all reachable Gc refs are gone
        let entry = unsafe { &*NonNull::as_ptr(self.entry) };

        entry.value.borrow()
    }

    /// Obtain a [RefMut] to the underlying GC object
    pub fn borrow_mut(&self) -> RefMut<'_, T> {
        // SAFETY
        // GcHeap enforces that an entry will remain valid until all reachable Gc refs are gone
        let entry = unsafe { &*NonNull::as_ptr(self.entry) };

        entry.value.borrow_mut()
    }
}

impl<T> Clone for Gc<T> {
    fn clone(&self) -> Self {
        Gc { entry: self.entry }
    }
}

/// Lox runtime heap which implements garbage collection using mark-and-sweep.
///
/// Objects are allocated by [GcHeap::allocate] which returns a [Gc] smart pointer.
/// Access is mediated via [Gc::borrow] and [Gc::borrow_mut] which return
/// `Ref<T>`/`RefMut<T>` respectively.
pub struct GcHeap {
    /// Owns the allocations behind typed GC handles.
    entries: Vec<Box<dyn GcManaged>>,

    // TODO: add back string interning
}

impl GcHeap {
    pub fn new() -> GcHeap {
        GcHeap {
            entries: Vec::new(),
        }
    }

    /// Allocate an object on the heap and register it with the garbage collector.
    pub fn allocate<T: 'static>(&mut self, object: T) -> Gc<T> {
        let mut entry = Box::new(GcEntry {
            value: RefCell::new(object),
        });

        let gcref = Gc {
            entry: NonNull::from_mut(entry.as_mut()),
        };

        self.entries.push(entry);

        gcref
    }

    // TODO: Implement mark & sweep
}

impl Debug for GcHeap {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("GcHeap")
            .field("entry_count", &self.entries.len())
            .finish_non_exhaustive()
    }
}

// impl Drop for GcHeap {
//     fn drop(&mut self) {
//         let mut current = self.root;
//         while let Some(obj) = current {
//             // SAFETY
//             // This ptr was allocated by Box for type GcEntry and has not been freed by a GC
//             // collection. We are now transferring responsibility of dropping to this local Box
//             let mut entry = unsafe { Box::from_raw(NonNull::as_ptr(obj)) };
//
//             current = entry.next.take();
//         }
//     }
// }

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn shares_memory() {
        let mut heap = GcHeap::new();

        let ref1: Gc<String> = heap.allocate("foo".to_string());
        let ref2 = ref1.clone();

        {
            let mut a = ref2.borrow_mut();
            *a = "bar".to_string();
        }

        let b = ref1.borrow();
        assert_eq!(*b, "bar");
    }

    #[test]
    fn supports_non_clone_payloads() {
        struct Payload(i32);

        let mut entry = GcEntry {
            value: RefCell::new(Payload(1)),
        };
        let handle: Gc<Payload> = Gc {
            entry: NonNull::from(&mut entry),
        };
        let cloned = handle.clone();

        cloned.borrow_mut().0 = 2;
        assert_eq!(handle.borrow().0, 2);
    }

    #[test]
    #[should_panic]
    fn panics_on_double_mut() {
        let mut heap = GcHeap::new();

        let obj1 = "foo".to_string();

        let ref1 = heap.allocate(obj1);
        let ref2 = ref1.clone();

        let a = ref1.borrow_mut();
        let b = ref2.borrow_mut();

        println!("{:?} {:?}", a, b);
    }
}
