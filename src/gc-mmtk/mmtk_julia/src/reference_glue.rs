use crate::JuliaVM;
use crate::julia_types::*;
use mmtk::util::opaque_pointer::*;
use mmtk::util::{Address, ObjectReference};
use mmtk::vm::Finalizable;
use mmtk::vm::ObjectTracer;
use mmtk::vm::ReferenceGlue;
use std::sync::atomic::{AtomicUsize, Ordering};

unsafe extern "C" {
    pub static jl_nothing: *mut jl_value_t;
}

#[derive(Copy, Clone, Eq, Hash, PartialOrd, PartialEq, Debug)]
pub struct JuliaFinalizableObject(pub ObjectReference, pub Address, pub bool);

impl Finalizable for JuliaFinalizableObject {
    #[inline(always)]
    fn get_reference(&self) -> ObjectReference {
        self.0
    }
    #[inline(always)]
    fn set_reference(&mut self, object: ObjectReference) {
        self.0 = object;
    }
    fn keep_alive<T: ObjectTracer>(&mut self, trace: &mut T) {
        self.set_reference(trace.trace_object(self.get_reference()));
        if !self.2 {
            // not a void pointer
            debug_assert!(!self.1.is_zero());
            let objref = unsafe { ObjectReference::from_raw_address_unchecked(self.1) };
            trace.trace_object(objref);
        }
    }
}

pub struct VMReferenceGlue {}

impl VMReferenceGlue {
    // `jl_weakref_t.value` is declared `_Atomic` in julia.h, so access it
    // through its address rather than relying on the layout bindgen gives
    // to `std::atomic<T>`.
    fn referent_slot(reference: ObjectReference) -> Address {
        let reff = reference.to_raw_address().to_ptr::<jl_weakref_t>();
        Address::from_ptr(unsafe { std::ptr::addr_of!((*reff).value) })
    }

    fn load_referent_raw(reference: ObjectReference) -> *mut jl_value_t {
        let value =
            unsafe { Self::referent_slot(reference).atomic_load::<AtomicUsize>(Ordering::Relaxed) };
        value as *mut jl_value_t
    }

    fn set_referent_raw(reference: ObjectReference, referent_raw: *mut jl_value_t) {
        unsafe {
            Self::referent_slot(reference)
                .atomic_store::<AtomicUsize>(referent_raw as usize, Ordering::Relaxed);
        }
    }
}

impl ReferenceGlue<JuliaVM> for VMReferenceGlue {
    type FinalizableType = JuliaFinalizableObject;

    fn set_referent(reference: ObjectReference, referent: ObjectReference) {
        Self::set_referent_raw(reference, referent.to_raw_address().to_mut_ptr());
    }

    fn clear_referent(new_reference: ObjectReference) {
        Self::set_referent_raw(new_reference, unsafe { jl_nothing });
    }

    fn get_referent(object: ObjectReference) -> Option<ObjectReference> {
        let value = Self::load_referent_raw(object);
        if value == unsafe { jl_nothing } {
            None
        } else {
            debug_assert!(
                !value.is_null(),
                "A weak reference {} contains null referent pointer",
                object
            );
            let objref =
                unsafe { ObjectReference::from_raw_address_unchecked(Address::from_ptr(value)) };
            Some(objref)
        }
    }

    fn enqueue_references(_references: &[ObjectReference], _tls: VMWorkerThread) {}
}
