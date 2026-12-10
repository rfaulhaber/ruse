//! The VM's root set, and the one safepoint that uses it.
//!
//! This file joins the crate's unsafe budget for exactly two items: the `unsafe impl
//! Trace` declaring what the VM keeps alive, and the `unsafe` call into
//! [`Heap::collect`] — the call site the resolved safe-versus-unsafe contract puts the
//! obligation on. Everything else about the VM is ordinary safe Rust.

#![allow(unsafe_code)]

use crate::gc::{Heap, Trace, Tracer};

use super::VmState;

// SAFETY: reports every `Value` the VM owns — each live frame's callee closure, its
// prototype-tree constants, and its full register window, plus every open upvalue cell,
// the global table, the wind and handler lists, the dead evaluation's wind list, the
// boot-time `%unwind-all`, `raise` and `raise-continuable` closures, every held last
// result, and the constants of the most recently compiled prototype. Windows are complete
// root sets by construction: every register in `[base, base + max_window)` was cleared to
// `undefined` at frame entry (or, for a frame a continuation reinstates, copied from a
// snapshot that held only words live when it was taken, with the rest `undefined`) and only
// ever rewritten with live values. While an open block is pending, the top frame's range
// grows to cover it: only a delivery into that frame produces a block, it writes every word
// of `[ret_base, open_top)`, and nothing frees those objects while the block is reported,
// so the words are live even where the block runs past the window. Registers above the
// deepest live window and any open block are neither reported nor ever read again, so stale
// words there are harmless. Open cells must be reported here because closing writes to them
// even after every closure that shared them has died; the variable an open cell names lives
// in a register a frame walk already reports.
unsafe impl Trace for VmState {
    fn trace(&self, tracer: &mut Tracer<'_>) {
        let top_frame = self.frames.len().saturating_sub(1);
        for (i, frame) in self.frames.iter().enumerate() {
            tracer.mark(frame.closure);
            frame.proto.trace_values(tracer);
            let mut end = frame.base + usize::from(frame.proto.max_window);
            if i == top_frame
                && let Some(top) = self.open_top
            {
                end = end.max(top);
            }
            let end = end.min(self.regs.len());
            for &v in self.regs.get(frame.base..end).unwrap_or(&[]) {
                tracer.mark(v);
            }
        }
        for &(_, cell) in &self.open_upvals {
            tracer.mark(cell);
        }
        self.globals.trace_into(tracer);
        tracer.mark(self.winds);
        tracer.mark(self.handlers);
        tracer.mark(self.dead_winds);
        tracer.mark(self.unwind_all);
        tracer.mark(self.raise);
        tracer.mark(self.raise_continuable);
        for &v in &self.last_results {
            tracer.mark(v);
        }
        self.compiled.trace(tracer);
    }
}

/// The dispatch loop's safepoint: collect with the VM state as the root set.
pub(super) fn safepoint(heap: &mut Heap, state: &VmState) {
    // SAFETY: called only at an instruction boundary. The `Trace` impl above reports
    // every register of every live window plus the open block the previous instruction
    // may have left past the top one, every frame's closure and prototype constants, the
    // globals, the wind and handler lists, the dead evaluation's wind list, the
    // `%unwind-all`, `raise` and `raise-continuable` closures, the held results, and the
    // retained compiled prototype — which is every `Value` the VM itself will read again.
    // A continuation reports its own snapshot when it is reached, so a saved stack lives
    // exactly as long as something can still invoke it. Native primitives run entirely
    // between safepoints and never trigger one, so no VM-internal Rust local holds an
    // unrooted `Value` here; the one a restarted run begins with, the error object a VM fault
    // is raised on, is written into the new bottom frame's first register before the loop
    // resumes. Values an *embedder* holds are outside this claim: their documented contract
    // (`Vm::global`, `Vm::execute`, `Vm::compile_only`) is validity until the next
    // evaluation, with `Vm::pins` as the way to hold on longer.
    unsafe {
        heap.collect(state);
    }
}
