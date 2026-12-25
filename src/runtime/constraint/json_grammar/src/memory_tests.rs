//! What schemas that reference themselves or fan out may allocate. The C++
//! tests check that they compile quickly and what they are refused with.
// Counting needs an allocator, and an allocator is unsafe code. This one passes
// every call to the system's unchanged.
#![allow(unsafe_code)]

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;

use crate::error::Failure;
use crate::syntax::{TaggedArguments, ToolSyntax};
use crate::tests::Sets;
use crate::tools;

const MIB: usize = 1 << 20;

/// Counts what each thread holds, as tests run side by side.
struct Counting;

thread_local! {
    static LIVE: Cell<usize> = const { Cell::new(0) };
    static PEAK: Cell<usize> = const { Cell::new(0) };
}

fn count(added: usize, removed: usize) {
    // Memory another thread allocated may be freed here.
    let live = (LIVE.get() + added).saturating_sub(removed);
    LIVE.set(live);
    PEAK.set(PEAK.get().max(live));
}

// SAFETY: every call goes to `System` with the caller's arguments.
unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        count(layout.size(), 0);
        // SAFETY: the caller keeps this function's contract, which is the same.
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, block: *mut u8, layout: Layout) {
        count(0, layout.size());
        // SAFETY: as above.
        unsafe { System.dealloc(block, layout) }
    }

    unsafe fn realloc(&self, block: *mut u8, layout: Layout, size: usize) -> *mut u8 {
        // The old block lives until the new one is filled.
        count(size, 0);
        count(0, layout.size());
        // SAFETY: as above.
        unsafe { System.realloc(block, layout, size) }
    }
}

#[global_allocator]
static ALLOCATOR: Counting = Counting;

/// The most that `call` holds at once, beyond what is held before it.
fn peak(call: impl FnOnce()) -> usize {
    let before = LIVE.get();
    PEAK.set(before);
    call();
    PEAK.get() - before
}

fn tagged(raw_value_open: &str, typed_value_open: &str) -> ToolSyntax {
    ToolSyntax {
        open: b"<call>".to_vec(),
        name_prefix: b"<function=".to_vec(),
        name_suffix: b">\n".to_vec(),
        close: b"</function></call>".to_vec(),
        tagged: Some(TaggedArguments {
            parameter_open: b"<parameter=".to_vec(),
            raw_value_open: raw_value_open.as_bytes().to_vec(),
            typed_value_open: typed_value_open.as_bytes().to_vec(),
            value_close: b"\n</parameter>\n".to_vec(),
            ..TaggedArguments::default()
        }),
        ..ToolSyntax::default()
    }
}

fn references(target: &str, count: usize) -> String {
    vec![format!(r##"{{"$ref":"#/$defs/{target}"}}"##); count].join(",")
}

#[test]
fn the_counter_sees_allocations() {
    let held = peak(|| drop(std::hint::black_box(vec![0u8; 3 * MIB])));
    assert!((3 * MIB..4 * MIB).contains(&held), "{held}");
}

#[test]
fn recursive_combinators_stay_small() {
    let syntaxes = [None, Some(tagged(">\n", ">\n")), Some(tagged(" text>", " json>"))];
    for kind in ["allOf", "anyOf", "oneOf"] {
        for branches in [2, 12, 32] {
            let schema = format!(
                r##"{{"type":"object","$defs":{{"a":{{"{kind}":[{}]}}}},"properties":{{"x":{{"$ref":"#/$defs/a"}}}}}}"##,
                references("a", branches)
            );
            let held = peak(|| {
                for strict in [false, true] {
                    for syntax in &syntaxes {
                        let grammar = tools::arguments(&schema, strict, syntax.as_ref(), &Sets);
                        assert!(strict || grammar.is_ok(), "{schema}: {grammar:?}");
                    }
                    let _ = tools::response(&schema, strict, false, &Sets);
                }
            });
            assert!(held < 64 * MIB, "{kind} {branches}: {held}");
        }
    }
}

#[test]
fn fan_out_is_refused_before_it_grows() {
    let (branches, length) = (16, 6);
    let defs: String = (0..length)
        .map(|i| {
            format!(r#""d{i}":{{"anyOf":[{}]}},"#, references(&format!("d{}", i + 1), branches))
        })
        .collect();
    let any_of = format!(r#"{{"anyOf":[{}],"minLength":1}}"#, references("d0", branches));
    for value in [r##"{"$ref":"#/$defs/d0","minLength":1}"##, &any_of] {
        let schema = format!(
            r#"{{"type":"object","$defs":{{{defs}"d{length}":{{"type":"string"}}}},"properties":{{"x":{value}}},"required":["x"],"additionalProperties":false}}"#
        );
        let held = peak(|| {
            let reason = "schema intersection exceeds its resource budget".to_owned();
            let refused = tools::response(&schema, true, false, &Sets).err();
            assert_eq!(refused, Some(Failure::Rejected(reason)));
        });
        assert!(held < 256 * MIB, "{held}");
    }
}
