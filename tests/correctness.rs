use addr2line::Loader;
use fallible_iterator::FallibleIterator;
use findshlibs::{IterationControl, SharedLibrary, TargetSharedLibrary};

fn executable_bias(ctx: &Loader) -> u64 {
    let module_base = ctx.relative_address_base();
    let mut bias = None;
    TargetSharedLibrary::each(|lib| {
        bias = Some((lib.virtual_memory_bias().0 as u64).wrapping_sub(module_base));
        IterationControl::Break
    });
    bias.unwrap()
}

#[test]
#[allow(clippy::fn_to_numeric_cast)]
fn correctness() {
    let path = std::env::current_exe().unwrap();
    let ctx = Loader::new(&path).unwrap();
    let bias = executable_bias(&ctx);

    #[allow(unused_mut)]
    let mut test = |sym: u64, expected_prefix: &str| {
        let ip = sym.wrapping_sub(bias);

        let frames = ctx.find_frames(ip).unwrap();
        let frame = frames.last().unwrap().unwrap();
        let name = frame.function.as_ref().unwrap().demangle().unwrap();
        // Old rust versions generate DWARF with wrong linkage name,
        // so only check the start.
        if !name.starts_with(expected_prefix) {
            panic!("incorrect name '{}', expected {:?}", name, expected_prefix);
        }
    };

    test(
        test_function as *const () as u64,
        "correctness::test_function",
    );
    test(
        small::test_function as *const () as u64,
        "correctness::small::test_function",
    );
    test(auxiliary::foo as *const () as u64, "auxiliary::foo");
}

mod small {
    pub fn test_function() {
        println!("y");
    }
}

fn test_function() {
    println!("x");
}

#[test]
fn zero_function() {
    let path = std::env::current_exe().unwrap();
    let ctx = Loader::new(&path).unwrap();
    for probe in 0..10 {
        // Test that we aren't finding large numbers of functions all at
        // low addresses. We do need to allow for a large amount of
        // inlined functions, so we allow for 20 frames.
        assert!(ctx.find_frames(probe).unwrap().count().unwrap() < 20);
    }
}

#[test]
fn max_address() {
    let path = std::env::current_exe().unwrap();
    let ctx = Loader::new(&path).unwrap();
    let probe = u64::MAX;
    assert!(ctx.find_location(probe).unwrap().is_none());
    assert_eq!(ctx.find_frames(probe).unwrap().count().unwrap(), 0);
}

// TODO: on macOS, `Loader::find_location_range` returns addresses relative to the .o
#[cfg(not(target_vendor = "apple"))]
#[test]
#[allow(clippy::fn_to_numeric_cast)]
fn empty_location_range() {
    let path = std::env::current_exe().unwrap();
    let ctx = Loader::new(&path).unwrap();
    let bias = executable_bias(&ctx);
    let rows = |low, high| -> Vec<(u64, u64)> {
        let iter = ctx.find_location_range(low, high).unwrap();
        Iterator::map(iter, |(addr, size, _)| (addr, size)).collect()
    };

    // Find a row that is large enough to have two addresses strictly inside it.
    let func = (test_function as *const () as u64).wrapping_sub(bias);
    let &(addr, _) = rows(func, func + 16)
        .iter()
        .find(|(_, size)| *size > 2)
        .unwrap();
    let probe = addr + 1;

    // Sanity check: a non-empty range starting inside the row finds it.
    assert!(rows(probe, probe + 1).iter().any(|&(a, _)| a == addr));

    // Empty and inverted ranges contain no addresses.
    assert_eq!(rows(probe, probe), []);
    assert_eq!(rows(probe + 1, probe), []);
    assert_eq!(rows(u64::MAX, u64::MAX), []);
    assert_eq!(rows(u64::MAX, 0), []);
}
