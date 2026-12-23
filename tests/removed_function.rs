use addr2line::Context;
use gimli::{EndianSlice, LittleEndian};

const ABBREV: &[u8] = &[
    // 1: DW_TAG_compile_unit, has children
    1, 0x11, 1, //
    0x03, 0x08, // DW_AT_name, DW_FORM_string
    0x11, 0x01, // DW_AT_low_pc, DW_FORM_addr
    0x12, 0x06, // DW_AT_high_pc, DW_FORM_data4
    0x10, 0x17, // DW_AT_stmt_list, DW_FORM_sec_offset
    0, 0, //
    // 2: DW_TAG_subprogram, no children
    2, 0x2e, 0, //
    0x03, 0x08, // DW_AT_name, DW_FORM_string
    0x11, 0x01, // DW_AT_low_pc, DW_FORM_addr
    0x12, 0x06, // DW_AT_high_pc, DW_FORM_data4
    0, 0, //
    0,
];

/// Append `body` with a 32-bit length before it.
fn push_with_length(section: &mut Vec<u8>, body: &[u8]) {
    section.extend((body.len() as u32).to_le_bytes());
    section.extend(body);
}

/// Append a unit that has one function and one row, which both cover the unit.
fn push_unit(info: &mut Vec<u8>, line: &mut Vec<u8>, name: &str, begin: u64, size: u16) {
    let name = [name.as_bytes(), &[0]].concat();
    let range = [&begin.to_le_bytes()[..], &u32::from(size).to_le_bytes()].concat();

    let mut unit = vec![4, 0, 0, 0, 0, 0, 8]; // version, debug_abbrev_offset, address_size
    unit.extend([&[1], &name[..], &range, &(line.len() as u32).to_le_bytes()].concat());
    unit.extend([&[2], &name[..], &range].concat());
    unit.push(0); // end of children
    push_with_length(info, &unit);

    // minimum_instruction_length, maximum_operations_per_instruction, default_is_stmt,
    // line_base, line_range, opcode_base, standard_opcode_lengths, end of include_directories
    let mut header = vec![1, 1, 1, 0xfb, 14, 10, 0, 1, 1, 1, 1, 0, 0, 0, 1, 0];
    header.extend(&name);
    header.extend([0, 0, 0, 0]); // directory, time, size, end of file_names
    let mut program = vec![4, 0]; // version
    push_with_length(&mut program, &header);
    program.extend([0, 9, 2]); // DW_LNE_set_address
    program.extend(begin.to_le_bytes());
    program.push(1); // DW_LNS_copy
    program.push(9); // DW_LNS_fixed_advance_pc
    program.extend(size.to_le_bytes());
    program.extend([0, 1, 1]); // DW_LNE_end_sequence
    push_with_length(line, &program);
}

/// Check which unit, function and file each address belongs to.
fn check(units: &[(&str, u64, u16)], lookups: &[(u64, &str)]) {
    let (mut info, mut line) = (Vec::new(), Vec::new());
    for &(name, begin, size) in units {
        push_unit(&mut info, &mut line, name, begin, size);
    }
    let dwarf = gimli::Dwarf::load(|id| {
        let data = match id {
            gimli::SectionId::DebugAbbrev => ABBREV,
            gimli::SectionId::DebugInfo => &info,
            gimli::SectionId::DebugLine => &line,
            _ => &[],
        };
        Ok::<_, gimli::Error>(EndianSlice::new(data, LittleEndian))
    });
    let ctx = Context::from_dwarf(dwarf.unwrap()).unwrap();

    for &(probe, name) in lookups {
        let unit = ctx.find_dwarf_and_unit(probe).skip_all_loads().unwrap();
        assert_eq!(unit.name.unwrap().slice(), name.as_bytes(), "{probe:#x}");

        let location = ctx.find_location(probe).unwrap().unwrap();
        assert_eq!(location.file, Some(name), "{probe:#x}");

        let mut frames = ctx.find_frames(probe).skip_all_loads().unwrap();
        let frame = frames.next().unwrap().unwrap();
        assert_eq!(frame.function.unwrap().raw_name().unwrap(), name);
        assert_eq!(frame.location.unwrap().file, Some(name), "{probe:#x}");
        assert!(frames.next().unwrap().is_none());
    }
}

#[test]
fn removed_function_covers_other_unit() {
    let live = ("live", 0x1000, 0x3000);
    let removed = ("removed", 0, 0x2000);
    let lookups = [(0x1000, "live"), (0x1fff, "live"), (0x2000, "live")];
    check(&[live, removed], &lookups);
    check(&[removed, live], &lookups);
}

#[test]
fn removed_function_and_code_at_zero() {
    let first = ("first", 0, 0x100);
    let second = ("second", 0x100, 0x200);
    let removed = ("removed", 0, 0x200);
    let lookups = [
        (0, "first"),
        (0xff, "first"),
        (0x100, "second"),
        (0x1ff, "second"),
    ];
    check(&[first, second, removed], &lookups);
    check(&[removed, second, first], &lookups);
}
