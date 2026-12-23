use addr2line::Context;
use gimli::{EndianSlice, LittleEndian};

const LOW_PC: u64 = 0x1000;
const SIZE: u32 = 0x100;
const PROBE: u64 = 0x1010;

const ABBREV: &[u8] = &[
    // 1: DW_TAG_compile_unit, has children
    1, 0x11, 1, //
    0x03, 0x08, // DW_AT_name, DW_FORM_string
    0x13, 0x0b, // DW_AT_language, DW_FORM_data1
    0x10, 0x17, // DW_AT_stmt_list, DW_FORM_sec_offset
    0x11, 0x01, // DW_AT_low_pc, DW_FORM_addr
    0x12, 0x06, // DW_AT_high_pc, DW_FORM_data4
    0, 0, //
    // 2: DW_TAG_subprogram, has children
    2, 0x2e, 1, //
    0x03, 0x08, // DW_AT_name, DW_FORM_string
    0x11, 0x01, // DW_AT_low_pc, DW_FORM_addr
    0x12, 0x06, // DW_AT_high_pc, DW_FORM_data4
    0, 0, //
    // 3: DW_TAG_inlined_subroutine, no children
    3, 0x1d, 0, //
    0x03, 0x08, // DW_AT_name, DW_FORM_string
    0x11, 0x01, // DW_AT_low_pc, DW_FORM_addr
    0x12, 0x06, // DW_AT_high_pc, DW_FORM_data4
    0x58, 0x0b, // DW_AT_call_file, DW_FORM_data1
    0x59, 0x0b, // DW_AT_call_line, DW_FORM_data1
    0, 0, //
    0,
];

/// Append `body` with a 32-bit length before it.
fn push_with_length(section: &mut Vec<u8>, body: &[u8]) {
    section.extend((body.len() as u32).to_le_bytes());
    section.extend(body);
}

/// Append a line program that has one file and no rows.
fn push_line_program(debug_line: &mut Vec<u8>, file: &str) {
    let mut header = vec![
        1,    // minimum_instruction_length
        1,    // maximum_operations_per_instruction
        1,    // default_is_stmt
        0xfb, // line_base
        14,   // line_range
        1,    // opcode_base
        0,    // end of include_directories
    ];
    header.extend(file.as_bytes());
    header.extend([0, 0, 0, 0]); // end of name, directory, time, size
    header.push(0); // end of file_names

    let mut program = vec![4, 0]; // version
    push_with_length(&mut program, &header);
    push_with_length(debug_line, &program);
}

/// Append a unit that covers `LOW_PC..LOW_PC + SIZE`.
fn push_unit(debug_info: &mut Vec<u8>, name: &str, language: u8, line_offset: u32, dies: &[u8]) {
    let mut unit = vec![
        4, 0, // version
        0, 0, 0, 0, // debug_abbrev_offset
        8, // address_size
    ];
    push_die(&mut unit, 1, name);
    unit.push(language);
    unit.extend(line_offset.to_le_bytes());
    push_range(&mut unit);
    unit.extend(dies);
    unit.push(0); // end of children
    push_with_length(debug_info, &unit);
}

fn push_die(unit: &mut Vec<u8>, abbrev: u8, name: &str) {
    unit.push(abbrev);
    unit.extend(name.as_bytes());
    unit.push(0);
}

fn push_range(unit: &mut Vec<u8>) {
    unit.extend(LOW_PC.to_le_bytes());
    unit.extend(SIZE.to_le_bytes());
}

/// Two units whose ranges both contain `PROBE`, but only the second unit has a
/// function there.
fn context() -> Context<EndianSlice<'static, LittleEndian>> {
    let mut debug_line = Vec::new();
    push_line_program(&mut debug_line, "first.cpp");
    let second_line_offset = debug_line.len() as u32;
    push_line_program(&mut debug_line, "second.c");

    let mut function = Vec::new();
    push_die(&mut function, 2, "caller");
    push_range(&mut function);
    push_die(&mut function, 3, "inlined");
    push_range(&mut function);
    function.extend([1, 42]); // call_file, call_line
    function.push(0); // end of children

    let c_plus_plus = gimli::DW_LANG_C_plus_plus.0 as u8;
    let c = gimli::DW_LANG_C99.0 as u8;
    let mut debug_info = Vec::new();
    push_unit(&mut debug_info, "first.cpp", c_plus_plus, 0, &[]);
    push_unit(
        &mut debug_info,
        "second.c",
        c,
        second_line_offset,
        &function,
    );

    let debug_info: &[u8] = debug_info.leak();
    let debug_line: &[u8] = debug_line.leak();
    let dwarf = gimli::Dwarf::load(|id| {
        let data = match id {
            gimli::SectionId::DebugAbbrev => ABBREV,
            gimli::SectionId::DebugInfo => debug_info,
            gimli::SectionId::DebugLine => debug_line,
            _ => &[],
        };
        Ok::<_, gimli::Error>(EndianSlice::new(data, LittleEndian))
    })
    .unwrap();
    Context::from_dwarf(dwarf).unwrap()
}

#[test]
fn find_dwarf_and_unit() {
    let ctx = context();
    let unit = ctx.find_dwarf_and_unit(PROBE).skip_all_loads().unwrap();
    assert_eq!(unit.name.unwrap().to_string().unwrap(), "second.c");
}

#[test]
fn find_frames() {
    let ctx = context();
    let mut frames = ctx.find_frames(PROBE).skip_all_loads().unwrap();

    let inlined = frames.next().unwrap().unwrap();
    assert_eq!(inlined.function.unwrap().raw_name().unwrap(), "inlined");

    let caller = frames.next().unwrap().unwrap();
    let location = caller.location.unwrap();
    assert_eq!(location.file, Some("second.c"));
    assert_eq!(location.line, Some(42));
    let function = caller.function.unwrap();
    assert_eq!(function.raw_name().unwrap(), "caller");
    assert_eq!(function.language, Some(gimli::DW_LANG_C99));

    assert!(frames.next().unwrap().is_none());
}
