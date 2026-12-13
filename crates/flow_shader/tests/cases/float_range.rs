//! An integer intermediate that is not a region output is range-checked before its float32 conversion: past
//! 2^24 the kernel sets E_GPU_FLOAT_RANGE (status bit 128) on both backends, never a rounded word.
use flow_ir::test_support as tp;
use flow_shader::emit::{self, Options};

/// `(16777217 + i) * 65536` is an intermediate: its only consumer converts it to float, and the region's output is that float.
const PROGRAM: &str = "(map (fn [(i : int)] (float (* (+ (+ 16777217 i) (int t)) 65536))) (array/range 16 :type int))";

fn msl() {
    let kernel = emit::kernel(&Options { fast: true, ..Options::default() }, &tp::compile(PROGRAM)).unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    let source = kernel.source;
    assert!(source.contains("16777216L"), "no 2^24 bound in the MSL:\n{source}");
    assert!(source.contains("?128u:0u"), "the range check does not set E_GPU_FLOAT_RANGE:\n{source}");
}

/// The SPIR-V words of each instruction: (opcode, operands). The five header words are skipped.
fn instructions(words: &[u32]) -> Vec<(u32, &[u32])> {
    let mut out = Vec::new();
    let mut at = 5;
    while at < words.len() {
        let count = (words[at] >> 16) as usize;
        assert!(count > 0, "a SPIR-V instruction has no words");
        out.push((words[at] & 0xffff, &words[at + 1..at + count]));
        at += count;
    }
    out
}

fn spirv() {
    let kernel = emit::kernel(&Options { fast: true, ..Options::default() }, &tp::compile(PROGRAM)).unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    let (bytes, _, _) = kernel.spirv.force().unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    let words: Vec<u32> = bytes.chunks_exact(4).map(|c| u32::from_le_bytes([c[0], c[1], c[2], c[3]])).collect();
    let code = instructions(&words);
    // OpConstant (43) whose literal is 2^24 (the low word of a 64-bit constant comes first, the high word is 0)
    assert!(code.iter().any(|(op, ops)| *op == 43 && ops.last() == Some(&16_777_216)), "no 2^24 constant in the SPIR-V");
    // OpSGreaterThan (173), OpSLessThan (177) and OpLogicalOr (166) compose the range test
    for (opcode, name) in [(173u32, "OpSGreaterThan"), (177, "OpSLessThan"), (166, "OpLogicalOr")] {
        assert!(code.iter().any(|(op, _)| *op == opcode), "no {name} in the SPIR-V: the range check is missing");
    }
    // the status bit the check sets is 128
    assert!(code.iter().any(|(op, ops)| *op == 43 && ops.last() == Some(&128)), "no E_GPU_FLOAT_RANGE status bit in the SPIR-V");
}

/// A uint32 output past 2^24 stays an integer word: it is exact, so it must not set E_GPU_FLOAT_RANGE.
const UINT32_PROGRAM: &str = "(map (fn [(i : int)] (+ (+ 16777217 i) (int t))) (array/range 16 :type int))";

fn uint32_output_is_not_range_checked() {
    let options = Options { fast: true, uint32_outputs: vec![0], ..Options::default() };
    let kernel = emit::kernel(&options, &tp::compile(UINT32_PROGRAM)).unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    assert_eq!(kernel.output_uint32, vec![true]);
    let source = kernel.source;
    assert!(!source.contains("?128u:0u"), "a uint32 output sets E_GPU_FLOAT_RANGE:\n{source}");
    let (bytes, _, _) = kernel.spirv.force().unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
    let words: Vec<u32> = bytes.chunks_exact(4).map(|c| u32::from_le_bytes([c[0], c[1], c[2], c[3]])).collect();
    let code = instructions(&words);
    assert!(!code.iter().any(|(op, ops)| *op == 43 && ops.last() == Some(&128)), "a uint32 output carries the E_GPU_FLOAT_RANGE bit in the SPIR-V");
}


pub const CASES: &[(&str, fn())] = &[
    ("float_range_checks_an_integer_intermediate_in_msl", msl),
    ("float_range_checks_an_integer_intermediate_in_spirv", spirv),
    ("uint32_output_is_not_range_checked", uint32_output_is_not_range_checked),
];
