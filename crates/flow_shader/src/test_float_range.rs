//! An integer intermediate that is not a region output is range-checked where it is converted to float32:
//! past 2^24 it sets E_GPU_FLOAT_RANGE (status bit 128) on both backends, rather than rounding.
use crate::{emit, lisp_stage};

/// The integer `h * 65536` is an intermediate: its only consumer converts it to float, and the region's
/// output is that float.
const SOURCE: &str = "(defn range-entry :context value [(seed : int)] (let* [h (int/mod (int/mul seed 40503) 65537) wide (int/mul h 65536)] (float wide)))";

fn kernel() -> emit::Kernel {
    let stage = lisp_stage::compile(&[], SOURCE, "range-entry").expect("the test program compiles");
    emit::kernel(&emit::Options::default(), &stage.program).expect("the test program lowers to MSL")
}

#[test]
fn msl_checks_an_integer_intermediate_before_its_float_conversion() {
    let source = kernel().source;
    assert!(source.contains("16777216L"), "no 2^24 bound in the MSL:\n{source}");
    assert!(source.contains("?128u:0u"), "the range check does not set E_GPU_FLOAT_RANGE:\n{source}");
    // the check is a statement before the conversion, so it runs whenever the conversion does
    let check = source.find("?128u:0u").unwrap();
    let converted = source.find("float(").expect("the integer converts to float");
    assert!(check < converted, "the range check follows its conversion");
}

/// The SPIR-V words of each instruction: (opcode, operands). Header words are skipped.
fn instructions(words: &[u32]) -> Vec<(u32, &[u32])> {
    let mut out = Vec::new();
    let mut at = 5;
    while at < words.len() {
        let count = (words[at] >> 16) as usize;
        let opcode = words[at] & 0xffff;
        assert!(count > 0, "a SPIR-V instruction has no words");
        out.push((opcode, &words[at + 1..at + count]));
        at += count;
    }
    out
}

#[test]
fn spirv_checks_an_integer_intermediate_before_its_float_conversion() {
    let (bytes, _, _) = kernel().spirv.force().expect("the test program lowers to SPIR-V");
    let words: Vec<u32> = bytes.chunks_exact(4).map(|c| u32::from_le_bytes([c[0], c[1], c[2], c[3]])).collect();
    let code = instructions(&words);
    // OpConstant (43) with the literal 2^24 (its low word; a 64-bit constant has high word 0 after it)
    assert!(code.iter().any(|(op, ops)| *op == 43 && ops.last() == Some(&16_777_216)), "no 2^24 constant in the SPIR-V");
    // OpSGreaterThan (173), OpSLessThan (177) and OpLogicalOr (166) compose the range test
    for (opcode, name) in [(173u32, "OpSGreaterThan"), (177, "OpSLessThan"), (166, "OpLogicalOr")] {
        assert!(code.iter().any(|(op, _)| *op == opcode), "no {name} in the SPIR-V: the range check is missing");
    }
    // the check's status bit is 128 (OpConstant with literal 128)
    assert!(code.iter().any(|(op, ops)| *op == 43 && ops.last() == Some(&128)), "no E_GPU_FLOAT_RANGE status bit in the SPIR-V");
}
