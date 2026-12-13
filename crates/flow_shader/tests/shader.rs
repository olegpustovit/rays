#[path = "../../../pxui/tools/t/window_harness.rs"]
mod runner;
#[path = "cases/goldens.rs"]
mod goldens;
#[path = "cases/test_emit.rs"]
mod test_emit;
#[path = "cases/test_spirv.rs"]
mod test_spirv;
#[path = "cases/float_range.rs"]
mod float_range;

fn release_keepalive() {}

fn main() {
    runner::run(&[goldens::CASES, test_emit::CASES, test_spirv::CASES, float_range::CASES].concat());
}
