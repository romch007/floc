pub mod args;

pub use args::Args;
use clap::CommandFactory;
use clap::FromArgMatches;
use clap::crate_version;

#[must_use]
pub fn get_version() -> String {
    let llvm_version = inkwell::support::get_llvm_version();

    format!(
        "{} (using LLVM {}.{}.{})",
        crate_version!(),
        llvm_version.0,
        llvm_version.1,
        llvm_version.2
    )
}

pub fn parse() -> Args {
    let command = Args::command();

    Args::from_arg_matches(&command.version(get_version()).get_matches())
        .unwrap_or_else(|e| e.exit())
}
