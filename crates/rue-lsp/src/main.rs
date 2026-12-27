use rue_lsp::{Backend, encode_uris};
use tower::ServiceExt;
use tower_lsp_server::{LspService, Server};

const HELP: &str = "\
The language server for Rue, which editors start and talk to over standard input and output

Usage: rue-lsp [OPTIONS]

Options:
      --stdio    Use standard input and output, which is always the case
  -h, --help     Print help
  -V, --version  Print version";

#[tokio::main]
async fn main() {
    // Editors can pass arguments of their own, so any others are ignored
    for arg in std::env::args_os().skip(1) {
        if arg == "--version" || arg == "-V" {
            println!("{} {}", env!("CARGO_PKG_NAME"), env!("CARGO_PKG_VERSION"));
            return;
        }

        if arg == "--help" || arg == "-h" {
            println!("{HELP}");
            return;
        }
    }

    let stdin = tokio::io::stdin();
    let stdout = tokio::io::stdout();

    let (service, socket) = LspService::new(Backend::new);
    let service = service.map_request(encode_uris);

    Server::new(stdin, stdout, socket).serve(service).await;
}
