final: prev:

{
  symbolize-rust = final.symlinkJoin {
    name = "symbolize-rust";
    paths = [
      final.openssl
      (final.rust-bin.nightly."2025-04-28".minimal.override {
        extensions = [
          "rust-src"
          "rust-analyzer"
          "rustfmt"
          "clippy"
        ];
      })
    ];
  };
  symbolize-rust-ci = final.symlinkJoin {
    name = "symbolize-rust-ci";
    paths = [
      final.openssl
      (final.rust-bin.nightly."2025-04-28".minimal.override {
        extensions = [
          "rustfmt"
          "clippy"
        ];
      })
    ];
  };
}
