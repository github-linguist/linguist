require_relative "./helper"

class TestBlob < Minitest::Test
  include Linguist

  def script_blob(name)
    blob = sample_blob_memory(name)
    blob.instance_variable_set(:@name, 'script')
    blob
  end

  def test_name
    assert_equal "foo.rb", sample_blob_memory("Ruby/foo.rb").name
  end

  def test_mime_type
    assert_equal "application/pdf", fixture_blob_memory("Binary/octocat.ai").mime_type
    assert_equal "application/x-ruby", sample_blob_memory("Ruby/grit.rb").mime_type
    assert_equal "application/x-sh", sample_blob_memory("Shell/script.sh").mime_type
    assert_equal "text/plain", fixture_blob_memory("Data/README").mime_type
  end

  def test_content_type
    assert_equal "application/pdf", fixture_blob_memory("Binary/foo.pdf").content_type
    assert_equal "image/png", fixture_blob_memory("Binary/foo.png").content_type
    assert_equal "text/plain; charset=iso-8859-2", fixture_blob_memory("Data/README").content_type
  end

  def test_disposition
    assert_equal "attachment; filename=foo+bar.jar", fixture_blob_memory("Binary/foo bar.jar").disposition
    assert_equal "attachment; filename=foo.bin", fixture_blob_memory("Binary/foo.bin").disposition
    assert_equal "attachment; filename=linguist.gem", fixture_blob_memory("Binary/linguist.gem").disposition
    assert_equal "attachment; filename=octocat.ai", fixture_blob_memory("Binary/octocat.ai").disposition
    assert_equal "inline", fixture_blob_memory("Data/README").disposition
    assert_equal "inline", sample_blob_memory("Text/foo.txt").disposition
    assert_equal "inline", sample_blob_memory("Ruby/grit.rb").disposition
    assert_equal "inline", fixture_blob_memory("Binary/octocat.png").disposition
  end

  def test_data
    assert_equal "module Foo\nend\n", sample_blob_memory("Ruby/foo.rb").data
  end

  def test_lines
    assert_equal ["module Foo", "end"], sample_blob_memory("Ruby/foo.rb").lines
    assert_equal ["line 1", "line 2"], sample_blob_memory("Text/mac.txt").lines
    assert_equal 474, sample_blob_memory("Emacs Lisp/ess-julia.el").lines.length
  end

  def test_first_and_last_lines_without_trailing_newline
    assert_equal ["only"], Blob.new("f.txt", "only").first_lines(5)
    assert_equal ["only"], Blob.new("f.txt", "only").last_lines(5)
    assert_equal ["a", "b"], Blob.new("f.txt", "a\nb").first_lines(5)
    assert_equal ["x", "y", "z"], Blob.new("f.txt", "x\ny\nz").last_lines(5)
  end

  def test_size
    assert_equal 15, sample_blob_memory("Ruby/foo.rb").size
  end

  def test_loc
    assert_equal 2, sample_blob_memory("Ruby/foo.rb").loc
    assert_equal 3, fixture_blob_memory("Data/utf16le-windows").loc
    assert_equal 3, fixture_blob_memory("Data/utf16le").loc
    assert_equal 1, fixture_blob_memory("Data/iso8859-8-i").loc
  end

  def test_sloc
    assert_equal 2, sample_blob_memory("Ruby/foo.rb").sloc
    assert_equal 3, fixture_blob_memory("Data/utf16le-windows").sloc
    assert_equal 3, fixture_blob_memory("Data/utf16le").sloc
    assert_equal 1, fixture_blob_memory("Data/iso8859-8-i").sloc

  end

  def test_encoding
    assert_equal "ISO-8859-2", fixture_blob_memory("Data/README").encoding
    assert_equal "ISO-8859-2", fixture_blob_memory("Data/README").ruby_encoding
    assert_equal "UTF-8", sample_blob_memory("Text/foo.txt").encoding
    assert_equal "UTF-8", sample_blob_memory("Text/foo.txt").ruby_encoding
    assert_equal "UTF-16LE", fixture_blob_memory("Data/utf16le").encoding
    assert_equal "UTF-16LE", fixture_blob_memory("Data/utf16le").ruby_encoding
    assert_equal "UTF-16LE", fixture_blob_memory("Data/utf16le-windows").encoding
    assert_equal "UTF-16LE", fixture_blob_memory("Data/utf16le-windows").ruby_encoding
    assert_equal "ISO-2022-KR", fixture_blob_memory("Text/ISO-2022-KR.txt").encoding
    assert_equal "binary", fixture_blob_memory("Text/ISO-2022-KR.txt").ruby_encoding
    assert_nil fixture_blob_memory("Binary/dog.o").encoding
  end

  def test_binary
    assert fixture_blob_memory("Binary/git.deb").binary?
    assert fixture_blob_memory("Binary/hello.pbc").binary?
    assert fixture_blob_memory("Binary/linguist.gem").binary?
    assert fixture_blob_memory("Binary/octocat.ai").binary?
    assert fixture_blob_memory("Binary/octocat.png").binary?
    assert fixture_blob_memory("Binary/zip").binary?
    assert !fixture_blob_memory("Data/README").binary?
    assert !sample_blob_memory("Ruby/foo.rb").binary?
    assert !sample_blob_memory("Perl/script.pl").binary?
  end

  def test_all_binary
    Samples.each do |sample|
      blob = sample_blob_memory(sample[:path])
      assert ! (blob.likely_binary? || blob.binary?), "#{sample[:path]} is a binary file"
    end
  end

  def test_text
    assert fixture_blob_memory("Data/README").text?
    assert fixture_blob_memory("Data/md").text?
    assert sample_blob_memory("Shell/script.sh").text?
    assert fixture_blob_memory("Data/txt").text?
  end

  def test_image
    assert fixture_blob_memory("Binary/octocat.png").image?
    assert !fixture_blob_memory("Binary/octocat.ai").image?
    assert !fixture_blob_memory("Binary/octocat.psd").image?
  end

  def test_additional_image_formats
    data = fixture_blob_memory("Binary/octocat.png").data

    %w[bmp ico tif tiff webp].each do |extension|
      [extension, extension.upcase].each do |ext|
        blob = Blob.new("image.#{ext}", data)
        assert blob.binary?
        assert blob.image?, "#{ext} should be treated as an image"
        assert_equal "inline", blob.disposition
        assert_match %r{\Aimage/}, blob.content_type
      end
    end

    %w[apng avif cur heic webp.exe].each do |extension|
      refute Blob.new("image.#{extension}", data).image?
    end
  end

  def test_solid
    assert fixture_blob_memory("Binary/cube.stl").solid?
    assert fixture_blob_memory("Generic/stl/STL/cube2.stl").solid?
  end

  def test_csv
    assert sample_blob_memory("CSV/cars.csv").csv?
  end

  def test_pdf
    assert fixture_blob_memory("Binary/foo.pdf").pdf?
  end

  def test_viewable
    assert fixture_blob_memory("Data/README").viewable?
    assert sample_blob_memory("Ruby/foo.rb").viewable?
    assert sample_blob_memory("Perl/script.pl").viewable?
    assert !fixture_blob_memory("Binary/linguist.gem").viewable?
    assert !fixture_blob_memory("Binary/octocat.ai").viewable?
    assert !fixture_blob_memory("Binary/octocat.png").viewable?
  end

  def test_generated
    assert !fixture_blob_memory("Data/README").generated?
    # Catch generated checks that don't return a boolean when they don't match
    refute_nil fixture_blob_memory("Data/README").generated?

    # Generated .NET Docfiles
    assert sample_blob_memory("XML/net_docfile.xml").generated?

    # Generated C# files
    assert Blob.new("AssemblyInfo.g.i.cs", "class C {}").generated?
    assert Blob.new("Code.cs", "// <auto-generated>\nclass C {}").generated?
    assert !Blob.new("Code.cs", "class C {}\n// <auto-generated>").generated?

    # Generated VB.NET files
    assert Blob.new("AssemblyInfo.g.i.vb", "Class C\nEnd Class").generated?
    assert Blob.new("Code.vb", "' <auto-generated>\nClass C\nEnd Class").generated?
    assert !Blob.new("Code.vb", "Class C\nEnd Class\n' <auto-generated>").generated?

    # Long line
    assert !sample_blob_memory("JavaScript/uglify.js").generated?

    # Inlined JS, but mostly code
    assert !sample_blob_memory("JavaScript/json2_backbone.js").generated?

    # Minified JS
    assert !sample_blob_memory("JavaScript/jquery-1.6.1.js").generated?
    assert sample_blob_memory("JavaScript/jquery-1.6.1.min.js").generated?
    assert sample_blob_memory("JavaScript/jquery-1.4.2.min.js").generated?

    # Go lockfiles
    assert sample_blob_memory("TOML/filenames/Gopkg.lock").generated?
    assert sample_blob_memory("YAML/filenames/glide.lock").generated?

    # Cargo generated Cargo.lock file
    assert sample_blob_memory("TOML/filenames/Cargo.lock").generated?

    # Composer generated composer.lock file
    assert sample_blob_memory("JSON/filenames/composer.lock").generated?

    # Nix generated flake.lock file
    assert sample_blob_memory("JSON/filenames/flake.lock").generated?

    # Bazel generated bzlmod lockfile
    assert sample_blob_memory("JSON/filenames/MODULE.bazel.lock").generated?

    # Deno generated deno.lock file
    assert sample_blob_memory("JSON/filenames/deno.lock").generated?

    # pixi lockfile
    assert sample_blob_memory("YAML/filenames/pixi.lock").generated?

    # pnpm lockfile
    assert fixture_blob_memory("YAML/pnpm-lock.yaml").generated?

    # PEG.js-generated parsers
    assert sample_blob_memory("JavaScript/parser.js").generated?

    # Generated PostScript
    assert !sample_blob_memory("PostScript/sierpinski.ps").generated?

    # These examples are too basic to tell
    assert !sample_blob_memory("JavaScript/hello.js").generated?

    assert sample_blob_memory("JavaScript/intro-old.js").generated?
    assert sample_blob_memory("JavaScript/classes-old.js").generated?

    assert sample_blob_memory("JavaScript/intro.js").generated?
    assert sample_blob_memory("JavaScript/classes.js").generated?

    assert sample_blob_memory("JavaScript/ccalc-lex.js").generated?
    assert sample_blob_memory("JavaScript/ccalc-parse.js").generated?

    # Protocol Buffer generated code
    assert sample_blob_memory("C++/protocol-buffer.pb.h").generated?
    assert sample_blob_memory("C++/protocol-buffer.pb.cc").generated?
    assert sample_blob_memory("Java/ProtocolBuffer.java").generated?
    assert sample_blob_memory("Python/protocol_buffer_pb2.py").generated?
    assert sample_blob_memory("Go/api.pb.go").generated?
    assert sample_blob_memory("Go/embedded.go").generated?
    assert sample_blob_memory("Go/oapi-codegen.go").generated?
    assert sample_blob_memory("JavaScript/proto.js").generated?
    assert sample_blob_memory("TypeScript/proto.ts").generated?
    assert sample_blob_memory("PHP/ProtobufGenerated.php").generated?

    # Twirp Ruby generated code
    assert sample_blob_memory("Ruby/haberdasher_twirp.rb").generated?

    # Apache Thrift generated code
    assert sample_blob_memory("Python/gen-py-linguist-thrift.py").generated?
    assert sample_blob_memory("Go/gen-go-linguist-thrift.go").generated?
    assert sample_blob_memory("Java/gen-java-linguist-thrift.java").generated?
    assert sample_blob_memory("JavaScript/gen-js-linguist-thrift.js").generated?
    assert sample_blob_memory("Ruby/gen-rb-linguist-thrift.rb").generated?
    assert sample_blob_memory("Objective-C/gen-cocoa-linguist-thrift.m").generated?
    assert sample_blob_memory("PHP/ThriftGenerated.php").generated?

    # Generated JNI
    assert sample_blob_memory("C/jni_layer.h").generated?

    # Minified CSS
    assert !sample_blob_memory("CSS/bootstrap.css").generated?
    assert sample_blob_memory("CSS/bootstrap.min.css").generated?

    # Generated VCR
    assert sample_blob_memory("YAML/vcr_cassette.yml").generated?

    # Generated by Zephir
    assert !sample_blob_memory("Zephir/Router.zep").generated?

    # Go vendored dependencies
    refute sample_blob("vendor/vendor.json").generated?
    assert sample_blob("vendor/github.com/kr/s3/sign.go").generated?
    refute fixture_blob("go/food_vendor/candy.go").generated?

    # Cython-generated C/C++
    assert sample_blob_memory("C/sgd_fast.c").generated?
    assert sample_blob_memory("C++/wrapper_inner.cpp").generated?

    # Unity3D-generated metadata
    assert sample_blob_memory("Unity3D Asset/Tiles.meta").generated?

    # Racc-generated Ruby
    assert sample_blob_memory("Ruby/racc.rb").generated?

    # protobuf/grpc-plugin C++
    assert sample_blob_memory("C++/hello.grpc.pb.h").generated?
    assert sample_blob_memory("C++/grpc.pb.cc").generated?

    # Generated HTML
    assert sample_blob_memory("HTML/pkgdown.html").generated?
    assert sample_blob_memory("HTML/pages.html").generated?
    assert fixture_blob_memory("HTML/mandoc.html").generated?
    assert fixture_blob_memory("HTML/node78.html").generated?

    # Generated Pascal _TLB file
    assert sample_blob_memory("Pascal/lazcomlib_1_0_tlb.pas").generated?

    # Sorbet RBI generated by Tapioca
    assert sample_blob_memory("Ruby/rails@7.0.3.1.rbi").generated?
    assert sample_blob_memory("Ruby/rendering.rbi").generated?
    assert sample_blob_memory("Ruby/actionmailer.rbi").generated?

    # SQLx query files
    assert fixture_blob_memory("Rust/.sqlx/query-2b8b1aae3740a05cb7179be9c7d5af30e8362c3cba0b07bc18fa32ff1a2232cc.json").generated?
  end

  def test_vendored
    assert !fixture_blob_memory("Data/README").vendored?

    # Go fixtures
    assert sample_blob("Go/testdata/foo.yml").vendored?
  end

  def test_rattle
    # Rattle marks its files with its own inner attributes, and uses contract
    # clauses that have no Rust equivalent.
    dialect = Blob.new("main.rt", "#![dialect(Rust)]\nfn main() {}\n")
    assert_equal "Rattle", dialect.language.name
    assert dialect.include_in_language_stats?

    contract = Blob.new("clamp.rt", <<~RATTLE)
      fn clamp(x: i32, lo: i32, hi: i32) -> i32
          requires { lo <= hi }
          ensures { result >= lo }
      {
          x
      }
    RATTLE
    assert_equal "Rattle", contract.language.name

    # Rattle ABI declarations can be `safe fn` and still carry contracts.
    safe_fn = Blob.new("ffi.rt", <<~RATTLE)
      unsafe extern "C" {
          pub safe fn read(out: &mut [u8]) -> usize
              ensures { result <= length out.old }
          ;
      }
    RATTLE
    assert_equal "Rattle", safe_fn.language.name

    refute_equal "Rattle", Blob.new("safe-fn.rt", <<~RUST).language&.name
      unsafe extern "C" {
          pub safe fn abs(x: i32) -> i32;
      }
    RUST

    # Inner and outer Rattle attributes, including crate-wide defaults.
    ["#![total]", "#![never_panics]", "#![targets(\"x86_64-linux\")]",
     "#[total]", "#[never_panics]", "#[partial]", "#[unconfined]"].each do |attribute|
      blob = Blob.new("attribute.rt", "#{attribute}\nfn f() {}\n")
      assert_equal "Rattle", blob.language.name, "expected #{attribute} to detect Rattle"
    end

    # Contract-free application code still carries Rattle's derivable Drop.
    derive_drop = Blob.new("button.rt", "#[derive(Clone, Drop)]\nstruct Button {}\n")
    assert_equal "Rattle", derive_drop.language.name
    derive_where = Blob.new("guard.rt", "#[derive_where(Drop)]\nstruct Guard<T>(T);\n")
    assert_equal "Rattle", derive_where.language.name
    refute_equal "Rattle", Blob.new("derive-drop-import.rt", "use custom::Drop;\n#[derive(Drop)]\nstruct S;\n").language&.name
    refute_equal "Rattle", Blob.new("plain-derive.rt", "#[derive(Debug, Clone)]\nstruct Plain {}\n").language&.name
    refute_equal "Rattle", Blob.new("plain-derive-where.rt", "#[derive_where(Clone)]\nstruct Plain<T>(T);\n").language&.name

    # Rattle's compiler-backed declaration attributes from the real standard
    # library, intrinsic and FFI crates.
    assert_equal "Rattle", Blob.new("intrinsic.rt", <<~RATTLE).language.name
      #[intrinsic = "size_of"]
      pub fn size_of<T>() -> usize;
    RATTLE
    assert_equal "Rattle", Blob.new("system-call.rt", <<~RATTLE).language.name
      #[system_call = "read"]
      unsafe fn raw_read(file: u32, buffer: *mut u8, size: usize) -> isize;
    RATTLE
    assert_equal "Rattle", Blob.new("foreign-path.rt", <<~RATTLE).language.name
      #[rust_path = "std::primitive"]
      extern "Rust" {
          #[rust_name = "u64::isqrt"]
          fn isqrt(value: u64) -> u64;
      }
    RATTLE
    assert_equal "Rattle", Blob.new("derived-tuple.rt", <<~RATTLE).language.name
      #[derived]
      impl<T> Clone for (T,) {}
    RATTLE
    assert_equal "Rattle", Blob.new("long-tuples.rt", <<~RATTLE).language.name
      #[long_tuples]
      impl<A, B> Marker for (A, B) {}
    RATTLE
    assert_equal "Rattle", Blob.new("macro-derive.rt", <<~RATTLE).language.name
      #[macro_derive(attributes(code, default))]
      macro_rules! Coded { derive() ($($item:tt)*) => {}; }
    RATTLE
    assert_equal "Rattle", Blob.new("macro-derive-helper.rt", <<~RATTLE).language.name
      #[macro_derive(attributes(base, code))]
      macro_rules! Coded {
          derive() ($($item:tt)*) => {};
      }
    RATTLE

    # The first Rattle clause may sit on the function signature line.
    assert_equal "Rattle", Blob.new("inline-clause.rt", <<~RATTLE).language.name
      pub fn applied() -> u8 ensures { result ≡ 3 }
      { 3 }
    RATTLE
    refute_equal "Rattle", Blob.new("where-spec.rt", <<~RUST).language&.name
      fn f<T>() where T: for<'a> spec {}
    RUST
    # A return type or identifier ending in "spec"/"requires" is not a clause.
    refute_equal "Rattle", Blob.new("timespec-return.rt", "fn f() -> Timespec {\n    Timespec::zero()\n}\n").language&.name
    refute_equal "Rattle", Blob.new("contract-suffix.rt", "fn identity() -> i32 contract_requires { true } { 10 }\n").language&.name
    refute_equal "Rattle", Blob.new("contract-suffix-ensures.rt", "fn identity() -> i32 contract_ensures { |_| true } { 10 }\n").language&.name

    # Rattle's contract clause forms.
    [
      "requires { lo <= hi }",
      "requires positive { lo <= hi }",
      "requires* { lo <= hi }",
      "ensures { result >= lo }",
      "ensures sum { result ≡ n }",
      "ensures* { result <= hi }",
      "requires io { io.old ≡ [] }",
      "ensures io { length io.new ≡ 0 }",
      "always { ⊤ }",
      "always io { ⊤ }",
      "canceled { future.new ≡ future.old }",
      "spec { λ run. limited_to (λ _ _. no_effects) this-clauses run }",
      "total_if { ⊤ }",
      "panics_only_if { ⊥ }",
      "ghost limit: { ℕ }",
    ].each do |clause|
      blob = Blob.new("clause.rt", "fn f()\n    #{clause}\n{\n}\n")
      assert_equal "Rattle", blob.language.name, "expected #{clause} to detect Rattle"
    end

    # Rattle's assembly functions and documented contract/library attributes.
    assert_equal "Rattle", Blob.new("asm.rt", "asm fn quiet() for \"x86-64-v3\" { code }\n{}\n").language.name
    assert_equal "Rattle", Blob.new("thread-local.rt", "#[thread_local(uses(Alloc))]\nstruct S;\n").language.name
    assert_equal "Rattle", Blob.new("defines.rt", "#[unsafe(defines(declared::add))]\nfn add() {}\n").language.name

    # Rattle's logic variables, inline ghost fields and inline pin fields.
    assert_equal "Rattle", Blob.new("logic.rt", "fn f() -> u8\nwhere\n    l >= 1,\n    logic l\n{\n    0\n}\n").language.name
    assert_equal "Rattle", Blob.new("ghost-field.rt", "struct S { value: u8, ghost even: { value % 2 ≡ 0 } }\n").language.name
    assert_equal "Rattle", Blob.new("pin-field.rt", "struct S { pin future: F }\n").language.name
    assert_equal "Rattle", Blob.new("pub-pin-field.rt", "pub struct S { pub pin future: F }\n").language.name
    assert_equal "Rattle", Blob.new("pin-param.rt", "fn f(pin value: u8) {}\n").language.name
    assert_equal "Rattle", Blob.new("pin-type.rt", "struct Pinned<T>(pin T);\n").language.name
    assert_equal "Rattle", Blob.new("pin-self.rt", "fn finish(pin self);\n").language.name
    # `&pin mut` is Rust pin-ergonomics sugar, not a Rattle-only construct.
    refute_equal "Rattle", Blob.new("pin-ref.rt", "fn poll(&pin mut self) {}\n").language&.name
    refute_equal "Rattle", Blob.new("pin-ref-type.rt", "fn f(x: &pin mut T) {}\n").language&.name
    # Rust pin sugar may be split across lines; a bare `pin const` continuation
    # is not a Rattle pinned type.
    refute_equal "Rattle", Blob.new("pin-ref-continuation.rt", <<~RUST).language&.name
      fn f() {
          let x: Pin<&_> = &
          pin const
          foo;
      }
    RUST
    refute_equal "Rattle", Blob.new("pin-comment.rt", "/// The test does not pin zeroed: counters.\nfn normalize() {}\n").language&.name
    refute_equal "Rattle", Blob.new("pin-ref-comment.rt", "/// A `&pin mut` reference in prose.\nfn normalize() {}\n").language&.name
    refute_equal "Rattle", Blob.new("pin-ref-string.rt", "fn note() { let _ = \"a &pin mut reference\"; }\n").language&.name
    refute_equal "Rattle", Blob.new("ghost-prose.rt", "/// { ghost even: { true } }\nfn f() {}\n").language&.name
    refute_equal "Rattle", Blob.new("pin-prose.rt", "// { pin future: F }\nfn f() {}\n").language&.name

    # Rattle's exit status, named impls and Rust ABI.
    assert_equal "Rattle", Blob.new("status.rt", "fn main() -> u8 {\n    0\n}\n").language.name
    named_impl = Blob.new("named.rt", "impl Ord for Point as ByX {\n    fn cmp(&self, other: &Point) -> Ordering { Ordering::Equal }\n}\n")
    assert_equal "Rattle", named_impl.language.name
    refute_equal "Rattle", Blob.new("qualified.rt", "impl Trait for <T as Other>::Assoc {}\n").language&.name
    assert_equal "Rattle", Blob.new("abi.rt", "extern \"Rattle\" fn allocate(size: usize) -> *mut u8;\n").language.name

    # .rt is shared with other formats, so Rust sources, React Templates markup
    # and raytracer scenes stay unclassified instead of becoming Rattle.
    refute_equal "Rattle", Blob.new("main.rt", "fn main() {}\n").language&.name
    refute_equal "Rattle", Blob.new("view.rt", "<div class=\"fiddle\"></div>\n").language&.name
    refute_equal "Rattle", Blob.new("scene.rt", "C 0,3,-25 0,0,1 70\n").language&.name

    # Rust positions that merely contain a clause keyword are not contracts.
    refute_equal "Rattle", Blob.new("match.rt", "fn f(e: E) {\n    match e {\n        ghost => {}\n    }\n}\n").language&.name
    refute_equal "Rattle", Blob.new("assign.rt", "fn f(mut spec: S) {\n    spec = S::default();\n}\n").language&.name
    refute_equal "Rattle", Blob.new("call.rt", "fn main() {\n    requires (true);\n}\n").language&.name
    refute_equal "Rattle", Blob.new("call-ensures.rt", "fn main() {\n    ensures (true);\n}\n").language&.name
    refute_equal "Rattle", Blob.new("call-always.rt", "fn main() {\n    always (true);\n}\n").language&.name
    refute_equal "Rattle", Blob.new("ghost-ident.rt", "fn f(ghost: u8) {\n    ghost as u8;\n}\n").language&.name
    refute_equal "Rattle", Blob.new("fn-requires.rt", "fn requires() {}\nfn main() {\n    requires();\n}\n").language&.name

    # Rust struct literals and custom attributes may resemble Rattle syntax.
    refute_equal "Rattle", Blob.new("struct-literal.rt", "fn f() {\n    requires { value: true };\n}\n").language&.name
    refute_equal "Rattle", Blob.new("custom-attr.rt", "#[str_form(Custom)]\nstruct S;\n").language&.name
    refute_equal "Rattle", Blob.new("custom-intrinsic.rt", "#[intrinsic]\nfn f() {}\n").language&.name
    refute_equal "Rattle", Blob.new("custom-system-call.rt", "#[system_call]\nfn f() {}\n").language&.name
    refute_equal "Rattle", Blob.new("custom-rust-path.rt", "#[rust_path]\nstruct S;\n").language&.name
    refute_equal "Rattle", Blob.new("rust-path-without-extern.rt", "#[rust_path = \"custom\"]\nstruct S;\n").language&.name
    refute_equal "Rattle", Blob.new("custom-derived.rt", "#[derived]\nstruct S;\n").language&.name
    refute_equal "Rattle", Blob.new("custom-long-tuples.rt", "#[long_tuples]\nstruct S;\n").language&.name
    refute_equal "Rattle", Blob.new("custom-macro-derive.rt", "#[macro_derive]\nstruct S;\n").language&.name
    refute_equal "Rattle", Blob.new("custom-macro-attr.rt", "#[macro_derive(attributes(custom))]\nstruct S;\n").language&.name
    refute_equal "Rattle", Blob.new("plain-logic.rt", "fn logic() {}\n").language&.name
    refute_equal "Rattle", Blob.new("pin-borrow.rt", "fn f(pin: u8) {\n    let _ = &pin;\n}\n").language&.name

    # A shebang still wins over the extension.
    assert_equal "Shell", Blob.new("cube.rt", "#!/bin/sh\nmged -c cube.g\n").language.name

    # Rust detection is unaffected.
    assert_equal "Rust", Blob.new("main.rs", "fn main() {}\n").language.name
  end

  def test_language
    # Failures are reasonable in some cases, such as when a file is fully valid in more than one language.
    allowed_failures = {
      "#{samples_path}/C/rpc.h" => ["C", "C++"],
      "#{samples_path}/JavaScript/js" => ["JavaScript", "TypeScript"],
    }
    Samples.each do |sample|
      blob = sample_blob_memory(sample[:path])
      assert blob.language, "No language for #{sample[:path]}"
      fs_name = blob.language.fs_name ? blob.language.fs_name : blob.language.name

      if allowed_failures.has_key? sample[:path]
        assert allowed_failures[sample[:path]].include?(sample[:language]), blob.name
      else
        assert_equal sample[:language], fs_name, blob.name
      end
    end

    # Test language detection for files which shouldn't be used as samples
    root = File.expand_path('../fixtures', __FILE__)
    Dir.entries(root).each do |language|
      next if language == '.' || language == '..' || language == 'Binary' ||
        File.basename(language) == 'ace_modes.json'

      # Each directory contains test files of a language
      dirname = File.join(root, language)
      Dir.entries(dirname).each do |filename|
        # By default blob search the file in the samples;
        # thus, we need to give it the absolute path
        filepath = File.join(dirname, filename)
        next unless File.file?(filepath)

        blob = fixture_blob_memory(filepath)
        if language == 'Data'
          assert blob.language.nil?, "A language was found for #{filepath}"
        elsif language == 'Generated'
          assert blob.generated?, "#{filepath} is not a generated file"
        elsif language == 'Generic'
          assert !blob.language, "#{filepath} should not match a language"
        else
          fs_name = blob.language.fs_name ? blob.language.fs_name : blob.language.name
          if allowed_failures.has_key? filepath
            assert allowed_failures[filepath].include?(fs_name), filepath
          else
            assert blob.language, "No language for #{filepath}"
            assert_equal language, fs_name, filepath
          end
        end
      end
    end
  end

  def test_minified_files_not_safe_to_highlight
    assert !sample_blob_memory("JavaScript/jquery-1.6.1.min.js").safe_to_colorize?
  end

  def test_empty
    blob = Struct.new(:data) { include Linguist::BlobHelper }

    assert blob.new("").empty?
    assert blob.new(nil).empty?
    refute blob.new(" ").empty?
    refute blob.new("nope").empty?
  end

  def test_include_in_language_stats
    generated = sample_blob_memory("CSS/bootstrap.min.css")
    assert_predicate generated, :generated?
    refute_predicate generated, :include_in_language_stats?

    data = sample_blob_memory("Ant Build System/filenames/ant.xml")
    assert_equal :data, data.language.type
    refute_predicate data, :include_in_language_stats?

    prose = sample_blob_memory("Markdown/tender.md")
    assert_equal :prose, prose.language.type
    refute_predicate prose, :include_in_language_stats?

    included = sample_blob_memory("HTML/pages.html")
    refute_predicate included, :include_in_language_stats?

    # Test detectable override (i.e by .gitattributes)

    def prose.detectable?; true end
    assert_predicate prose, :include_in_language_stats?

    included_not_detectable = included.clone()
    def included_not_detectable.detectable?; false end
    refute_predicate included_not_detectable, :include_in_language_stats?

    # Test not included if vendored, documentation or generated overridden
    # even if detectable

    included_vendored = included.clone()
    def included_vendored.vendored?; true end
    refute_predicate included_vendored, :include_in_language_stats?
    def included_vendored.detectable?; true end
    refute_predicate included_vendored, :include_in_language_stats?

    included_documentation = included.clone()
    def included_documentation.documentation?; true end
    refute_predicate included_documentation, :include_in_language_stats?
    def included_documentation.detectable?; true end
    refute_predicate included_documentation, :include_in_language_stats?

    included_generated = included.clone()
    def included_generated.generated?; true end
    refute_predicate included_generated, :include_in_language_stats?
    def included_generated.detectable?; true end
    refute_predicate included_generated, :include_in_language_stats?

  end
end
