//! Encrypted source in the shared pipeline: the root and an include are named
//! once, whichever filesystem holds them, and the edge set says it is
//! incomplete. The text is synthetic.

use std::path::{Path, PathBuf};

use oxabl_pipeline::{Completeness, DegradedReason, LintPipeline, PipelineConfig};
use oxabl_workspace::{EncodedFileSystem, InMemoryFileSystem, SourceDecoding, SourceEncoding};

/// Header bytes of encrypted files, then bytes no ABL holds.
fn encrypted() -> String {
    let mut text = String::from("\u{13}Y/%\u{7}\t1I;%");
    for i in 0..400u32 {
        text.push(char::from_u32(0x20 + (i * 37) % 0x5f).unwrap());
        text.push(char::from_u32(1 + (i * 11) % 0x1f).unwrap_or(' '));
    }
    text
}

fn config() -> PipelineConfig {
    PipelineConfig {
        include_paths: vec![PathBuf::from("/proj")],
        ..PipelineConfig::default()
    }
}

fn codes(result: &oxabl_pipeline::LintResult) -> Vec<&'static str> {
    result.all().map(|d| d.diagnostic.code.0).collect()
}

#[test]
fn an_encrypted_root_gives_one_finding_and_no_model() {
    let fs = InMemoryFileSystem::new();
    let config = config();
    let base = LintPipeline::new(&config, &fs);
    let pipeline = base.with_file("/proj/main.p");

    let result = pipeline.run(&encrypted());
    assert_eq!(codes(&result), ["SOURCE001"]);
    assert!(result.semantic().is_none());
    assert!(!result.failed_run());
    assert!(
        pipeline.edge_set(&encrypted()).is_err(),
        "no edges are claimed for a file that was not read"
    );
}

#[test]
fn an_encrypted_include_gives_one_finding_and_an_incomplete_edge_set() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/proj/enc.i"), encrypted());
    let config = config();
    let base = LintPipeline::new(&config, &fs);
    let pipeline = base.with_file("/proj/main.p");
    let source = "{enc.i}\nMESSAGE \"x\".\n";

    let result = pipeline.run(source);
    assert_eq!(codes(&result), ["SOURCE001"]);
    let message = &result.all().next().unwrap().diagnostic.message;
    assert!(
        message.contains("include 'enc.i' is encrypted, not checked"),
        "{message}"
    );

    let edges = pipeline.edge_set(source).expect("edge set");
    assert_eq!(
        edges.completeness(),
        &Completeness::Degraded {
            reasons: vec![DegradedReason::UnreadableInclude]
        }
    );
}

#[test]
fn real_xcode_fixture_include_gives_source001_and_unreadable_include_edge() {
    let fixtures =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../oxabl_workspace/tests/fixtures/xcode");
    let cases = [
        ("enc-default", "short.i", false),
        ("enc-alpha", "short.i", false),
        ("enc-k2-longer-key-123", "long.i", false),
        ("enc-Z", "main.p", false),
        ("enc-default", "short.i", true),
    ];

    for (key, file, as_v11) in cases {
        let mut bytes = std::fs::read(fixtures.join(key).join(file)).unwrap();
        if as_v11 {
            bytes[0] = 0x11;
        }
        for decoding in [
            SourceDecoding::new(SourceEncoding::Utf8, None),
            SourceDecoding::new(SourceEncoding::Windows1252, None),
        ] {
            let tmp = tempfile::tempdir().unwrap();
            std::fs::write(tmp.path().join("enc.i"), &bytes).unwrap();
            let fs = EncodedFileSystem::new(decoding);
            let config = PipelineConfig {
                include_paths: vec![tmp.path().to_path_buf()],
                ..PipelineConfig::default()
            };
            let base = LintPipeline::new(&config, &fs);
            let pipeline = base.with_file(tmp.path().join("main.p"));
            let source = "{enc.i}\nMESSAGE \"x\".\n";

            let result = pipeline.run(source);
            assert_eq!(
                codes(&result),
                ["SOURCE001"],
                "{key}/{file} v11={as_v11} {decoding:?}"
            );
            let diag = &result.all().next().unwrap().diagnostic;
            assert!(
                diag.message
                    .contains("include 'enc.i' is encrypted, not checked"),
                "{}",
                diag.message
            );
            assert_eq!(diag.span.span.start, 0);
            assert_eq!(diag.span.span.end, u32::try_from("{enc.i}".len()).unwrap());

            let edges = pipeline.edge_set(source).expect("edge set");
            assert_eq!(
                edges.completeness(),
                &Completeness::Degraded {
                    reasons: vec![DegradedReason::UnreadableInclude]
                },
                "{key}/{file} v11={as_v11} {decoding:?}"
            );
        }
    }
}
