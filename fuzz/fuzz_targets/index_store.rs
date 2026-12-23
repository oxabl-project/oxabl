#![no_main]

use libfuzzer_sys::fuzz_target;

// The codec of the workspace index store never panics. The bytes it reads give facts that it
// writes again, and those read back as the same bytes.
fuzz_target!(|data: &[u8]| {
    check(data);
    // Past the magic value and the version, which a run does not find soon by itself.
    check(&[b"OXINDEX\0\x01\0\0\0", data].concat());
});

fn check(bytes: &[u8]) {
    let Some(once) = oxabl_daemon::reencode_index_store(bytes) else {
        return;
    };
    let once = once.expect("facts that were read can be written");
    let again = oxabl_daemon::reencode_index_store(&once).expect("the written bytes are read");
    assert_eq!(again.as_ref(), Some(&once));
}
