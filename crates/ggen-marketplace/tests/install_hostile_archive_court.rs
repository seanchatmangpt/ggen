//! Hostile-input court for pack install: traversal pack ids, traversal/link
//! tar entries, and archive-bomb bounds. Real temp dirs, forged tar.gz bytes.

use std::fs;
use std::io::Write;

use flate2::write::GzEncoder;
use flate2::Compression;
use ggen_marketplace::marketplace::error::Error;
use ggen_marketplace::marketplace::install::{
    extract_tar_gz_bounded, install_pack_by_id, validate_pack_id, ArchiveLimits, InstallByIdInput,
};

fn gz(tar_bytes: &[u8]) -> Vec<u8> {
    let mut enc = GzEncoder::new(Vec::new(), Compression::default());
    enc.write_all(tar_bytes).expect("gzip write to Vec");
    enc.finish().expect("gzip finish")
}

/// Regular-file entry with a raw (unvalidated) name, bypassing Builder's `..` guard.
fn raw_name_entry(name: &str, content: &[u8]) -> Vec<u8> {
    let mut tar_bytes = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_bytes);
        let mut header = tar::Header::new_gnu();
        header.set_size(content.len() as u64);
        header.set_mode(0o644);
        header.set_entry_type(tar::EntryType::Regular);
        let bytes = name.as_bytes();
        header.as_old_mut().name[..bytes.len()].copy_from_slice(bytes);
        header.set_cksum();
        builder.append(&header, content).expect("append raw entry");
        builder.finish().expect("finish tar");
    }
    tar_bytes
}

fn files_entry(entries: &[(&str, &[u8])]) -> Vec<u8> {
    let mut tar_bytes = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_bytes);
        for (name, content) in entries {
            let mut header = tar::Header::new_gnu();
            header.set_size(content.len() as u64);
            header.set_mode(0o644);
            header.set_cksum();
            builder
                .append_data(&mut header, name, *content)
                .expect("append data");
        }
        builder.finish().expect("finish tar");
    }
    tar_bytes
}

#[test]
fn traversal_pack_ids_are_refused() {
    for bad in [
        "../../x:y",
        "..",
        "a/../b",
        "/etc/passwd",
        "a//b",
        "a\\b",
        "",
        "x\0y",
        "-rf",
    ] {
        assert!(
            validate_pack_id(bad).is_err(),
            "pack id {bad:?} must be refused"
        );
    }
    for good in [
        "test-pack",
        "io.ggen.trust-ok",
        "acme/base",
        "npm:@scope/pkg",
        "cratesio:serde",
    ] {
        assert!(
            validate_pack_id(good).is_ok(),
            "pack id {good:?} must be accepted"
        );
    }
}

#[tokio::test]
async fn install_refuses_traversal_pack_id_before_touching_disk() {
    let target = tempfile::TempDir::new().expect("tempdir");
    let marker = target.path().join("must-not-exist");
    // No ':' so the id is not routed to an external registry; it must be
    // refused by validate_pack_id.
    let input = InstallByIdInput {
        pack_id: "../../x".to_string(),
        target_dir: Some(marker.clone()),
        force: false,
        dry_run: false,
    };
    let result = install_pack_by_id(&input).await;
    match result {
        Err(Error::InstallationFailed { reason }) => {
            assert!(reason.contains("Invalid pack id"), "reason: {reason}");
            assert!(reason.contains("not permitted"), "reason: {reason}");
        }
        other => panic!("expected validator refusal, got {other:?}"),
    }
    assert!(
        !marker.exists(),
        "refused install must not create the target"
    );
}

#[test]
fn pax_size_larger_than_header_size_is_refused_on_actual_bytes() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");

    let payload = vec![9u8; 4096];
    let mut tar_bytes = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_bytes);
        builder
            .append_pax_extensions([("size", b"4096".as_slice())])
            .expect("append pax extension");
        let mut header = tar::Header::new_gnu();
        header.set_size(4); // raw ustar size far below the cap
        header.set_mode(0o644);
        header.set_entry_type(tar::EntryType::Regular);
        header.set_path("pax.bin").expect("set path");
        header.set_cksum();
        builder
            .append(&header, payload.as_slice())
            .expect("append entry");
        builder.finish().expect("finish tar");
    }
    let limits = ArchiveLimits {
        max_entries: 10,
        max_entry_bytes: 1024,
        max_total_bytes: 1 << 20,
    };

    let result = extract_tar_gz_bounded(&gz(&tar_bytes), &dest, &limits);

    match result {
        Err(Error::InstallationFailed { reason }) => {
            assert!(reason.contains("Archive bomb refused"), "reason: {reason}")
        }
        other => panic!("expected bomb refusal, got {other:?}"),
    }
    assert!(
        !dest.join("pax.bin").exists(),
        "oversize entry left on disk"
    );
}

#[test]
fn tar_entry_with_dotdot_is_refused() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");
    let data = gz(&raw_name_entry("../evil", b"pwned"));

    let result = extract_tar_gz_bounded(&data, &dest, &ArchiveLimits::default());

    assert!(result.is_err(), "got {result:?}");
    assert!(!dest_root.path().join("evil").exists(), "escaped dest");
}

#[test]
fn tar_symlink_entry_is_refused() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");
    let outside = dest_root.path().join("outside");
    fs::create_dir_all(&outside).expect("mkdir outside");

    let mut tar_bytes = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_bytes);
        let mut header = tar::Header::new_gnu();
        header.set_entry_type(tar::EntryType::Symlink);
        header.set_size(0);
        header.set_mode(0o777);
        builder
            .append_link(&mut header, "evil", &outside)
            .expect("append link");
        builder.finish().expect("finish tar");
    }

    let result = extract_tar_gz_bounded(&gz(&tar_bytes), &dest, &ArchiveLimits::default());

    match result {
        Err(Error::InstallationFailed { reason }) => {
            assert!(reason.contains("Link entry refused"), "reason: {reason}")
        }
        other => panic!("expected link refusal, got {other:?}"),
    }
    assert!(
        fs::symlink_metadata(dest.join("evil")).is_err(),
        "symlink must not be created"
    );
}

#[test]
fn tar_hardlink_entry_is_refused() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");

    let mut tar_bytes = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_bytes);
        let mut header = tar::Header::new_gnu();
        header.set_entry_type(tar::EntryType::Link);
        header.set_size(0);
        header.set_mode(0o644);
        builder
            .append_link(&mut header, "hard", "target")
            .expect("append hardlink");
        builder.finish().expect("finish tar");
    }

    let result = extract_tar_gz_bounded(&gz(&tar_bytes), &dest, &ArchiveLimits::default());
    assert!(
        matches!(result, Err(Error::InstallationFailed { .. })),
        "got {result:?}"
    );
}

#[test]
fn oversize_entry_is_refused_before_write() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");
    let data = gz(&files_entry(&[("big.bin", &[7u8; 4096])]));
    let limits = ArchiveLimits {
        max_entries: 10,
        max_entry_bytes: 1024,
        max_total_bytes: 1 << 20,
    };

    let result = extract_tar_gz_bounded(&data, &dest, &limits);

    assert!(
        matches!(result, Err(Error::InstallationFailed { .. })),
        "got {result:?}"
    );
    assert!(!dest.join("big.bin").exists(), "oversize entry was written");
}

#[test]
fn total_expanded_and_entry_count_caps_are_enforced() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");
    let data = gz(&files_entry(&[
        ("a", &[1u8; 600]),
        ("b", &[2u8; 600]),
        ("c", &[3u8; 600]),
    ]));

    let total_cap = ArchiveLimits {
        max_entries: 10,
        max_entry_bytes: 1024,
        max_total_bytes: 1000,
    };
    assert!(extract_tar_gz_bounded(&data, &dest, &total_cap).is_err());

    let count_cap = ArchiveLimits {
        max_entries: 2,
        max_entry_bytes: 1024,
        max_total_bytes: 1 << 20,
    };
    assert!(extract_tar_gz_bounded(&data, &dest, &count_cap).is_err());
}

fn typed_entry(name: &str, ty: u8, content: &[u8]) -> Vec<u8> {
    let mut tar_bytes = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_bytes);
        let mut header = tar::Header::new_gnu();
        header.set_size(content.len() as u64);
        header.set_mode(0o644);
        header.set_entry_type(tar::EntryType::new(ty));
        header.set_path(name).expect("set path");
        header.set_cksum();
        builder.append(&header, content).expect("append typed");
        builder.finish().expect("finish tar");
    }
    tar_bytes
}

#[test]
fn non_regular_entry_types_are_refused() {
    // GNUSparse, char device, block device, fifo
    for ty in [b'S', b'3', b'4', b'6'] {
        let dest_root = tempfile::TempDir::new().expect("tempdir");
        let dest = dest_root.path().join("dest");
        fs::create_dir_all(&dest).expect("mkdir dest");
        let data = gz(&typed_entry("odd.bin", ty, &[5u8; 64]));

        let result = extract_tar_gz_bounded(&data, &dest, &ArchiveLimits::default());

        match result {
            Err(Error::InstallationFailed { reason }) => {
                assert!(reason.contains("entry type refused"), "type {ty}: {reason}")
            }
            other => panic!("type {ty}: expected refusal, got {other:?}"),
        }
        assert!(!dest.join("odd.bin").exists(), "type {ty} written to disk");
    }
}

#[cfg(unix)]
#[test]
fn exec_bit_is_preserved_on_regular_file() {
    use std::os::unix::fs::PermissionsExt;
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");

    let mut tar_bytes = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_bytes);
        for (name, mode) in [("run.sh", 0o755u32), ("data.txt", 0o600)] {
            let mut header = tar::Header::new_gnu();
            header.set_size(2);
            header.set_mode(mode);
            header.set_cksum();
            builder
                .append_data(&mut header, name, b"ok".as_slice())
                .expect("append data");
        }
        builder.finish().expect("finish tar");
    }

    extract_tar_gz_bounded(&gz(&tar_bytes), &dest, &ArchiveLimits::default()).expect("extract");

    let exec = fs::metadata(dest.join("run.sh"))
        .expect("meta")
        .permissions()
        .mode();
    let plain = fs::metadata(dest.join("data.txt"))
        .expect("meta")
        .permissions()
        .mode();
    assert_eq!(exec & 0o777, 0o755);
    assert_eq!(plain & 0o777, 0o644);
}

#[test]
fn directory_entry_is_created() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");
    let data = gz(&typed_entry("emptydir/", b'5', &[]));

    extract_tar_gz_bounded(&data, &dest, &ArchiveLimits::default()).expect("extract");

    assert!(dest.join("emptydir").is_dir());
}

#[test]
fn leading_pax_global_header_is_skipped_and_file_installs() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");

    // git-archive style: a leading 'g' entry carrying a comment record.
    let record = b"52 comment=0123456789abcdef0123456789abcdef01234567\n";
    let mut tar_bytes = Vec::new();
    {
        let mut builder = tar::Builder::new(&mut tar_bytes);
        let mut ghdr = tar::Header::new_ustar();
        ghdr.set_entry_type(tar::EntryType::XGlobalHeader);
        ghdr.set_size(record.len() as u64);
        ghdr.set_mode(0o666);
        ghdr.set_path("pax_global_header").expect("set path");
        ghdr.set_cksum();
        builder
            .append(&ghdr, record.as_slice())
            .expect("append global header");

        let mut header = tar::Header::new_gnu();
        header.set_size(5);
        header.set_mode(0o644);
        header.set_cksum();
        builder
            .append_data(&mut header, "pkg/hello.txt", b"hello".as_slice())
            .expect("append data");
        builder.finish().expect("finish tar");
    }

    let result = extract_tar_gz_bounded(&gz(&tar_bytes), &dest, &ArchiveLimits::default());

    assert!(
        result.is_ok(),
        "pax global header must be skipped, got {result:?}"
    );
    assert_eq!(
        fs::read_to_string(dest.join("pkg/hello.txt")).expect("read hello"),
        "hello"
    );
    assert!(
        !dest.join("pax_global_header").exists(),
        "global header must not be written to disk"
    );
}

#[test]
fn control_archive_installs() {
    let dest_root = tempfile::TempDir::new().expect("tempdir");
    let dest = dest_root.path().join("dest");
    fs::create_dir_all(&dest).expect("mkdir dest");
    let data = gz(&files_entry(&[
        ("hello.txt", b"hello"),
        ("sub/inner.txt", b"inner"),
    ]));

    let result = extract_tar_gz_bounded(&data, &dest, &ArchiveLimits::default());

    assert!(result.is_ok(), "control must install, got {result:?}");
    assert_eq!(
        fs::read_to_string(dest.join("hello.txt")).expect("read hello"),
        "hello"
    );
    assert_eq!(
        fs::read_to_string(dest.join("sub/inner.txt")).expect("read inner"),
        "inner"
    );
}
