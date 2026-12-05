//! Length/null guards on the C-ABI verify path, with a real-signature control.

use ggen_dsa::cabi::{ggen_dsa_keygen_from_seed, ggen_dsa_sign, ggen_dsa_verify, GGEN_DSA_ERR_ARG};
use ggen_dsa::{ML_DSA_65_SIGNATURE_LEN, ML_DSA_65_VERIFYING_KEY_LEN};

struct Fixture {
    pk: Vec<u8>,
    sig: Vec<u8>,
}

const MSG: &[u8] = b"cabi len guard";
const CTX: &[u8] = b"ctx";

fn fixture() -> Fixture {
    let seed = [7u8; 32];
    let mut pk = vec![0u8; ML_DSA_65_VERIFYING_KEY_LEN];
    let mut sig = vec![0u8; ML_DSA_65_SIGNATURE_LEN];
    // SAFETY: all buffers are live and sized per the stated lengths.
    unsafe {
        assert_eq!(
            ggen_dsa_keygen_from_seed(seed.as_ptr(), 32, pk.as_mut_ptr(), pk.len()),
            0
        );
        assert_eq!(
            ggen_dsa_sign(
                seed.as_ptr(),
                32,
                MSG.as_ptr(),
                MSG.len(),
                CTX.as_ptr(),
                CTX.len(),
                sig.as_mut_ptr(),
                sig.len()
            ),
            0
        );
    }
    Fixture { pk, sig }
}

#[allow(clippy::too_many_arguments)]
fn verify(f: &Fixture, sig_len: usize, ctx: *const u8, ctx_len: usize, sig: *const u8) -> i32 {
    // SAFETY: refused-path cases never dereference beyond the guards; the control
    // case passes valid pointers with exact lengths.
    unsafe {
        ggen_dsa_verify(
            f.pk.as_ptr(),
            f.pk.len(),
            MSG.as_ptr(),
            MSG.len(),
            ctx,
            ctx_len,
            sig,
            sig_len,
        )
    }
}

#[test]
fn control_real_signature_verifies() {
    let f = fixture();
    assert_eq!(
        verify(&f, f.sig.len(), CTX.as_ptr(), CTX.len(), f.sig.as_ptr()),
        1
    );
}

#[test]
fn wrong_sig_len_refused() {
    let f = fixture();
    assert_eq!(
        verify(&f, f.sig.len() - 1, CTX.as_ptr(), CTX.len(), f.sig.as_ptr()),
        GGEN_DSA_ERR_ARG
    );
    assert_eq!(
        verify(&f, usize::MAX, CTX.as_ptr(), CTX.len(), f.sig.as_ptr()),
        GGEN_DSA_ERR_ARG
    );
}

#[test]
fn ctx_len_256_refused() {
    let f = fixture();
    let ctx = [0u8; 256];
    assert_eq!(
        verify(&f, f.sig.len(), ctx.as_ptr(), ctx.len(), f.sig.as_ptr()),
        GGEN_DSA_ERR_ARG
    );
}

#[test]
fn null_pointer_with_nonzero_len_refused() {
    let f = fixture();
    assert_eq!(
        verify(&f, f.sig.len(), std::ptr::null(), 4, f.sig.as_ptr()),
        GGEN_DSA_ERR_ARG
    );
    assert_eq!(
        verify(&f, f.sig.len(), CTX.as_ptr(), CTX.len(), std::ptr::null()),
        GGEN_DSA_ERR_ARG
    );
}
