//! FIPS 204 ML-DSA-65 size fence (ZP-22). Real crate API, no mocks.
//! Signature = 3309 B, public key = 1952 B (2420 B is ML-DSA-44, not -65).

use ggen_dsa::{
    sign, signing_key_from_seed, verify, verifying_key_bytes, verifying_key_from_seed,
    ML_DSA_65_SIGNATURE_LEN, ML_DSA_65_VERIFYING_KEY_LEN,
};

const FIPS_204_ML_DSA_65_SIG: usize = 3309;
const FIPS_204_ML_DSA_65_PK: usize = 1952;

#[test]
fn exported_constants_match_fips_204() {
    assert_eq!(ML_DSA_65_SIGNATURE_LEN, FIPS_204_ML_DSA_65_SIG);
    assert_eq!(ML_DSA_65_VERIFYING_KEY_LEN, FIPS_204_ML_DSA_65_PK);
}

#[test]
fn sign_output_and_pk_have_fips_204_lengths() {
    let seed = [7u8; 32];
    let sk = signing_key_from_seed(&seed);
    let sig = sign(&sk, b"frozen-size-fence", b"ctx");
    assert_eq!(sig.len(), FIPS_204_ML_DSA_65_SIG);
    assert_ne!(sig.len(), 2420, "2420 is ML-DSA-44");
    assert_eq!(verifying_key_bytes(&sk).len(), FIPS_204_ML_DSA_65_PK);
    let pk = verifying_key_from_seed(&seed);
    assert!(verify(&pk, b"frozen-size-fence", b"ctx", &sig));
}
