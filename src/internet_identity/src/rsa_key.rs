//! The RSA public keys that signature checks accept.

use rsa::{BoxedUint, PublicKey};
use std::ops::RangeInclusive;

/// Accepted modulus sizes in bits. Set here so that the defaults of the `rsa`
/// crate don't decide which OpenID, DNSSEC and DKIM keys are accepted.
const MODULUS_BITS: RangeInclusive<usize> = 1..=4096;

/// The RSA public key with the big-endian modulus `n` and exponent `e`.
pub fn rsa_public_key(n: &[u8], e: &[u8]) -> rsa::Result<PublicKey> {
    PublicKey::new_with_size_limits(uint(n), uint(e), MODULUS_BITS)
}

/// Leading zeros are dropped because every byte given here makes each later
/// calculation with the number slower.
fn uint(bytes: &[u8]) -> BoxedUint {
    let start = bytes.iter().position(|b| *b != 0).unwrap_or(bytes.len());
    BoxedUint::from_be_slice_vartime(&bytes[start..])
}

#[cfg(test)]
mod tests {
    use super::*;
    use rsa::traits::PublicKeyParts;

    const E: &[u8] = &[1, 0, 1];

    /// An odd number of exactly `bits` bits.
    fn modulus(bits: usize) -> Vec<u8> {
        let mut n = vec![0; bits.div_ceil(8)];
        n[0] = 1 << ((bits - 1) % 8);
        *n.last_mut().unwrap() |= 1;
        n
    }

    #[test]
    fn a_modulus_of_at_most_4096_bits_is_accepted() {
        for bits in [512, 1023, 1024, 2048, 4095, 4096] {
            let key = rsa_public_key(&modulus(bits), E).unwrap();
            assert_eq!(key.n().bit_width_vartime() as usize, bits);
        }
        assert_eq!(
            rsa_public_key(&modulus(4097), E),
            Err(rsa::Error::ModulusTooLarge)
        );
    }

    #[test]
    fn leading_zeros_change_nothing_about_a_key() {
        let mut n = vec![0; 60_000];
        n.extend(modulus(2048));
        let key = rsa_public_key(&n, &[0, 0, 1, 0, 1]).unwrap();
        assert_eq!(key, rsa_public_key(&modulus(2048), E).unwrap());
        assert_eq!(key.size(), 256);
        assert_eq!(key.n_bits_precision(), 2048);
    }

    #[test]
    fn an_exponent_from_3_to_33_bits_is_accepted() {
        let n = modulus(2048);
        for e in [&[3][..], E, &[1, 0xff, 0xff, 0xff, 0xff]] {
            assert!(rsa_public_key(&n, e).is_ok(), "{e:?}");
        }
        for e in [
            &[][..],
            &[0],
            &[1],
            &[2],
            &[1, 0, 0],
            &[2, 0, 0, 0, 1],
            &[1; 9],
        ] {
            assert!(rsa_public_key(&n, e).is_err(), "{e:?}");
        }
    }

    #[test]
    fn an_even_or_empty_modulus_is_refused() {
        let mut n = modulus(2048);
        *n.last_mut().unwrap() = 2;
        assert!(rsa_public_key(&n, E).is_err());
        assert!(rsa_public_key(&[], E).is_err());
        assert!(rsa_public_key(&[0, 0], E).is_err());
    }
}
