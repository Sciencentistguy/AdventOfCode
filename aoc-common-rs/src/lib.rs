#![feature(portable_simd)]
#![feature(pattern)]

use std::str::pattern::Pattern;

use collect_slice::CollectSlice;
use ndarray::Array2;
use num_traits::{PrimInt, WrappingAdd, WrappingMul, WrappingSub};
use smallvec::SmallVec;

pub mod vec2d;
pub use vec2d::*;
pub mod byte_split;
pub use byte_split::*;
pub mod merged_range;
pub use merged_range::*;

pub trait ArraySplit {
    type Out<'a>
    where
        Self: 'a;

    fn array_split<const N: usize>(&self, pat: impl Pattern) -> [Self::Out<'_>; N];
    fn array_lines<const N: usize>(&self) -> [Self::Out<'_>; N];
    fn array_split_ascii_whitespace<const N: usize>(&self) -> [Self::Out<'_>; N];
}

impl ArraySplit for str {
    type Out<'a> = &'a Self;

    fn array_split<const N: usize>(&self, pat: impl Pattern) -> [Self::Out<'_>; N] {
        let mut a = [""; N];
        self.split(pat).collect_slice_checked(&mut a);
        a
    }

    fn array_lines<const N: usize>(&self) -> [Self::Out<'_>; N] {
        let mut a = [""; N];
        self.lines().collect_slice_checked(&mut a);
        a
    }

    fn array_split_ascii_whitespace<const N: usize>(&self) -> [Self::Out<'_>; N] {
        let mut a = [""; N];
        self.split_ascii_whitespace().collect_slice_checked(&mut a);
        a
    }
}

pub trait MonadicJoin {
    type Output;
    fn join(self) -> Self::Output;
}

impl<T> MonadicJoin for Option<Option<T>> {
    type Output = Option<T>;
    fn join(self) -> Self::Output {
        self.and_then(|x| x)
    }
}
impl<'a, T> MonadicJoin for Option<&'a Option<T>> {
    type Output = Option<&'a T>;
    fn join(self) -> Self::Output {
        self.and_then(|x| x.as_ref())
    }
}

#[inline]
pub fn generate_combs_n<T: Clone, const N: usize>(vals: &[T], n: usize) -> Vec<SmallVec<T, N>> {
    #[inline]
    fn generate_combs_recursive<T: Clone, const N: usize>(
        vals: &[T],
        n: usize,
        current: &mut SmallVec<T, N>,
        result: &mut Vec<SmallVec<T, N>>,
    ) {
        if n == 0 {
            result.push(current.clone());
            return;
        }
        for c in vals {
            current.push(c.clone());
            generate_combs_recursive(vals, n - 1, current, result);
            current.pop();
        }
    }

    let num_combs = vals.len().pow(n as u32);
    let mut result = Vec::with_capacity(num_combs);
    let mut current = SmallVec::<_, N>::with_capacity(n);
    generate_combs_recursive(vals, n, &mut current, &mut result);
    result
}

pub trait Neighbours {
    #[rustfmt::skip]
    const NEIGHBOUR_OFFSETS: [(isize, isize); 8] = [
        (-1, -1), (0, -1), (1, -1),
        (-1,  0),          (1,  0),
        (-1,  1), (0,  1), (1,  1),
    ];

    type T;
    fn neighbours(&self, pos: (usize, usize)) -> impl Iterator<Item = Self::T>;
}

impl<U: Copy> Neighbours for [Vec<U>] {
    type T = U;

    #[inline(always)]
    fn neighbours(&self, (x, y): (usize, usize)) -> impl Iterator<Item = Self::T> {
        Self::NEIGHBOUR_OFFSETS.iter().flat_map(move |(dx, dy)| {
            self.get(y.wrapping_add_signed(*dy))
                .and_then(|row| row.get(x.wrapping_add_signed(*dx)))
                .copied()
        })
    }
}

impl<U: Copy> Neighbours for Array2<U> {
    type T = U;

    #[inline(always)]
    fn neighbours(&self, (x, y): (usize, usize)) -> impl Iterator<Item = Self::T> {
        Self::NEIGHBOUR_OFFSETS.iter().flat_map(move |(dx, dy)| {
            self.get((x.wrapping_add_signed(*dx), y.wrapping_add_signed(*dy)))
                .copied()
        })
    }
}

#[inline]
pub fn parse_asciinum_fast<T>(slice: &[u8]) -> T
where
    T: PrimInt + WrappingAdd + WrappingMul + WrappingSub + From<u8>,
{
    let ten: T = 10u8.into();
    let zero: T = b'0'.into();
    slice.iter().fold(T::zero(), |acc, &b| {
        let d: T = b.into();
        acc.wrapping_mul(&ten).wrapping_add(&d.wrapping_sub(&zero))
    })
}

#[inline]
pub const fn array_range<const N: usize>(start: usize) -> [usize; N] {
    let mut arr = [0; N];
    let mut i = start;
    while i < arr.len() {
        arr[i] = i;
        i += 1;
    }
    arr
}

#[inline]
pub fn count_bytes<const BINS: usize>(data: &[u8]) -> [usize; BINS] {
    use std::simd::prelude::*;

    const LANES: usize = 32; // AVX2

    // Replaces the `[(); BINS - 1]:` bound; fails at monomorphisation time
    const { assert!(BINS >= 1) };

    let mut counts = [0; BINS];

    let (head, body, tail) = data.as_simd::<LANES>();
    for &b in head.iter().chain(tail) {
        counts[b as usize] += 1; // panics if a byte is >= BINS
    }

    // Sized BINS, but only 0..BINS-1 are used; the last slot is dead
    let keys: [Simd<u8, LANES>; BINS] = std::array::from_fn(|i| Simd::splat(i as u8));

    for block in body.chunks(255) {
        let mut acc = [Simd::<u8, LANES>::splat(0); BINS];
        for &v in block {
            for i in 0..BINS - 1 {
                // mask true = 0xFF; wrapping subtract == +1
                acc[i] -= v.simd_eq(keys[i]).to_simd().cast::<u8>();
            }
        }
        for i in 0..BINS - 1 {
            counts[i] += acc[i].cast::<u16>().reduce_sum() as usize;
        }
    }

    // Everything not counted in bins 0..BINS-1 is the last bin (also covers head/tail)
    counts[BINS - 1] = data.len() - counts[..BINS - 1].iter().sum::<usize>();
    counts
}

pub const fn dup(a: [u8; 16]) -> [u8; 32] {
    let mut o = [0u8; 32];
    let mut i = 0;
    while i < 16 {
        o[i] = a[i];
        o[i + 16] = a[i];
        i += 1;
    }
    o
}

#[cfg(test)]
mod test {
    use crate::parse_asciinum_fast;

    #[test]
    fn test_parse_asciinum_fast() {
        assert_eq!(123, parse_asciinum_fast(b"123"));
        assert_eq!(123444, parse_asciinum_fast(b"123444"))
    }
}
