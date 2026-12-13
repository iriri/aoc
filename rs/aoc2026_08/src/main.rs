use std::{slice, str};

use aoc::*;

const SEED: &[u8] = "swbchgpd".as_bytes();
const START: usize = 1267 - 1;
const LENGTH: usize = 16;

fn one() {
   let mut s = Vec::from(SEED);
   for i in 1.. {
      s.reserve(s.len() + i);
      let j = i - 1;
      let s1 = unsafe { slice::from_raw_parts(s.as_ptr().add(j), i) };
      s.extend(s1.iter().rev());
      if s.len() >= START + LENGTH {
         println!("{}", unsafe { str::from_utf8_unchecked(&s[START..START + LENGTH]) });
         return;
      }
   }
}

fn char_at(i: usize) -> u8 {
   if let Some(&c) = SEED.get(i) {
      return c;
   }
   let i = i - SEED.len();
   let a = (((8 * i) + 1).isqrt() - 1) / 2;
   let b = (a * (a + 1)) / 2;
   char_at((2 * a) - (i - b))
}

fn two() {
   let start = START + 100000000000000;
   let s = (start..start + LENGTH).map(char_at).collect::<Vec<_>>();
   println!("{}", unsafe { str::from_utf8_unchecked(&s) });
}

fn main() -> Result<()> {
   one();
   two();
   Ok(())
}
