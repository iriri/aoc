use std::collections::VecDeque;
use std::{env, fs};

use aoc::*;

fn bfs(ln: &[u8], chars: &[u8]) -> usize {
   let check = |p: &[_], ln: &[_]| {
      ln.iter().enumerate().filter(|&(_, &c)| c != b'?').all(|(i, &c)| p[i % p.len()] == c)
   };
   let mut queue = VecDeque::new();
   let mut prog = Vec::new();
   loop {
      if prog.len() + 1 < ln.len() {
         match ln[prog.len()] {
            b'?' => {
               for &c in &chars[..chars.len() - 1] {
                  let mut p = prog.clone();
                  p.push(c);
                  queue.push_back(p);
               }
               prog.push(chars[chars.len() - 1]);
            },
            c => prog.push(c),
         }
         queue.push_back(prog);
      }

      let Some(p) = queue.pop_front() else {
         return ln.len();
      };
      if check(&p, ln) {
         return p.len();
      }
      prog = p;
   }
}

fn one(input: &[u8]) -> usize {
   input.split(|&c| c == b'\n').filter(|ln| !ln.is_empty()).fold(0, |acc, ln| {
      let mut chars = [false; 26];
      ln.iter().filter(|&&c| c != b'?').for_each(|&c| chars[(c - b'a') as usize] = true);
      let chars = chars
         .into_iter()
         .enumerate()
         .filter_map(|(i, p)| p.then_some(i as u8 + b'a'))
         .collect::<Vec<_>>();
      acc + match chars.is_empty() {
         true => 1,
         false => bfs(ln, &chars),
      }
   })
}

fn two(input: Vec<u8>) -> usize {
   let ln = input.into_iter().filter(|&c| c != b'\n').collect::<Vec<_>>();
   let check = |ln: &[_], n| {
      let mut i = 0;
      while i + n < ln.len() {
         if ln[i] != b'?' && ln[i + n] != b'?' && ln[i] != ln[i + n] {
            return false;
         }
         i += 1;
      }
      true
   };
   for n in 1.. {
      if check(&ln, n) {
         return n;
      }
   }
   unsafe { std::hint::unreachable_unchecked() };
}

fn main() -> Result<()> {
   let arg = env::args().nth(1).ok_or_else(|| error("missing argument"))?;
   let buf = fs::read(&arg)?;
   println!("{}", one(&buf));
   println!("{}", two(buf));
   Ok(())
}
