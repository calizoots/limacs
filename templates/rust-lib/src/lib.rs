//! {{name}}
//!
//! Try it from examples/demo.rs ("example demo" in Emacs's Run panel), and
//! see these docs with "docs".

/// Adds two numbers.
///
/// ```
/// assert_eq!({{crate}}::add(2, 2), 4);
/// ```
pub fn add(left: u64, right: u64) -> u64 {
    left + right
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn adds() {
        assert_eq!(add(2, 2), 4);
    }
}
