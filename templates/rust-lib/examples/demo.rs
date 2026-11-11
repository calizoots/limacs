//! cargo run --example demo: the library from the outside, like a user would

fn main() {
    println!("2 + 3 = {}", {{crate}}::add(2, 3));
}
