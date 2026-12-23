# smear-resolver

What a resolver is given, and what it answers. No transport and no runtime is named here, so the
resolvers of a program can serve GraphQL, or whatever else calls them. It is not published
(`publish = false`) until the owner decides to publish it.

This is the ground floor: the values, what a client wrote, the parents of a call, its answers, its
errors. The table that calls resolvers by type and field, the half for GraphQL and what a build writes
come on top of it.

## A resolver

A resolver below a root is given every parent of its level at once, and answers each of them. So the
reviews of a hundred products are one query, and nobody has to know of the problem that this solves.

```rust
use smear_resolver::{Cx, Each, Failure, Level, Resolver, Utf8Bytes, object};

struct Product {
  id: Utf8Bytes,
}

struct Review {
  stars: i32,
}

object! { Product = "Product", Review = "Review" }

struct Shop;

impl Resolver for Shop {
  /// Who asks.
  type Context = Utf8Bytes;
  type Error = Failure;
}

impl Shop {
  /// `Product.reviews(first: Int!): [Review!]!`
  async fn reviews(
    &self,
    products: Level<'_, Product>,
    first: i32,
    _: Cx<'_, Self>,
  ) -> Result<Each<Vec<Review>>, Failure> {
    // Here stands one query, for `products.iter().map(|product| &product.id)`.
    Ok(products.try_map(|product| match &*product.id {
      "tea" => Ok((0..first).map(|_| Review { stars: 5 }).collect()),
      _ => Err(Failure::new("nobody knows this product").with_code("NOT_FOUND")),
    }))
  }
}
```

- **An `Each` has one answer for each parent,** and only a `Level` makes one. One parent can fail
  alone. An `Err` of the whole call is the error of each.
- **For a service that knows one key at a time,** `products.map(|product|
  self.stock(product)).join()` awaits the calls side by side.
- **A client reads of an error what a `Failure` states,** and an application states it. The text of
  a database reaches nobody by accident: `Failure::internal(error)` is "internal error" to a client,
  and `Resolver::report` is given the rest.
- **A resolver is a method,** so a test calls it: `Shop.reviews(Level::of(&[&tea]), 2,
  Cx::of(&visitor))`.

## Two kinds of program

| | Its futures | What it may hold |
|---|---|---|
| `Shared` | move between threads | what is `Send + Sync` |
| `Local` | stay on one, as in a server with a program on each core | an `Rc`, a `RefCell` |

A program that blocks has no futures, and is a `Local` one. What a resolver is given is the same
type in each: `Level`, `Each`, `Cx` and `Failure` know no kind.

## What a resolver made

It has one owner, and every value in it is a part of that: a price in a product in a list is one
count and no copy, however deep. A list of a thousand products costs one allocation.

- `Output` says how a Rust type is seen as a `Value`. It is there for the built-in scalars, for
  `Option`, `Vec` and `Box`. `object!`, `union!` and `enumeration!` write it for the types of a
  schema.
- Text is best a `Utf8Bytes`, which is shared. A `String` in a row is copied each time that it is
  read.
- `Held` is a value or a part of one, with its owner. All of the crate's `unsafe` is in its module.
