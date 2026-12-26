# smear-resolver

What a resolver is given, and what it answers. No transport and no runtime is named here, so the
resolvers of a program can serve GraphQL, or whatever else calls them. It is not published
yet (`publish = false`).

This is the ground floor: the values, what a client wrote, the parents of a call, its answers, its
errors, and the table that says how each field is answered. The half for GraphQL, which calls that
table, and what a build writes come on top of it.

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

- **An `Each` has one answer for each parent,** and only a `Level` makes one. A resolver must
  answer the level it was given (`Level::of` is for tests); an `Each` from another level is refused
  as an internal error. One parent can fail alone. An `Err` of the whole call is the error of each.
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
type in each: `Level`, `Each`, `Cx` and `Failure` know no kind. The table is shared by all threads
in either kind, so an answer's closure is `Send + Sync`, and what stays on one thread lives in the
resolver.

## A table by hand

A build writes a table for a schema. By hand it is the same: an answer for each field, an object of
answers for each type, and the objects collected.

```rust
use smear_resolver::{
  Answers, Each, Failure, Level, Resolver, Utf8Bytes, arguments, lend, level, object, pin, read,
  root,
};

struct Money {
  cents: i32,
}

struct Product {
  id: Utf8Bytes,
  price: Money,
}

struct Review {
  stars: i32,
}

object! { Money = "Money", Product = "Product", Review = "Review" }

struct ById {
  id: Utf8Bytes,
}

struct First {
  first: i32,
}

arguments!(ById { id: "id" });
arguments!(First { first: "first" });

struct Shop;

impl Resolver for Shop {
  type Context = ();
  type Error = Failure;
}

impl Shop {
  async fn product(&self, args: &ById) -> Result<Option<Product>, Failure> {
    let price = Money { cents: 250 };
    Ok((*args.id == *"tea").then(|| Product { id: args.id.clone(), price }))
  }

  async fn reviews(
    &self,
    products: Level<'_, Product>,
    args: &First,
  ) -> Result<Each<Vec<Review>>, Failure> {
    Ok(products.map(|_| (0..args.first).map(|_| Review { stars: 5 }).collect()))
  }
}

let shop: Answers<Shop> = [
  object(
    "Query",
    [("product", root(|shop: &Shop, args: &ById, _| pin(shop.product(args))))],
  ),
  object(
    "Product",
    [
      ("id", read(|product: &Product| product.id.clone())),
      ("price", lend(|product: &Product| &product.price)),
      (
        "reviews",
        level(|shop: &Shop, products, args: &First, _| pin(shop.reviews(products, args))),
      ),
    ],
  ),
  object("Money", [("cents", read(|money: &Money| money.cents))]),
  object("Review", [("stars", read(|review: &Review| review.stars))]),
]
.into_iter()
.collect();
```

| | It is given | It answers |
|---|---|---|
| `read` | the parent | a value made of it |
| `lend` | the parent | a part of it, which is shared and not copied |
| `lend_option` | the parent | the same, or `null` |
| `try_read`, `try_lend` | the parent, which may not decode | the same, or an error |
| `now` | the resolver, the parent, the arguments and the context | a value, at once |
| `level` | the resolver, every parent of the level, the arguments and the context | an `Each`, by a future |
| `blocking` | the same | an `Each`, by a function that may block |
| `root` | the resolver, the arguments and the context | a value, by a future |

- **An answer is a value,** and nothing runs until its field is asked for.
- **Any Rust type can stand for an object type:** the one that its answers read. Two crates can
  give their objects to one table.
- **`arguments!`, `input!` and `enumeration!`** say what a struct or an enum of your own reads.
  What a client wrote amiss is said to it with its way: `` `range`: `to`: expected an Int, found a
  String ``. A name that a reader does not know is refused, and never read as left out.
- **Whoever serves a schema compares the table with it** before anything runs, and says at once
  each field that nothing answers, each that the schema does not have, and each whose types do not
  agree. For an answer, the check compares its type and kind (object, scalar, enum, list, or
  abstract) where both sides say it; enum values and union members of an answer are not compared.
  All answers of one object type read one Rust type.

## What a resolver made

It has one owner, and every value in it is a part of that: a price in a product in a list is one
count and no copy, however deep. A list of a thousand products costs one allocation.

- `Output` says how a Rust type is seen as a `Value`. It is there for the built-in scalars, for
  `Option`, `Vec` and `Box`. `object!`, `union!` and `enumeration!` write it for the types of a
  schema.
- Text is best a `Utf8Bytes`, which is shared. A `String` in a row is copied each time that it is
  read.
- `Held` is a value or a part of one, with its owner. All of the crate's `unsafe` is in its module.
