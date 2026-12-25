//! The traits of a node that names an allocator, as the derives write them.
//!
//! A derive asks each type parameter for the trait that it writes. A tree needs nothing of its
//! allocator but `Clone`, and that to be cloned: an arena compares and prints nothing, and two trees
//! in it are compared and printed all the same.

/// Implements the listed traits for a node, whose variants or fields are given by their names:
///
/// ```ignore
/// node_traits!(Selection<S, A>, [S] in A, [Debug, Clone], { enum Field, FragmentSpread });
/// node_traits!(UseTree<S, Span, A>, [S, Span] in A, [Hash], { struct UseTree: span, prefix, kind });
/// ```
///
/// A variant without a payload stands behind a `;`.
macro_rules! node_traits {
  ($node:ty, $params:tt in $alloc:ident, [$($trait:ident),+], $shape:tt) => {
    $($crate::value::node_traits!(@$trait $node, $params in $alloc, $shape);)+
  };

  (@Debug $node:ty, [$($param:ident),+] in $alloc:ident,
    { enum $($variant:ident),+ $(; $unit:ident)? }) => {
    impl<$($param: ::core::fmt::Debug,)+ $alloc: ::core::alloc::Allocator> ::core::fmt::Debug
      for $node
    {
      fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        match self {
          $(Self::$variant(value) => f.debug_tuple(stringify!($variant)).field(value).finish(),)+
          $(Self::$unit => f.write_str(stringify!($unit)),)?
        }
      }
    }
  };
  (@Debug $node:ty, [$($param:ident),+] in $alloc:ident,
    { struct $name:ident: $($field:ident),+ }) => {
    impl<$($param: ::core::fmt::Debug,)+ $alloc: ::core::alloc::Allocator> ::core::fmt::Debug
      for $node
    {
      fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        f.debug_struct(stringify!($name))
          $(.field(stringify!($field), &self.$field))+
          .finish()
      }
    }
  };

  (@Clone $node:ty, [$($param:ident),+] in $alloc:ident,
    { enum $($variant:ident),+ $(; $unit:ident)? }) => {
    impl<$($param: Clone,)+ $alloc: ::core::alloc::Allocator + Clone> Clone for $node {
      fn clone(&self) -> Self {
        match self {
          $(Self::$variant(value) => Self::$variant(value.clone()),)+
          $(Self::$unit => Self::$unit,)?
        }
      }
    }
  };
  (@Clone $node:ty, [$($param:ident),+] in $alloc:ident,
    { struct $name:ident: $($field:ident),+ }) => {
    impl<$($param: Clone,)+ $alloc: ::core::alloc::Allocator + Clone> Clone for $node {
      fn clone(&self) -> Self {
        Self { $($field: self.$field.clone(),)+ }
      }
    }
  };

  (@PartialEq $node:ty, [$($param:ident),+] in $alloc:ident,
    { enum $($variant:ident),+ $(; $unit:ident)? }) => {
    impl<$($param: PartialEq,)+ $alloc: ::core::alloc::Allocator> PartialEq for $node {
      fn eq(&self, other: &Self) -> bool {
        match (self, other) {
          $((Self::$variant(value), Self::$variant(other)) => value == other,)+
          $((Self::$unit, Self::$unit) => true,)?
          _ => false,
        }
      }
    }
  };
  (@PartialEq $node:ty, [$($param:ident),+] in $alloc:ident,
    { struct $name:ident: $($field:ident),+ }) => {
    impl<$($param: PartialEq,)+ $alloc: ::core::alloc::Allocator> PartialEq for $node {
      fn eq(&self, other: &Self) -> bool {
        $(self.$field == other.$field)&&+
      }
    }
  };

  (@Eq $node:ty, [$($param:ident),+] in $alloc:ident, $shape:tt) => {
    impl<$($param: Eq,)+ $alloc: ::core::alloc::Allocator> Eq for $node {}
  };

  (@Hash $node:ty, [$($param:ident),+] in $alloc:ident,
    { enum $($variant:ident),+ $(; $unit:ident)? }) => {
    impl<$($param: ::core::hash::Hash,)+ $alloc: ::core::alloc::Allocator> ::core::hash::Hash
      for $node
    {
      fn hash<H: ::core::hash::Hasher>(&self, state: &mut H) {
        ::core::mem::discriminant(self).hash(state);
        match self {
          $(Self::$variant(value) => value.hash(state),)+
          $(Self::$unit => {})?
        }
      }
    }
  };
  (@Hash $node:ty, [$($param:ident),+] in $alloc:ident,
    { struct $name:ident: $($field:ident),+ }) => {
    impl<$($param: ::core::hash::Hash,)+ $alloc: ::core::alloc::Allocator> ::core::hash::Hash
      for $node
    {
      fn hash<H: ::core::hash::Hasher>(&self, state: &mut H) {
        $(self.$field.hash(state);)+
      }
    }
  };
}

pub(crate) use node_traits;
