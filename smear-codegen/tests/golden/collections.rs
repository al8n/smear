/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
impl ::vitrina::Nullness<self::Scope> for ::packvec::Utf8Bytes {
    type NonNull = Self;
}
pub mod app {
    #[derive(Debug, Clone)]
    #[allow(clippy::mutable_key_type)]
    pub struct Doc {
        scores: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > ,
        counts: ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> ,
        tags: ::std::collections::BTreeSet< ::packvec::Utf8Bytes> ,
        flags: ::std::collections::HashSet< ::packvec::Utf8Bytes> ,
        maybe_scores: ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
        maybe_tags: ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > ,
    }
    #[allow(clippy::mutable_key_type)]
    impl Doc {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_scores: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > ,
            __vitrina_counts: ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> ,
            __vitrina_tags: ::std::collections::BTreeSet< ::packvec::Utf8Bytes> ,
            __vitrina_flags: ::std::collections::HashSet< ::packvec::Utf8Bytes>
        ) -> Self {
            Self {
                scores: __vitrina_scores,
                counts: __vitrina_counts,
                tags: __vitrina_tags,
                flags: __vitrina_flags,
                maybe_scores: ::core::option::Option::None,
                maybe_tags: ::core::option::Option::None,
            }
        }
        /// Creates a new `Doc`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            scores: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > ,
            counts: ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> ,
            tags: ::std::collections::BTreeSet< ::packvec::Utf8Bytes> ,
            flags: ::std::collections::HashSet< ::packvec::Utf8Bytes>
        ) -> Self {
            Self::__vitrina_ctor_0(scores, counts, tags, flags)
        }
        /// Returns a reference to `scores`.
        pub const fn scores(&self,) -> & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &self.scores
        }
        /// Returns a mutable reference to `scores`.
        pub const fn scores_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.scores
        }
        /// Returns a reference to `scores`.
        pub const fn scores_ref(&self,) -> & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &self.scores
        }
        /// Returns a mutable reference to `scores`.
        pub const fn scores_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.scores
        }
        /// Returns `scores` by value, consuming `self`.
        pub fn into_scores(self,) -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            self.scores
        }
        /// Sets `scores`.
        pub fn set_scores(
            &mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            self.scores = __vitrina_value;
            self
        }
        /// Sets `scores` and returns `self`.
        #[must_use]
        pub fn with_scores(
            mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            self.scores = __vitrina_value;
            self
        }
        /// Clears `scores`.
        pub fn clear_scores(&mut self,) -> &mut Self {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.scores
            );
            self
        }
        /// Updates `scores` in place with `f`.
        pub fn update_scores(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.scores);
            self
        }
        /// Clears `scores` and returns `self`.
        #[must_use]
        pub fn without_scores(mut self,) -> Self {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.scores
            );
            self
        }
        /// Takes `scores` out, leaving its default value.
        pub fn take_scores(&mut self,) -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.scores
            )
        }
        /// Returns the number of entries in `scores`.
        pub fn scores_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::len(
                &self.scores
            )
        }
        /// Returns whether `scores` has no entry.
        pub fn scores_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::is_empty(
                &self.scores
            )
        }
        /// Returns the value under `key` in `scores`, if any.
        pub fn get_score<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.scores,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `scores`, mutably, if any.
        pub fn get_score_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
                &mut self.scores,
                __vitrina_key
            )
        }
        /// Returns whether `scores` has an entry under `key`.
        pub fn contains_score<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.scores,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `scores`, and returns the value it replaces, if any.
        pub fn insert_score(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::insert(
                &mut self.scores,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts `value` under `key` in `scores` and returns `self`. A value it replaces is dropped.
        #[must_use]
        pub fn with_score(
            mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
        ) -> Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::insert(
                &mut self.scores,
                __vitrina_key,
                __vitrina_value
            );
            self
        }
        /// Inserts every entry of `iter` into `scores`.
        pub fn scores_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
                ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
            )>
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::extend_from(
                &mut self.scores,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `scores`, and returns its value, if any.
        pub fn remove_score<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.scores,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `scores` for which `f` returns `true`.
        pub fn scores_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > ,
                &mut ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::retain(
                &mut self.scores,
                __vitrina_f
            );
            self
        }
        /// Returns a reference to `counts`.
        pub const fn counts(&self,) -> & ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &self.counts
        }
        /// Returns a mutable reference to `counts`.
        pub const fn counts_mut(
            &mut self,
        ) -> &mut ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &mut self.counts
        }
        /// Returns a reference to `counts`.
        pub const fn counts_ref(&self,) -> & ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &self.counts
        }
        /// Returns a mutable reference to `counts`.
        pub const fn counts_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &mut self.counts
        }
        /// Returns `counts` by value, consuming `self`.
        pub fn into_counts(self,) -> ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            self.counts
        }
        /// Sets `counts`.
        pub fn set_counts(
            &mut self,
            __vitrina_value: ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> &mut Self {
            self.counts = __vitrina_value;
            self
        }
        /// Sets `counts` and returns `self`.
        #[must_use]
        pub fn with_counts(
            mut self,
            __vitrina_value: ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> Self {
            self.counts = __vitrina_value;
            self
        }
        /// Clears `counts`.
        pub fn clear_counts(&mut self,) -> &mut Self {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::clear(
                &mut self.counts
            );
            self
        }
        /// Updates `counts` in place with `f`.
        pub fn update_counts(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.counts);
            self
        }
        /// Clears `counts` and returns `self`.
        #[must_use]
        pub fn without_counts(mut self,) -> Self {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::clear(
                &mut self.counts
            );
            self
        }
        /// Takes `counts` out, leaving its default value.
        pub fn take_counts(&mut self,) -> ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.counts
            )
        }
        /// Returns the number of entries in `counts`.
        pub fn counts_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::len(
                &self.counts
            )
        }
        /// Returns whether `counts` has no entry.
        pub fn counts_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::is_empty(
                &self.counts
            )
        }
        /// Returns the value under `key` in `counts`, if any.
        pub fn counts_get<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.counts,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `counts`, mutably, if any.
        pub fn counts_get_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
                &mut self.counts,
                __vitrina_key
            )
        }
        /// Returns whether `counts` has an entry under `key`.
        pub fn counts_contains_key<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.counts,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `counts`, and returns the value it replaces, if any.
        pub fn counts_insert(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::insert(
                &mut self.counts,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts every entry of `iter` into `counts`.
        pub fn counts_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
                ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> >
            )>
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::extend_from(
                &mut self.counts,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `counts`, and returns its value, if any.
        pub fn counts_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.counts,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `counts` for which `f` returns `true`.
        pub fn counts_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
                &mut ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::BTreeMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::retain(
                &mut self.counts,
                __vitrina_f
            );
            self
        }
        /// Returns a reference to `tags`.
        pub const fn tags(&self,) -> & ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            &self.tags
        }
        /// Returns a mutable reference to `tags`.
        pub const fn tags_mut(
            &mut self,
        ) -> &mut ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            &mut self.tags
        }
        /// Returns a reference to `tags`.
        pub const fn tags_ref(&self,) -> & ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            &self.tags
        }
        /// Returns a mutable reference to `tags`.
        pub const fn tags_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            &mut self.tags
        }
        /// Returns `tags` by value, consuming `self`.
        pub fn into_tags(self,) -> ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            self.tags
        }
        /// Sets `tags`.
        pub fn set_tags(
            &mut self,
            __vitrina_value: ::std::collections::BTreeSet< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.tags = __vitrina_value;
            self
        }
        /// Sets `tags` and returns `self`.
        #[must_use]
        pub fn with_tags(
            mut self,
            __vitrina_value: ::std::collections::BTreeSet< ::packvec::Utf8Bytes>
        ) -> Self {
            self.tags = __vitrina_value;
            self
        }
        /// Clears `tags`.
        pub fn clear_tags(&mut self,) -> &mut Self {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::clear(
                &mut self.tags
            );
            self
        }
        /// Updates `tags` in place with `f`.
        pub fn update_tags(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::BTreeSet< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.tags);
            self
        }
        /// Clears `tags` and returns `self`.
        #[must_use]
        pub fn without_tags(mut self,) -> Self {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::clear(
                &mut self.tags
            );
            self
        }
        /// Takes `tags` out, leaving its default value.
        pub fn take_tags(&mut self,) -> ::std::collections::BTreeSet< ::packvec::Utf8Bytes> {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.tags
            )
        }
        /// Returns the number of members of `tags`.
        pub fn tags_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::len(
                &self.tags
            )
        }
        /// Returns whether `tags` has no member.
        pub fn tags_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::is_empty(
                &self.tags
            )
        }
        /// Returns whether `tags` holds `member`.
        pub fn contains_tag<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_member: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeSet< ::packvec::Utf8Bytes> : ::vitrina::SetLookup<__VitrinaI> {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::SetLookup<__VitrinaI> > ::contains(
                &self.tags,
                __vitrina_member
            )
        }
        /// Adds `member` to `tags`, and returns whether it was not there.
        pub fn insert_tag(
            &mut self,
            __vitrina_member: ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> >
        ) -> ::core::primitive::bool
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::insert(
                &mut self.tags,
                __vitrina_member
            )
        }
        /// Adds `member` to `tags` and returns `self`.
        #[must_use]
        pub fn with_tag(
            mut self,
            __vitrina_member: ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> >
        ) -> Self
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::insert(
                &mut self.tags,
                __vitrina_member
            );
            self
        }
        /// Adds every member of `iter` to `tags`.
        pub fn tags_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >
        ) -> &mut Self
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::extend_from(
                &mut self.tags,
                __vitrina_iter
            );
            self
        }
        /// Removes `member` from `tags`, and returns whether it was there.
        pub fn remove_tag<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_member: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeSet< ::packvec::Utf8Bytes> : ::vitrina::SetLookup<__VitrinaI> {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::SetLookup<__VitrinaI> > ::remove(
                &mut self.tags,
                __vitrina_member
            )
        }
        /// Keeps only the members of `tags` for which `f` returns `true`.
        pub fn tags_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::BTreeSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::retain(
                &mut self.tags,
                __vitrina_f
            );
            self
        }
        /// Returns a reference to `flags`.
        pub const fn flags(&self,) -> & ::std::collections::HashSet< ::packvec::Utf8Bytes> {
            &self.flags
        }
        /// Returns a mutable reference to `flags`.
        pub const fn flags_mut(
            &mut self,
        ) -> &mut ::std::collections::HashSet< ::packvec::Utf8Bytes> {
            &mut self.flags
        }
        /// Returns a reference to `flags`.
        pub const fn flags_ref(&self,) -> & ::std::collections::HashSet< ::packvec::Utf8Bytes> {
            &self.flags
        }
        /// Returns a mutable reference to `flags`.
        pub const fn flags_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::HashSet< ::packvec::Utf8Bytes> {
            &mut self.flags
        }
        /// Returns `flags` by value, consuming `self`.
        pub fn into_flags(self,) -> ::std::collections::HashSet< ::packvec::Utf8Bytes> {
            self.flags
        }
        /// Sets `flags`.
        pub fn set_flags(
            &mut self,
            __vitrina_value: ::std::collections::HashSet< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.flags = __vitrina_value;
            self
        }
        /// Sets `flags` and returns `self`.
        #[must_use]
        pub fn with_flags(
            mut self,
            __vitrina_value: ::std::collections::HashSet< ::packvec::Utf8Bytes>
        ) -> Self {
            self.flags = __vitrina_value;
            self
        }
        /// Clears `flags`.
        pub fn clear_flags(&mut self,) -> &mut Self {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::clear(
                &mut self.flags
            );
            self
        }
        /// Updates `flags` in place with `f`.
        pub fn update_flags(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::HashSet< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.flags);
            self
        }
        /// Clears `flags` and returns `self`.
        #[must_use]
        pub fn without_flags(mut self,) -> Self {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::clear(
                &mut self.flags
            );
            self
        }
        /// Takes `flags` out, leaving its default value.
        pub fn take_flags(&mut self,) -> ::std::collections::HashSet< ::packvec::Utf8Bytes> {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.flags
            )
        }
        /// Returns the number of members of `flags`.
        pub fn flags_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::len(
                &self.flags
            )
        }
        /// Returns whether `flags` has no member.
        pub fn flags_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::is_empty(
                &self.flags
            )
        }
        /// Returns whether `flags` holds `member`.
        pub fn flags_contains<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_member: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::HashSet< ::packvec::Utf8Bytes> : ::vitrina::SetLookup<__VitrinaI> {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::SetLookup<__VitrinaI> > ::contains(
                &self.flags,
                __vitrina_member
            )
        }
        /// Adds `member` to `flags`, and returns whether it was not there.
        pub fn flags_insert(
            &mut self,
            __vitrina_member: ::vitrina::Member< ::std::collections::HashSet< ::packvec::Utf8Bytes> >
        ) -> ::core::primitive::bool
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::HashSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::insert(
                &mut self.flags,
                __vitrina_member
            )
        }
        /// Adds every member of `iter` to `flags`.
        pub fn flags_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::vitrina::Member< ::std::collections::HashSet< ::packvec::Utf8Bytes> > >
        ) -> &mut Self
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::HashSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::extend_from(
                &mut self.flags,
                __vitrina_iter
            );
            self
        }
        /// Removes `member` from `flags`, and returns whether it was there.
        pub fn flags_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_member: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::HashSet< ::packvec::Utf8Bytes> : ::vitrina::SetLookup<__VitrinaI> {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::SetLookup<__VitrinaI> > ::remove(
                &mut self.flags,
                __vitrina_member
            )
        }
        /// Keeps only the members of `flags` for which `f` returns `true`.
        pub fn flags_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Member< ::std::collections::HashSet< ::packvec::Utf8Bytes> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            Self: ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Member< ::std::collections::HashSet< ::packvec::Utf8Bytes> > > {
            < ::std::collections::HashSet< ::packvec::Utf8Bytes> as ::vitrina::Set> ::retain(
                &mut self.flags,
                __vitrina_f
            );
            self
        }
        /// Returns `maybe_scores` as an `Option` of a reference.
        pub const fn maybe_scores(
            &self,
        ) -> ::core::option::Option< & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_ref(&self.maybe_scores)
        }
        /// Returns `maybe_scores` as an `Option` of a mutable reference.
        pub const fn maybe_scores_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_mut(&mut self.maybe_scores)
        }
        /// Returns `maybe_scores` as an `Option` of a reference.
        pub const fn maybe_scores_ref(
            &self,
        ) -> ::core::option::Option< & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_ref(&self.maybe_scores)
        }
        /// Returns `maybe_scores` as an `Option` of a mutable reference.
        pub const fn maybe_scores_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_mut(&mut self.maybe_scores)
        }
        /// Returns `maybe_scores` by value, consuming `self`.
        pub fn into_maybe_scores(
            self,
        ) -> ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > {
            self.maybe_scores
        }
        /// Sets `maybe_scores`.
        pub fn set_maybe_scores(
            &mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            self.maybe_scores = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `maybe_scores` and returns `self`.
        #[must_use]
        pub fn with_maybe_scores(
            mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            self.maybe_scores = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `maybe_scores`.
        pub fn clear_maybe_scores(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            self.maybe_scores = ::core::option::Option::None;
            self
        }
        /// Updates `maybe_scores` in place with `f`.
        pub fn update_maybe_scores(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.maybe_scores);
            self
        }
        /// Sets `maybe_scores` to `value` (or `None` to clear it).
        pub fn maybe_set_maybe_scores(
            &mut self,
            __vitrina_value: ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            self.maybe_scores = __vitrina_value;
            self
        }
        /// Sets `maybe_scores` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_maybe_scores(
            mut self,
            __vitrina_value: ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            self.maybe_scores = __vitrina_value;
            self
        }
        /// Clears `maybe_scores` and returns `self`.
        #[must_use]
        pub fn without_maybe_scores(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > >();
            self.maybe_scores = ::core::option::Option::None;
            self
        }
        /// Takes `maybe_scores` out, leaving its default value.
        pub fn take_maybe_scores(
            &mut self,
        ) -> ::core::option::Option< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::option::Option< ::core::primitive::i32> > > {
            ::core::mem::take(&mut self.maybe_scores)
        }
        /// Returns `maybe_tags` as an `Option` of a reference.
        pub const fn maybe_tags(
            &self,
        ) -> ::core::option::Option< & ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            ::core::option::Option::as_ref(&self.maybe_tags)
        }
        /// Returns `maybe_tags` as an `Option` of a mutable reference.
        pub const fn maybe_tags_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            ::core::option::Option::as_mut(&mut self.maybe_tags)
        }
        /// Returns `maybe_tags` as an `Option` of a reference.
        pub const fn maybe_tags_ref(
            &self,
        ) -> ::core::option::Option< & ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            ::core::option::Option::as_ref(&self.maybe_tags)
        }
        /// Returns `maybe_tags` as an `Option` of a mutable reference.
        pub const fn maybe_tags_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            ::core::option::Option::as_mut(&mut self.maybe_tags)
        }
        /// Returns `maybe_tags` by value, consuming `self`.
        pub fn into_maybe_tags(
            self,
        ) -> ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > {
            self.maybe_tags
        }
        /// Sets `maybe_tags`.
        pub fn set_maybe_tags(
            &mut self,
            __vitrina_value: ::std::collections::BTreeSet< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            self.maybe_tags = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `maybe_tags` and returns `self`.
        #[must_use]
        pub fn with_maybe_tags(
            mut self,
            __vitrina_value: ::std::collections::BTreeSet< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            self.maybe_tags = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `maybe_tags`.
        pub fn clear_maybe_tags(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            self.maybe_tags = ::core::option::Option::None;
            self
        }
        /// Updates `maybe_tags` in place with `f`.
        pub fn update_maybe_tags(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.maybe_tags);
            self
        }
        /// Sets `maybe_tags` to `value` (or `None` to clear it).
        pub fn maybe_set_maybe_tags(
            &mut self,
            __vitrina_value: ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            self.maybe_tags = __vitrina_value;
            self
        }
        /// Sets `maybe_tags` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_maybe_tags(
            mut self,
            __vitrina_value: ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            self.maybe_tags = __vitrina_value;
            self
        }
        /// Clears `maybe_tags` and returns `self`.
        #[must_use]
        pub fn without_maybe_tags(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > >();
            self.maybe_tags = ::core::option::Option::None;
            self
        }
        /// Takes `maybe_tags` out, leaving its default value.
        pub fn take_maybe_tags(
            &mut self,
        ) -> ::core::option::Option< ::std::collections::BTreeSet< ::packvec::Utf8Bytes> > {
            ::core::mem::take(&mut self.maybe_tags)
        }
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::Viewable for Doc {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ViewableMut for Doc {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstViewable for Doc {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstViewableMut for Doc {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewable for Doc {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewableMut for Doc {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Index<K: ::vitrina::Nullness<super::Scope> , V> {
        m: ::std::collections::HashMap<K::NonNull, V> ,
        s: ::std::collections::BTreeSet<K::NonNull> ,
        __phantom: ::core::marker::PhantomData<fn() -> (K, V, K::NonNull)> ,
    }
    impl<K: ::vitrina::Nullness<super::Scope> , V> Index<K, V> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_m: ::std::collections::HashMap<K::NonNull, V> ,
            __vitrina_s: ::std::collections::BTreeSet<K::NonNull>
        ) -> Self {
            Self { m: __vitrina_m, s: __vitrina_s, __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Index`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            m: ::std::collections::HashMap<K::NonNull, V> ,
            s: ::std::collections::BTreeSet<K::NonNull>
        ) -> Self {
            Self::__vitrina_ctor_0(m, s)
        }
        /// Returns a reference to `m`.
        pub const fn m(&self,) -> & ::std::collections::HashMap<K::NonNull, V> {
            &self.m
        }
        /// Returns a mutable reference to `m`.
        pub const fn m_mut(&mut self,) -> &mut ::std::collections::HashMap<K::NonNull, V> {
            &mut self.m
        }
        /// Returns a reference to `m`.
        pub const fn m_ref(&self,) -> & ::std::collections::HashMap<K::NonNull, V> {
            &self.m
        }
        /// Returns a mutable reference to `m`.
        pub const fn m_ref_mut(&mut self,) -> &mut ::std::collections::HashMap<K::NonNull, V> {
            &mut self.m
        }
        /// Returns `m` by value, consuming `self`.
        pub fn into_m(self,) -> ::std::collections::HashMap<K::NonNull, V>
        where
            Self: ::core::marker::Sized {
            self.m
        }
        /// Sets `m`.
        pub fn set_m(
            &mut self,
            __vitrina_value: ::std::collections::HashMap<K::NonNull, V>
        ) -> &mut Self {
            self.m = __vitrina_value;
            self
        }
        /// Sets `m` and returns `self`.
        #[must_use]
        pub fn with_m(
            mut self,
            __vitrina_value: ::std::collections::HashMap<K::NonNull, V>
        ) -> Self where Self: ::core::marker::Sized {
            self.m = __vitrina_value;
            self
        }
        /// Clears `m`.
        pub fn clear_m(&mut self,) -> &mut Self
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::Mapping {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::Mapping> ::clear(
                &mut self.m
            );
            self
        }
        /// Updates `m` in place with `f`.
        pub fn update_m(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::collections::HashMap<K::NonNull, V>)
        ) -> &mut Self {
            __vitrina_f(&mut self.m);
            self
        }
        /// Clears `m` and returns `self`.
        #[must_use]
        pub fn without_m(mut self,) -> Self
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::Mapping,
            Self: ::core::marker::Sized {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::Mapping> ::clear(
                &mut self.m
            );
            self
        }
        /// Takes `m` out, leaving its default value.
        pub fn take_m(&mut self,) -> ::std::collections::HashMap<K::NonNull, V>
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::__private::TakeDefault {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.m
            )
        }
        /// Returns the number of entries in `m`.
        pub fn m_len(
            &self,
        ) -> ::core::primitive::usize
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::Mapping {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::Mapping> ::len(&self.m)
        }
        /// Returns whether `m` has no entry.
        pub fn m_is_empty(
            &self,
        ) -> ::core::primitive::bool
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::Mapping {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::Mapping> ::is_empty(
                &self.m
            )
        }
        /// Returns the value under `key` in `m`, if any.
        pub fn m_get<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > >
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness<V, Out = ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > > {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.m,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `m`, mutably, if any.
        pub fn m_get_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > >
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness<V, Out = ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > > {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
                &mut self.m,
                __vitrina_key
            )
        }
        /// Returns whether `m` has an entry under `key`.
        pub fn m_contains_key<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.m,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `m`, and returns the value it replaces, if any.
        pub fn m_insert(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::HashMap<K::NonNull, V> > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > >
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::Mapping,
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Key< ::std::collections::HashMap<K::NonNull, V> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness<V, Out = ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > > {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::Mapping> ::insert(
                &mut self.m,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts every entry of `iter` into `m`.
        pub fn m_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key< ::std::collections::HashMap<K::NonNull, V> > ,
                ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> >
            )>
        ) -> &mut Self
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::Mapping,
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Key< ::std::collections::HashMap<K::NonNull, V> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness<V, Out = ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > > {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::Mapping> ::extend_from(
                &mut self.m,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `m`, and returns its value, if any.
        pub fn m_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > >
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness<V, Out = ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > > {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.m,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `m` for which `f` returns `true`.
        pub fn m_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key< ::std::collections::HashMap<K::NonNull, V> > ,
                &mut ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::std::collections::HashMap<K::NonNull, V> : ::vitrina::Mapping,
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Key< ::std::collections::HashMap<K::NonNull, V> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness<V, Out = ::vitrina::Value< ::std::collections::HashMap<K::NonNull, V> > > {
            < ::std::collections::HashMap<K::NonNull, V> as ::vitrina::Mapping> ::retain(
                &mut self.m,
                __vitrina_f
            );
            self
        }
        /// Returns a reference to `s`.
        pub const fn s(&self,) -> & ::std::collections::BTreeSet<K::NonNull> {
            &self.s
        }
        /// Returns a mutable reference to `s`.
        pub const fn s_mut(&mut self,) -> &mut ::std::collections::BTreeSet<K::NonNull> {
            &mut self.s
        }
        /// Returns a reference to `s`.
        pub const fn s_ref(&self,) -> & ::std::collections::BTreeSet<K::NonNull> {
            &self.s
        }
        /// Returns a mutable reference to `s`.
        pub const fn s_ref_mut(&mut self,) -> &mut ::std::collections::BTreeSet<K::NonNull> {
            &mut self.s
        }
        /// Returns `s` by value, consuming `self`.
        pub fn into_s(
            self,
        ) -> ::std::collections::BTreeSet<K::NonNull> where Self: ::core::marker::Sized {
            self.s
        }
        /// Sets `s`.
        pub fn set_s(
            &mut self,
            __vitrina_value: ::std::collections::BTreeSet<K::NonNull>
        ) -> &mut Self {
            self.s = __vitrina_value;
            self
        }
        /// Sets `s` and returns `self`.
        #[must_use]
        pub fn with_s(
            mut self,
            __vitrina_value: ::std::collections::BTreeSet<K::NonNull>
        ) -> Self where Self: ::core::marker::Sized {
            self.s = __vitrina_value;
            self
        }
        /// Clears `s`.
        pub fn clear_s(
            &mut self,
        ) -> &mut Self where ::std::collections::BTreeSet<K::NonNull> : ::vitrina::Set {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::Set> ::clear(&mut self.s);
            self
        }
        /// Updates `s` in place with `f`.
        pub fn update_s(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::collections::BTreeSet<K::NonNull>)
        ) -> &mut Self {
            __vitrina_f(&mut self.s);
            self
        }
        /// Clears `s` and returns `self`.
        #[must_use]
        pub fn without_s(
            mut self,
        ) -> Self
        where
            ::std::collections::BTreeSet<K::NonNull> : ::vitrina::Set,
            Self: ::core::marker::Sized {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::Set> ::clear(&mut self.s);
            self
        }
        /// Takes `s` out, leaving its default value.
        pub fn take_s(
            &mut self,
        ) -> ::std::collections::BTreeSet<K::NonNull>
        where
            ::std::collections::BTreeSet<K::NonNull> : ::vitrina::__private::TakeDefault {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.s
            )
        }
        /// Returns the number of members of `s`.
        pub fn s_len(
            &self,
        ) -> ::core::primitive::usize
        where
            ::std::collections::BTreeSet<K::NonNull> : ::vitrina::Set {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::Set> ::len(&self.s)
        }
        /// Returns whether `s` has no member.
        pub fn s_is_empty(
            &self,
        ) -> ::core::primitive::bool where ::std::collections::BTreeSet<K::NonNull> : ::vitrina::Set {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::Set> ::is_empty(&self.s)
        }
        /// Returns whether `s` holds `member`.
        pub fn s_contains<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_member: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeSet<K::NonNull> : ::vitrina::SetLookup<__VitrinaI> {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::SetLookup<__VitrinaI> > ::contains(
                &self.s,
                __vitrina_member
            )
        }
        /// Adds `member` to `s`, and returns whether it was not there.
        pub fn s_insert(
            &mut self,
            __vitrina_member: ::vitrina::Member< ::std::collections::BTreeSet<K::NonNull> >
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeSet<K::NonNull> : ::vitrina::Set,
            Self: ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Member< ::std::collections::BTreeSet<K::NonNull> > > {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::Set> ::insert(
                &mut self.s,
                __vitrina_member
            )
        }
        /// Adds every member of `iter` to `s`.
        pub fn s_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::vitrina::Member< ::std::collections::BTreeSet<K::NonNull> > >
        ) -> &mut Self
        where
            ::std::collections::BTreeSet<K::NonNull> : ::vitrina::Set,
            Self: ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Member< ::std::collections::BTreeSet<K::NonNull> > > {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::Set> ::extend_from(
                &mut self.s,
                __vitrina_iter
            );
            self
        }
        /// Removes `member` from `s`, and returns whether it was there.
        pub fn s_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_member: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeSet<K::NonNull> : ::vitrina::SetLookup<__VitrinaI> {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::SetLookup<__VitrinaI> > ::remove(
                &mut self.s,
                __vitrina_member
            )
        }
        /// Keeps only the members of `s` for which `f` returns `true`.
        pub fn s_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Member< ::std::collections::BTreeSet<K::NonNull> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::std::collections::BTreeSet<K::NonNull> : ::vitrina::Set,
            Self: ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Member< ::std::collections::BTreeSet<K::NonNull> > > {
            < ::std::collections::BTreeSet<K::NonNull> as ::vitrina::Set> ::retain(
                &mut self.s,
                __vitrina_f
            );
            self
        }
    }
    impl<K: ::vitrina::Nullness<super::Scope> , V> ::vitrina::Viewable for Index<K, V> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<K: ::vitrina::Nullness<super::Scope> , V> ::vitrina::ViewableMut
    for Index<K, V> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<K: ::vitrina::Nullness<super::Scope> , V> ::vitrina::ConstViewable
    for Index<K, V> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<K: ::vitrina::Nullness<super::Scope> , V> ::vitrina::ConstViewableMut
    for Index<K, V> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<K: ::vitrina::Nullness<super::Scope> , V> ::vitrina::ConstOptionViewable
    for Index<K, V> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<K: ::vitrina::Nullness<super::Scope> , V> ::vitrina::ConstOptionViewableMut
    for Index<K, V> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Query {
        doc: super::app::Doc,
        idx: super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> > ,
    }
    impl Query {
        /// Creates a new `Query`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            doc: super::app::Doc,
            idx: super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            Self { doc, idx, }
        }
        /// Returns a reference to `doc`.
        pub const fn doc(&self,) -> &super::app::Doc {
            &self.doc
        }
        /// Returns a mutable reference to `doc`.
        pub const fn doc_mut(&mut self,) -> &mut super::app::Doc {
            &mut self.doc
        }
        /// Returns a reference to `doc`.
        pub const fn doc_ref(&self,) -> &super::app::Doc {
            &self.doc
        }
        /// Returns a mutable reference to `doc`.
        pub const fn doc_ref_mut(&mut self,) -> &mut super::app::Doc {
            &mut self.doc
        }
        /// Returns `doc` by value, consuming `self`.
        pub fn into_doc(self,) -> super::app::Doc {
            self.doc
        }
        /// Sets `doc`.
        pub fn set_doc(&mut self, __vitrina_value: super::app::Doc) -> &mut Self {
            self.doc = __vitrina_value;
            self
        }
        /// Sets `doc` and returns `self`.
        #[must_use]
        pub fn with_doc(mut self, __vitrina_value: super::app::Doc) -> Self {
            self.doc = __vitrina_value;
            self
        }
        /// Updates `doc` in place with `f`.
        pub fn update_doc(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Doc)
        ) -> &mut Self {
            __vitrina_f(&mut self.doc);
            self
        }
        /// Returns a reference to `idx`.
        pub const fn idx(
            &self,
        ) -> &super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> > {
            &self.idx
        }
        /// Returns a mutable reference to `idx`.
        pub const fn idx_mut(
            &mut self,
        ) -> &mut super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> > {
            &mut self.idx
        }
        /// Returns a reference to `idx`.
        pub const fn idx_ref(
            &self,
        ) -> &super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> > {
            &self.idx
        }
        /// Returns a mutable reference to `idx`.
        pub const fn idx_ref_mut(
            &mut self,
        ) -> &mut super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> > {
            &mut self.idx
        }
        /// Returns `idx` by value, consuming `self`.
        pub fn into_idx(self,) -> super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> > {
            self.idx
        }
        /// Sets `idx`.
        pub fn set_idx(
            &mut self,
            __vitrina_value: super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            self.idx = __vitrina_value;
            self
        }
        /// Sets `idx` and returns `self`.
        #[must_use]
        pub fn with_idx(
            mut self,
            __vitrina_value: super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            self.idx = __vitrina_value;
            self
        }
        /// Updates `idx` in place with `f`.
        pub fn update_idx(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Index< ::core::option::Option< ::packvec::Utf8Bytes> , ::core::option::Option< ::core::primitive::i32> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.idx);
            self
        }
    }
    impl ::vitrina::Viewable for Query {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Query {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Query {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Query {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Query {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Query {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
