/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
pub mod app {
    /// A user account.
    #[derive(Debug, Clone)]
    pub struct User {
        /// Stable identifier.
        id: ::packvec::Utf8Bytes,
        first_name: ::core::option::Option< ::packvec::Utf8Bytes> ,
        #[deprecated(note = "use firstName")]
        old_name: ::core::option::Option< ::packvec::Utf8Bytes> ,
        scores: ::std::vec::Vec< ::core::primitive::i32> ,
        age: ::core::option::Option< ::core::primitive::i32> ,
    }
    impl User {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0_build(
            __vitrina_f0: ::packvec::Utf8Bytes,
            __vitrina_f1: ::core::option::Option< ::packvec::Utf8Bytes> ,
            __vitrina_f2: ::core::option::Option< ::packvec::Utf8Bytes> ,
            __vitrina_f3: ::std::vec::Vec< ::core::primitive::i32> ,
            __vitrina_f4: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            Self {
                id: __vitrina_f0,
                first_name: __vitrina_f1,
                #[allow(deprecated)]
                old_name: __vitrina_f2,
                scores: __vitrina_f3,
                age: __vitrina_f4,
            }
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_id: ::packvec::Utf8Bytes,
            __vitrina_scores: ::std::vec::Vec< ::core::primitive::i32>
        ) -> Self {
            Self::__vitrina_ctor_0_build(
                __vitrina_id,
                ::core::option::Option::None,
                ::core::option::Option::None,
                __vitrina_scores,
                ::core::option::Option::None
            )
        }
        /// Creates a new `User`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            id: ::packvec::Utf8Bytes,
            scores: ::std::vec::Vec< ::core::primitive::i32>
        ) -> Self {
            Self::__vitrina_ctor_0(id, scores)
        }
        /// Stable identifier.
        ///
        /// Returns the pinned view of `id`.
        pub fn id(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.id)
        }
        /// Stable identifier.
        ///
        /// Returns a mutable reference to `id`.
        pub const fn id_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.id
        }
        /// Stable identifier.
        ///
        /// Returns a reference to `id`.
        pub const fn id_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.id
        }
        /// Stable identifier.
        ///
        /// Returns a mutable reference to `id`.
        pub const fn id_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.id
        }
        /// Stable identifier.
        ///
        /// Returns `id` by value, consuming `self`.
        pub fn into_id(self,) -> ::packvec::Utf8Bytes {
            self.id
        }
        /// Stable identifier.
        ///
        /// Sets `id`.
        pub fn set_id(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.id = __vitrina_value;
            self
        }
        /// Stable identifier.
        ///
        /// Sets `id` and returns `self`.
        #[must_use]
        pub fn with_id(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.id = __vitrina_value;
            self
        }
        /// Stable identifier.
        ///
        /// Clears `id`.
        pub fn clear_id(&mut self,) -> &mut Self {
            self.id = ::core::default::Default::default();
            self
        }
        /// Stable identifier.
        ///
        /// Updates `id` in place with `f`.
        pub fn update_id(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.id);
            self
        }
        /// Stable identifier.
        ///
        /// Clears `id` and returns `self`.
        #[must_use]
        pub fn without_id(mut self,) -> Self {
            self.id = ::core::default::Default::default();
            self
        }
        /// Stable identifier.
        ///
        /// Takes `id` out, leaving its default value.
        pub fn take_id(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.id)
        }
        /// Returns the pinned view of `first_name`.
        #[allow(clippy::unnecessary_unwrap)]
        pub fn first_name(&self,) -> ::core::option::Option< & ::core::primitive::str> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            if ::core::option::Option::is_some(&self.first_name) {
                ::core::option::Option::Some(
                    < ::packvec::Utf8Bytes> ::as_str(
                        ::core::option::Option::unwrap(
                            ::core::option::Option::as_ref(&self.first_name)
                        )
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `first_name` as an `Option` of a mutable reference.
        pub const fn first_name_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.first_name)
        }
        /// Returns `first_name` as an `Option` of a reference.
        pub const fn first_name_ref(&self,) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_ref(&self.first_name)
        }
        /// Returns `first_name` as an `Option` of a mutable reference.
        pub const fn first_name_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.first_name)
        }
        /// Returns `first_name` by value, consuming `self`.
        pub fn into_first_name(self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            self.first_name
        }
        /// Sets `first_name`.
        pub fn set_first_name(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.first_name = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `first_name` and returns `self`.
        #[must_use]
        pub fn with_first_name(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.first_name = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `first_name`.
        pub fn clear_first_name(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.first_name = ::core::option::Option::None;
            self
        }
        /// Updates `first_name` in place with `f`.
        pub fn update_first_name(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.first_name);
            self
        }
        /// Sets `first_name` to `value` (or `None` to clear it).
        pub fn maybe_set_first_name(
            &mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.first_name = __vitrina_value;
            self
        }
        /// Sets `first_name` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_first_name(
            mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.first_name = __vitrina_value;
            self
        }
        /// Clears `first_name` and returns `self`.
        #[must_use]
        pub fn without_first_name(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.first_name = ::core::option::Option::None;
            self
        }
        /// Takes `first_name` out, leaving its default value.
        pub fn take_first_name(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.first_name)
        }
        /// Returns the pinned view of `old_name`.
        #[deprecated(note = "use firstName")]
        #[allow(clippy::unnecessary_unwrap)]
        pub fn old_name(&self,) -> ::core::option::Option< & ::core::primitive::str> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            if ::core::option::Option::is_some(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &self.old_name;
                    __vitrina_dep
                }
            ) {
                ::core::option::Option::Some(
                    < ::packvec::Utf8Bytes> ::as_str(
                        ::core::option::Option::unwrap(
                            ::core::option::Option::as_ref(
                                {
                                    #[allow(deprecated)]
                                    let __vitrina_dep = &self.old_name;
                                    __vitrina_dep
                                }
                            )
                        )
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `old_name` as an `Option` of a mutable reference.
        #[deprecated(note = "use firstName")]
        pub const fn old_name_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.old_name;
                    __vitrina_dep
                }
            )
        }
        /// Returns `old_name` as an `Option` of a reference.
        #[deprecated(note = "use firstName")]
        pub const fn old_name_ref(&self,) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_ref(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &self.old_name;
                    __vitrina_dep
                }
            )
        }
        /// Returns `old_name` as an `Option` of a mutable reference.
        #[deprecated(note = "use firstName")]
        pub const fn old_name_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.old_name;
                    __vitrina_dep
                }
            )
        }
        /// Returns `old_name` by value, consuming `self`.
        #[deprecated(note = "use firstName")]
        pub fn into_old_name(self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            {
                #[allow(deprecated)]
                let __vitrina_dep = self.old_name;
                __vitrina_dep
            }
        }
        /// Sets `old_name`.
        #[deprecated(note = "use firstName")]
        pub fn set_old_name(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.old_name = ::core::option::Option::Some(__vitrina_rhs);
            }
            self
        }
        /// Sets `old_name` and returns `self`.
        #[deprecated(note = "use firstName")]
        #[must_use]
        pub fn with_old_name(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.old_name = ::core::option::Option::Some(__vitrina_rhs);
            }
            self
        }
        /// Clears `old_name`.
        #[deprecated(note = "use firstName")]
        pub fn clear_old_name(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = ::core::option::Option::None;
            #[allow(deprecated)]
            {
                self.old_name = __vitrina_rhs;
            }
            self
        }
        /// Updates `old_name` in place with `f`.
        #[deprecated(note = "use firstName")]
        pub fn update_old_name(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.old_name;
                    __vitrina_dep
                }
            );
            self
        }
        /// Sets `old_name` to `value` (or `None` to clear it).
        #[deprecated(note = "use firstName")]
        pub fn maybe_set_old_name(
            &mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.old_name = __vitrina_rhs;
            }
            self
        }
        /// Sets `old_name` to `value` (or `None` to clear it) and returns `self`.
        #[deprecated(note = "use firstName")]
        #[must_use]
        pub fn maybe_with_old_name(
            mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.old_name = __vitrina_rhs;
            }
            self
        }
        /// Clears `old_name` and returns `self`.
        #[deprecated(note = "use firstName")]
        #[must_use]
        pub fn without_old_name(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = ::core::option::Option::None;
            #[allow(deprecated)]
            {
                self.old_name = __vitrina_rhs;
            }
            self
        }
        /// Takes `old_name` out, leaving its default value.
        #[deprecated(note = "use firstName")]
        pub fn take_old_name(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            ::core::mem::take(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.old_name;
                    __vitrina_dep
                }
            )
        }
        /// Returns the pinned view of `scores`.
        pub const fn scores(&self,) -> &[::core::primitive::i32] {
            ::std::vec::Vec::as_slice(&self.scores)
        }
        /// Returns the pinned mutable view of `scores`.
        pub const fn scores_mut(&mut self,) -> &mut [::core::primitive::i32] {
            ::std::vec::Vec::as_mut_slice(&mut self.scores)
        }
        /// Returns a reference to `scores`.
        pub const fn scores_ref(&self,) -> & ::std::vec::Vec< ::core::primitive::i32> {
            &self.scores
        }
        /// Returns a mutable reference to `scores`.
        pub const fn scores_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::core::primitive::i32> {
            &mut self.scores
        }
        /// Returns `scores` by value, consuming `self`.
        pub fn into_scores(self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            self.scores
        }
        /// Sets `scores`.
        pub fn set_scores(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> &mut Self {
            self.scores = __vitrina_value;
            self
        }
        /// Sets `scores` and returns `self`.
        #[must_use]
        pub fn with_scores(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> Self {
            self.scores = __vitrina_value;
            self
        }
        /// Clears `scores`.
        pub fn clear_scores(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.scores,
                0
            );
            self
        }
        /// Updates `scores` in place with `f`.
        pub fn update_scores(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::core::primitive::i32>)
        ) -> &mut Self {
            __vitrina_f(&mut self.scores);
            self
        }
        /// Clears `scores` and returns `self`.
        #[must_use]
        pub fn without_scores(mut self,) -> Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.scores,
                0
            );
            self
        }
        /// Takes `scores` out, leaving its default value.
        pub fn take_scores(&mut self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            ::core::mem::take(&mut self.scores)
        }
        /// Returns the number of items in `scores`.
        pub fn scores_len(&self,) -> ::core::primitive::usize {
            <[
                ::core::primitive::i32
            ]> ::len(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.scores
                )
            )
        }
        /// Returns whether `scores` is empty.
        pub fn scores_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::core::primitive::i32
            ]> ::is_empty(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.scores
                )
            )
        }
        /// Returns the item of `scores` at `index`, if any.
        pub fn scores_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.scores
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `scores` at `index`, mutably, if any.
        pub fn scores_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.scores
                ),
                __vitrina_index
            )
        }
        /// Returns whether `scores` contains `value`.
        pub fn scores_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::core::primitive::i32> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.scores,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `scores`.
        pub fn scores_iter(&self,) -> ::core::slice::Iter<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.scores
                )
            )
        }
        /// Returns a mutable iterator over the items of `scores`.
        pub fn scores_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.scores
                )
            )
        }
        /// Appends `value` to `scores`.
        pub fn scores_push(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::push(
                &mut self.scores,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `scores`.
        pub fn scores_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::core::primitive::i32>
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::extend_from(
                &mut self.scores,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `scores` at `index`.
        pub fn scores_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::insert(
                &mut self.scores,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `scores` at `index`.
        pub fn scores_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::primitive::i32 {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::remove(
                &mut self.scores,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `scores`, if any.
        pub fn scores_pop(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::pop(
                &mut self.scores
            )
        }
        /// Keeps only the items of `scores` for which `f` returns `true`.
        pub fn scores_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::core::primitive::i32
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::retain(
                &mut self.scores,
                __vitrina_f
            );
            self
        }
        /// Shortens `scores` to at most `len` items.
        pub fn scores_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.scores,
                __vitrina_len
            );
            self
        }
        /// Returns a copy of `age`.
        pub const fn age(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.age
        }
        /// Returns `age` as an `Option` of a mutable reference.
        pub const fn age_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.age)
        }
        /// Returns `age` as an `Option` of a reference.
        pub const fn age_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.age)
        }
        /// Returns `age` as an `Option` of a mutable reference.
        pub const fn age_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.age)
        }
        /// Returns `age` by value, consuming `self`.
        pub fn into_age(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.age
        }
        /// Sets `age`.
        pub const fn set_age(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.age = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `age` and returns `self`.
        #[must_use]
        pub const fn with_age(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.age = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `age`.
        pub const fn clear_age(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.age = ::core::option::Option::None;
            self
        }
        /// Updates `age` in place with `f`.
        pub fn update_age(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.age);
            self
        }
        /// Sets `age` to `value` (or `None` to clear it).
        pub const fn maybe_set_age(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.age = __vitrina_value;
            self
        }
        /// Sets `age` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_age(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.age = __vitrina_value;
            self
        }
        /// Clears `age` and returns `self`.
        #[must_use]
        pub const fn without_age(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.age = ::core::option::Option::None;
            self
        }
        /// Takes `age` out, leaving its default value.
        pub fn take_age(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.age)
        }
    }
    impl ::vitrina::Viewable for User {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for User {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for User {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for User {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for User {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for User {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct UserFilter {
        min_age: ::core::option::Option< ::core::primitive::i32> ,
    }
    impl UserFilter {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { min_age: ::core::option::Option::None, }
        }
        /// Creates a new `UserFilter`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns a copy of `min_age`.
        pub const fn min_age(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.min_age
        }
        /// Returns `min_age` as an `Option` of a mutable reference.
        pub const fn min_age_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.min_age)
        }
        /// Returns `min_age` as an `Option` of a reference.
        pub const fn min_age_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.min_age)
        }
        /// Returns `min_age` as an `Option` of a mutable reference.
        pub const fn min_age_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.min_age)
        }
        /// Returns `min_age` by value, consuming `self`.
        pub fn into_min_age(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.min_age
        }
        /// Sets `min_age`.
        pub const fn set_min_age(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.min_age = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `min_age` and returns `self`.
        #[must_use]
        pub const fn with_min_age(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.min_age = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `min_age`.
        pub const fn clear_min_age(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.min_age = ::core::option::Option::None;
            self
        }
        /// Updates `min_age` in place with `f`.
        pub fn update_min_age(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.min_age);
            self
        }
        /// Sets `min_age` to `value` (or `None` to clear it).
        pub const fn maybe_set_min_age(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.min_age = __vitrina_value;
            self
        }
        /// Sets `min_age` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_min_age(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.min_age = __vitrina_value;
            self
        }
        /// Clears `min_age` and returns `self`.
        #[must_use]
        pub const fn without_min_age(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.min_age = ::core::option::Option::None;
            self
        }
        /// Takes `min_age` out, leaving its default value.
        pub fn take_min_age(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.min_age)
        }
    }
    impl ::vitrina::Viewable for UserFilter {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for UserFilter {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for UserFilter {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for UserFilter {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for UserFilter {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for UserFilter {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
