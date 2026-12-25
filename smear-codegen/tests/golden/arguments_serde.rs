/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
pub mod app {
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Query {
        /// What is found.
        search: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
    }
    impl Query {
        /// Creates a new `Query`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(search: ::std::vec::Vec< ::packvec::Utf8Bytes>) -> Self {
            Self { search, }
        }
        /// What is found.
        ///
        /// Returns the pinned view of `search`.
        pub const fn search(&self,) -> &[::packvec::Utf8Bytes] {
            ::std::vec::Vec::as_slice(&self.search)
        }
        /// What is found.
        ///
        /// Returns the pinned mutable view of `search`.
        pub const fn search_mut(&mut self,) -> &mut [::packvec::Utf8Bytes] {
            ::std::vec::Vec::as_mut_slice(&mut self.search)
        }
        /// What is found.
        ///
        /// Returns a reference to `search`.
        pub const fn search_ref(&self,) -> & ::std::vec::Vec< ::packvec::Utf8Bytes> {
            &self.search
        }
        /// What is found.
        ///
        /// Returns a mutable reference to `search`.
        pub const fn search_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::packvec::Utf8Bytes> {
            &mut self.search
        }
        /// What is found.
        ///
        /// Returns `search` by value, consuming `self`.
        pub fn into_search(self,) -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            self.search
        }
        /// What is found.
        ///
        /// Sets `search`.
        pub fn set_search(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.search = __vitrina_value;
            self
        }
        /// What is found.
        ///
        /// Sets `search` and returns `self`.
        #[must_use]
        pub fn with_search(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> Self {
            self.search = __vitrina_value;
            self
        }
        /// What is found.
        ///
        /// Clears `search`.
        pub fn clear_search(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.search,
                0
            );
            self
        }
        /// What is found.
        ///
        /// Updates `search` in place with `f`.
        pub fn update_search(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::packvec::Utf8Bytes>)
        ) -> &mut Self {
            __vitrina_f(&mut self.search);
            self
        }
        /// What is found.
        ///
        /// Clears `search` and returns `self`.
        #[must_use]
        pub fn without_search(mut self,) -> Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.search,
                0
            );
            self
        }
        /// What is found.
        ///
        /// Takes `search` out, leaving its default value.
        pub fn take_search(&mut self,) -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.search)
        }
        /// What is found.
        ///
        /// Returns the number of items in `search`.
        pub fn search_len(&self,) -> ::core::primitive::usize {
            <[
                ::packvec::Utf8Bytes
            ]> ::len(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.search
                )
            )
        }
        /// What is found.
        ///
        /// Returns whether `search` is empty.
        pub fn search_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::packvec::Utf8Bytes
            ]> ::is_empty(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.search
                )
            )
        }
        /// What is found.
        ///
        /// Returns the item of `search` at `index`, if any.
        pub fn search_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::get(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.search
                ),
                __vitrina_index
            )
        }
        /// What is found.
        ///
        /// Returns the item of `search` at `index`, mutably, if any.
        pub fn search_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::get_mut(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.search
                ),
                __vitrina_index
            )
        }
        /// What is found.
        ///
        /// Returns whether `search` contains `value`.
        pub fn search_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::packvec::Utf8Bytes> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.search,
                __vitrina_value,
            )
        }
        /// What is found.
        ///
        /// Returns an iterator over the items of `search`.
        pub fn search_iter(&self,) -> ::core::slice::Iter<'_, ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::iter(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.search
                )
            )
        }
        /// What is found.
        ///
        /// Returns a mutable iterator over the items of `search`.
        pub fn search_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::iter_mut(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.search
                )
            )
        }
        /// What is found.
        ///
        /// Appends `value` to `search`.
        pub fn search_push(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::push(
                &mut self.search,
                __vitrina_value
            );
            self
        }
        /// What is found.
        ///
        /// Appends every item of `iter` to `search`.
        pub fn search_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::packvec::Utf8Bytes>
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::extend_from(
                &mut self.search,
                __vitrina_iter
            );
            self
        }
        /// What is found.
        ///
        /// Inserts `value` into `search` at `index`.
        pub fn search_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::packvec::Utf8Bytes
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::insert(
                &mut self.search,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// What is found.
        ///
        /// Removes and returns the item of `search` at `index`.
        pub fn search_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::packvec::Utf8Bytes {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::remove(
                &mut self.search,
                __vitrina_index
            )
        }
        /// What is found.
        ///
        /// Removes and returns the last item of `search`, if any.
        pub fn search_pop(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::pop(
                &mut self.search
            )
        }
        /// What is found.
        ///
        /// Keeps only the items of `search` for which `f` returns `true`.
        pub fn search_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(& ::packvec::Utf8Bytes) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::retain(
                &mut self.search,
                __vitrina_f
            );
            self
        }
        /// What is found.
        ///
        /// Shortens `search` to at most `len` items.
        pub fn search_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.search,
                __vitrina_len
            );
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
    /// The arguments of `Query.search`.
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct QuerySearchArgs {
        text: ::packvec::Utf8Bytes,
        #[serde(default = "super::app::QuerySearchArgs::__default_first")]
        first: ::core::primitive::i32,
        #[serde(rename = "inOrder")]
        in_order: ::core::option::Option< ::core::primitive::bool> ,
    }
    impl QuerySearchArgs {
        /// Returns the default value of `first`.
        const fn __default_first() -> ::core::primitive::i32 {
            10i32
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_text: ::packvec::Utf8Bytes) -> Self {
            Self {
                text: __vitrina_text,
                first: Self::__default_first(),
                in_order: ::core::option::Option::None,
            }
        }
        /// Creates a new `QuerySearchArgs`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(text: ::packvec::Utf8Bytes) -> Self {
            Self::__vitrina_ctor_0(text)
        }
        /// Returns the pinned view of `text`.
        pub fn text(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.text)
        }
        /// Returns a mutable reference to `text`.
        pub const fn text_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.text
        }
        /// Returns a reference to `text`.
        pub const fn text_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.text
        }
        /// Returns a mutable reference to `text`.
        pub const fn text_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.text
        }
        /// Returns `text` by value, consuming `self`.
        pub fn into_text(self,) -> ::packvec::Utf8Bytes {
            self.text
        }
        /// Sets `text`.
        pub fn set_text(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.text = __vitrina_value;
            self
        }
        /// Sets `text` and returns `self`.
        #[must_use]
        pub fn with_text(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.text = __vitrina_value;
            self
        }
        /// Clears `text`.
        pub fn clear_text(&mut self,) -> &mut Self {
            self.text = ::core::default::Default::default();
            self
        }
        /// Updates `text` in place with `f`.
        pub fn update_text(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.text);
            self
        }
        /// Clears `text` and returns `self`.
        #[must_use]
        pub fn without_text(mut self,) -> Self {
            self.text = ::core::default::Default::default();
            self
        }
        /// Takes `text` out, leaving its default value.
        pub fn take_text(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.text)
        }
        /// Returns a copy of `first`.
        pub const fn first(&self,) -> ::core::primitive::i32 {
            self.first
        }
        /// Returns a mutable reference to `first`.
        pub const fn first_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.first
        }
        /// Returns a reference to `first`.
        pub const fn first_ref(&self,) -> & ::core::primitive::i32 {
            &self.first
        }
        /// Returns a mutable reference to `first`.
        pub const fn first_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.first
        }
        /// Returns `first` by value, consuming `self`.
        pub fn into_first(self,) -> ::core::primitive::i32 {
            self.first
        }
        /// Sets `first`.
        pub const fn set_first(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.first = __vitrina_value;
            self
        }
        /// Sets `first` and returns `self`.
        #[must_use]
        pub const fn with_first(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.first = __vitrina_value;
            self
        }
        /// Clears `first`.
        pub fn clear_first(&mut self,) -> &mut Self {
            self.first = ::core::default::Default::default();
            self
        }
        /// Updates `first` in place with `f`.
        pub fn update_first(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.first);
            self
        }
        /// Clears `first` and returns `self`.
        #[must_use]
        pub fn without_first(mut self,) -> Self {
            self.first = ::core::default::Default::default();
            self
        }
        /// Takes `first` out, leaving its default value.
        pub fn take_first(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.first)
        }
        /// Returns a copy of `in_order`.
        pub const fn in_order(&self,) -> ::core::option::Option< ::core::primitive::bool> {
            self.in_order
        }
        /// Returns `in_order` as an `Option` of a mutable reference.
        pub const fn in_order_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_mut(&mut self.in_order)
        }
        /// Returns `in_order` as an `Option` of a reference.
        pub const fn in_order_ref(&self,) -> ::core::option::Option< & ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_ref(&self.in_order)
        }
        /// Returns `in_order` as an `Option` of a mutable reference.
        pub const fn in_order_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_mut(&mut self.in_order)
        }
        /// Returns `in_order` by value, consuming `self`.
        pub fn into_in_order(self,) -> ::core::option::Option< ::core::primitive::bool> {
            self.in_order
        }
        /// Sets `in_order`.
        pub const fn set_in_order(
            &mut self,
            __vitrina_value: ::core::primitive::bool
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.in_order = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `in_order` and returns `self`.
        #[must_use]
        pub const fn with_in_order(mut self, __vitrina_value: ::core::primitive::bool) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.in_order = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `in_order`.
        pub const fn clear_in_order(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.in_order = ::core::option::Option::None;
            self
        }
        /// Updates `in_order` in place with `f`.
        pub fn update_in_order(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::bool>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.in_order);
            self
        }
        /// Sets `in_order` to `value` (or `None` to clear it).
        pub const fn maybe_set_in_order(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::bool>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.in_order = __vitrina_value;
            self
        }
        /// Sets `in_order` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_in_order(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::bool>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.in_order = __vitrina_value;
            self
        }
        /// Clears `in_order` and returns `self`.
        #[must_use]
        pub const fn without_in_order(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            self.in_order = ::core::option::Option::None;
            self
        }
        /// Takes `in_order` out, leaving its default value.
        pub fn take_in_order(&mut self,) -> ::core::option::Option< ::core::primitive::bool> {
            ::core::mem::take(&mut self.in_order)
        }
    }
    impl ::vitrina::Viewable for QuerySearchArgs {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for QuerySearchArgs {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for QuerySearchArgs {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for QuerySearchArgs {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for QuerySearchArgs {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for QuerySearchArgs {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
