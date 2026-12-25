/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
pub mod app {
    #[derive(Debug, Clone)]
    pub struct Doc {
        new: ::core::primitive::i32,
        name: ::packvec::Utf8Bytes,
        set_name: ::packvec::Utf8Bytes,
        items: ::std::vec::Vec< ::core::primitive::i32> ,
        items_len: ::core::primitive::i32,
    }
    impl Doc {
        /// Creates a new `Doc`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            new: ::core::primitive::i32,
            name: ::packvec::Utf8Bytes,
            set_name: ::packvec::Utf8Bytes,
            items: ::std::vec::Vec< ::core::primitive::i32> ,
            items_len: ::core::primitive::i32
        ) -> Self {
            Self { new, name, set_name, items, items_len, }
        }
        /// Returns a mutable reference to `new`.
        pub const fn new_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.new
        }
        /// Returns a reference to `new`.
        pub const fn new_ref(&self,) -> & ::core::primitive::i32 {
            &self.new
        }
        /// Returns a mutable reference to `new`.
        pub const fn new_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.new
        }
        /// Returns `new` by value, consuming `self`.
        pub fn into_new(self,) -> ::core::primitive::i32 {
            self.new
        }
        /// Sets `new`.
        pub const fn set_new(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.new = __vitrina_value;
            self
        }
        /// Sets `new` and returns `self`.
        #[must_use]
        pub const fn with_new(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.new = __vitrina_value;
            self
        }
        /// Clears `new`.
        pub fn clear_new(&mut self,) -> &mut Self {
            self.new = ::core::default::Default::default();
            self
        }
        /// Updates `new` in place with `f`.
        pub fn update_new(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.new);
            self
        }
        /// Clears `new` and returns `self`.
        #[must_use]
        pub fn without_new(mut self,) -> Self {
            self.new = ::core::default::Default::default();
            self
        }
        /// Takes `new` out, leaving its default value.
        pub fn take_new(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.new)
        }
        /// Returns the pinned view of `name`.
        pub fn name(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.name)
        }
        /// Returns a mutable reference to `name`.
        pub const fn name_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.name
        }
        /// Returns a reference to `name`.
        pub const fn name_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.name
        }
        /// Returns a mutable reference to `name`.
        pub const fn name_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.name
        }
        /// Returns `name` by value, consuming `self`.
        pub fn into_name(self,) -> ::packvec::Utf8Bytes {
            self.name
        }
        /// Sets `name` and returns `self`.
        #[must_use]
        pub fn with_name(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.name = __vitrina_value;
            self
        }
        /// Clears `name`.
        pub fn clear_name(&mut self,) -> &mut Self {
            self.name = ::core::default::Default::default();
            self
        }
        /// Updates `name` in place with `f`.
        pub fn update_name(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.name);
            self
        }
        /// Clears `name` and returns `self`.
        #[must_use]
        pub fn without_name(mut self,) -> Self {
            self.name = ::core::default::Default::default();
            self
        }
        /// Takes `name` out, leaving its default value.
        pub fn take_name(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.name)
        }
        /// Returns the pinned view of `set_name`.
        pub fn set_name(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.set_name)
        }
        /// Returns a mutable reference to `set_name`.
        pub const fn set_name_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.set_name
        }
        /// Returns a reference to `set_name`.
        pub const fn set_name_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.set_name
        }
        /// Returns a mutable reference to `set_name`.
        pub const fn set_name_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.set_name
        }
        /// Returns `set_name` by value, consuming `self`.
        pub fn into_set_name(self,) -> ::packvec::Utf8Bytes {
            self.set_name
        }
        /// Sets `set_name`.
        pub fn set_set_name(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.set_name = __vitrina_value;
            self
        }
        /// Sets `set_name` and returns `self`.
        #[must_use]
        pub fn with_set_name(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.set_name = __vitrina_value;
            self
        }
        /// Clears `set_name`.
        pub fn clear_set_name(&mut self,) -> &mut Self {
            self.set_name = ::core::default::Default::default();
            self
        }
        /// Updates `set_name` in place with `f`.
        pub fn update_set_name(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.set_name);
            self
        }
        /// Clears `set_name` and returns `self`.
        #[must_use]
        pub fn without_set_name(mut self,) -> Self {
            self.set_name = ::core::default::Default::default();
            self
        }
        /// Takes `set_name` out, leaving its default value.
        pub fn take_set_name(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.set_name)
        }
        /// Returns the pinned view of `items`.
        pub const fn items(&self,) -> &[::core::primitive::i32] {
            ::std::vec::Vec::as_slice(&self.items)
        }
        /// Returns the pinned mutable view of `items`.
        pub const fn items_mut(&mut self,) -> &mut [::core::primitive::i32] {
            ::std::vec::Vec::as_mut_slice(&mut self.items)
        }
        /// Returns a reference to `items`.
        pub const fn items_ref(&self,) -> & ::std::vec::Vec< ::core::primitive::i32> {
            &self.items
        }
        /// Returns a mutable reference to `items`.
        pub const fn items_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::core::primitive::i32> {
            &mut self.items
        }
        /// Returns `items` by value, consuming `self`.
        pub fn into_items(self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            self.items
        }
        /// Sets `items`.
        pub fn set_items(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> &mut Self {
            self.items = __vitrina_value;
            self
        }
        /// Sets `items` and returns `self`.
        #[must_use]
        pub fn with_items(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::core::primitive::i32>
        ) -> Self {
            self.items = __vitrina_value;
            self
        }
        /// Clears `items`.
        pub fn clear_items(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.items,
                0
            );
            self
        }
        /// Updates `items` in place with `f`.
        pub fn update_items(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::core::primitive::i32>)
        ) -> &mut Self {
            __vitrina_f(&mut self.items);
            self
        }
        /// Clears `items` and returns `self`.
        #[must_use]
        pub fn without_items(mut self,) -> Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.items,
                0
            );
            self
        }
        /// Takes `items` out, leaving its default value.
        pub fn take_items(&mut self,) -> ::std::vec::Vec< ::core::primitive::i32> {
            ::core::mem::take(&mut self.items)
        }
        /// Returns whether `items` is empty.
        pub fn items_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::core::primitive::i32
            ]> ::is_empty(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.items
                )
            )
        }
        /// Returns the item of `items` at `index`, if any.
        pub fn items_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.items
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `items` at `index`, mutably, if any.
        pub fn items_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::get_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.items
                ),
                __vitrina_index
            )
        }
        /// Returns whether `items` contains `value`.
        pub fn items_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::core::primitive::i32> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.items,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `items`.
        pub fn items_iter(&self,) -> ::core::slice::Iter<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_slice(
                    &self.items
                )
            )
        }
        /// Returns a mutable iterator over the items of `items`.
        pub fn items_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::core::primitive::i32> {
            <[
                ::core::primitive::i32
            ]> ::iter_mut(
                < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.items
                )
            )
        }
        /// Appends `value` to `items`.
        pub fn items_push(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::push(
                &mut self.items,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `items`.
        pub fn items_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::core::primitive::i32>
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::extend_from(
                &mut self.items,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `items` at `index`.
        pub fn items_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::insert(
                &mut self.items,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `items` at `index`.
        pub fn items_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::primitive::i32 {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::remove(
                &mut self.items,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `items`, if any.
        pub fn items_pop(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::pop(
                &mut self.items
            )
        }
        /// Keeps only the items of `items` for which `f` returns `true`.
        pub fn items_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::core::primitive::i32
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::retain(
                &mut self.items,
                __vitrina_f
            );
            self
        }
        /// Shortens `items` to at most `len` items.
        pub fn items_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::core::primitive::i32> as ::vitrina::Sequence> ::truncate(
                &mut self.items,
                __vitrina_len
            );
            self
        }
        /// Returns a copy of `items_len`.
        pub const fn items_len(&self,) -> ::core::primitive::i32 {
            self.items_len
        }
        /// Returns a mutable reference to `items_len`.
        pub const fn items_len_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.items_len
        }
        /// Returns a reference to `items_len`.
        pub const fn items_len_ref(&self,) -> & ::core::primitive::i32 {
            &self.items_len
        }
        /// Returns a mutable reference to `items_len`.
        pub const fn items_len_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.items_len
        }
        /// Returns `items_len` by value, consuming `self`.
        pub fn into_items_len(self,) -> ::core::primitive::i32 {
            self.items_len
        }
        /// Sets `items_len`.
        pub const fn set_items_len(
            &mut self,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            self.items_len = __vitrina_value;
            self
        }
        /// Sets `items_len` and returns `self`.
        #[must_use]
        pub const fn with_items_len(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.items_len = __vitrina_value;
            self
        }
        /// Clears `items_len`.
        pub fn clear_items_len(&mut self,) -> &mut Self {
            self.items_len = ::core::default::Default::default();
            self
        }
        /// Updates `items_len` in place with `f`.
        pub fn update_items_len(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.items_len);
            self
        }
        /// Clears `items_len` and returns `self`.
        #[must_use]
        pub fn without_items_len(mut self,) -> Self {
            self.items_len = ::core::default::Default::default();
            self
        }
        /// Takes `items_len` out, leaving its default value.
        pub fn take_items_len(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.items_len)
        }
    }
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
    impl ::vitrina::ConstViewable for Doc {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Doc {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Doc {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Doc {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
