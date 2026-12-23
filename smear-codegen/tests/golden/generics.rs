/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
impl ::vitrina::Nullness<self::Scope> for self::app::Color {
    type NonNull = Self;
}
pub mod app {
    /// Ordered by declaration, because a B-tree map or set of this schema keys on it.
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
    pub enum Color {
        Red,
        Blue,
    }
    impl Color {
        /// Returns whether `self` is `Red`.
        pub const fn is_red(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Red)
        }
        /// Returns whether `self` is `Blue`.
        pub const fn is_blue(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Blue)
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            match *self {
                Self::Red => "RED",
                Self::Blue => "BLUE",
            }
        }
    }
    impl ::vitrina::Viewable for Color where Self: ::core::marker::Copy {
        type View<'a> = Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            *self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> { self }
    }
    impl ::vitrina::ViewableMut for Color where Self: ::core::marker::Copy {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> { self }
    }
    impl ::vitrina::ConstViewable for Color where Self: ::core::marker::Copy {
        type Viewer = ::vitrina::CopyViewer<Self> ;
        const VIEWER: ::vitrina::CopyViewer<Self> = ::vitrina::CopyViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Color where Self: ::core::marker::Copy {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Color where Self: ::core::marker::Copy {
        type OptionViewer = ::vitrina::OptionCopyViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionCopyViewer<Self> = ::vitrina::OptionCopyViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Color where Self: ::core::marker::Copy {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Page<T: ::vitrina::Nullness<super::Scope> > {
        first: T::NonNull,
        maybe: T,
        items: ::std::vec::Vec<T> ,
        __phantom: ::core::marker::PhantomData<fn() -> (T, T::NonNull)> ,
    }
    impl<T: ::vitrina::Nullness<super::Scope> > Page<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_first: T::NonNull,
            __vitrina_maybe: T,
            __vitrina_items: ::std::vec::Vec<T>
        ) -> Self where T::NonNull: ::core::marker::Sized, T: ::core::marker::Sized {
            Self {
                first: __vitrina_first,
                maybe: __vitrina_maybe,
                items: __vitrina_items,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Page`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            first: T::NonNull,
            maybe: T,
            items: ::std::vec::Vec<T>
        ) -> Self where T::NonNull: ::core::marker::Sized, T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(first, maybe, items)
        }
        /// Returns a reference to `first`.
        pub const fn first(&self,) -> &T::NonNull {
            &self.first
        }
        /// Returns a mutable reference to `first`.
        pub const fn first_mut(&mut self,) -> &mut T::NonNull {
            &mut self.first
        }
        /// Returns a reference to `first`.
        pub const fn first_ref(&self,) -> &T::NonNull {
            &self.first
        }
        /// Returns a mutable reference to `first`.
        pub const fn first_ref_mut(&mut self,) -> &mut T::NonNull {
            &mut self.first
        }
        /// Returns `first` by value, consuming `self`.
        pub fn into_first(self,) -> T::NonNull
        where
            T::NonNull: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.first
        }
        /// Sets `first`.
        pub fn set_first(
            &mut self,
            __vitrina_value: T::NonNull
        ) -> &mut Self where T::NonNull: ::core::marker::Sized {
            self.first = __vitrina_value;
            self
        }
        /// Sets `first` and returns `self`.
        #[must_use]
        pub fn with_first(
            mut self,
            __vitrina_value: T::NonNull
        ) -> Self where T::NonNull: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.first = __vitrina_value;
            self
        }
        /// Clears `first`.
        pub fn clear_first(&mut self,) -> &mut Self where T::NonNull: ::core::default::Default {
            self.first = ::core::default::Default::default();
            self
        }
        /// Updates `first` in place with `f`.
        pub fn update_first(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut T::NonNull)
        ) -> &mut Self {
            __vitrina_f(&mut self.first);
            self
        }
        /// Clears `first` and returns `self`.
        #[must_use]
        pub fn without_first(mut self,) -> Self
        where
            T::NonNull: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.first = ::core::default::Default::default();
            self
        }
        /// Takes `first` out, leaving its default value.
        pub fn take_first(&mut self,) -> T::NonNull where T::NonNull: ::core::default::Default {
            ::core::mem::take(&mut self.first)
        }
        /// Returns a reference to `maybe`.
        pub const fn maybe(&self,) -> &T {
            &self.maybe
        }
        /// Returns a mutable reference to `maybe`.
        pub const fn maybe_mut(&mut self,) -> &mut T {
            &mut self.maybe
        }
        /// Returns a reference to `maybe`.
        pub const fn maybe_ref(&self,) -> &T {
            &self.maybe
        }
        /// Returns a mutable reference to `maybe`.
        pub const fn maybe_ref_mut(&mut self,) -> &mut T {
            &mut self.maybe
        }
        /// Returns `maybe` by value, consuming `self`.
        pub fn into_maybe(self,) -> T where T: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.maybe
        }
        /// Sets `maybe`.
        pub fn set_maybe(
            &mut self,
            __vitrina_value: T
        ) -> &mut Self where T: ::core::marker::Sized {
            self.maybe = __vitrina_value;
            self
        }
        /// Sets `maybe` and returns `self`.
        #[must_use]
        pub fn with_maybe(mut self, __vitrina_value: T) -> Self
        where
            T: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.maybe = __vitrina_value;
            self
        }
        /// Clears `maybe`.
        pub fn clear_maybe(&mut self,) -> &mut Self where T: ::core::default::Default {
            self.maybe = ::core::default::Default::default();
            self
        }
        /// Updates `maybe` in place with `f`.
        pub fn update_maybe(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut T)) -> &mut Self {
            __vitrina_f(&mut self.maybe);
            self
        }
        /// Clears `maybe` and returns `self`.
        #[must_use]
        pub fn without_maybe(mut self,) -> Self
        where
            T: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.maybe = ::core::default::Default::default();
            self
        }
        /// Takes `maybe` out, leaving its default value.
        pub fn take_maybe(&mut self,) -> T where T: ::core::default::Default {
            ::core::mem::take(&mut self.maybe)
        }
        /// Returns the pinned view of `items`.
        pub const fn items(&self,) -> &[T] {
            ::std::vec::Vec::as_slice(&self.items)
        }
        /// Returns the pinned mutable view of `items`.
        pub const fn items_mut(&mut self,) -> &mut [T] {
            ::std::vec::Vec::as_mut_slice(&mut self.items)
        }
        /// Returns a reference to `items`.
        pub const fn items_ref(&self,) -> & ::std::vec::Vec<T> {
            &self.items
        }
        /// Returns a mutable reference to `items`.
        pub const fn items_ref_mut(&mut self,) -> &mut ::std::vec::Vec<T> {
            &mut self.items
        }
        /// Returns `items` by value, consuming `self`.
        pub fn into_items(self,) -> ::std::vec::Vec<T> where Self: ::core::marker::Sized {
            self.items
        }
        /// Sets `items`.
        pub fn set_items(&mut self, __vitrina_value: ::std::vec::Vec<T>) -> &mut Self {
            self.items = __vitrina_value;
            self
        }
        /// Sets `items` and returns `self`.
        #[must_use]
        pub fn with_items(
            mut self,
            __vitrina_value: ::std::vec::Vec<T>
        ) -> Self where Self: ::core::marker::Sized {
            self.items = __vitrina_value;
            self
        }
        /// Clears `items`.
        pub fn clear_items(&mut self,) -> &mut Self {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::truncate(&mut self.items, 0);
            self
        }
        /// Updates `items` in place with `f`.
        pub fn update_items(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec<T>)
        ) -> &mut Self {
            __vitrina_f(&mut self.items);
            self
        }
        /// Clears `items` and returns `self`.
        #[must_use]
        pub fn without_items(mut self,) -> Self where Self: ::core::marker::Sized {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::truncate(&mut self.items, 0);
            self
        }
        /// Takes `items` out, leaving its default value.
        pub fn take_items(
            &mut self,
        ) -> ::std::vec::Vec<T> where ::std::vec::Vec<T> : ::core::default::Default {
            ::core::mem::take(&mut self.items)
        }
        /// Returns the number of items in `items`.
        pub fn items_len(&self,) -> ::core::primitive::usize {
            <[T]> ::len(< ::std::vec::Vec<T> as ::vitrina::Sequence> ::as_slice(&self.items))
        }
        /// Returns whether `items` is empty.
        pub fn items_is_empty(&self,) -> ::core::primitive::bool {
            <[T]> ::is_empty(< ::std::vec::Vec<T> as ::vitrina::Sequence> ::as_slice(&self.items))
        }
        /// Returns the item of `items` at `index`, if any.
        pub fn items_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &T> {
            <[
                T
            ]> ::get(
                < ::std::vec::Vec<T> as ::vitrina::Sequence> ::as_slice(&self.items),
                __vitrina_index
            )
        }
        /// Returns the item of `items` at `index`, mutably, if any.
        pub fn items_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut T> {
            <[
                T
            ]> ::get_mut(
                < ::std::vec::Vec<T> as ::vitrina::Sequence> ::as_mut_slice(&mut self.items),
                __vitrina_index
            )
        }
        /// Returns whether `items` contains `value`.
        pub fn items_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec<T> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec<T> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.items,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `items`.
        pub fn items_iter(&self,) -> ::core::slice::Iter<'_, T> {
            <[T]> ::iter(< ::std::vec::Vec<T> as ::vitrina::Sequence> ::as_slice(&self.items))
        }
        /// Returns a mutable iterator over the items of `items`.
        pub fn items_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, T> {
            <[
                T
            ]> ::iter_mut(
                < ::std::vec::Vec<T> as ::vitrina::Sequence> ::as_mut_slice(&mut self.items)
            )
        }
        /// Appends `value` to `items`.
        pub fn items_push(&mut self, __vitrina_value: T) -> &mut Self {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::push(&mut self.items, __vitrina_value);
            self
        }
        /// Appends every item of `iter` to `items`.
        pub fn items_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = T>
        ) -> &mut Self {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::extend_from(
                &mut self.items,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `items` at `index`.
        pub fn items_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: T
        ) -> &mut Self {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::insert(
                &mut self.items,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `items` at `index`.
        pub fn items_remove(&mut self, __vitrina_index: ::core::primitive::usize) -> T {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::remove(
                &mut self.items,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `items`, if any.
        pub fn items_pop(&mut self,) -> ::core::option::Option<T> {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::pop(&mut self.items)
        }
        /// Keeps only the items of `items` for which `f` returns `true`.
        pub fn items_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(&T) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::retain(&mut self.items, __vitrina_f);
            self
        }
        /// Shortens `items` to at most `len` items.
        pub fn items_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec<T> as ::vitrina::Sequence> ::truncate(&mut self.items, __vitrina_len);
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Page<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Page<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Page<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut for Page<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Page<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Page<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Wrap<T> {
        value: T,
        __phantom: ::core::marker::PhantomData<fn() -> (T,)> ,
    }
    impl<T> Wrap<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_value: T) -> Self where T: ::core::marker::Sized {
            Self { value: __vitrina_value, __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Wrap`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(value: T) -> Self where T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(value)
        }
        /// Returns a reference to `value`.
        pub const fn value(&self,) -> &T {
            &self.value
        }
        /// Returns a mutable reference to `value`.
        pub const fn value_mut(&mut self,) -> &mut T {
            &mut self.value
        }
        /// Returns a reference to `value`.
        pub const fn value_ref(&self,) -> &T {
            &self.value
        }
        /// Returns a mutable reference to `value`.
        pub const fn value_ref_mut(&mut self,) -> &mut T {
            &mut self.value
        }
        /// Returns `value` by value, consuming `self`.
        pub fn into_value(self,) -> T where T: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.value
        }
        /// Sets `value`.
        pub fn set_value(
            &mut self,
            __vitrina_value: T
        ) -> &mut Self where T: ::core::marker::Sized {
            self.value = __vitrina_value;
            self
        }
        /// Sets `value` and returns `self`.
        #[must_use]
        pub fn with_value(mut self, __vitrina_value: T) -> Self
        where
            T: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.value = __vitrina_value;
            self
        }
        /// Clears `value`.
        pub fn clear_value(&mut self,) -> &mut Self where T: ::core::default::Default {
            self.value = ::core::default::Default::default();
            self
        }
        /// Updates `value` in place with `f`.
        pub fn update_value(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut T)) -> &mut Self {
            __vitrina_f(&mut self.value);
            self
        }
        /// Clears `value` and returns `self`.
        #[must_use]
        pub fn without_value(mut self,) -> Self
        where
            T: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.value = ::core::default::Default::default();
            self
        }
        /// Takes `value` out, leaving its default value.
        pub fn take_value(&mut self,) -> T where T: ::core::default::Default {
            ::core::mem::take(&mut self.value)
        }
    }
    impl<T> ::vitrina::Viewable for Wrap<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T> ::vitrina::ViewableMut for Wrap<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T> ::vitrina::ConstViewable for Wrap<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T> ::vitrina::ConstViewableMut for Wrap<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewable for Wrap<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewableMut for Wrap<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Outer<U: ::vitrina::Nullness<super::Scope> > {
        p: ::core::option::Option<super::app::Page<U> > ,
        w: ::core::option::Option<super::app::Wrap<U::NonNull> > ,
        __phantom: ::core::marker::PhantomData<fn() -> (U, U::NonNull)> ,
    }
    impl<U: ::vitrina::Nullness<super::Scope> > Outer<U> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self {
                p: ::core::option::Option::None,
                w: ::core::option::Option::None,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Outer`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns `p` as an `Option` of a reference.
        pub const fn p(&self,) -> ::core::option::Option< &super::app::Page<U> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            ::core::option::Option::as_ref(&self.p)
        }
        /// Returns `p` as an `Option` of a mutable reference.
        pub const fn p_mut(&mut self,) -> ::core::option::Option< &mut super::app::Page<U> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            ::core::option::Option::as_mut(&mut self.p)
        }
        /// Returns `p` as an `Option` of a reference.
        pub const fn p_ref(&self,) -> ::core::option::Option< &super::app::Page<U> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            ::core::option::Option::as_ref(&self.p)
        }
        /// Returns `p` as an `Option` of a mutable reference.
        pub const fn p_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::Page<U> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            ::core::option::Option::as_mut(&mut self.p)
        }
        /// Returns `p` by value, consuming `self`.
        pub fn into_p(
            self,
        ) -> ::core::option::Option<super::app::Page<U> > where Self: ::core::marker::Sized {
            self.p
        }
        /// Sets `p`.
        pub fn set_p(&mut self, __vitrina_value: super::app::Page<U>) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            self.p = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `p` and returns `self`.
        #[must_use]
        pub fn with_p(
            mut self,
            __vitrina_value: super::app::Page<U>
        ) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            self.p = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `p`.
        pub fn clear_p(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            self.p = ::core::option::Option::None;
            self
        }
        /// Updates `p` in place with `f`.
        pub fn update_p(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::Page<U> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.p);
            self
        }
        /// Sets `p` to `value` (or `None` to clear it).
        pub fn maybe_set_p(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Page<U> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            self.p = __vitrina_value;
            self
        }
        /// Sets `p` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_p(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Page<U> >
        ) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            self.p = __vitrina_value;
            self
        }
        /// Clears `p` and returns `self`.
        #[must_use]
        pub fn without_p(mut self,) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Page<U> > >();
            self.p = ::core::option::Option::None;
            self
        }
        /// Takes `p` out, leaving its default value.
        pub fn take_p(
            &mut self,
        ) -> ::core::option::Option<super::app::Page<U> >
        where
            ::core::option::Option<super::app::Page<U> > : ::core::default::Default {
            ::core::mem::take(&mut self.p)
        }
        /// Returns `w` as an `Option` of a reference.
        pub const fn w(&self,) -> ::core::option::Option< &super::app::Wrap<U::NonNull> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            ::core::option::Option::as_ref(&self.w)
        }
        /// Returns `w` as an `Option` of a mutable reference.
        pub const fn w_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::Wrap<U::NonNull> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            ::core::option::Option::as_mut(&mut self.w)
        }
        /// Returns `w` as an `Option` of a reference.
        pub const fn w_ref(&self,) -> ::core::option::Option< &super::app::Wrap<U::NonNull> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            ::core::option::Option::as_ref(&self.w)
        }
        /// Returns `w` as an `Option` of a mutable reference.
        pub const fn w_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::Wrap<U::NonNull> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            ::core::option::Option::as_mut(&mut self.w)
        }
        /// Returns `w` by value, consuming `self`.
        pub fn into_w(
            self,
        ) -> ::core::option::Option<super::app::Wrap<U::NonNull> > where Self: ::core::marker::Sized {
            self.w
        }
        /// Sets `w`.
        pub fn set_w(&mut self, __vitrina_value: super::app::Wrap<U::NonNull>) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            self.w = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `w` and returns `self`.
        #[must_use]
        pub fn with_w(
            mut self,
            __vitrina_value: super::app::Wrap<U::NonNull>
        ) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            self.w = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `w`.
        pub fn clear_w(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            self.w = ::core::option::Option::None;
            self
        }
        /// Updates `w` in place with `f`.
        pub fn update_w(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::Wrap<U::NonNull> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.w);
            self
        }
        /// Sets `w` to `value` (or `None` to clear it).
        pub fn maybe_set_w(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Wrap<U::NonNull> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            self.w = __vitrina_value;
            self
        }
        /// Sets `w` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_w(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Wrap<U::NonNull> >
        ) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            self.w = __vitrina_value;
            self
        }
        /// Clears `w` and returns `self`.
        #[must_use]
        pub fn without_w(mut self,) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Wrap<U::NonNull> > >();
            self.w = ::core::option::Option::None;
            self
        }
        /// Takes `w` out, leaving its default value.
        pub fn take_w(
            &mut self,
        ) -> ::core::option::Option<super::app::Wrap<U::NonNull> >
        where
            ::core::option::Option<super::app::Wrap<U::NonNull> > : ::core::default::Default {
            ::core::mem::take(&mut self.w)
        }
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Outer<U> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Outer<U> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Outer<U> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut for Outer<U> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Outer<U> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Outer<U> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Tree<T: ::vitrina::Nullness<super::Scope> > {
        v: T::NonNull,
        children: ::std::vec::Vec<super::app::Tree<T::NonNull> > ,
        __phantom: ::core::marker::PhantomData<fn() -> (T, T::NonNull)> ,
    }
    impl<T: ::vitrina::Nullness<super::Scope> > Tree<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_v: T::NonNull,
            __vitrina_children: ::std::vec::Vec<super::app::Tree<T::NonNull> >
        ) -> Self where T::NonNull: ::core::marker::Sized {
            Self {
                v: __vitrina_v,
                children: __vitrina_children,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Tree`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            v: T::NonNull,
            children: ::std::vec::Vec<super::app::Tree<T::NonNull> >
        ) -> Self where T::NonNull: ::core::marker::Sized {
            Self::__vitrina_ctor_0(v, children)
        }
        /// Returns a reference to `v`.
        pub const fn v(&self,) -> &T::NonNull {
            &self.v
        }
        /// Returns a mutable reference to `v`.
        pub const fn v_mut(&mut self,) -> &mut T::NonNull {
            &mut self.v
        }
        /// Returns a reference to `v`.
        pub const fn v_ref(&self,) -> &T::NonNull {
            &self.v
        }
        /// Returns a mutable reference to `v`.
        pub const fn v_ref_mut(&mut self,) -> &mut T::NonNull {
            &mut self.v
        }
        /// Returns `v` by value, consuming `self`.
        pub fn into_v(self,) -> T::NonNull
        where
            T::NonNull: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.v
        }
        /// Sets `v`.
        pub fn set_v(
            &mut self,
            __vitrina_value: T::NonNull
        ) -> &mut Self where T::NonNull: ::core::marker::Sized {
            self.v = __vitrina_value;
            self
        }
        /// Sets `v` and returns `self`.
        #[must_use]
        pub fn with_v(
            mut self,
            __vitrina_value: T::NonNull
        ) -> Self where T::NonNull: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.v = __vitrina_value;
            self
        }
        /// Clears `v`.
        pub fn clear_v(&mut self,) -> &mut Self where T::NonNull: ::core::default::Default {
            self.v = ::core::default::Default::default();
            self
        }
        /// Updates `v` in place with `f`.
        pub fn update_v(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut T::NonNull)
        ) -> &mut Self {
            __vitrina_f(&mut self.v);
            self
        }
        /// Clears `v` and returns `self`.
        #[must_use]
        pub fn without_v(mut self,) -> Self
        where
            T::NonNull: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.v = ::core::default::Default::default();
            self
        }
        /// Takes `v` out, leaving its default value.
        pub fn take_v(&mut self,) -> T::NonNull where T::NonNull: ::core::default::Default {
            ::core::mem::take(&mut self.v)
        }
        /// Returns the pinned view of `children`.
        pub const fn children(&self,) -> &[super::app::Tree<T::NonNull>] {
            ::std::vec::Vec::as_slice(&self.children)
        }
        /// Returns the pinned mutable view of `children`.
        pub const fn children_mut(&mut self,) -> &mut [super::app::Tree<T::NonNull>] {
            ::std::vec::Vec::as_mut_slice(&mut self.children)
        }
        /// Returns a reference to `children`.
        pub const fn children_ref(&self,) -> & ::std::vec::Vec<super::app::Tree<T::NonNull> > {
            &self.children
        }
        /// Returns a mutable reference to `children`.
        pub const fn children_ref_mut(
            &mut self,
        ) -> &mut ::std::vec::Vec<super::app::Tree<T::NonNull> > {
            &mut self.children
        }
        /// Returns `children` by value, consuming `self`.
        pub fn into_children(
            self,
        ) -> ::std::vec::Vec<super::app::Tree<T::NonNull> > where Self: ::core::marker::Sized {
            self.children
        }
        /// Sets `children`.
        pub fn set_children(
            &mut self,
            __vitrina_value: ::std::vec::Vec<super::app::Tree<T::NonNull> >
        ) -> &mut Self {
            self.children = __vitrina_value;
            self
        }
        /// Sets `children` and returns `self`.
        #[must_use]
        pub fn with_children(
            mut self,
            __vitrina_value: ::std::vec::Vec<super::app::Tree<T::NonNull> >
        ) -> Self where Self: ::core::marker::Sized {
            self.children = __vitrina_value;
            self
        }
        /// Clears `children`.
        pub fn clear_children(&mut self,) -> &mut Self {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::truncate(
                &mut self.children,
                0
            );
            self
        }
        /// Updates `children` in place with `f`.
        pub fn update_children(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::vec::Vec<super::app::Tree<T::NonNull> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.children);
            self
        }
        /// Clears `children` and returns `self`.
        #[must_use]
        pub fn without_children(mut self,) -> Self where Self: ::core::marker::Sized {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::truncate(
                &mut self.children,
                0
            );
            self
        }
        /// Takes `children` out, leaving its default value.
        pub fn take_children(
            &mut self,
        ) -> ::std::vec::Vec<super::app::Tree<T::NonNull> >
        where
            ::std::vec::Vec<super::app::Tree<T::NonNull> > : ::core::default::Default {
            ::core::mem::take(&mut self.children)
        }
        /// Returns the number of items in `children`.
        pub fn children_len(&self,) -> ::core::primitive::usize {
            <[
                super::app::Tree<T::NonNull>
            ]> ::len(
                < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::as_slice(
                    &self.children
                )
            )
        }
        /// Returns whether `children` is empty.
        pub fn children_is_empty(&self,) -> ::core::primitive::bool {
            <[
                super::app::Tree<T::NonNull>
            ]> ::is_empty(
                < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::as_slice(
                    &self.children
                )
            )
        }
        /// Returns the item of `children` at `index`, if any.
        pub fn children_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &super::app::Tree<T::NonNull> > {
            <[
                super::app::Tree<T::NonNull>
            ]> ::get(
                < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::as_slice(
                    &self.children
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `children` at `index`, mutably, if any.
        pub fn children_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut super::app::Tree<T::NonNull> > {
            <[
                super::app::Tree<T::NonNull>
            ]> ::get_mut(
                < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.children
                ),
                __vitrina_index
            )
        }
        /// Returns whether `children` contains `value`.
        pub fn children_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec<super::app::Tree<T::NonNull> > : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.children,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `children`.
        pub fn children_iter(&self,) -> ::core::slice::Iter<'_, super::app::Tree<T::NonNull> > {
            <[
                super::app::Tree<T::NonNull>
            ]> ::iter(
                < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::as_slice(
                    &self.children
                )
            )
        }
        /// Returns a mutable iterator over the items of `children`.
        pub fn children_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, super::app::Tree<T::NonNull> > {
            <[
                super::app::Tree<T::NonNull>
            ]> ::iter_mut(
                < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.children
                )
            )
        }
        /// Appends `value` to `children`.
        pub fn children_push(
            &mut self,
            __vitrina_value: super::app::Tree<T::NonNull>
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::push(
                &mut self.children,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `children`.
        pub fn children_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = super::app::Tree<T::NonNull> >
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::extend_from(
                &mut self.children,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `children` at `index`.
        pub fn children_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: super::app::Tree<T::NonNull>
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::insert(
                &mut self.children,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `children` at `index`.
        pub fn children_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> super::app::Tree<T::NonNull> {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::remove(
                &mut self.children,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `children`, if any.
        pub fn children_pop(&mut self,) -> ::core::option::Option<super::app::Tree<T::NonNull> > {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::pop(
                &mut self.children
            )
        }
        /// Keeps only the items of `children` for which `f` returns `true`.
        pub fn children_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                &super::app::Tree<T::NonNull>
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::retain(
                &mut self.children,
                __vitrina_f
            );
            self
        }
        /// Shortens `children` to at most `len` items.
        pub fn children_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec<super::app::Tree<T::NonNull> > as ::vitrina::Sequence> ::truncate(
                &mut self.children,
                __vitrina_len
            );
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Tree<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Tree<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Tree<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut for Tree<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Tree<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Tree<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum Choice<T: ::vitrina::Nullness<super::Scope> > {
        X(T::NonNull),
    }
    #[allow(clippy::large_enum_variant)]
    impl<T: ::vitrina::Nullness<super::Scope> > Choice<T> {
        /// Returns whether `self` is `X`.
        pub const fn is_x(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `X`, panicking on any other variant.
        pub fn unwrap_x(self,) -> T::NonNull {
            match self {
                Self::X(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `X`, panicking on any other variant.
        pub const fn unwrap_x_ref(&self,) -> &T::NonNull {
            match *self {
                Self::X(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `X`, panicking on any other variant.
        pub const fn unwrap_x_mut(&mut self,) -> &mut T::NonNull {
            match *self {
                Self::X(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `X`, or `Err(self)` on any other variant.
        pub fn try_unwrap_x(self,) -> ::core::result::Result<T::NonNull, Self> {
            match self {
                Self::X(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `X`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_x_ref(&self,) -> ::core::result::Result< &T::NonNull, &Self> {
            match *self {
                Self::X(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `X`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_x_mut(&mut self,) -> ::core::result::Result< &mut T::NonNull, &mut Self> {
            match *self {
                Self::X(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Choice<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Choice<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Choice<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut
    for Choice<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Choice<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Choice<T> {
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
    pub struct Suffix<A, B, C = ::core::option::Option< ::core::primitive::i32> > {
        a: A,
        b: B,
        c: C,
        __phantom: ::core::marker::PhantomData<fn() -> (A, B, C)> ,
    }
    impl<A, B, C> Suffix<A, B, C> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_a: A,
            __vitrina_b: B,
            __vitrina_c: C
        ) -> Self where A: ::core::marker::Sized, B: ::core::marker::Sized, C: ::core::marker::Sized {
            Self {
                a: __vitrina_a,
                b: __vitrina_b,
                c: __vitrina_c,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Suffix`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(a: A, b: B, c: C) -> Self
        where
            A: ::core::marker::Sized,
            B: ::core::marker::Sized,
            C: ::core::marker::Sized {
            Self::__vitrina_ctor_0(a, b, c)
        }
        /// Returns a reference to `a`.
        pub const fn a(&self,) -> &A {
            &self.a
        }
        /// Returns a mutable reference to `a`.
        pub const fn a_mut(&mut self,) -> &mut A {
            &mut self.a
        }
        /// Returns a reference to `a`.
        pub const fn a_ref(&self,) -> &A {
            &self.a
        }
        /// Returns a mutable reference to `a`.
        pub const fn a_ref_mut(&mut self,) -> &mut A {
            &mut self.a
        }
        /// Returns `a` by value, consuming `self`.
        pub fn into_a(self,) -> A where A: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.a
        }
        /// Sets `a`.
        pub fn set_a(&mut self, __vitrina_value: A) -> &mut Self where A: ::core::marker::Sized {
            self.a = __vitrina_value;
            self
        }
        /// Sets `a` and returns `self`.
        #[must_use]
        pub fn with_a(mut self, __vitrina_value: A) -> Self
        where
            A: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.a = __vitrina_value;
            self
        }
        /// Clears `a`.
        pub fn clear_a(&mut self,) -> &mut Self where A: ::core::default::Default {
            self.a = ::core::default::Default::default();
            self
        }
        /// Updates `a` in place with `f`.
        pub fn update_a(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut A)) -> &mut Self {
            __vitrina_f(&mut self.a);
            self
        }
        /// Clears `a` and returns `self`.
        #[must_use]
        pub fn without_a(mut self,) -> Self
        where
            A: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.a = ::core::default::Default::default();
            self
        }
        /// Takes `a` out, leaving its default value.
        pub fn take_a(&mut self,) -> A where A: ::core::default::Default {
            ::core::mem::take(&mut self.a)
        }
        /// Returns a reference to `b`.
        pub const fn b(&self,) -> &B {
            &self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_mut(&mut self,) -> &mut B {
            &mut self.b
        }
        /// Returns a reference to `b`.
        pub const fn b_ref(&self,) -> &B {
            &self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_ref_mut(&mut self,) -> &mut B {
            &mut self.b
        }
        /// Returns `b` by value, consuming `self`.
        pub fn into_b(self,) -> B where B: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.b
        }
        /// Sets `b`.
        pub fn set_b(&mut self, __vitrina_value: B) -> &mut Self where B: ::core::marker::Sized {
            self.b = __vitrina_value;
            self
        }
        /// Sets `b` and returns `self`.
        #[must_use]
        pub fn with_b(mut self, __vitrina_value: B) -> Self
        where
            B: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.b = __vitrina_value;
            self
        }
        /// Clears `b`.
        pub fn clear_b(&mut self,) -> &mut Self where B: ::core::default::Default {
            self.b = ::core::default::Default::default();
            self
        }
        /// Updates `b` in place with `f`.
        pub fn update_b(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut B)) -> &mut Self {
            __vitrina_f(&mut self.b);
            self
        }
        /// Clears `b` and returns `self`.
        #[must_use]
        pub fn without_b(mut self,) -> Self
        where
            B: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.b = ::core::default::Default::default();
            self
        }
        /// Takes `b` out, leaving its default value.
        pub fn take_b(&mut self,) -> B where B: ::core::default::Default {
            ::core::mem::take(&mut self.b)
        }
        /// Returns a reference to `c`.
        pub const fn c(&self,) -> &C {
            &self.c
        }
        /// Returns a mutable reference to `c`.
        pub const fn c_mut(&mut self,) -> &mut C {
            &mut self.c
        }
        /// Returns a reference to `c`.
        pub const fn c_ref(&self,) -> &C {
            &self.c
        }
        /// Returns a mutable reference to `c`.
        pub const fn c_ref_mut(&mut self,) -> &mut C {
            &mut self.c
        }
        /// Returns `c` by value, consuming `self`.
        pub fn into_c(self,) -> C where C: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.c
        }
        /// Sets `c`.
        pub fn set_c(&mut self, __vitrina_value: C) -> &mut Self where C: ::core::marker::Sized {
            self.c = __vitrina_value;
            self
        }
        /// Sets `c` and returns `self`.
        #[must_use]
        pub fn with_c(mut self, __vitrina_value: C) -> Self
        where
            C: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.c = __vitrina_value;
            self
        }
        /// Clears `c`.
        pub fn clear_c(&mut self,) -> &mut Self where C: ::core::default::Default {
            self.c = ::core::default::Default::default();
            self
        }
        /// Updates `c` in place with `f`.
        pub fn update_c(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut C)) -> &mut Self {
            __vitrina_f(&mut self.c);
            self
        }
        /// Clears `c` and returns `self`.
        #[must_use]
        pub fn without_c(mut self,) -> Self
        where
            C: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.c = ::core::default::Default::default();
            self
        }
        /// Takes `c` out, leaving its default value.
        pub fn take_c(&mut self,) -> C where C: ::core::default::Default {
            ::core::mem::take(&mut self.c)
        }
    }
    impl<A, B, C> ::vitrina::Viewable for Suffix<A, B, C> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<A, B, C> ::vitrina::ViewableMut for Suffix<A, B, C> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<A, B, C> ::vitrina::ConstViewable for Suffix<A, B, C> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<A, B, C> ::vitrina::ConstViewableMut for Suffix<A, B, C> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<A, B, C> ::vitrina::ConstOptionViewable for Suffix<A, B, C> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<A, B, C> ::vitrina::ConstOptionViewableMut for Suffix<A, B, C> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(non_camel_case_types)]
    pub struct Lowercase<t> {
        item: t,
        __phantom: ::core::marker::PhantomData<fn() -> (t,)> ,
    }
    #[allow(non_camel_case_types)]
    impl<t> Lowercase<t> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_item: t) -> Self where t: ::core::marker::Sized {
            Self { item: __vitrina_item, __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Lowercase`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(item: t) -> Self where t: ::core::marker::Sized {
            Self::__vitrina_ctor_0(item)
        }
        /// Returns a reference to `item`.
        pub const fn item(&self,) -> &t {
            &self.item
        }
        /// Returns a mutable reference to `item`.
        pub const fn item_mut(&mut self,) -> &mut t {
            &mut self.item
        }
        /// Returns a reference to `item`.
        pub const fn item_ref(&self,) -> &t {
            &self.item
        }
        /// Returns a mutable reference to `item`.
        pub const fn item_ref_mut(&mut self,) -> &mut t {
            &mut self.item
        }
        /// Returns `item` by value, consuming `self`.
        pub fn into_item(self,) -> t where t: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.item
        }
        /// Sets `item`.
        pub fn set_item(&mut self, __vitrina_value: t) -> &mut Self where t: ::core::marker::Sized {
            self.item = __vitrina_value;
            self
        }
        /// Sets `item` and returns `self`.
        #[must_use]
        pub fn with_item(mut self, __vitrina_value: t) -> Self
        where
            t: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.item = __vitrina_value;
            self
        }
        /// Clears `item`.
        pub fn clear_item(&mut self,) -> &mut Self where t: ::core::default::Default {
            self.item = ::core::default::Default::default();
            self
        }
        /// Updates `item` in place with `f`.
        pub fn update_item(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut t)) -> &mut Self {
            __vitrina_f(&mut self.item);
            self
        }
        /// Clears `item` and returns `self`.
        #[must_use]
        pub fn without_item(mut self,) -> Self
        where
            t: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.item = ::core::default::Default::default();
            self
        }
        /// Takes `item` out, leaving its default value.
        pub fn take_item(&mut self,) -> t where t: ::core::default::Default {
            ::core::mem::take(&mut self.item)
        }
    }
    #[allow(non_camel_case_types)]
    impl<t> ::vitrina::Viewable for Lowercase<t> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    #[allow(non_camel_case_types)]
    impl<t> ::vitrina::ViewableMut for Lowercase<t> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    #[allow(non_camel_case_types)]
    impl<t> ::vitrina::ConstViewable for Lowercase<t> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(non_camel_case_types)]
    impl<t> ::vitrina::ConstViewableMut for Lowercase<t> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(non_camel_case_types)]
    impl<t> ::vitrina::ConstOptionViewable for Lowercase<t> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(non_camel_case_types)]
    impl<t> ::vitrina::ConstOptionViewableMut for Lowercase<t> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Ranked<K: ::vitrina::Nullness<super::Scope> > {
        m: ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > ,
        __phantom: ::core::marker::PhantomData<fn() ->(K, K::NonNull)> ,
    }
    impl<K: ::vitrina::Nullness<super::Scope> > Ranked<K> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_m: ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            Self { m: __vitrina_m, __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Ranked`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            m: ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            Self::__vitrina_ctor_0(m)
        }
        /// Returns a reference to `m`.
        pub const fn m(&self,) -> & ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > {
            &self.m
        }
        /// Returns a mutable reference to `m`.
        pub const fn m_mut(&mut self,) -> &mut ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.m
        }
        /// Returns a reference to `m`.
        pub const fn m_ref(&self,) -> & ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > {
            &self.m
        }
        /// Returns a mutable reference to `m`.
        pub const fn m_ref_mut(&mut self,) -> &mut ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > {
            &mut self.m
        }
        /// Returns `m` by value, consuming `self`.
        pub fn into_m(self,) -> ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> >
        where
            Self: ::core::marker::Sized {
            self.m
        }
        /// Sets `m`.
        pub fn set_m(
            &mut self,
            __vitrina_value: ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            self.m = __vitrina_value;
            self
        }
        /// Sets `m` and returns `self`.
        #[must_use]
        pub fn with_m(
            mut self,
            __vitrina_value: ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> >
        ) -> Self where Self: ::core::marker::Sized {
            self.m = __vitrina_value;
            self
        }
        /// Clears `m`.
        pub fn clear_m(&mut self,) -> &mut Self
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::Mapping {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.m
            );
            self
        }
        /// Updates `m` in place with `f`.
        pub fn update_m(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.m);
            self
        }
        /// Clears `m` and returns `self`.
        #[must_use]
        pub fn without_m(mut self,) -> Self
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::Mapping,
            Self: ::core::marker::Sized {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::clear(
                &mut self.m
            );
            self
        }
        /// Takes `m` out, leaving its default value.
        pub fn take_m(&mut self,) -> ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> >
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::__private::TakeDefault {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.m
            )
        }
        /// Returns the number of entries in `m`.
        pub fn m_len(
            &self,
        ) -> ::core::primitive::usize
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::Mapping {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::len(
                &self.m
            )
        }
        /// Returns whether `m` has no entry.
        pub fn m_is_empty(
            &self,
        ) -> ::core::primitive::bool
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::Mapping {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::is_empty(
                &self.m
            )
        }
        /// Returns the value under `key` in `m`, if any.
        pub fn m_get<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.m,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `m`, mutably, if any.
        pub fn m_get_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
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
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.m,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `m`, and returns the value it replaces, if any.
        pub fn m_insert(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::Mapping,
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Key< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::insert(
                &mut self.m,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts every entry of `iter` into `m`.
        pub fn m_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > ,
                ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > >
            )>
        ) -> &mut Self
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::Mapping,
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Key< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::extend_from(
                &mut self.m,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `m`, and returns its value, if any.
        pub fn m_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > >
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.m,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `m` for which `f` returns `true`.
        pub fn m_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > ,
                &mut ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > : ::vitrina::Mapping,
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness<K::NonNull, Out = ::vitrina::Key< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::option::Option< ::core::primitive::i32> , Out = ::vitrina::Value< ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > > > {
            < ::std::collections::BTreeMap<K::NonNull, ::core::option::Option< ::core::primitive::i32> > as ::vitrina::Mapping> ::retain(
                &mut self.m,
                __vitrina_f
            );
            self
        }
    }
    impl<K: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Ranked<K> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<K: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Ranked<K> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<K: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Ranked<K> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<K: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut
    for Ranked<K> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<K: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Ranked<K> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<K: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Ranked<K> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Query {
        a: super::app::Page< ::core::option::Option<super::app::Color> > ,
        b: super::app::Page<super::app::Color> ,
        r: super::app::Ranked< ::core::option::Option<super::app::Color> > ,
    }
    impl Query {
        /// Creates a new `Query`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            a: super::app::Page< ::core::option::Option<super::app::Color> > ,
            b: super::app::Page<super::app::Color> ,
            r: super::app::Ranked< ::core::option::Option<super::app::Color> >
        ) -> Self {
            Self { a, b, r, }
        }
        /// Returns a reference to `a`.
        pub const fn a(&self,) -> &super::app::Page< ::core::option::Option<super::app::Color> > {
            &self.a
        }
        /// Returns a mutable reference to `a`.
        pub const fn a_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Color> > {
            &mut self.a
        }
        /// Returns a reference to `a`.
        pub const fn a_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::Color> > {
            &self.a
        }
        /// Returns a mutable reference to `a`.
        pub const fn a_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Color> > {
            &mut self.a
        }
        /// Returns `a` by value, consuming `self`.
        pub fn into_a(self,) -> super::app::Page< ::core::option::Option<super::app::Color> > {
            self.a
        }
        /// Sets `a`.
        pub fn set_a(
            &mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::Color> >
        ) -> &mut Self {
            self.a = __vitrina_value;
            self
        }
        /// Sets `a` and returns `self`.
        #[must_use]
        pub fn with_a(
            mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::Color> >
        ) -> Self {
            self.a = __vitrina_value;
            self
        }
        /// Updates `a` in place with `f`.
        pub fn update_a(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::core::option::Option<super::app::Color> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.a);
            self
        }
        /// Returns a reference to `b`.
        pub const fn b(&self,) -> &super::app::Page<super::app::Color> {
            &self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_mut(&mut self,) -> &mut super::app::Page<super::app::Color> {
            &mut self.b
        }
        /// Returns a reference to `b`.
        pub const fn b_ref(&self,) -> &super::app::Page<super::app::Color> {
            &self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_ref_mut(&mut self,) -> &mut super::app::Page<super::app::Color> {
            &mut self.b
        }
        /// Returns `b` by value, consuming `self`.
        pub fn into_b(self,) -> super::app::Page<super::app::Color> {
            self.b
        }
        /// Sets `b`.
        pub fn set_b(&mut self, __vitrina_value: super::app::Page<super::app::Color>) -> &mut Self {
            self.b = __vitrina_value;
            self
        }
        /// Sets `b` and returns `self`.
        #[must_use]
        pub fn with_b(mut self, __vitrina_value: super::app::Page<super::app::Color>) -> Self {
            self.b = __vitrina_value;
            self
        }
        /// Updates `b` in place with `f`.
        pub fn update_b(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Page<super::app::Color>)
        ) -> &mut Self {
            __vitrina_f(&mut self.b);
            self
        }
        /// Returns a reference to `r`.
        pub const fn r(&self,) -> &super::app::Ranked< ::core::option::Option<super::app::Color> > {
            &self.r
        }
        /// Returns a mutable reference to `r`.
        pub const fn r_mut(
            &mut self,
        ) -> &mut super::app::Ranked< ::core::option::Option<super::app::Color> > {
            &mut self.r
        }
        /// Returns a reference to `r`.
        pub const fn r_ref(
            &self,
        ) -> &super::app::Ranked< ::core::option::Option<super::app::Color> > {
            &self.r
        }
        /// Returns a mutable reference to `r`.
        pub const fn r_ref_mut(
            &mut self,
        ) -> &mut super::app::Ranked< ::core::option::Option<super::app::Color> > {
            &mut self.r
        }
        /// Returns `r` by value, consuming `self`.
        pub fn into_r(self,) -> super::app::Ranked< ::core::option::Option<super::app::Color> > {
            self.r
        }
        /// Sets `r`.
        pub fn set_r(
            &mut self,
            __vitrina_value: super::app::Ranked< ::core::option::Option<super::app::Color> >
        ) -> &mut Self {
            self.r = __vitrina_value;
            self
        }
        /// Sets `r` and returns `self`.
        #[must_use]
        pub fn with_r(
            mut self,
            __vitrina_value: super::app::Ranked< ::core::option::Option<super::app::Color> >
        ) -> Self {
            self.r = __vitrina_value;
            self
        }
        /// Updates `r` in place with `f`.
        pub fn update_r(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Ranked< ::core::option::Option<super::app::Color> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.r);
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
