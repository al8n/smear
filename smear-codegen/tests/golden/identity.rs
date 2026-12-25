/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
impl ::vitrina::Nullness<self::Scope> for self::app::User {
    type NonNull = Self;
}
impl ::vitrina::Nullness<self::Scope> for self::app::Color {
    type NonNull = Self;
}
impl ::vitrina::Nullness<self::Scope> for ::core::primitive::i32 {
    type NonNull = Self;
}
impl ::vitrina::Nullness<self::Scope> for ::std::string::String {
    type NonNull = Self;
}
impl<T: ::vitrina::Nullness<self::Scope> > ::vitrina::Nullness<self::Scope>
for self::app::Page<T> {
    type NonNull = Self;
}
impl<T> ::vitrina::Nullness<self::Scope> for self::app::Wrap<T> {
    type NonNull = Self;
}
impl<A0> ::vitrina::Nullness<self::Scope> for ::std::vec::Vec<A0> {
    type NonNull = Self;
}
impl<A0, A1> ::vitrina::Nullness<self::Scope> for ::std::collections::HashMap<A0, A1> {
    type NonNull = Self;
}
pub mod app {
    #[derive(Debug, Clone)]
    pub struct User {
        id: ::packvec::Utf8Bytes,
    }
    impl User {
        /// Creates a new `User`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(id: ::packvec::Utf8Bytes) -> Self {
            Self { id, }
        }
        /// Returns the pinned view of `id`.
        pub fn id(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.id)
        }
        /// Returns a mutable reference to `id`.
        pub const fn id_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.id
        }
        /// Returns a reference to `id`.
        pub const fn id_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.id
        }
        /// Returns a mutable reference to `id`.
        pub const fn id_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.id
        }
        /// Returns `id` by value, consuming `self`.
        pub fn into_id(self,) -> ::packvec::Utf8Bytes {
            self.id
        }
        /// Sets `id`.
        pub fn set_id(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.id = __vitrina_value;
            self
        }
        /// Sets `id` and returns `self`.
        #[must_use]
        pub fn with_id(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.id = __vitrina_value;
            self
        }
        /// Clears `id`.
        pub fn clear_id(&mut self,) -> &mut Self {
            self.id = ::core::default::Default::default();
            self
        }
        /// Updates `id` in place with `f`.
        pub fn update_id(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.id);
            self
        }
        /// Clears `id` and returns `self`.
        #[must_use]
        pub fn without_id(mut self,) -> Self {
            self.id = ::core::default::Default::default();
            self
        }
        /// Takes `id` out, leaving its default value.
        pub fn take_id(&mut self,) -> ::packvec::Utf8Bytes { ::core::mem::take(&mut self.id) }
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
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub enum Color {
        Red,
    }
    impl Color {
        /// Returns whether `self` is `Red`.
        pub const fn is_red(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            match *self {
                Self::Red => "RED",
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
        __phantom: ::core::marker::PhantomData<fn() -> (T, T::NonNull)> ,
    }
    impl<T: ::vitrina::Nullness<super::Scope> > Page<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_first: T::NonNull,
            __vitrina_maybe: T
        ) -> Self where T::NonNull: ::core::marker::Sized, T: ::core::marker::Sized {
            Self {
                first: __vitrina_first,
                maybe: __vitrina_maybe,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Page`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            first: T::NonNull,
            maybe: T
        ) -> Self where T::NonNull: ::core::marker::Sized, T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(first, maybe)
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
    pub struct Range<T = ::core::option::Option< ::core::primitive::i32> > {
        max: T,
        __phantom: ::core::marker::PhantomData<fn() -> (T,)> ,
    }
    impl<T> Range<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_max: T) -> Self where T: ::core::marker::Sized {
            Self { max: __vitrina_max, __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Range`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// `max`: its default in the schema is `10`.
        pub const fn new(max: T) -> Self where T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(max)
        }
        /// Returns a reference to `max`.
        pub const fn max(&self,) -> &T {
            &self.max
        }
        /// Returns a mutable reference to `max`.
        pub const fn max_mut(&mut self,) -> &mut T {
            &mut self.max
        }
        /// Returns a reference to `max`.
        pub const fn max_ref(&self,) -> &T {
            &self.max
        }
        /// Returns a mutable reference to `max`.
        pub const fn max_ref_mut(&mut self,) -> &mut T {
            &mut self.max
        }
        /// Returns `max` by value, consuming `self`.
        pub fn into_max(self,) -> T where T: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.max
        }
        /// Sets `max`.
        pub fn set_max(&mut self, __vitrina_value: T) -> &mut Self where T: ::core::marker::Sized {
            self.max = __vitrina_value;
            self
        }
        /// Sets `max` and returns `self`.
        #[must_use]
        pub fn with_max(mut self, __vitrina_value: T) -> Self
        where
            T: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.max = __vitrina_value;
            self
        }
        /// Clears `max`.
        pub fn clear_max(&mut self,) -> &mut Self where T: ::core::default::Default {
            self.max = ::core::default::Default::default();
            self
        }
        /// Updates `max` in place with `f`.
        pub fn update_max(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut T)) -> &mut Self {
            __vitrina_f(&mut self.max);
            self
        }
        /// Clears `max` and returns `self`.
        #[must_use]
        pub fn without_max(mut self,) -> Self
        where
            T: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.max = ::core::default::Default::default();
            self
        }
        /// Takes `max` out, leaving its default value.
        pub fn take_max(&mut self,) -> T where T: ::core::default::Default {
            ::core::mem::take(&mut self.max)
        }
    }
    impl<T> ::vitrina::Viewable for Range<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T> ::vitrina::ViewableMut for Range<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T> ::vitrina::ConstViewable for Range<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T> ::vitrina::ConstViewableMut for Range<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewable for Range<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewableMut for Range<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Q {
        r: ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > ,
    }
    impl Q {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_0() -> ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > {
            ::core::option::Option::Some(
                super::app::Range:: < ::core::option::Option< ::core::primitive::i32> > ::new(
                    ::core::option::Option::Some(10i32)
                )
            )
        }
        /// Creates a new `Q`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self { r: Self::__vitrina_ctor_0_0(), }
        }
        /// Returns `r` as an `Option` of a reference.
        pub const fn r(
            &self,
        ) -> ::core::option::Option< &super::app::Range< ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_ref(&self.r)
        }
        /// Returns `r` as an `Option` of a mutable reference.
        pub const fn r_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::Range< ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_mut(&mut self.r)
        }
        /// Returns `r` as an `Option` of a reference.
        pub const fn r_ref(
            &self,
        ) -> ::core::option::Option< &super::app::Range< ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_ref(&self.r)
        }
        /// Returns `r` as an `Option` of a mutable reference.
        pub const fn r_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::Range< ::core::option::Option< ::core::primitive::i32> > > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            ::core::option::Option::as_mut(&mut self.r)
        }
        /// Returns `r` by value, consuming `self`.
        pub fn into_r(
            self,
        ) -> ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > {
            self.r
        }
        /// Sets `r`.
        pub fn set_r(
            &mut self,
            __vitrina_value: super::app::Range< ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            self.r = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `r` and returns `self`.
        #[must_use]
        pub fn with_r(
            mut self,
            __vitrina_value: super::app::Range< ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            self.r = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `r`.
        pub fn clear_r(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            self.r = ::core::option::Option::None;
            self
        }
        /// Updates `r` in place with `f`.
        pub fn update_r(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.r);
            self
        }
        /// Sets `r` to `value` (or `None` to clear it).
        pub fn maybe_set_r(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            self.r = __vitrina_value;
            self
        }
        /// Sets `r` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_r(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            self.r = __vitrina_value;
            self
        }
        /// Clears `r` and returns `self`.
        #[must_use]
        pub fn without_r(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > >();
            self.r = ::core::option::Option::None;
            self
        }
        /// Takes `r` out, leaving its default value.
        pub fn take_r(
            &mut self,
        ) -> ::core::option::Option<super::app::Range< ::core::option::Option< ::core::primitive::i32> > > {
            ::core::mem::take(&mut self.r)
        }
    }
    impl ::vitrina::Viewable for Q {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Q {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Q {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Q {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Q {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Q {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Query {
        a: super::app::Page< ::core::option::Option<super::app::User> > ,
        b: super::app::Page<super::app::User> ,
        c: super::app::Page< ::core::option::Option<super::app::Color> > ,
        d: super::app::Page< ::core::option::Option< ::core::primitive::i32> > ,
        e: super::app::Page< ::core::option::Option< ::std::string::String> > ,
        f: super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > > ,
        h: super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > > ,
        i: super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > > ,
        l: super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > > ,
    }
    impl Query {
        /// Creates a new `Query`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::too_many_arguments)]
        pub const fn new(
            a: super::app::Page< ::core::option::Option<super::app::User> > ,
            b: super::app::Page<super::app::User> ,
            c: super::app::Page< ::core::option::Option<super::app::Color> > ,
            d: super::app::Page< ::core::option::Option< ::core::primitive::i32> > ,
            e: super::app::Page< ::core::option::Option< ::std::string::String> > ,
            f: super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > > ,
            h: super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > > ,
            i: super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > > ,
            l: super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > >
        ) -> Self {
            Self { a, b, c, d, e, f, h, i, l, }
        }
        /// Returns a reference to `a`.
        pub const fn a(&self,) -> &super::app::Page< ::core::option::Option<super::app::User> > {
            &self.a
        }
        /// Returns a mutable reference to `a`.
        pub const fn a_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::User> > {
            &mut self.a
        }
        /// Returns a reference to `a`.
        pub const fn a_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::User> > {
            &self.a
        }
        /// Returns a mutable reference to `a`.
        pub const fn a_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::User> > {
            &mut self.a
        }
        /// Returns `a` by value, consuming `self`.
        pub fn into_a(self,) -> super::app::Page< ::core::option::Option<super::app::User> > {
            self.a
        }
        /// Sets `a`.
        pub fn set_a(
            &mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::User> >
        ) -> &mut Self {
            self.a = __vitrina_value;
            self
        }
        /// Sets `a` and returns `self`.
        #[must_use]
        pub fn with_a(
            mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::User> >
        ) -> Self {
            self.a = __vitrina_value;
            self
        }
        /// Updates `a` in place with `f`.
        pub fn update_a(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::core::option::Option<super::app::User> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.a);
            self
        }
        /// Returns a reference to `b`.
        pub const fn b(&self,) -> &super::app::Page<super::app::User> {
            &self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_mut(&mut self,) -> &mut super::app::Page<super::app::User> {
            &mut self.b
        }
        /// Returns a reference to `b`.
        pub const fn b_ref(&self,) -> &super::app::Page<super::app::User> {
            &self.b
        }
        /// Returns a mutable reference to `b`.
        pub const fn b_ref_mut(&mut self,) -> &mut super::app::Page<super::app::User> {
            &mut self.b
        }
        /// Returns `b` by value, consuming `self`.
        pub fn into_b(self,) -> super::app::Page<super::app::User> {
            self.b
        }
        /// Sets `b`.
        pub fn set_b(&mut self, __vitrina_value: super::app::Page<super::app::User>) -> &mut Self {
            self.b = __vitrina_value;
            self
        }
        /// Sets `b` and returns `self`.
        #[must_use]
        pub fn with_b(mut self, __vitrina_value: super::app::Page<super::app::User>) -> Self {
            self.b = __vitrina_value;
            self
        }
        /// Updates `b` in place with `f`.
        pub fn update_b(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Page<super::app::User>)
        ) -> &mut Self {
            __vitrina_f(&mut self.b);
            self
        }
        /// Returns a reference to `c`.
        pub const fn c(&self,) -> &super::app::Page< ::core::option::Option<super::app::Color> > {
            &self.c
        }
        /// Returns a mutable reference to `c`.
        pub const fn c_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Color> > {
            &mut self.c
        }
        /// Returns a reference to `c`.
        pub const fn c_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::Color> > {
            &self.c
        }
        /// Returns a mutable reference to `c`.
        pub const fn c_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Color> > {
            &mut self.c
        }
        /// Returns `c` by value, consuming `self`.
        pub fn into_c(self,) -> super::app::Page< ::core::option::Option<super::app::Color> > {
            self.c
        }
        /// Sets `c`.
        pub fn set_c(
            &mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::Color> >
        ) -> &mut Self {
            self.c = __vitrina_value;
            self
        }
        /// Sets `c` and returns `self`.
        #[must_use]
        pub fn with_c(
            mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::Color> >
        ) -> Self {
            self.c = __vitrina_value;
            self
        }
        /// Updates `c` in place with `f`.
        pub fn update_c(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::core::option::Option<super::app::Color> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.c);
            self
        }
        /// Returns a reference to `d`.
        pub const fn d(
            &self,
        ) -> &super::app::Page< ::core::option::Option< ::core::primitive::i32> > {
            &self.d
        }
        /// Returns a mutable reference to `d`.
        pub const fn d_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option< ::core::primitive::i32> > {
            &mut self.d
        }
        /// Returns a reference to `d`.
        pub const fn d_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option< ::core::primitive::i32> > {
            &self.d
        }
        /// Returns a mutable reference to `d`.
        pub const fn d_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option< ::core::primitive::i32> > {
            &mut self.d
        }
        /// Returns `d` by value, consuming `self`.
        pub fn into_d(
            self,
        ) -> super::app::Page< ::core::option::Option< ::core::primitive::i32> > {
            self.d
        }
        /// Sets `d`.
        pub fn set_d(
            &mut self,
            __vitrina_value: super::app::Page< ::core::option::Option< ::core::primitive::i32> >
        ) -> &mut Self {
            self.d = __vitrina_value;
            self
        }
        /// Sets `d` and returns `self`.
        #[must_use]
        pub fn with_d(
            mut self,
            __vitrina_value: super::app::Page< ::core::option::Option< ::core::primitive::i32> >
        ) -> Self {
            self.d = __vitrina_value;
            self
        }
        /// Updates `d` in place with `f`.
        pub fn update_d(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::core::option::Option< ::core::primitive::i32> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.d);
            self
        }
        /// Returns a reference to `e`.
        pub const fn e(
            &self,
        ) -> &super::app::Page< ::core::option::Option< ::std::string::String> > {
            &self.e
        }
        /// Returns a mutable reference to `e`.
        pub const fn e_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option< ::std::string::String> > {
            &mut self.e
        }
        /// Returns a reference to `e`.
        pub const fn e_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option< ::std::string::String> > {
            &self.e
        }
        /// Returns a mutable reference to `e`.
        pub const fn e_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option< ::std::string::String> > {
            &mut self.e
        }
        /// Returns `e` by value, consuming `self`.
        pub fn into_e(self,) -> super::app::Page< ::core::option::Option< ::std::string::String> > {
            self.e
        }
        /// Sets `e`.
        pub fn set_e(
            &mut self,
            __vitrina_value: super::app::Page< ::core::option::Option< ::std::string::String> >
        ) -> &mut Self {
            self.e = __vitrina_value;
            self
        }
        /// Sets `e` and returns `self`.
        #[must_use]
        pub fn with_e(
            mut self,
            __vitrina_value: super::app::Page< ::core::option::Option< ::std::string::String> >
        ) -> Self {
            self.e = __vitrina_value;
            self
        }
        /// Updates `e` in place with `f`.
        pub fn update_e(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::core::option::Option< ::std::string::String> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.e);
            self
        }
        /// Returns a reference to `f`.
        pub const fn f(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > > {
            &self.f
        }
        /// Returns a mutable reference to `f`.
        pub const fn f_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > > {
            &mut self.f
        }
        /// Returns a reference to `f`.
        pub const fn f_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > > {
            &self.f
        }
        /// Returns a mutable reference to `f`.
        pub const fn f_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > > {
            &mut self.f
        }
        /// Returns `f` by value, consuming `self`.
        pub fn into_f(
            self,
        ) -> super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > > {
            self.f
        }
        /// Sets `f`.
        pub fn set_f(
            &mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > >
        ) -> &mut Self {
            self.f = __vitrina_value;
            self
        }
        /// Sets `f` and returns `self`.
        #[must_use]
        pub fn with_f(
            mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > >
        ) -> Self {
            self.f = __vitrina_value;
            self
        }
        /// Updates `f` in place with `f`.
        pub fn update_f(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::core::option::Option<super::app::Page< ::core::option::Option<super::app::User> > > >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.f);
            self
        }
        /// Returns a reference to `h`.
        pub const fn h(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > > {
            &self.h
        }
        /// Returns a mutable reference to `h`.
        pub const fn h_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > > {
            &mut self.h
        }
        /// Returns a reference to `h`.
        pub const fn h_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > > {
            &self.h
        }
        /// Returns a mutable reference to `h`.
        pub const fn h_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > > {
            &mut self.h
        }
        /// Returns `h` by value, consuming `self`.
        pub fn into_h(
            self,
        ) -> super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > > {
            self.h
        }
        /// Sets `h`.
        pub fn set_h(
            &mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > >
        ) -> &mut Self {
            self.h = __vitrina_value;
            self
        }
        /// Sets `h` and returns `self`.
        #[must_use]
        pub fn with_h(
            mut self,
            __vitrina_value: super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > >
        ) -> Self {
            self.h = __vitrina_value;
            self
        }
        /// Updates `h` in place with `f`.
        pub fn update_h(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::core::option::Option<super::app::Wrap< ::core::option::Option<super::app::User> > > >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.h);
            self
        }
        /// Returns a reference to `i`.
        pub const fn i(
            &self,
        ) -> &super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > > {
            &self.i
        }
        /// Returns a mutable reference to `i`.
        pub const fn i_mut(
            &mut self,
        ) -> &mut super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > > {
            &mut self.i
        }
        /// Returns a reference to `i`.
        pub const fn i_ref(
            &self,
        ) -> &super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > > {
            &self.i
        }
        /// Returns a mutable reference to `i`.
        pub const fn i_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > > {
            &mut self.i
        }
        /// Returns `i` by value, consuming `self`.
        pub fn into_i(
            self,
        ) -> super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > > {
            self.i
        }
        /// Sets `i`.
        pub fn set_i(
            &mut self,
            __vitrina_value: super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > >
        ) -> &mut Self {
            self.i = __vitrina_value;
            self
        }
        /// Sets `i` and returns `self`.
        #[must_use]
        pub fn with_i(
            mut self,
            __vitrina_value: super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > >
        ) -> Self {
            self.i = __vitrina_value;
            self
        }
        /// Updates `i` in place with `f`.
        pub fn update_i(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::std::vec::Vec< ::core::option::Option<super::app::User> > >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.i);
            self
        }
        /// Returns a reference to `l`.
        pub const fn l(
            &self,
        ) -> &super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > > {
            &self.l
        }
        /// Returns a mutable reference to `l`.
        pub const fn l_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > > {
            &mut self.l
        }
        /// Returns a reference to `l`.
        pub const fn l_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > > {
            &self.l
        }
        /// Returns a mutable reference to `l`.
        pub const fn l_ref_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > > {
            &mut self.l
        }
        /// Returns `l` by value, consuming `self`.
        pub fn into_l(
            self,
        ) -> super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > > {
            self.l
        }
        /// Sets `l`.
        pub fn set_l(
            &mut self,
            __vitrina_value: super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > >
        ) -> &mut Self {
            self.l = __vitrina_value;
            self
        }
        /// Sets `l` and returns `self`.
        #[must_use]
        pub fn with_l(
            mut self,
            __vitrina_value: super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > >
        ) -> Self {
            self.l = __vitrina_value;
            self
        }
        /// Updates `l` in place with `f`.
        pub fn update_l(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Page< ::core::option::Option< ::std::collections::HashMap< ::std::string::String, ::core::option::Option< ::core::primitive::i32> > > >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.l);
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
