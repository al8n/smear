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
pub mod app {
    /// The ids of what was found, in order.
    pub type Ids = ::std::vec::Vec< ::packvec::Utf8Bytes> ;
    pub type Dict<K, V> = ::std::collections::HashMap<K, V> ;
    /// One that reads its parameter both ways.
    pub type Both<T> = ::std::collections::HashMap< <T as ::vitrina::Nullness<super::Scope> > ::NonNull, T> ;
    pub type Same<T> = T;
    pub type Named<V = ::core::option::Option< ::core::primitive::i32> > = ::std::collections::HashMap< ::packvec::Utf8Bytes, V> ;
    #[allow(non_camel_case_types)]
    pub type color_map = ::std::vec::Vec<super::app::Color> ;
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub enum Color {
        Red,
        Green,
    }
    impl Color {
        /// Returns whether `self` is `Red`.
        pub const fn is_red(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Red)
        }
        /// Returns whether `self` is `Green`.
        pub const fn is_green(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Green)
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            match *self {
                Self::Red => "RED",
                Self::Green => "GREEN",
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
    /// No field names it.
    pub type Users = super::app::Page< ::core::option::Option<super::app::User> > ;
    pub type Q<T> = super::app::Page<T> ;
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum Found {
        Users(super::app::Page< ::core::option::Option<super::app::User> >),
        QColor(super::app::Page< ::core::option::Option<super::app::Color> >),
    }
    #[allow(clippy::large_enum_variant)]
    impl Found {
        /// Returns whether `self` is `Users`.
        pub const fn is_users(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Users(..))
        }
        /// Returns the payload of `Users`, panicking on any other variant.
        pub fn unwrap_users(self,) -> super::app::Page< ::core::option::Option<super::app::User> > {
            match self {
                Self::Users(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Users`, panicking on any other variant.
        pub const fn unwrap_users_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::User> > {
            match *self {
                Self::Users(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Users`, panicking on any other variant.
        pub const fn unwrap_users_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::User> > {
            match *self {
                Self::Users(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Users`, or `Err(self)` on any other variant.
        pub fn try_unwrap_users(
            self,
        ) -> ::core::result::Result<super::app::Page< ::core::option::Option<super::app::User> > , Self> {
            match self {
                Self::Users(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Users`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_users_ref(
            &self,
        ) -> ::core::result::Result< &super::app::Page< ::core::option::Option<super::app::User> > , &Self> {
            match *self {
                Self::Users(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Users`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_users_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Page< ::core::option::Option<super::app::User> > , &mut Self> {
            match *self {
                Self::Users(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `QColor`.
        pub const fn is_q_color(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::QColor(..))
        }
        /// Returns the payload of `QColor`, panicking on any other variant.
        pub fn unwrap_q_color(
            self,
        ) -> super::app::Page< ::core::option::Option<super::app::Color> > {
            match self {
                Self::QColor(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `QColor`, panicking on any other variant.
        pub const fn unwrap_q_color_ref(
            &self,
        ) -> &super::app::Page< ::core::option::Option<super::app::Color> > {
            match *self {
                Self::QColor(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `QColor`, panicking on any other variant.
        pub const fn unwrap_q_color_mut(
            &mut self,
        ) -> &mut super::app::Page< ::core::option::Option<super::app::Color> > {
            match *self {
                Self::QColor(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `QColor`, or `Err(self)` on any other variant.
        pub fn try_unwrap_q_color(
            self,
        ) -> ::core::result::Result<super::app::Page< ::core::option::Option<super::app::Color> > , Self> {
            match self {
                Self::QColor(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `QColor`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_q_color_ref(
            &self,
        ) -> ::core::result::Result< &super::app::Page< ::core::option::Option<super::app::Color> > , &Self> {
            match *self {
                Self::QColor(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `QColor`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_q_color_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Page< ::core::option::Option<super::app::Color> > , &mut Self> {
            match *self {
                Self::QColor(
                    ref mut __vitrina_value
                ) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::Users(..) => "unexpected variant `Users`",
                Self::QColor(..) => "unexpected variant `QColor`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for Found {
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
    impl ::vitrina::ViewableMut for Found {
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
    impl ::vitrina::ConstViewable for Found {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for Found {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for Found {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for Found {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::mutable_key_type)]
    pub struct Query {
        ids: ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > ,
        one: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
        counts: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> ,
        found: ::core::option::Option<super::app::Found> ,
    }
    #[allow(clippy::mutable_key_type)]
    impl Query {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_one: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
            __vitrina_counts: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> Self {
            Self {
                ids: ::core::option::Option::None,
                one: __vitrina_one,
                counts: __vitrina_counts,
                found: ::core::option::Option::None,
            }
        }
        /// Creates a new `Query`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            one: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
            counts: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> Self {
            Self::__vitrina_ctor_0(one, counts)
        }
        /// Returns the pinned view of `ids`.
        #[allow(clippy::unnecessary_unwrap)]
        pub const fn ids(&self,) -> ::core::option::Option< &[::packvec::Utf8Bytes]> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            if ::core::option::Option::is_some(&self.ids) {
                ::core::option::Option::Some(
                    ::std::vec::Vec::as_slice(
                        ::core::option::Option::unwrap(::core::option::Option::as_ref(&self.ids))
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `ids` as an `Option` of a mutable reference.
        pub const fn ids_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            ::core::option::Option::as_mut(&mut self.ids)
        }
        /// Returns `ids` as an `Option` of a reference.
        pub const fn ids_ref(
            &self,
        ) -> ::core::option::Option< & ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            ::core::option::Option::as_ref(&self.ids)
        }
        /// Returns `ids` as an `Option` of a mutable reference.
        pub const fn ids_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            ::core::option::Option::as_mut(&mut self.ids)
        }
        /// Returns `ids` by value, consuming `self`.
        pub fn into_ids(self,) -> ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            self.ids
        }
        /// Sets `ids`.
        pub fn set_ids(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            self.ids = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `ids` and returns `self`.
        #[must_use]
        pub fn with_ids(mut self, __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            self.ids = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `ids`.
        pub fn clear_ids(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            self.ids = ::core::option::Option::None;
            self
        }
        /// Updates `ids` in place with `f`.
        pub fn update_ids(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.ids);
            self
        }
        /// Sets `ids` to `value` (or `None` to clear it).
        pub fn maybe_set_ids(
            &mut self,
            __vitrina_value: ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            self.ids = __vitrina_value;
            self
        }
        /// Sets `ids` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_ids(
            mut self,
            __vitrina_value: ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            self.ids = __vitrina_value;
            self
        }
        /// Clears `ids` and returns `self`.
        #[must_use]
        pub fn without_ids(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > >();
            self.ids = ::core::option::Option::None;
            self
        }
        /// Takes `ids` out, leaving its default value.
        pub fn take_ids(
            &mut self,
        ) -> ::core::option::Option< ::std::vec::Vec< ::packvec::Utf8Bytes> > {
            ::core::mem::take(&mut self.ids)
        }
        /// Returns the pinned view of `one`.
        pub const fn one(&self,) -> &[::packvec::Utf8Bytes] {
            ::std::vec::Vec::as_slice(&self.one)
        }
        /// Returns the pinned mutable view of `one`.
        pub const fn one_mut(&mut self,) -> &mut [::packvec::Utf8Bytes] {
            ::std::vec::Vec::as_mut_slice(&mut self.one)
        }
        /// Returns a reference to `one`.
        pub const fn one_ref(&self,) -> & ::std::vec::Vec< ::packvec::Utf8Bytes> {
            &self.one
        }
        /// Returns a mutable reference to `one`.
        pub const fn one_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::packvec::Utf8Bytes> {
            &mut self.one
        }
        /// Returns `one` by value, consuming `self`.
        pub fn into_one(self,) -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            self.one
        }
        /// Sets `one`.
        pub fn set_one(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.one = __vitrina_value;
            self
        }
        /// Sets `one` and returns `self`.
        #[must_use]
        pub fn with_one(mut self, __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>) -> Self {
            self.one = __vitrina_value;
            self
        }
        /// Clears `one`.
        pub fn clear_one(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.one,
                0
            );
            self
        }
        /// Updates `one` in place with `f`.
        pub fn update_one(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::packvec::Utf8Bytes>)
        ) -> &mut Self {
            __vitrina_f(&mut self.one);
            self
        }
        /// Clears `one` and returns `self`.
        #[must_use]
        pub fn without_one(mut self,) -> Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.one,
                0
            );
            self
        }
        /// Takes `one` out, leaving its default value.
        pub fn take_one(&mut self,) -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.one)
        }
        /// Returns the number of items in `one`.
        pub fn one_len(&self,) -> ::core::primitive::usize {
            <[
                ::packvec::Utf8Bytes
            ]> ::len(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.one
                )
            )
        }
        /// Returns whether `one` is empty.
        pub fn one_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::packvec::Utf8Bytes
            ]> ::is_empty(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.one
                )
            )
        }
        /// Returns the item of `one` at `index`, if any.
        pub fn one_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::get(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.one
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `one` at `index`, mutably, if any.
        pub fn one_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::get_mut(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.one
                ),
                __vitrina_index
            )
        }
        /// Returns whether `one` contains `value`.
        pub fn one_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::packvec::Utf8Bytes> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.one,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `one`.
        pub fn one_iter(&self,) -> ::core::slice::Iter<'_, ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::iter(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.one
                )
            )
        }
        /// Returns a mutable iterator over the items of `one`.
        pub fn one_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::iter_mut(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.one
                )
            )
        }
        /// Appends `value` to `one`.
        pub fn one_push(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::push(
                &mut self.one,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `one`.
        pub fn one_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::packvec::Utf8Bytes>
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::extend_from(
                &mut self.one,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `one` at `index`.
        pub fn one_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::packvec::Utf8Bytes
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::insert(
                &mut self.one,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `one` at `index`.
        pub fn one_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::packvec::Utf8Bytes {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::remove(
                &mut self.one,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `one`, if any.
        pub fn one_pop(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::pop(&mut self.one)
        }
        /// Keeps only the items of `one` for which `f` returns `true`.
        pub fn one_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(& ::packvec::Utf8Bytes) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::retain(
                &mut self.one,
                __vitrina_f
            );
            self
        }
        /// Shortens `one` to at most `len` items.
        pub fn one_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.one,
                __vitrina_len
            );
            self
        }
        /// Returns a reference to `counts`.
        pub const fn counts(&self,) -> & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &self.counts
        }
        /// Returns a mutable reference to `counts`.
        pub const fn counts_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &mut self.counts
        }
        /// Returns a reference to `counts`.
        pub const fn counts_ref(&self,) -> & ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &self.counts
        }
        /// Returns a mutable reference to `counts`.
        pub const fn counts_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &mut self.counts
        }
        /// Returns `counts` by value, consuming `self`.
        pub fn into_counts(self,) -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            self.counts
        }
        /// Sets `counts`.
        pub fn set_counts(
            &mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> &mut Self {
            self.counts = __vitrina_value;
            self
        }
        /// Sets `counts` and returns `self`.
        #[must_use]
        pub fn with_counts(
            mut self,
            __vitrina_value: ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> Self {
            self.counts = __vitrina_value;
            self
        }
        /// Clears `counts`.
        pub fn clear_counts(&mut self,) -> &mut Self {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::clear(
                &mut self.counts
            );
            self
        }
        /// Updates `counts` in place with `f`.
        pub fn update_counts(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.counts);
            self
        }
        /// Clears `counts` and returns `self`.
        #[must_use]
        pub fn without_counts(mut self,) -> Self {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::clear(
                &mut self.counts
            );
            self
        }
        /// Takes `counts` out, leaving its default value.
        pub fn take_counts(&mut self,) -> ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.counts
            )
        }
        /// Returns the number of entries in `counts`.
        pub fn counts_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::len(
                &self.counts
            )
        }
        /// Returns whether `counts` has no entry.
        pub fn counts_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::is_empty(
                &self.counts
            )
        }
        /// Returns the value under `key` in `counts`, if any.
        pub fn counts_get<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.counts,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `counts`, mutably, if any.
        pub fn counts_get_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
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
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.counts,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `counts`, and returns the value it replaces, if any.
        pub fn counts_insert(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::insert(
                &mut self.counts,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts every entry of `iter` into `counts`.
        pub fn counts_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
                ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> >
            )>
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::extend_from(
                &mut self.counts,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `counts`, and returns its value, if any.
        pub fn counts_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.counts,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `counts` for which `f` returns `true`.
        pub fn counts_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
                &mut ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::retain(
                &mut self.counts,
                __vitrina_f
            );
            self
        }
        /// Returns `found` as an `Option` of a reference.
        pub const fn found(&self,) -> ::core::option::Option< &super::app::Found> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            ::core::option::Option::as_ref(&self.found)
        }
        /// Returns `found` as an `Option` of a mutable reference.
        pub const fn found_mut(&mut self,) -> ::core::option::Option< &mut super::app::Found> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            ::core::option::Option::as_mut(&mut self.found)
        }
        /// Returns `found` as an `Option` of a reference.
        pub const fn found_ref(&self,) -> ::core::option::Option< &super::app::Found> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            ::core::option::Option::as_ref(&self.found)
        }
        /// Returns `found` as an `Option` of a mutable reference.
        pub const fn found_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::Found> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            ::core::option::Option::as_mut(&mut self.found)
        }
        /// Returns `found` by value, consuming `self`.
        pub fn into_found(self,) -> ::core::option::Option<super::app::Found> {
            self.found
        }
        /// Sets `found`.
        pub fn set_found(&mut self, __vitrina_value: super::app::Found) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            self.found = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `found` and returns `self`.
        #[must_use]
        pub fn with_found(mut self, __vitrina_value: super::app::Found) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            self.found = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `found`.
        pub fn clear_found(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            self.found = ::core::option::Option::None;
            self
        }
        /// Updates `found` in place with `f`.
        pub fn update_found(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<super::app::Found>)
        ) -> &mut Self {
            __vitrina_f(&mut self.found);
            self
        }
        /// Sets `found` to `value` (or `None` to clear it).
        pub fn maybe_set_found(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Found>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            self.found = __vitrina_value;
            self
        }
        /// Sets `found` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_found(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Found>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            self.found = __vitrina_value;
            self
        }
        /// Clears `found` and returns `self`.
        #[must_use]
        pub fn without_found(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Found> >();
            self.found = ::core::option::Option::None;
            self
        }
        /// Takes `found` out, leaving its default value.
        pub fn take_found(&mut self,) -> ::core::option::Option<super::app::Found> {
            ::core::mem::take(&mut self.found)
        }
    }
    #[allow(clippy::mutable_key_type)]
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
    #[allow(clippy::mutable_key_type)]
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
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstViewable for Query {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstViewableMut for Query {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewable for Query {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewableMut for Query {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
