/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
/// The name of an object type, asked of a value of it or of any trait object.
pub trait Typename {
    /// The name of this value's object type in the schema.
    fn typename(&self) -> &'static ::core::primitive::str;
}
pub mod app {
    /// What a log can keep.
    pub trait Kept {}
    impl super::app::Kept for super::app::ListingValue {}
    impl super::app::Kept for super::app::Here {}
    impl<T> super::app::Kept for super::app::Page<T> {}
    impl super::app::Kept for super::app::Level {}
    impl super::app::Kept for super::app::Search {}
    impl super::app::Kept for ::core::primitive::u64 {}
    impl super::app::Kept for super::app::inner::There {}
    pub trait Sealed: super::app::Kept {}
    impl super::app::Sealed for super::app::Level {}
    /// An interface in another module than one of its implementors.
    pub trait Listing: super::Typename + super::app::Kept {
        /// The users it lists, as each module spells their type.
        fn users(&self) -> &[super::app::User];
        fn first(&self) -> ::core::option::Option< &super::app::User> ;
    }
    /// What every object that implements `Listing` has and no trait object can carry.
    pub trait ListingExt: super::app::Listing {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// An interface in another module than one of its implementors.
    ///
    /// A value of any object type that implements `Listing`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum ListingValue {
        Here(super::app::Here),
        There(super::app::inner::There),
    }
    #[allow(clippy::large_enum_variant)]
    impl ListingValue {
        /// Returns whether `self` is `Here`.
        pub const fn is_here(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Here(..))
        }
        /// Returns the payload of `Here`, panicking on any other variant.
        pub fn unwrap_here(self,) -> super::app::Here {
            match self {
                Self::Here(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Here`, panicking on any other variant.
        pub const fn unwrap_here_ref(&self,) -> &super::app::Here {
            match *self {
                Self::Here(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Here`, panicking on any other variant.
        pub const fn unwrap_here_mut(&mut self,) -> &mut super::app::Here {
            match *self {
                Self::Here(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Here`, or `Err(self)` on any other variant.
        pub fn try_unwrap_here(self,) -> ::core::result::Result<super::app::Here, Self> {
            match self {
                Self::Here(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Here`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_here_ref(&self,) -> ::core::result::Result< &super::app::Here, &Self> {
            match *self {
                Self::Here(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Here`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_here_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Here, &mut Self> {
            match *self {
                Self::Here(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `There`.
        pub const fn is_there(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::There(..))
        }
        /// Returns the payload of `There`, panicking on any other variant.
        pub fn unwrap_there(self,) -> super::app::inner::There {
            match self {
                Self::There(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `There`, panicking on any other variant.
        pub const fn unwrap_there_ref(&self,) -> &super::app::inner::There {
            match *self {
                Self::There(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `There`, panicking on any other variant.
        pub const fn unwrap_there_mut(&mut self,) -> &mut super::app::inner::There {
            match *self {
                Self::There(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `There`, or `Err(self)` on any other variant.
        pub fn try_unwrap_there(self,) -> ::core::result::Result<super::app::inner::There, Self> {
            match self {
                Self::There(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `There`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_there_ref(
            &self,
        ) -> ::core::result::Result< &super::app::inner::There, &Self> {
            match *self {
                Self::There(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `There`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_there_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::inner::There, &mut Self> {
            match *self {
                Self::There(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::Here(..) => "unexpected variant `Here`",
                Self::There(..) => "unexpected variant `There`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for ListingValue {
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
    impl ::vitrina::ViewableMut for ListingValue {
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
    impl ::vitrina::ConstViewable for ListingValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for ListingValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for ListingValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for ListingValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::ListingValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::ListingValue::Here(__value) => super::Typename::typename(__value),
                super::app::ListingValue::There(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Listing for super::app::ListingValue {
        fn users(&self) -> &[super::app::User] {
            match self {
                super::app::ListingValue::Here(__value) => super::app::Listing::users(__value),
                super::app::ListingValue::There(__value) => super::app::Listing::users(__value),
            }
        }
        fn first(&self) -> ::core::option::Option< &super::app::User> {
            match self {
                super::app::ListingValue::Here(__value) => super::app::Listing::first(__value),
                super::app::ListingValue::There(__value) => super::app::Listing::first(__value),
            }
        }
    }
    #[derive(Debug, Clone)]
    pub struct User {
        name: ::core::option::Option< ::packvec::Utf8Bytes> ,
    }
    impl User {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { name: ::core::option::Option::None, }
        }
        /// Creates a new `User`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns the pinned view of `name`.
        #[allow(clippy::unnecessary_unwrap)]
        pub fn name(&self,) -> ::core::option::Option< & ::core::primitive::str> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            if ::core::option::Option::is_some(&self.name) {
                ::core::option::Option::Some(
                    < ::packvec::Utf8Bytes> ::as_str(
                        ::core::option::Option::unwrap(::core::option::Option::as_ref(&self.name))
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `name` as an `Option` of a mutable reference.
        pub const fn name_mut(&mut self,) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.name)
        }
        /// Returns `name` as an `Option` of a reference.
        pub const fn name_ref(&self,) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_ref(&self.name)
        }
        /// Returns `name` as an `Option` of a mutable reference.
        pub const fn name_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.name)
        }
        /// Returns `name` by value, consuming `self`.
        pub fn into_name(self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            self.name
        }
        /// Sets `name`.
        pub fn set_name(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.name = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `name` and returns `self`.
        #[must_use]
        pub fn with_name(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.name = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `name`.
        pub fn clear_name(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.name = ::core::option::Option::None;
            self
        }
        /// Updates `name` in place with `f`.
        pub fn update_name(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.name);
            self
        }
        /// Sets `name` to `value` (or `None` to clear it).
        pub fn maybe_set_name(
            &mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.name = __vitrina_value;
            self
        }
        /// Sets `name` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_name(
            mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.name = __vitrina_value;
            self
        }
        /// Clears `name` and returns `self`.
        #[must_use]
        pub fn without_name(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.name = ::core::option::Option::None;
            self
        }
        /// Takes `name` out, leaving its default value.
        pub fn take_name(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.name)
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
    pub struct Here {
        users: ::std::vec::Vec<super::app::User> ,
        first: ::core::option::Option<super::app::User> ,
    }
    impl Here {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_users: ::std::vec::Vec<super::app::User>) -> Self {
            Self { users: __vitrina_users, first: ::core::option::Option::None, }
        }
        /// Creates a new `Here`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(users: ::std::vec::Vec<super::app::User>) -> Self {
            Self::__vitrina_ctor_0(users)
        }
        /// Returns the pinned view of `users`.
        pub const fn users(&self,) -> &[super::app::User] {
            ::std::vec::Vec::as_slice(&self.users)
        }
        /// Returns the pinned mutable view of `users`.
        pub const fn users_mut(&mut self,) -> &mut [super::app::User] {
            ::std::vec::Vec::as_mut_slice(&mut self.users)
        }
        /// Returns a reference to `users`.
        pub const fn users_ref(&self,) -> & ::std::vec::Vec<super::app::User> {
            &self.users
        }
        /// Returns a mutable reference to `users`.
        pub const fn users_ref_mut(&mut self,) -> &mut ::std::vec::Vec<super::app::User> {
            &mut self.users
        }
        /// Returns `users` by value, consuming `self`.
        pub fn into_users(self,) -> ::std::vec::Vec<super::app::User> {
            self.users
        }
        /// Sets `users`.
        pub fn set_users(
            &mut self,
            __vitrina_value: ::std::vec::Vec<super::app::User>
        ) -> &mut Self {
            self.users = __vitrina_value;
            self
        }
        /// Sets `users` and returns `self`.
        #[must_use]
        pub fn with_users(mut self, __vitrina_value: ::std::vec::Vec<super::app::User>) -> Self {
            self.users = __vitrina_value;
            self
        }
        /// Clears `users`.
        pub fn clear_users(&mut self,) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.users,
                0
            );
            self
        }
        /// Updates `users` in place with `f`.
        pub fn update_users(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec<super::app::User>)
        ) -> &mut Self {
            __vitrina_f(&mut self.users);
            self
        }
        /// Clears `users` and returns `self`.
        #[must_use]
        pub fn without_users(mut self,) -> Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.users,
                0
            );
            self
        }
        /// Takes `users` out, leaving its default value.
        pub fn take_users(&mut self,) -> ::std::vec::Vec<super::app::User> {
            ::core::mem::take(&mut self.users)
        }
        /// Returns the number of items in `users`.
        pub fn users_len(&self,) -> ::core::primitive::usize {
            <[
                super::app::User
            ]> ::len(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(&self.users)
            )
        }
        /// Returns whether `users` is empty.
        pub fn users_is_empty(&self,) -> ::core::primitive::bool {
            <[
                super::app::User
            ]> ::is_empty(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(&self.users)
            )
        }
        /// Returns the item of `users` at `index`, if any.
        pub fn users_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &super::app::User> {
            <[
                super::app::User
            ]> ::get(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(&self.users),
                __vitrina_index
            )
        }
        /// Returns the item of `users` at `index`, mutably, if any.
        pub fn users_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut super::app::User> {
            <[
                super::app::User
            ]> ::get_mut(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.users
                ),
                __vitrina_index
            )
        }
        /// Returns whether `users` contains `value`.
        pub fn users_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec<super::app::User> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec<super::app::User> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.users,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `users`.
        pub fn users_iter(&self,) -> ::core::slice::Iter<'_, super::app::User> {
            <[
                super::app::User
            ]> ::iter(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(&self.users)
            )
        }
        /// Returns a mutable iterator over the items of `users`.
        pub fn users_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, super::app::User> {
            <[
                super::app::User
            ]> ::iter_mut(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.users
                )
            )
        }
        /// Appends `value` to `users`.
        pub fn users_push(&mut self, __vitrina_value: super::app::User) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::push(
                &mut self.users,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `users`.
        pub fn users_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = super::app::User>
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::extend_from(
                &mut self.users,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `users` at `index`.
        pub fn users_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: super::app::User
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::insert(
                &mut self.users,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `users` at `index`.
        pub fn users_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> super::app::User {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::remove(
                &mut self.users,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `users`, if any.
        pub fn users_pop(&mut self,) -> ::core::option::Option<super::app::User> {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::pop(&mut self.users)
        }
        /// Keeps only the items of `users` for which `f` returns `true`.
        pub fn users_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(&super::app::User) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::retain(
                &mut self.users,
                __vitrina_f
            );
            self
        }
        /// Shortens `users` to at most `len` items.
        pub fn users_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.users,
                __vitrina_len
            );
            self
        }
        /// Returns `first` as an `Option` of a reference.
        pub const fn first(&self,) -> ::core::option::Option< &super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_ref(&self.first)
        }
        /// Returns `first` as an `Option` of a mutable reference.
        pub const fn first_mut(&mut self,) -> ::core::option::Option< &mut super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_mut(&mut self.first)
        }
        /// Returns `first` as an `Option` of a reference.
        pub const fn first_ref(&self,) -> ::core::option::Option< &super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_ref(&self.first)
        }
        /// Returns `first` as an `Option` of a mutable reference.
        pub const fn first_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_mut(&mut self.first)
        }
        /// Returns `first` by value, consuming `self`.
        pub fn into_first(self,) -> ::core::option::Option<super::app::User> {
            self.first
        }
        /// Sets `first`.
        pub fn set_first(&mut self, __vitrina_value: super::app::User) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.first = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `first` and returns `self`.
        #[must_use]
        pub fn with_first(mut self, __vitrina_value: super::app::User) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.first = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `first`.
        pub fn clear_first(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.first = ::core::option::Option::None;
            self
        }
        /// Updates `first` in place with `f`.
        pub fn update_first(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<super::app::User>)
        ) -> &mut Self {
            __vitrina_f(&mut self.first);
            self
        }
        /// Sets `first` to `value` (or `None` to clear it).
        pub fn maybe_set_first(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::User>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.first = __vitrina_value;
            self
        }
        /// Sets `first` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_first(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::User>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.first = __vitrina_value;
            self
        }
        /// Clears `first` and returns `self`.
        #[must_use]
        pub fn without_first(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.first = ::core::option::Option::None;
            self
        }
        /// Takes `first` out, leaving its default value.
        pub fn take_first(&mut self,) -> ::core::option::Option<super::app::User> {
            ::core::mem::take(&mut self.first)
        }
    }
    impl ::vitrina::Viewable for Here {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Here {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Here {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Here {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Here {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Here {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::Here {
        fn typename(&self) -> &'static ::core::primitive::str {
            "Here"
        }
    }
    impl super::app::Listing for super::app::Here {
        fn users(&self) -> &[super::app::User] {
            ::std::vec::Vec::as_slice(&self.users)
        }
        fn first(&self) -> ::core::option::Option< &super::app::User> {
            ::core::option::Option::as_ref(&self.first)
        }
    }
    impl super::app::ListingExt for super::app::Here {
        const TYPENAME: &'static ::core::primitive::str = "Here";
        type Value = super::app::ListingValue;
        fn into_value(self) -> super::app::ListingValue {
            super::app::ListingValue::Here(self)
        }
    }
    #[derive(Debug, Clone)]
    pub struct Page<T> {
        item: T,
        __phantom: ::core::marker::PhantomData<fn() -> (T,)> ,
    }
    impl<T> Page<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_item: T) -> Self where T: ::core::marker::Sized {
            Self { item: __vitrina_item, __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Page`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(item: T) -> Self where T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(item)
        }
        /// Returns a reference to `item`.
        pub const fn item(&self,) -> &T {
            &self.item
        }
        /// Returns a mutable reference to `item`.
        pub const fn item_mut(&mut self,) -> &mut T {
            &mut self.item
        }
        /// Returns a reference to `item`.
        pub const fn item_ref(&self,) -> &T {
            &self.item
        }
        /// Returns a mutable reference to `item`.
        pub const fn item_ref_mut(&mut self,) -> &mut T {
            &mut self.item
        }
        /// Returns `item` by value, consuming `self`.
        pub fn into_item(self,) -> T where T: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.item
        }
        /// Sets `item`.
        pub fn set_item(&mut self, __vitrina_value: T) -> &mut Self where T: ::core::marker::Sized {
            self.item = __vitrina_value;
            self
        }
        /// Sets `item` and returns `self`.
        #[must_use]
        pub fn with_item(mut self, __vitrina_value: T) -> Self
        where
            T: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.item = __vitrina_value;
            self
        }
        /// Clears `item`.
        pub fn clear_item(&mut self,) -> &mut Self where T: ::core::default::Default {
            self.item = ::core::default::Default::default();
            self
        }
        /// Updates `item` in place with `f`.
        pub fn update_item(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut T)) -> &mut Self {
            __vitrina_f(&mut self.item);
            self
        }
        /// Clears `item` and returns `self`.
        #[must_use]
        pub fn without_item(mut self,) -> Self
        where
            T: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.item = ::core::default::Default::default();
            self
        }
        /// Takes `item` out, leaving its default value.
        pub fn take_item(&mut self,) -> T where T: ::core::default::Default {
            ::core::mem::take(&mut self.item)
        }
    }
    impl<T> ::vitrina::Viewable for Page<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T> ::vitrina::ViewableMut for Page<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T> ::vitrina::ConstViewable for Page<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T> ::vitrina::ConstViewableMut for Page<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewable for Page<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewableMut for Page<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub enum Level {
        Low,
        High,
    }
    impl Level {
        /// Returns whether `self` is `Low`.
        pub const fn is_low(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Low)
        }
        /// Returns whether `self` is `High`.
        pub const fn is_high(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::High)
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            match *self {
                Self::Low => "LOW",
                Self::High => "HIGH",
            }
        }
    }
    impl ::vitrina::Viewable for Level where Self: ::core::marker::Copy {
        type View<'a> = Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            *self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> { self }
    }
    impl ::vitrina::ViewableMut for Level where Self: ::core::marker::Copy {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> { self }
    }
    impl ::vitrina::ConstViewable for Level where Self: ::core::marker::Copy {
        type Viewer = ::vitrina::CopyViewer<Self> ;
        const VIEWER: ::vitrina::CopyViewer<Self> = ::vitrina::CopyViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Level where Self: ::core::marker::Copy {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Level where Self: ::core::marker::Copy {
        type OptionViewer = ::vitrina::OptionCopyViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionCopyViewer<Self> = ::vitrina::OptionCopyViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Level where Self: ::core::marker::Copy {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Search {
        text: ::packvec::Utf8Bytes,
    }
    impl Search {
        /// Creates a new `Search`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(text: ::packvec::Utf8Bytes) -> Self {
            Self { text, }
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
        pub fn take_text(&mut self,) -> ::packvec::Utf8Bytes { ::core::mem::take(&mut self.text) }
    }
    impl ::vitrina::Viewable for Search {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Search {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Search {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Search {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Search {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Search {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    pub mod inner {
        #[derive(Debug, Clone)]
        pub struct There {
            users: ::std::vec::Vec<super::super::app::User> ,
            first: ::core::option::Option<super::super::app::User> ,
        }
        impl There {
            #[inline(always)]
            #[allow(clippy::too_many_arguments)]
            const fn __vitrina_ctor_0(
                __vitrina_users: ::std::vec::Vec<super::super::app::User>
            ) -> Self {
                Self { users: __vitrina_users, first: ::core::option::Option::None, }
            }
            /// Creates a new `There`.
            ///
            /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
            pub const fn new(users: ::std::vec::Vec<super::super::app::User>) -> Self {
                Self::__vitrina_ctor_0(users)
            }
            /// Returns the pinned view of `users`.
            pub const fn users(&self,) -> &[super::super::app::User] {
                ::std::vec::Vec::as_slice(&self.users)
            }
            /// Returns the pinned mutable view of `users`.
            pub const fn users_mut(&mut self,) -> &mut [super::super::app::User] {
                ::std::vec::Vec::as_mut_slice(&mut self.users)
            }
            /// Returns a reference to `users`.
            pub const fn users_ref(&self,) -> & ::std::vec::Vec<super::super::app::User> {
                &self.users
            }
            /// Returns a mutable reference to `users`.
            pub const fn users_ref_mut(
                &mut self,
            ) -> &mut ::std::vec::Vec<super::super::app::User> {
                &mut self.users
            }
            /// Returns `users` by value, consuming `self`.
            pub fn into_users(self,) -> ::std::vec::Vec<super::super::app::User> {
                self.users
            }
            /// Sets `users`.
            pub fn set_users(
                &mut self,
                __vitrina_value: ::std::vec::Vec<super::super::app::User>
            ) -> &mut Self {
                self.users = __vitrina_value;
                self
            }
            /// Sets `users` and returns `self`.
            #[must_use]
            pub fn with_users(
                mut self,
                __vitrina_value: ::std::vec::Vec<super::super::app::User>
            ) -> Self {
                self.users = __vitrina_value;
                self
            }
            /// Clears `users`.
            pub fn clear_users(&mut self,) -> &mut Self {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::truncate(
                    &mut self.users,
                    0
                );
                self
            }
            /// Updates `users` in place with `f`.
            pub fn update_users(
                &mut self,
                __vitrina_f: impl ::core::ops::FnOnce(
                    &mut ::std::vec::Vec<super::super::app::User>
                )
            ) -> &mut Self {
                __vitrina_f(&mut self.users);
                self
            }
            /// Clears `users` and returns `self`.
            #[must_use]
            pub fn without_users(mut self,) -> Self {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::truncate(
                    &mut self.users,
                    0
                );
                self
            }
            /// Takes `users` out, leaving its default value.
            pub fn take_users(&mut self,) -> ::std::vec::Vec<super::super::app::User> {
                ::core::mem::take(&mut self.users)
            }
            /// Returns the number of items in `users`.
            pub fn users_len(&self,) -> ::core::primitive::usize {
                <[
                    super::super::app::User
                ]> ::len(
                    < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::as_slice(
                        &self.users
                    )
                )
            }
            /// Returns whether `users` is empty.
            pub fn users_is_empty(&self,) -> ::core::primitive::bool {
                <[
                    super::super::app::User
                ]> ::is_empty(
                    < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::as_slice(
                        &self.users
                    )
                )
            }
            /// Returns the item of `users` at `index`, if any.
            pub fn users_at(
                &self,
                __vitrina_index: ::core::primitive::usize
            ) -> ::core::option::Option< &super::super::app::User> {
                <[
                    super::super::app::User
                ]> ::get(
                    < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::as_slice(
                        &self.users
                    ),
                    __vitrina_index
                )
            }
            /// Returns the item of `users` at `index`, mutably, if any.
            pub fn users_at_mut(
                &mut self,
                __vitrina_index: ::core::primitive::usize
            ) -> ::core::option::Option< &mut super::super::app::User> {
                <[
                    super::super::app::User
                ]> ::get_mut(
                    < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::as_mut_slice(
                        &mut self.users
                    ),
                    __vitrina_index
                )
            }
            /// Returns whether `users` contains `value`.
            pub fn users_contains<__VitrinaI>(
                &self,
                __vitrina_value: &__VitrinaI
            ) -> ::core::primitive::bool
            where
                ::std::vec::Vec<super::super::app::User> : ::vitrina::__private::SequenceContains<__VitrinaI> {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                    &self.users,
                    __vitrina_value,
                )
            }
            /// Returns an iterator over the items of `users`.
            pub fn users_iter(&self,) -> ::core::slice::Iter<'_, super::super::app::User> {
                <[
                    super::super::app::User
                ]> ::iter(
                    < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::as_slice(
                        &self.users
                    )
                )
            }
            /// Returns a mutable iterator over the items of `users`.
            pub fn users_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, super::super::app::User> {
                <[
                    super::super::app::User
                ]> ::iter_mut(
                    < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::as_mut_slice(
                        &mut self.users
                    )
                )
            }
            /// Appends `value` to `users`.
            pub fn users_push(&mut self, __vitrina_value: super::super::app::User) -> &mut Self {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::push(
                    &mut self.users,
                    __vitrina_value
                );
                self
            }
            /// Appends every item of `iter` to `users`.
            pub fn users_extend(
                &mut self,
                __vitrina_iter: impl ::core::iter::IntoIterator<Item = super::super::app::User>
            ) -> &mut Self {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::extend_from(
                    &mut self.users,
                    __vitrina_iter
                );
                self
            }
            /// Inserts `value` into `users` at `index`.
            pub fn users_insert(
                &mut self,
                __vitrina_index: ::core::primitive::usize,
                __vitrina_value: super::super::app::User
            ) -> &mut Self {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::insert(
                    &mut self.users,
                    __vitrina_index,
                    __vitrina_value
                );
                self
            }
            /// Removes and returns the item of `users` at `index`.
            pub fn users_remove(
                &mut self,
                __vitrina_index: ::core::primitive::usize
            ) -> super::super::app::User {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::remove(
                    &mut self.users,
                    __vitrina_index
                )
            }
            /// Removes and returns the last item of `users`, if any.
            pub fn users_pop(&mut self,) -> ::core::option::Option<super::super::app::User> {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::pop(
                    &mut self.users
                )
            }
            /// Keeps only the items of `users` for which `f` returns `true`.
            pub fn users_retain(
                &mut self,
                __vitrina_f: impl ::core::ops::FnMut(
                    &super::super::app::User
                ) -> ::core::primitive::bool
            ) -> &mut Self {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::retain(
                    &mut self.users,
                    __vitrina_f
                );
                self
            }
            /// Shortens `users` to at most `len` items.
            pub fn users_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
                < ::std::vec::Vec<super::super::app::User> as ::vitrina::Sequence> ::truncate(
                    &mut self.users,
                    __vitrina_len
                );
                self
            }
            /// Returns `first` as an `Option` of a reference.
            pub const fn first(&self,) -> ::core::option::Option< &super::super::app::User> {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                ::core::option::Option::as_ref(&self.first)
            }
            /// Returns `first` as an `Option` of a mutable reference.
            pub const fn first_mut(
                &mut self,
            ) -> ::core::option::Option< &mut super::super::app::User> {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                ::core::option::Option::as_mut(&mut self.first)
            }
            /// Returns `first` as an `Option` of a reference.
            pub const fn first_ref(&self,) -> ::core::option::Option< &super::super::app::User> {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                ::core::option::Option::as_ref(&self.first)
            }
            /// Returns `first` as an `Option` of a mutable reference.
            pub const fn first_ref_mut(
                &mut self,
            ) -> ::core::option::Option< &mut super::super::app::User> {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                ::core::option::Option::as_mut(&mut self.first)
            }
            /// Returns `first` by value, consuming `self`.
            pub fn into_first(self,) -> ::core::option::Option<super::super::app::User> {
                self.first
            }
            /// Sets `first`.
            pub fn set_first(&mut self, __vitrina_value: super::super::app::User) -> &mut Self {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                self.first = ::core::option::Option::Some(__vitrina_value);
                self
            }
            /// Sets `first` and returns `self`.
            #[must_use]
            pub fn with_first(mut self, __vitrina_value: super::super::app::User) -> Self {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                self.first = ::core::option::Option::Some(__vitrina_value);
                self
            }
            /// Clears `first`.
            pub fn clear_first(&mut self,) -> &mut Self {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                self.first = ::core::option::Option::None;
                self
            }
            /// Updates `first` in place with `f`.
            pub fn update_first(
                &mut self,
                __vitrina_f: impl ::core::ops::FnOnce(
                    &mut ::core::option::Option<super::super::app::User>
                )
            ) -> &mut Self {
                __vitrina_f(&mut self.first);
                self
            }
            /// Sets `first` to `value` (or `None` to clear it).
            pub fn maybe_set_first(
                &mut self,
                __vitrina_value: ::core::option::Option<super::super::app::User>
            ) -> &mut Self {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                self.first = __vitrina_value;
                self
            }
            /// Sets `first` to `value` (or `None` to clear it) and returns `self`.
            #[must_use]
            pub fn maybe_with_first(
                mut self,
                __vitrina_value: ::core::option::Option<super::super::app::User>
            ) -> Self {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                self.first = __vitrina_value;
                self
            }
            /// Clears `first` and returns `self`.
            #[must_use]
            pub fn without_first(mut self,) -> Self {
                ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::super::app::User> >();
                self.first = ::core::option::Option::None;
                self
            }
            /// Takes `first` out, leaving its default value.
            pub fn take_first(&mut self,) -> ::core::option::Option<super::super::app::User> {
                ::core::mem::take(&mut self.first)
            }
        }
        impl ::vitrina::Viewable for There {
            type View<'a> = &'a Self where Self: 'a;
            type Ref<'a> = &'a Self where Self: 'a;
            fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
                self
            }
            fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
                self
            }
        }
        impl ::vitrina::ViewableMut for There {
            type ViewMut<'a> = &'a mut Self where Self: 'a;
            type RefMut<'a> = &'a mut Self where Self: 'a;
            fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
                self
            }
            fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
                self
            }
        }
        impl ::vitrina::ConstViewable for There {
            type Viewer = ::vitrina::RefViewer<Self> ;
            const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
        }
        impl ::vitrina::ConstViewableMut for There {
            type ViewerMut = ::vitrina::RefMutViewer<Self> ;
            const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
        }
        impl ::vitrina::ConstOptionViewable for There {
            type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
            const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
        }
        impl ::vitrina::ConstOptionViewableMut for There {
            type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
            const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
        }
        impl super::super::Typename for super::super::app::inner::There {
            fn typename(&self) -> &'static ::core::primitive::str {
                "There"
            }
        }
        impl super::super::app::Listing for super::super::app::inner::There {
            fn users(&self) -> &[super::super::app::User] {
                ::std::vec::Vec::as_slice(&self.users)
            }
            fn first(&self) -> ::core::option::Option< &super::super::app::User> {
                ::core::option::Option::as_ref(&self.first)
            }
        }
        impl super::super::app::ListingExt for super::super::app::inner::There {
            const TYPENAME: &'static ::core::primitive::str = "There";
            type Value = super::super::app::ListingValue;
            fn into_value(self) -> super::super::app::ListingValue {
                super::super::app::ListingValue::There(self)
            }
        }
    }
}
