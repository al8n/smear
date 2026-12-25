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
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct User {
        #[serde(rename = "userID")]
        user_id: ::packvec::Utf8Bytes,
        name: ::core::option::Option< ::packvec::Utf8Bytes> ,
    }
    impl User {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_user_id: ::packvec::Utf8Bytes) -> Self {
            Self { user_id: __vitrina_user_id, name: ::core::option::Option::None, }
        }
        /// Creates a new `User`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(user_id: ::packvec::Utf8Bytes) -> Self {
            Self::__vitrina_ctor_0(user_id)
        }
        /// Returns the pinned view of `user_id`.
        pub fn user_id(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.user_id)
        }
        /// Returns a mutable reference to `user_id`.
        pub const fn user_id_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.user_id
        }
        /// Returns a reference to `user_id`.
        pub const fn user_id_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.user_id
        }
        /// Returns a mutable reference to `user_id`.
        pub const fn user_id_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.user_id
        }
        /// Returns `user_id` by value, consuming `self`.
        pub fn into_user_id(self,) -> ::packvec::Utf8Bytes {
            self.user_id
        }
        /// Sets `user_id`.
        pub fn set_user_id(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.user_id = __vitrina_value;
            self
        }
        /// Sets `user_id` and returns `self`.
        #[must_use]
        pub fn with_user_id(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.user_id = __vitrina_value;
            self
        }
        /// Clears `user_id`.
        pub fn clear_user_id(&mut self,) -> &mut Self {
            self.user_id = ::core::default::Default::default();
            self
        }
        /// Updates `user_id` in place with `f`.
        pub fn update_user_id(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.user_id);
            self
        }
        /// Clears `user_id` and returns `self`.
        #[must_use]
        pub fn without_user_id(mut self,) -> Self {
            self.user_id = ::core::default::Default::default();
            self
        }
        /// Takes `user_id` out, leaving its default value.
        pub fn take_user_id(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.user_id)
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
    pub trait Node: super::Typename {
        fn key(&self) -> & ::core::primitive::str;
    }
    /// What every object that implements `Node` has and no trait object can carry.
    pub trait NodeExt: super::app::Node {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// A value of any object type that implements `Node`.
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[allow(clippy::large_enum_variant)]
    #[serde(tag = "__typename")]
    pub enum NodeValue { Tag(super::app::Tag), }
    #[allow(clippy::large_enum_variant)]
    impl NodeValue {
        /// Returns whether `self` is `Tag`.
        pub const fn is_tag(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `Tag`, panicking on any other variant.
        pub fn unwrap_tag(self,) -> super::app::Tag {
            match self {
                Self::Tag(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `Tag`, panicking on any other variant.
        pub const fn unwrap_tag_ref(&self,) -> &super::app::Tag {
            match *self {
                Self::Tag(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `Tag`, panicking on any other variant.
        pub const fn unwrap_tag_mut(&mut self,) -> &mut super::app::Tag {
            match *self {
                Self::Tag(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `Tag`, or `Err(self)` on any other variant.
        pub fn try_unwrap_tag(self,) -> ::core::result::Result<super::app::Tag, Self> {
            match self {
                Self::Tag(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `Tag`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_tag_ref(&self,) -> ::core::result::Result< &super::app::Tag, &Self> {
            match *self {
                Self::Tag(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `Tag`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_tag_mut(&mut self,) -> ::core::result::Result< &mut super::app::Tag, &mut Self> {
            match *self {
                Self::Tag(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for NodeValue {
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
    impl ::vitrina::ViewableMut for NodeValue {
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
    impl ::vitrina::ConstViewable for NodeValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for NodeValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for NodeValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for NodeValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::NodeValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::NodeValue::Tag(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Node for super::app::NodeValue {
        fn key(&self) -> & ::core::primitive::str {
            match self {
                super::app::NodeValue::Tag(__value) => super::app::Node::key(__value),
            }
        }
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Tag {
        key: ::packvec::Utf8Bytes,
    }
    impl Tag {
        /// Creates a new `Tag`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(key: ::packvec::Utf8Bytes) -> Self {
            Self { key, }
        }
        /// Returns the pinned view of `key`.
        pub fn key(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.key)
        }
        /// Returns a mutable reference to `key`.
        pub const fn key_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.key
        }
        /// Returns a reference to `key`.
        pub const fn key_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.key
        }
        /// Returns a mutable reference to `key`.
        pub const fn key_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.key
        }
        /// Returns `key` by value, consuming `self`.
        pub fn into_key(self,) -> ::packvec::Utf8Bytes {
            self.key
        }
        /// Sets `key`.
        pub fn set_key(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.key = __vitrina_value;
            self
        }
        /// Sets `key` and returns `self`.
        #[must_use]
        pub fn with_key(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.key = __vitrina_value;
            self
        }
        /// Clears `key`.
        pub fn clear_key(&mut self,) -> &mut Self {
            self.key = ::core::default::Default::default();
            self
        }
        /// Updates `key` in place with `f`.
        pub fn update_key(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.key);
            self
        }
        /// Clears `key` and returns `self`.
        #[must_use]
        pub fn without_key(mut self,) -> Self {
            self.key = ::core::default::Default::default();
            self
        }
        /// Takes `key` out, leaving its default value.
        pub fn take_key(&mut self,) -> ::packvec::Utf8Bytes { ::core::mem::take(&mut self.key) }
    }
    impl ::vitrina::Viewable for Tag {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Tag {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Tag {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Tag {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Tag {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Tag {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::Tag {
        fn typename(&self) -> &'static ::core::primitive::str {
            "Tag"
        }
    }
    impl super::app::Node for super::app::Tag {
        fn key(&self) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.key)
        }
    }
    impl super::app::NodeExt for super::app::Tag {
        const TYPENAME: &'static ::core::primitive::str = "Tag";
        type Value = super::app::NodeValue;
        fn into_value(self) -> super::app::NodeValue {
            super::app::NodeValue::Tag(self)
        }
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Repo {
        stars: ::core::primitive::i32,
        note: ::core::option::Option< ::core::primitive::i32> ,
    }
    impl Repo {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0_0() -> ::core::primitive::i32 {
            0i32
        }
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0_1() -> ::core::option::Option< ::core::primitive::i32> {
            ::core::option::Option::Some(1i32)
        }
        /// Creates a new `Repo`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `stars` is not `const`.
        #[allow(clippy::new_without_default)]
        pub fn new() -> Self {
            Self { stars: Self::__vitrina_ctor_0_0(), note: Self::__vitrina_ctor_0_1(), }
        }
        /// Returns a copy of `stars`.
        pub const fn stars(&self,) -> ::core::primitive::i32 {
            self.stars
        }
        /// Returns a mutable reference to `stars`.
        pub const fn stars_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.stars
        }
        /// Returns a reference to `stars`.
        pub const fn stars_ref(&self,) -> & ::core::primitive::i32 {
            &self.stars
        }
        /// Returns a mutable reference to `stars`.
        pub const fn stars_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.stars
        }
        /// Returns `stars` by value, consuming `self`.
        pub fn into_stars(self,) -> ::core::primitive::i32 {
            self.stars
        }
        /// Sets `stars`.
        pub const fn set_stars(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.stars = __vitrina_value;
            self
        }
        /// Sets `stars` and returns `self`.
        #[must_use]
        pub const fn with_stars(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.stars = __vitrina_value;
            self
        }
        /// Clears `stars`.
        pub fn clear_stars(&mut self,) -> &mut Self {
            self.stars = ::core::default::Default::default();
            self
        }
        /// Updates `stars` in place with `f`.
        pub fn update_stars(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.stars);
            self
        }
        /// Clears `stars` and returns `self`.
        #[must_use]
        pub fn without_stars(mut self,) -> Self {
            self.stars = ::core::default::Default::default();
            self
        }
        /// Takes `stars` out, leaving its default value.
        pub fn take_stars(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.stars)
        }
        /// Returns a copy of `note`.
        pub const fn note(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.note
        }
        /// Returns `note` as an `Option` of a mutable reference.
        pub const fn note_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.note)
        }
        /// Returns `note` as an `Option` of a reference.
        pub const fn note_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.note)
        }
        /// Returns `note` as an `Option` of a mutable reference.
        pub const fn note_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.note)
        }
        /// Returns `note` by value, consuming `self`.
        pub fn into_note(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.note
        }
        /// Sets `note`.
        pub const fn set_note(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.note = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `note` and returns `self`.
        #[must_use]
        pub const fn with_note(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.note = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `note`.
        pub const fn clear_note(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.note = ::core::option::Option::None;
            self
        }
        /// Updates `note` in place with `f`.
        pub fn update_note(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.note);
            self
        }
        /// Sets `note` to `value` (or `None` to clear it).
        pub const fn maybe_set_note(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.note = __vitrina_value;
            self
        }
        /// Sets `note` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_note(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.note = __vitrina_value;
            self
        }
        /// Clears `note` and returns `self`.
        #[must_use]
        pub const fn without_note(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.note = ::core::option::Option::None;
            self
        }
        /// Takes `note` out, leaving its default value.
        pub fn take_note(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.note)
        }
    }
    impl ::vitrina::Viewable for Repo {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Repo {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Repo {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Repo {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Repo {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Repo {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Scores {
        scores: ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> ,
    }
    impl Scores {
        /// Creates a new `Scores`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            scores: ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32>
        ) -> Self {
            Self { scores, }
        }
        /// Returns a reference to `scores`.
        pub const fn scores(&self,) -> & ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> {
            &self.scores
        }
        /// Returns a mutable reference to `scores`.
        pub const fn scores_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> {
            &mut self.scores
        }
        /// Returns a reference to `scores`.
        pub const fn scores_ref(&self,) -> & ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> {
            &self.scores
        }
        /// Returns a mutable reference to `scores`.
        pub const fn scores_ref_mut(
            &mut self,
        ) -> &mut ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> {
            &mut self.scores
        }
        /// Returns `scores` by value, consuming `self`.
        pub fn into_scores(self,) -> ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> {
            self.scores
        }
        /// Sets `scores`.
        pub fn set_scores(
            &mut self,
            __vitrina_value: ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32>
        ) -> &mut Self {
            self.scores = __vitrina_value;
            self
        }
        /// Sets `scores` and returns `self`.
        #[must_use]
        pub fn with_scores(
            mut self,
            __vitrina_value: ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32>
        ) -> Self {
            self.scores = __vitrina_value;
            self
        }
        /// Clears `scores`.
        pub fn clear_scores(&mut self,) -> &mut Self {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::Mapping> ::clear(
                &mut self.scores
            );
            self
        }
        /// Updates `scores` in place with `f`.
        pub fn update_scores(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.scores);
            self
        }
        /// Clears `scores` and returns `self`.
        #[must_use]
        pub fn without_scores(mut self,) -> Self {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::Mapping> ::clear(
                &mut self.scores
            );
            self
        }
        /// Takes `scores` out, leaving its default value.
        pub fn take_scores(&mut self,) -> ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.scores
            )
        }
        /// Returns the number of entries in `scores`.
        pub fn scores_len(&self,) -> ::core::primitive::usize {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::Mapping> ::len(
                &self.scores
            )
        }
        /// Returns whether `scores` has no entry.
        pub fn scores_is_empty(&self,) -> ::core::primitive::bool {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::Mapping> ::is_empty(
                &self.scores
            )
        }
        /// Returns the value under `key` in `scores`, if any.
        pub fn scores_get<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > >
        where
            ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.scores,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `scores`, mutably, if any.
        pub fn scores_get_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > >
        where
            ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
                &mut self.scores,
                __vitrina_key
            )
        }
        /// Returns whether `scores` has an entry under `key`.
        pub fn scores_contains_key<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.scores,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `scores`, and returns the value it replaces, if any.
        pub fn scores_insert(
            &mut self,
            __vitrina_key: ::vitrina::Key< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > ,
            __vitrina_value: ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> >
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > >
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Key< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::Mapping> ::insert(
                &mut self.scores,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts every entry of `iter` into `scores`.
        pub fn scores_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > ,
                ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> >
            )>
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Key< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::Mapping> ::extend_from(
                &mut self.scores,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `scores`, and returns its value, if any.
        pub fn scores_remove<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > >
        where
            ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.scores,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `scores` for which `f` returns `true`.
        pub fn scores_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > ,
                &mut ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Key< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value< ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> > > {
            < ::std::collections::HashMap< ::core::primitive::i32, ::core::primitive::i32> as ::vitrina::Mapping> ::retain(
                &mut self.scores,
                __vitrina_f
            );
            self
        }
    }
    impl ::vitrina::Viewable for Scores {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Scores {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Scores {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Scores {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Scores {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Scores {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[allow(clippy::large_enum_variant)]
    #[serde(tag = "__typename")]
    pub enum Hit { User(super::app::User), Repo(super::app::Repo), }
    #[allow(clippy::large_enum_variant)]
    impl Hit {
        /// Returns whether `self` is `User`.
        pub const fn is_user(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::User(..))
        }
        /// Returns the payload of `User`, panicking on any other variant.
        pub fn unwrap_user(self,) -> super::app::User {
            match self {
                Self::User(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `User`, panicking on any other variant.
        pub const fn unwrap_user_ref(&self,) -> &super::app::User {
            match *self {
                Self::User(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `User`, panicking on any other variant.
        pub const fn unwrap_user_mut(&mut self,) -> &mut super::app::User {
            match *self {
                Self::User(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `User`, or `Err(self)` on any other variant.
        pub fn try_unwrap_user(self,) -> ::core::result::Result<super::app::User, Self> {
            match self {
                Self::User(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `User`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_user_ref(&self,) -> ::core::result::Result< &super::app::User, &Self> {
            match *self {
                Self::User(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `User`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_user_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::User, &mut Self> {
            match *self {
                Self::User(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `Repo`.
        pub const fn is_repo(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Repo(..))
        }
        /// Returns the payload of `Repo`, panicking on any other variant.
        pub fn unwrap_repo(self,) -> super::app::Repo {
            match self {
                Self::Repo(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Repo`, panicking on any other variant.
        pub const fn unwrap_repo_ref(&self,) -> &super::app::Repo {
            match *self {
                Self::Repo(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Repo`, panicking on any other variant.
        pub const fn unwrap_repo_mut(&mut self,) -> &mut super::app::Repo {
            match *self {
                Self::Repo(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Repo`, or `Err(self)` on any other variant.
        pub fn try_unwrap_repo(self,) -> ::core::result::Result<super::app::Repo, Self> {
            match self {
                Self::Repo(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Repo`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_repo_ref(&self,) -> ::core::result::Result< &super::app::Repo, &Self> {
            match *self {
                Self::Repo(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Repo`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_repo_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Repo, &mut Self> {
            match *self {
                Self::Repo(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::User(..) => "unexpected variant `User`",
                Self::Repo(..) => "unexpected variant `Repo`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for Hit {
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
    impl ::vitrina::ViewableMut for Hit {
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
    impl ::vitrina::ConstViewable for Hit {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for Hit {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for Hit {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for Hit {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, ::serde::Serialize, ::serde::Deserialize)]
    pub enum Color {
        #[serde(rename = "IN_PROGRESS")]
        InProgress,
        #[serde(rename = "DONE")]
        Done,
    }
    impl Color {
        /// Returns whether `self` is `InProgress`.
        pub const fn is_in_progress(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::InProgress)
        }
        /// Returns whether `self` is `Done`.
        pub const fn is_done(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Done)
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            match *self {
                Self::InProgress => "IN_PROGRESS",
                Self::Done => "DONE",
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
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Opts {
        #[serde(default = "super::app::Opts::__default_limit")]
        limit: ::core::primitive::i32,
        after: ::core::option::Option< ::packvec::Utf8Bytes> ,
    }
    impl Opts {
        /// Returns the default value of `limit`.
        const fn __default_limit() -> ::core::primitive::i32 {
            10i32
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { limit: Self::__default_limit(), after: ::core::option::Option::None, }
        }
        /// Creates a new `Opts`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns a copy of `limit`.
        pub const fn limit(&self,) -> ::core::primitive::i32 {
            self.limit
        }
        /// Returns a mutable reference to `limit`.
        pub const fn limit_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.limit
        }
        /// Returns a reference to `limit`.
        pub const fn limit_ref(&self,) -> & ::core::primitive::i32 {
            &self.limit
        }
        /// Returns a mutable reference to `limit`.
        pub const fn limit_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.limit
        }
        /// Returns `limit` by value, consuming `self`.
        pub fn into_limit(self,) -> ::core::primitive::i32 {
            self.limit
        }
        /// Sets `limit`.
        pub const fn set_limit(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.limit = __vitrina_value;
            self
        }
        /// Sets `limit` and returns `self`.
        #[must_use]
        pub const fn with_limit(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.limit = __vitrina_value;
            self
        }
        /// Clears `limit`.
        pub fn clear_limit(&mut self,) -> &mut Self {
            self.limit = ::core::default::Default::default();
            self
        }
        /// Updates `limit` in place with `f`.
        pub fn update_limit(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.limit);
            self
        }
        /// Clears `limit` and returns `self`.
        #[must_use]
        pub fn without_limit(mut self,) -> Self {
            self.limit = ::core::default::Default::default();
            self
        }
        /// Takes `limit` out, leaving its default value.
        pub fn take_limit(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.limit)
        }
        /// Returns the pinned view of `after`.
        #[allow(clippy::unnecessary_unwrap)]
        pub fn after(&self,) -> ::core::option::Option< & ::core::primitive::str> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            if ::core::option::Option::is_some(&self.after) {
                ::core::option::Option::Some(
                    < ::packvec::Utf8Bytes> ::as_str(
                        ::core::option::Option::unwrap(::core::option::Option::as_ref(&self.after))
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `after` as an `Option` of a mutable reference.
        pub const fn after_mut(&mut self,) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.after)
        }
        /// Returns `after` as an `Option` of a reference.
        pub const fn after_ref(&self,) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_ref(&self.after)
        }
        /// Returns `after` as an `Option` of a mutable reference.
        pub const fn after_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(&mut self.after)
        }
        /// Returns `after` by value, consuming `self`.
        pub fn into_after(self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            self.after
        }
        /// Sets `after`.
        pub fn set_after(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `after` and returns `self`.
        #[must_use]
        pub fn with_after(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `after`.
        pub fn clear_after(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = ::core::option::Option::None;
            self
        }
        /// Updates `after` in place with `f`.
        pub fn update_after(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.after);
            self
        }
        /// Sets `after` to `value` (or `None` to clear it).
        pub fn maybe_set_after(
            &mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = __vitrina_value;
            self
        }
        /// Sets `after` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_after(
            mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = __vitrina_value;
            self
        }
        /// Clears `after` and returns `self`.
        #[must_use]
        pub fn without_after(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            self.after = ::core::option::Option::None;
            self
        }
        /// Takes `after` out, leaving its default value.
        pub fn take_after(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.after)
        }
    }
    impl ::vitrina::Viewable for Opts {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Opts {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Opts {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Opts {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Opts {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Opts {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Taken {
        #[serde(default = "super::app::Taken::__default_limit")]
        limit: ::core::option::Option< ::core::primitive::i32> ,
        default_limit: ::core::option::Option< ::core::primitive::i32> ,
    }
    impl Taken {
        /// Returns the default value of `limit`.
        const fn __default_limit() -> ::core::option::Option< ::core::primitive::i32> {
            ::core::option::Option::Some(10i32)
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { limit: Self::__default_limit(), default_limit: ::core::option::Option::None, }
        }
        /// Creates a new `Taken`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns a copy of `limit`.
        pub const fn limit(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.limit
        }
        /// Returns `limit` as an `Option` of a mutable reference.
        pub const fn limit_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.limit)
        }
        /// Returns `limit` as an `Option` of a reference.
        pub const fn limit_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.limit)
        }
        /// Returns `limit` as an `Option` of a mutable reference.
        pub const fn limit_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.limit)
        }
        /// Returns `limit` by value, consuming `self`.
        pub fn into_limit(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.limit
        }
        /// Sets `limit`.
        pub const fn set_limit(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `limit` and returns `self`.
        #[must_use]
        pub const fn with_limit(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `limit`.
        pub const fn clear_limit(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = ::core::option::Option::None;
            self
        }
        /// Updates `limit` in place with `f`.
        pub fn update_limit(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.limit);
            self
        }
        /// Sets `limit` to `value` (or `None` to clear it).
        pub const fn maybe_set_limit(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = __vitrina_value;
            self
        }
        /// Sets `limit` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_limit(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = __vitrina_value;
            self
        }
        /// Clears `limit` and returns `self`.
        #[must_use]
        pub const fn without_limit(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.limit = ::core::option::Option::None;
            self
        }
        /// Takes `limit` out, leaving its default value.
        pub fn take_limit(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.limit)
        }
        /// Returns a copy of `default_limit`.
        pub const fn default_limit(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.default_limit
        }
        /// Returns `default_limit` as an `Option` of a mutable reference.
        pub const fn default_limit_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.default_limit)
        }
        /// Returns `default_limit` as an `Option` of a reference.
        pub const fn default_limit_ref(
            &self,
        ) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.default_limit)
        }
        /// Returns `default_limit` as an `Option` of a mutable reference.
        pub const fn default_limit_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.default_limit)
        }
        /// Returns `default_limit` by value, consuming `self`.
        pub fn into_default_limit(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.default_limit
        }
        /// Sets `default_limit`.
        pub const fn set_default_limit(
            &mut self,
            __vitrina_value: ::core::primitive::i32
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.default_limit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `default_limit` and returns `self`.
        #[must_use]
        pub const fn with_default_limit(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.default_limit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `default_limit`.
        pub const fn clear_default_limit(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.default_limit = ::core::option::Option::None;
            self
        }
        /// Updates `default_limit` in place with `f`.
        pub fn update_default_limit(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.default_limit);
            self
        }
        /// Sets `default_limit` to `value` (or `None` to clear it).
        pub const fn maybe_set_default_limit(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.default_limit = __vitrina_value;
            self
        }
        /// Sets `default_limit` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_default_limit(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.default_limit = __vitrina_value;
            self
        }
        /// Clears `default_limit` and returns `self`.
        #[must_use]
        pub const fn without_default_limit(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.default_limit = ::core::option::Option::None;
            self
        }
        /// Takes `default_limit` out, leaving its default value.
        pub fn take_default_limit(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.default_limit)
        }
    }
    impl ::vitrina::Viewable for Taken {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Taken {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Taken {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Taken {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Taken {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Taken {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Patch {
        #[serde(default, skip_serializing_if = "::vitrina::Presence::is_absent")]
        bio: ::vitrina::Presence< ::packvec::Utf8Bytes> ,
    }
    impl Patch {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { bio: ::vitrina::Presence::Absent, }
        }
        /// Creates a new `Patch`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns the pinned view of `bio`.
        pub fn bio(&self,) -> ::vitrina::Presence< & ::core::primitive::str> {
            ::vitrina::Presence::as_deref(&self.bio)
        }
        /// Returns the pinned mutable view of `bio`.
        pub const fn bio_mut(&mut self,) -> ::vitrina::Presence< &mut ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_mut(&mut self.bio)
        }
        /// Returns the pinned view of `bio`.
        pub const fn bio_ref(&self,) -> ::vitrina::Presence< & ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_ref(&self.bio)
        }
        /// Returns the pinned mutable view of `bio`.
        pub const fn bio_ref_mut(&mut self,) -> ::vitrina::Presence< &mut ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_mut(&mut self.bio)
        }
        /// Returns `bio` by value, consuming `self`.
        pub fn into_bio(self,) -> ::vitrina::Presence< ::packvec::Utf8Bytes> {
            self.bio
        }
        /// Sets `bio`.
        pub fn set_bio(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.bio = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `bio` to `value`: absent, null or a value.
        pub fn maybe_set_bio(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.bio = __vitrina_value;
            self
        }
        /// Sets `bio` and returns `self`.
        #[must_use]
        pub fn with_bio(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.bio = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `bio` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_bio(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::packvec::Utf8Bytes>
        ) -> Self {
            self.bio = __vitrina_value;
            self
        }
        /// Leaves `bio` out: absent, not null.
        pub fn clear_bio(&mut self,) -> &mut Self {
            self.bio = ::core::default::Default::default();
            self
        }
        /// Updates `bio` in place with `f`.
        pub fn update_bio(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::vitrina::Presence< ::packvec::Utf8Bytes>)
        ) -> &mut Self {
            __vitrina_f(&mut self.bio);
            self
        }
        /// Leaves `bio` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_bio(mut self,) -> Self {
            self.bio = ::core::default::Default::default();
            self
        }
        /// Takes `bio` out and leaves it absent.
        pub fn take_bio(&mut self,) -> ::vitrina::Presence< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.bio)
        }
    }
    impl ::vitrina::Viewable for Patch {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Patch {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Patch {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Patch {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Patch {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Patch {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[allow(clippy::large_enum_variant)]
    pub enum Pick {
        #[serde(rename = "id")]
        Id(::packvec::Utf8Bytes),
        #[serde(rename = "byName")]
        ByName(::packvec::Utf8Bytes),
    }
    #[allow(clippy::large_enum_variant)]
    impl Pick {
        /// Returns whether `self` is `Id`.
        pub const fn is_id(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Id(..))
        }
        /// Returns the payload of `Id`, panicking on any other variant.
        pub fn unwrap_id(self,) -> ::packvec::Utf8Bytes {
            match self {
                Self::Id(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `Id`, panicking on any other variant.
        pub const fn unwrap_id_ref(&self,) -> & ::packvec::Utf8Bytes {
            match *self {
                Self::Id(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `Id`, panicking on any other variant.
        pub const fn unwrap_id_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            match *self {
                Self::Id(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `Id`, or `Err(self)` on any other variant.
        pub fn try_unwrap_id(self,) -> ::core::result::Result< ::packvec::Utf8Bytes, Self> {
            match self {
                Self::Id(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `Id`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_id_ref(&self,) -> ::core::result::Result< & ::packvec::Utf8Bytes, &Self> {
            match *self {
                Self::Id(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `Id`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_id_mut(
            &mut self,
        ) -> ::core::result::Result< &mut ::packvec::Utf8Bytes, &mut Self> {
            match *self {
                Self::Id(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns whether `self` is `ByName`.
        pub const fn is_by_name(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::ByName(..))
        }
        /// Returns the payload of `ByName`, panicking on any other variant.
        pub fn unwrap_by_name(self,) -> ::packvec::Utf8Bytes {
            match self {
                Self::ByName(__vitrina_value) => __vitrina_value,
                ref __vitrina_other => ::core::panic!(
                    "{}",
                    Self::__vitrina_variant_name(__vitrina_other)
                ),
            }
        }
        /// Returns a reference to the payload of `ByName`, panicking on any other variant.
        pub const fn unwrap_by_name_ref(&self,) -> & ::packvec::Utf8Bytes {
            match *self {
                Self::ByName(ref __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns a mutable reference to the payload of `ByName`, panicking on any other variant.
        pub const fn unwrap_by_name_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            match *self {
                Self::ByName(ref mut __vitrina_value) => __vitrina_value,
                _ => ::core::panic!("{}", Self::__vitrina_variant_name(self)),
            }
        }
        /// Returns the payload of `ByName`, or `Err(self)` on any other variant.
        pub fn try_unwrap_by_name(self,) -> ::core::result::Result< ::packvec::Utf8Bytes, Self> {
            match self {
                Self::ByName(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                __vitrina_other => ::core::result::Result::Err(__vitrina_other),
            }
        }
        /// Returns a reference to the payload of `ByName`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_by_name_ref(
            &self,
        ) -> ::core::result::Result< & ::packvec::Utf8Bytes, &Self> {
            match *self {
                Self::ByName(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        /// Returns a mutable reference to the payload of `ByName`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_by_name_mut(
            &mut self,
        ) -> ::core::result::Result< &mut ::packvec::Utf8Bytes, &mut Self> {
            match *self {
                Self::ByName(
                    ref mut __vitrina_value
                ) => ::core::result::Result::Ok(__vitrina_value),
                _ => ::core::result::Result::Err(self),
            }
        }
        const fn __vitrina_variant_name(&self) -> &'static ::core::primitive::str {
            match *self {
                Self::Id(..) => "unexpected variant `Id`",
                Self::ByName(..) => "unexpected variant `ByName`",
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for Pick {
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
    impl ::vitrina::ViewableMut for Pick {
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
    impl ::vitrina::ConstViewable for Pick {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for Pick {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for Pick {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for Pick {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(serialize = "T: ::serde::Serialize", deserialize = "T: ::serde::Deserialize<'de>"))]
    pub struct Range<T = ::core::option::Option< ::core::primitive::i32> > {
        #[serde(deserialize_with = "::serde::Deserialize::deserialize")]
        max: T,
        min: T,
        #[serde(skip)]
        __phantom: ::core::marker::PhantomData<fn() ->(T,)> ,
    }
    impl<T> Range<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_max: T,
            __vitrina_min: T
        ) -> Self where T: ::core::marker::Sized {
            Self {
                max: __vitrina_max,
                min: __vitrina_min,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Range`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// `max`: its default in the schema is `10`.
        pub const fn new(max: T, min: T) -> Self where T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(max, min)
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
        /// Returns a reference to `min`.
        pub const fn min(&self,) -> &T {
            &self.min
        }
        /// Returns a mutable reference to `min`.
        pub const fn min_mut(&mut self,) -> &mut T {
            &mut self.min
        }
        /// Returns a reference to `min`.
        pub const fn min_ref(&self,) -> &T {
            &self.min
        }
        /// Returns a mutable reference to `min`.
        pub const fn min_ref_mut(&mut self,) -> &mut T {
            &mut self.min
        }
        /// Returns `min` by value, consuming `self`.
        pub fn into_min(self,) -> T where T: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.min
        }
        /// Sets `min`.
        pub fn set_min(&mut self, __vitrina_value: T) -> &mut Self where T: ::core::marker::Sized {
            self.min = __vitrina_value;
            self
        }
        /// Sets `min` and returns `self`.
        #[must_use]
        pub fn with_min(mut self, __vitrina_value: T) -> Self
        where
            T: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.min = __vitrina_value;
            self
        }
        /// Clears `min`.
        pub fn clear_min(&mut self,) -> &mut Self where T: ::core::default::Default {
            self.min = ::core::default::Default::default();
            self
        }
        /// Updates `min` in place with `f`.
        pub fn update_min(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut T)) -> &mut Self {
            __vitrina_f(&mut self.min);
            self
        }
        /// Clears `min` and returns `self`.
        #[must_use]
        pub fn without_min(mut self,) -> Self
        where
            T: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.min = ::core::default::Default::default();
            self
        }
        /// Takes `min` out, leaving its default value.
        pub fn take_min(&mut self,) -> T where T: ::core::default::Default {
            ::core::mem::take(&mut self.min)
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
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(serialize = "T: ::serde::Serialize", deserialize = "T: ::serde::Deserialize<'de>"))]
    pub struct Listed<T = ::core::option::Option< ::core::primitive::i32> > {
        #[serde(deserialize_with = "::serde::Deserialize::deserialize")]
        l: ::core::option::Option< ::std::vec::Vec<T> > ,
        #[serde(skip)]
        __phantom: ::core::marker::PhantomData<fn() ->(T,)> ,
    }
    impl<T> Listed<T> {
        /// Returns the default value of `l`.
        fn __default_l() -> ::core::option::Option< ::std::vec::Vec<T> > {
            ::core::option::Option::None
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        fn __vitrina_ctor_0() -> Self {
            Self { l: Self::__default_l(), __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Listed`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `l` is not `const`.
        #[allow(clippy::new_without_default)]
        pub fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns the pinned view of `l`.
        #[allow(clippy::unnecessary_unwrap)]
        pub const fn l(&self,) -> ::core::option::Option< &[T]> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            if ::core::option::Option::is_some(&self.l) {
                ::core::option::Option::Some(
                    ::std::vec::Vec::as_slice(
                        ::core::option::Option::unwrap(::core::option::Option::as_ref(&self.l))
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `l` as an `Option` of a mutable reference.
        pub const fn l_mut(&mut self,) -> ::core::option::Option< &mut ::std::vec::Vec<T> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            ::core::option::Option::as_mut(&mut self.l)
        }
        /// Returns `l` as an `Option` of a reference.
        pub const fn l_ref(&self,) -> ::core::option::Option< & ::std::vec::Vec<T> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            ::core::option::Option::as_ref(&self.l)
        }
        /// Returns `l` as an `Option` of a mutable reference.
        pub const fn l_ref_mut(&mut self,) -> ::core::option::Option< &mut ::std::vec::Vec<T> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            ::core::option::Option::as_mut(&mut self.l)
        }
        /// Returns `l` by value, consuming `self`.
        pub fn into_l(
            self,
        ) -> ::core::option::Option< ::std::vec::Vec<T> > where Self: ::core::marker::Sized {
            self.l
        }
        /// Sets `l`.
        pub fn set_l(&mut self, __vitrina_value: ::std::vec::Vec<T>) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            self.l = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `l` and returns `self`.
        #[must_use]
        pub fn with_l(
            mut self,
            __vitrina_value: ::std::vec::Vec<T>
        ) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            self.l = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `l`.
        pub fn clear_l(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            self.l = ::core::option::Option::None;
            self
        }
        /// Updates `l` in place with `f`.
        pub fn update_l(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::std::vec::Vec<T> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.l);
            self
        }
        /// Sets `l` to `value` (or `None` to clear it).
        pub fn maybe_set_l(
            &mut self,
            __vitrina_value: ::core::option::Option< ::std::vec::Vec<T> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            self.l = __vitrina_value;
            self
        }
        /// Sets `l` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_l(
            mut self,
            __vitrina_value: ::core::option::Option< ::std::vec::Vec<T> >
        ) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            self.l = __vitrina_value;
            self
        }
        /// Clears `l` and returns `self`.
        #[must_use]
        pub fn without_l(mut self,) -> Self where Self: ::core::marker::Sized {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::vec::Vec<T> > >();
            self.l = ::core::option::Option::None;
            self
        }
        /// Takes `l` out, leaving its default value.
        pub fn take_l(
            &mut self,
        ) -> ::core::option::Option< ::std::vec::Vec<T> >
        where
            ::core::option::Option< ::std::vec::Vec<T> > : ::core::default::Default {
            ::core::mem::take(&mut self.l)
        }
    }
    impl<T> ::vitrina::Viewable for Listed<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T> ::vitrina::ViewableMut for Listed<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T> ::vitrina::ConstViewable for Listed<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T> ::vitrina::ConstViewableMut for Listed<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewable for Listed<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewableMut for Listed<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Both {
        #[serde(default = "super::app::Both::__default_n")]
        n: ::core::option::Option< ::core::primitive::i32> ,
    }
    impl Both {
        /// Returns the default value of `n`.
        fn __default_n() -> ::core::option::Option< ::core::primitive::i32> {
            ::core::option::Option::Some(7i32)
        }
        /// Creates a new `Both`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `n` is not `const`.
        #[allow(clippy::new_without_default)]
        pub fn new() -> Self {
            Self { n: Self::__default_n(), }
        }
        /// Returns a copy of `n`.
        pub const fn n(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.n
        }
        /// Returns `n` as an `Option` of a mutable reference.
        pub const fn n_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.n)
        }
        /// Returns `n` as an `Option` of a reference.
        pub const fn n_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.n)
        }
        /// Returns `n` as an `Option` of a mutable reference.
        pub const fn n_ref_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.n)
        }
        /// Returns `n` by value, consuming `self`.
        pub fn into_n(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.n
        }
        /// Sets `n`.
        pub const fn set_n(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.n = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `n` and returns `self`.
        #[must_use]
        pub const fn with_n(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.n = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `n`.
        pub const fn clear_n(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.n = ::core::option::Option::None;
            self
        }
        /// Updates `n` in place with `f`.
        pub fn update_n(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.n);
            self
        }
        /// Sets `n` to `value` (or `None` to clear it).
        pub const fn maybe_set_n(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.n = __vitrina_value;
            self
        }
        /// Sets `n` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_n(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.n = __vitrina_value;
            self
        }
        /// Clears `n` and returns `self`.
        #[must_use]
        pub const fn without_n(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.n = ::core::option::Option::None;
            self
        }
        /// Takes `n` out, leaving its default value.
        pub fn take_n(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.n)
        }
    }
    impl ::vitrina::Viewable for Both {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Both {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Both {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Both {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Both {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Both {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(serialize = "T: ::serde::Serialize", deserialize = "T: ::serde::Deserialize<'de>"))]
    pub struct Wrapped<T> {
        v: T,
        #[serde(skip)]
        __phantom: ::core::marker::PhantomData<fn() ->(T,)> ,
    }
    impl<T> Wrapped<T> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_v: T) -> Self where T: ::core::marker::Sized {
            Self { v: __vitrina_v, __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Wrapped`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(v: T) -> Self where T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(v)
        }
        /// Returns a reference to `v`.
        pub const fn v(&self,) -> &T {
            &self.v
        }
        /// Returns a mutable reference to `v`.
        pub const fn v_mut(&mut self,) -> &mut T {
            &mut self.v
        }
        /// Returns a reference to `v`.
        pub const fn v_ref(&self,) -> &T {
            &self.v
        }
        /// Returns a mutable reference to `v`.
        pub const fn v_ref_mut(&mut self,) -> &mut T {
            &mut self.v
        }
        /// Returns `v` by value, consuming `self`.
        pub fn into_v(self,) -> T where T: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.v
        }
        /// Sets `v`.
        pub fn set_v(&mut self, __vitrina_value: T) -> &mut Self where T: ::core::marker::Sized {
            self.v = __vitrina_value;
            self
        }
        /// Sets `v` and returns `self`.
        #[must_use]
        pub fn with_v(mut self, __vitrina_value: T) -> Self
        where
            T: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.v = __vitrina_value;
            self
        }
        /// Clears `v`.
        pub fn clear_v(&mut self,) -> &mut Self where T: ::core::default::Default {
            self.v = ::core::default::Default::default();
            self
        }
        /// Updates `v` in place with `f`.
        pub fn update_v(&mut self, __vitrina_f: impl ::core::ops::FnOnce(&mut T)) -> &mut Self {
            __vitrina_f(&mut self.v);
            self
        }
        /// Clears `v` and returns `self`.
        #[must_use]
        pub fn without_v(mut self,) -> Self
        where
            T: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.v = ::core::default::Default::default();
            self
        }
        /// Takes `v` out, leaving its default value.
        pub fn take_v(&mut self,) -> T where T: ::core::default::Default {
            ::core::mem::take(&mut self.v)
        }
    }
    impl<T> ::vitrina::Viewable for Wrapped<T> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<T> ::vitrina::ViewableMut for Wrapped<T> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<T> ::vitrina::ConstViewable for Wrapped<T> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T> ::vitrina::ConstViewableMut for Wrapped<T> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewable for Wrapped<T> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T> ::vitrina::ConstOptionViewableMut for Wrapped<T> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(serialize = "T: ::serde::Serialize, T::NonNull: ::serde::Serialize", deserialize = "T: ::serde::Deserialize<'de>, T::NonNull: ::serde::Deserialize<'de>"))]
    pub struct Page<T: ::vitrina::Nullness<super::Scope> > {
        first: T::NonNull,
        maybe: T,
        #[serde(skip)]
        __phantom: ::core::marker::PhantomData<fn() ->(T, T::NonNull)> ,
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
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    #[serde(bound(serialize = "U: ::serde::Serialize, U::NonNull: ::serde::Serialize", deserialize = "U: ::serde::Deserialize<'de>, U::NonNull: ::serde::Deserialize<'de>"))]
    pub struct Shelf<U: ::vitrina::Nullness<super::Scope> > {
        page: super::app::Page<U> ,
        #[serde(skip)]
        __phantom: ::core::marker::PhantomData<fn() ->(U, U::NonNull)> ,
    }
    impl<U: ::vitrina::Nullness<super::Scope> > Shelf<U> {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_page: super::app::Page<U>) -> Self {
            Self { page: __vitrina_page, __phantom: ::core::marker::PhantomData, }
        }
        /// Creates a new `Shelf`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(page: super::app::Page<U>) -> Self {
            Self::__vitrina_ctor_0(page)
        }
        /// Returns a reference to `page`.
        pub const fn page(&self,) -> &super::app::Page<U> {
            &self.page
        }
        /// Returns a mutable reference to `page`.
        pub const fn page_mut(&mut self,) -> &mut super::app::Page<U> {
            &mut self.page
        }
        /// Returns a reference to `page`.
        pub const fn page_ref(&self,) -> &super::app::Page<U> {
            &self.page
        }
        /// Returns a mutable reference to `page`.
        pub const fn page_ref_mut(&mut self,) -> &mut super::app::Page<U> {
            &mut self.page
        }
        /// Returns `page` by value, consuming `self`.
        pub fn into_page(self,) -> super::app::Page<U> where Self: ::core::marker::Sized {
            self.page
        }
        /// Sets `page`.
        pub fn set_page(&mut self, __vitrina_value: super::app::Page<U>) -> &mut Self {
            self.page = __vitrina_value;
            self
        }
        /// Sets `page` and returns `self`.
        #[must_use]
        pub fn with_page(
            mut self,
            __vitrina_value: super::app::Page<U>
        ) -> Self where Self: ::core::marker::Sized {
            self.page = __vitrina_value;
            self
        }
        /// Clears `page`.
        pub fn clear_page(
            &mut self,
        ) -> &mut Self where super::app::Page<U> : ::core::default::Default {
            self.page = ::core::default::Default::default();
            self
        }
        /// Updates `page` in place with `f`.
        pub fn update_page(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Page<U>)
        ) -> &mut Self {
            __vitrina_f(&mut self.page);
            self
        }
        /// Clears `page` and returns `self`.
        #[must_use]
        pub fn without_page(mut self,) -> Self
        where
            super::app::Page<U> : ::core::default::Default,
            Self: ::core::marker::Sized {
            self.page = ::core::default::Default::default();
            self
        }
        /// Takes `page` out, leaving its default value.
        pub fn take_page(
            &mut self,
        ) -> super::app::Page<U> where super::app::Page<U> : ::core::default::Default {
            ::core::mem::take(&mut self.page)
        }
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Shelf<U> {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Shelf<U> {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Shelf<U> {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut for Shelf<U> {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable
    for Shelf<U> {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<U: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut
    for Shelf<U> {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone, ::serde::Serialize, ::serde::Deserialize)]
    pub struct Holder {
        node: ::core::option::Option<super::app::NodeValue> ,
        hit: ::core::option::Option<super::app::Hit> ,
        color: super::app::Color,
    }
    impl Holder {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_color: super::app::Color) -> Self {
            Self {
                node: ::core::option::Option::None,
                hit: ::core::option::Option::None,
                color: __vitrina_color,
            }
        }
        /// Creates a new `Holder`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(color: super::app::Color) -> Self {
            Self::__vitrina_ctor_0(color)
        }
        /// Returns `node` as an `Option` of a reference.
        pub const fn node(&self,) -> ::core::option::Option< &super::app::NodeValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            ::core::option::Option::as_ref(&self.node)
        }
        /// Returns `node` as an `Option` of a mutable reference.
        pub const fn node_mut(&mut self,) -> ::core::option::Option< &mut super::app::NodeValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            ::core::option::Option::as_mut(&mut self.node)
        }
        /// Returns `node` as an `Option` of a reference.
        pub const fn node_ref(&self,) -> ::core::option::Option< &super::app::NodeValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            ::core::option::Option::as_ref(&self.node)
        }
        /// Returns `node` as an `Option` of a mutable reference.
        pub const fn node_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::NodeValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            ::core::option::Option::as_mut(&mut self.node)
        }
        /// Returns `node` by value, consuming `self`.
        pub fn into_node(self,) -> ::core::option::Option<super::app::NodeValue> {
            self.node
        }
        /// Sets `node`.
        pub fn set_node(&mut self, __vitrina_value: super::app::NodeValue) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            self.node = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `node` and returns `self`.
        #[must_use]
        pub fn with_node(mut self, __vitrina_value: super::app::NodeValue) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            self.node = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `node`.
        pub fn clear_node(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            self.node = ::core::option::Option::None;
            self
        }
        /// Updates `node` in place with `f`.
        pub fn update_node(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::NodeValue>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.node);
            self
        }
        /// Sets `node` to `value` (or `None` to clear it).
        pub fn maybe_set_node(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::NodeValue>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            self.node = __vitrina_value;
            self
        }
        /// Sets `node` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_node(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::NodeValue>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            self.node = __vitrina_value;
            self
        }
        /// Clears `node` and returns `self`.
        #[must_use]
        pub fn without_node(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NodeValue> >();
            self.node = ::core::option::Option::None;
            self
        }
        /// Takes `node` out, leaving its default value.
        pub fn take_node(&mut self,) -> ::core::option::Option<super::app::NodeValue> {
            ::core::mem::take(&mut self.node)
        }
        /// Returns `hit` as an `Option` of a reference.
        pub const fn hit(&self,) -> ::core::option::Option< &super::app::Hit> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            ::core::option::Option::as_ref(&self.hit)
        }
        /// Returns `hit` as an `Option` of a mutable reference.
        pub const fn hit_mut(&mut self,) -> ::core::option::Option< &mut super::app::Hit> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            ::core::option::Option::as_mut(&mut self.hit)
        }
        /// Returns `hit` as an `Option` of a reference.
        pub const fn hit_ref(&self,) -> ::core::option::Option< &super::app::Hit> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            ::core::option::Option::as_ref(&self.hit)
        }
        /// Returns `hit` as an `Option` of a mutable reference.
        pub const fn hit_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::Hit> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            ::core::option::Option::as_mut(&mut self.hit)
        }
        /// Returns `hit` by value, consuming `self`.
        pub fn into_hit(self,) -> ::core::option::Option<super::app::Hit> {
            self.hit
        }
        /// Sets `hit`.
        pub fn set_hit(&mut self, __vitrina_value: super::app::Hit) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            self.hit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `hit` and returns `self`.
        #[must_use]
        pub fn with_hit(mut self, __vitrina_value: super::app::Hit) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            self.hit = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `hit`.
        pub fn clear_hit(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            self.hit = ::core::option::Option::None;
            self
        }
        /// Updates `hit` in place with `f`.
        pub fn update_hit(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<super::app::Hit>)
        ) -> &mut Self {
            __vitrina_f(&mut self.hit);
            self
        }
        /// Sets `hit` to `value` (or `None` to clear it).
        pub fn maybe_set_hit(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Hit>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            self.hit = __vitrina_value;
            self
        }
        /// Sets `hit` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_hit(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Hit>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            self.hit = __vitrina_value;
            self
        }
        /// Clears `hit` and returns `self`.
        #[must_use]
        pub fn without_hit(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Hit> >();
            self.hit = ::core::option::Option::None;
            self
        }
        /// Takes `hit` out, leaving its default value.
        pub fn take_hit(&mut self,) -> ::core::option::Option<super::app::Hit> {
            ::core::mem::take(&mut self.hit)
        }
        /// Returns a copy of `color`.
        pub const fn color(&self,) -> super::app::Color {
            self.color
        }
        /// Returns a mutable reference to `color`.
        pub const fn color_mut(&mut self,) -> &mut super::app::Color {
            &mut self.color
        }
        /// Returns a reference to `color`.
        pub const fn color_ref(&self,) -> &super::app::Color {
            &self.color
        }
        /// Returns a mutable reference to `color`.
        pub const fn color_ref_mut(&mut self,) -> &mut super::app::Color {
            &mut self.color
        }
        /// Returns `color` by value, consuming `self`.
        pub fn into_color(self,) -> super::app::Color {
            self.color
        }
        /// Sets `color`.
        pub const fn set_color(&mut self, __vitrina_value: super::app::Color) -> &mut Self {
            self.color = __vitrina_value;
            self
        }
        /// Sets `color` and returns `self`.
        #[must_use]
        pub const fn with_color(mut self, __vitrina_value: super::app::Color) -> Self {
            self.color = __vitrina_value;
            self
        }
        /// Updates `color` in place with `f`.
        pub fn update_color(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Color)
        ) -> &mut Self {
            __vitrina_f(&mut self.color);
            self
        }
    }
    impl ::vitrina::Viewable for Holder {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Holder {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Holder {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Holder {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Holder {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Holder {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
