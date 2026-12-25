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
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub enum Order {
        Newest,
        Oldest,
    }
    impl Order {
        /// Returns whether `self` is `Newest`.
        pub const fn is_newest(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Newest)
        }
        /// Returns whether `self` is `Oldest`.
        pub const fn is_oldest(&self,) -> ::core::primitive::bool {
            ::core::matches!(self, Self::Oldest)
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            match *self {
                Self::Newest => "NEWEST",
                Self::Oldest => "OLDEST",
            }
        }
    }
    impl ::vitrina::Viewable for Order where Self: ::core::marker::Copy {
        type View<'a> = Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            *self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> { self }
    }
    impl ::vitrina::ViewableMut for Order where Self: ::core::marker::Copy {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> { self }
    }
    impl ::vitrina::ConstViewable for Order where Self: ::core::marker::Copy {
        type Viewer = ::vitrina::CopyViewer<Self> ;
        const VIEWER: ::vitrina::CopyViewer<Self> = ::vitrina::CopyViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Order where Self: ::core::marker::Copy {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Order where Self: ::core::marker::Copy {
        type OptionViewer = ::vitrina::OptionCopyViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionCopyViewer<Self> = ::vitrina::OptionCopyViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Order where Self: ::core::marker::Copy {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Range {
        from: ::core::option::Option< ::core::primitive::i32> ,
        to: ::core::primitive::i32,
    }
    impl Range {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_1() -> ::core::primitive::i32 {
            100i32
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { from: ::core::option::Option::None, to: Self::__vitrina_ctor_0_1(), }
        }
        /// Creates a new `Range`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns a copy of `from`.
        pub const fn from(&self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.from
        }
        /// Returns `from` as an `Option` of a mutable reference.
        pub const fn from_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.from)
        }
        /// Returns `from` as an `Option` of a reference.
        pub const fn from_ref(&self,) -> ::core::option::Option< & ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_ref(&self.from)
        }
        /// Returns `from` as an `Option` of a mutable reference.
        pub const fn from_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::i32> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            ::core::option::Option::as_mut(&mut self.from)
        }
        /// Returns `from` by value, consuming `self`.
        pub fn into_from(self,) -> ::core::option::Option< ::core::primitive::i32> {
            self.from
        }
        /// Sets `from`.
        pub const fn set_from(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.from = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `from` and returns `self`.
        #[must_use]
        pub const fn with_from(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.from = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `from`.
        pub const fn clear_from(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.from = ::core::option::Option::None;
            self
        }
        /// Updates `from` in place with `f`.
        pub fn update_from(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.from);
            self
        }
        /// Sets `from` to `value` (or `None` to clear it).
        pub const fn maybe_set_from(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.from = __vitrina_value;
            self
        }
        /// Sets `from` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_from(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::i32>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.from = __vitrina_value;
            self
        }
        /// Clears `from` and returns `self`.
        #[must_use]
        pub const fn without_from(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::i32> >();
            self.from = ::core::option::Option::None;
            self
        }
        /// Takes `from` out, leaving its default value.
        pub fn take_from(&mut self,) -> ::core::option::Option< ::core::primitive::i32> {
            ::core::mem::take(&mut self.from)
        }
        /// Returns a copy of `to`.
        pub const fn to(&self,) -> ::core::primitive::i32 {
            self.to
        }
        /// Returns a mutable reference to `to`.
        pub const fn to_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.to
        }
        /// Returns a reference to `to`.
        pub const fn to_ref(&self,) -> & ::core::primitive::i32 {
            &self.to
        }
        /// Returns a mutable reference to `to`.
        pub const fn to_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.to
        }
        /// Returns `to` by value, consuming `self`.
        pub fn into_to(self,) -> ::core::primitive::i32 {
            self.to
        }
        /// Sets `to`.
        pub const fn set_to(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.to = __vitrina_value;
            self
        }
        /// Sets `to` and returns `self`.
        #[must_use]
        pub const fn with_to(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.to = __vitrina_value;
            self
        }
        /// Clears `to`.
        pub fn clear_to(&mut self,) -> &mut Self {
            self.to = ::core::default::Default::default();
            self
        }
        /// Updates `to` in place with `f`.
        pub fn update_to(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.to);
            self
        }
        /// Clears `to` and returns `self`.
        #[must_use]
        pub fn without_to(mut self,) -> Self {
            self.to = ::core::default::Default::default();
            self
        }
        /// Takes `to` out, leaving its default value.
        pub fn take_to(&mut self,) -> ::core::primitive::i32 { ::core::mem::take(&mut self.to) }
    }
    impl ::vitrina::Viewable for Range {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Range {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Range {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Range {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Range {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Range {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    pub trait Node: super::Typename {
        fn id(&self) -> & ::core::primitive::str;
        /// What is near.
        fn related(&self) -> ::core::primitive::i32;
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
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum NodeValue {
        User(super::app::User),
    }
    #[allow(clippy::large_enum_variant)]
    impl NodeValue {
        /// Returns whether `self` is `User`.
        pub const fn is_user(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `User`, panicking on any other variant.
        pub fn unwrap_user(self,) -> super::app::User {
            match self {
                Self::User(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `User`, panicking on any other variant.
        pub const fn unwrap_user_ref(&self,) -> &super::app::User {
            match *self {
                Self::User(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `User`, panicking on any other variant.
        pub const fn unwrap_user_mut(&mut self,) -> &mut super::app::User {
            match *self {
                Self::User(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `User`, or `Err(self)` on any other variant.
        pub fn try_unwrap_user(self,) -> ::core::result::Result<super::app::User, Self> {
            match self {
                Self::User(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `User`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_user_ref(&self,) -> ::core::result::Result< &super::app::User, &Self> {
            match *self {
                Self::User(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `User`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_user_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::User, &mut Self> {
            match *self {
                Self::User(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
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
                super::app::NodeValue::User(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Node for super::app::NodeValue {
        fn id(&self) -> & ::core::primitive::str {
            match self {
                super::app::NodeValue::User(__value) => super::app::Node::id(__value),
            }
        }
        fn related(&self) -> ::core::primitive::i32 {
            match self {
                super::app::NodeValue::User(__value) => super::app::Node::related(__value),
            }
        }
    }
    /// The arguments of `Node.related`.
    #[derive(Debug, Clone)]
    pub struct NodeRelatedArgs {
        /// How many at most.
        first: ::core::primitive::i32,
    }
    impl NodeRelatedArgs {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_0() -> ::core::primitive::i32 {
            5i32
        }
        /// Creates a new `NodeRelatedArgs`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self { first: Self::__vitrina_ctor_0_0(), }
        }
        /// How many at most.
        ///
        /// Returns a copy of `first`.
        pub const fn first(&self,) -> ::core::primitive::i32 {
            self.first
        }
        /// How many at most.
        ///
        /// Returns a mutable reference to `first`.
        pub const fn first_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.first
        }
        /// How many at most.
        ///
        /// Returns a reference to `first`.
        pub const fn first_ref(&self,) -> & ::core::primitive::i32 {
            &self.first
        }
        /// How many at most.
        ///
        /// Returns a mutable reference to `first`.
        pub const fn first_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.first
        }
        /// How many at most.
        ///
        /// Returns `first` by value, consuming `self`.
        pub fn into_first(self,) -> ::core::primitive::i32 {
            self.first
        }
        /// How many at most.
        ///
        /// Sets `first`.
        pub const fn set_first(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.first = __vitrina_value;
            self
        }
        /// How many at most.
        ///
        /// Sets `first` and returns `self`.
        #[must_use]
        pub const fn with_first(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.first = __vitrina_value;
            self
        }
        /// How many at most.
        ///
        /// Clears `first`.
        pub fn clear_first(&mut self,) -> &mut Self {
            self.first = ::core::default::Default::default();
            self
        }
        /// How many at most.
        ///
        /// Updates `first` in place with `f`.
        pub fn update_first(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.first);
            self
        }
        /// How many at most.
        ///
        /// Clears `first` and returns `self`.
        #[must_use]
        pub fn without_first(mut self,) -> Self {
            self.first = ::core::default::Default::default();
            self
        }
        /// How many at most.
        ///
        /// Takes `first` out, leaving its default value.
        pub fn take_first(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.first)
        }
    }
    impl ::vitrina::Viewable for NodeRelatedArgs {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for NodeRelatedArgs {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for NodeRelatedArgs {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for NodeRelatedArgs {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for NodeRelatedArgs {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for NodeRelatedArgs {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct User {
        id: ::packvec::Utf8Bytes,
        related: ::core::primitive::i32,
        orders: ::core::primitive::i32,
        friends: ::core::primitive::i32,
    }
    impl User {
        /// Creates a new `User`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            id: ::packvec::Utf8Bytes,
            related: ::core::primitive::i32,
            orders: ::core::primitive::i32,
            friends: ::core::primitive::i32
        ) -> Self {
            Self { id, related, orders, friends, }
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
        pub fn take_id(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.id)
        }
        /// Returns a copy of `related`.
        pub const fn related(&self,) -> ::core::primitive::i32 {
            self.related
        }
        /// Returns a mutable reference to `related`.
        pub const fn related_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.related
        }
        /// Returns a reference to `related`.
        pub const fn related_ref(&self,) -> & ::core::primitive::i32 {
            &self.related
        }
        /// Returns a mutable reference to `related`.
        pub const fn related_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.related
        }
        /// Returns `related` by value, consuming `self`.
        pub fn into_related(self,) -> ::core::primitive::i32 {
            self.related
        }
        /// Sets `related`.
        pub const fn set_related(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.related = __vitrina_value;
            self
        }
        /// Sets `related` and returns `self`.
        #[must_use]
        pub const fn with_related(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.related = __vitrina_value;
            self
        }
        /// Clears `related`.
        pub fn clear_related(&mut self,) -> &mut Self {
            self.related = ::core::default::Default::default();
            self
        }
        /// Updates `related` in place with `f`.
        pub fn update_related(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.related);
            self
        }
        /// Clears `related` and returns `self`.
        #[must_use]
        pub fn without_related(mut self,) -> Self {
            self.related = ::core::default::Default::default();
            self
        }
        /// Takes `related` out, leaving its default value.
        pub fn take_related(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.related)
        }
        /// Returns a copy of `orders`.
        pub const fn orders(&self,) -> ::core::primitive::i32 {
            self.orders
        }
        /// Returns a mutable reference to `orders`.
        pub const fn orders_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.orders
        }
        /// Returns a reference to `orders`.
        pub const fn orders_ref(&self,) -> & ::core::primitive::i32 {
            &self.orders
        }
        /// Returns a mutable reference to `orders`.
        pub const fn orders_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.orders
        }
        /// Returns `orders` by value, consuming `self`.
        pub fn into_orders(self,) -> ::core::primitive::i32 {
            self.orders
        }
        /// Sets `orders`.
        pub const fn set_orders(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.orders = __vitrina_value;
            self
        }
        /// Sets `orders` and returns `self`.
        #[must_use]
        pub const fn with_orders(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.orders = __vitrina_value;
            self
        }
        /// Clears `orders`.
        pub fn clear_orders(&mut self,) -> &mut Self {
            self.orders = ::core::default::Default::default();
            self
        }
        /// Updates `orders` in place with `f`.
        pub fn update_orders(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.orders);
            self
        }
        /// Clears `orders` and returns `self`.
        #[must_use]
        pub fn without_orders(mut self,) -> Self {
            self.orders = ::core::default::Default::default();
            self
        }
        /// Takes `orders` out, leaving its default value.
        pub fn take_orders(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.orders)
        }
        /// Returns a copy of `friends`.
        pub const fn friends(&self,) -> ::core::primitive::i32 {
            self.friends
        }
        /// Returns a mutable reference to `friends`.
        pub const fn friends_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.friends
        }
        /// Returns a reference to `friends`.
        pub const fn friends_ref(&self,) -> & ::core::primitive::i32 {
            &self.friends
        }
        /// Returns a mutable reference to `friends`.
        pub const fn friends_ref_mut(&mut self,) -> &mut ::core::primitive::i32 {
            &mut self.friends
        }
        /// Returns `friends` by value, consuming `self`.
        pub fn into_friends(self,) -> ::core::primitive::i32 {
            self.friends
        }
        /// Sets `friends`.
        pub const fn set_friends(&mut self, __vitrina_value: ::core::primitive::i32) -> &mut Self {
            self.friends = __vitrina_value;
            self
        }
        /// Sets `friends` and returns `self`.
        #[must_use]
        pub const fn with_friends(mut self, __vitrina_value: ::core::primitive::i32) -> Self {
            self.friends = __vitrina_value;
            self
        }
        /// Clears `friends`.
        pub fn clear_friends(&mut self,) -> &mut Self {
            self.friends = ::core::default::Default::default();
            self
        }
        /// Updates `friends` in place with `f`.
        pub fn update_friends(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::primitive::i32)
        ) -> &mut Self {
            __vitrina_f(&mut self.friends);
            self
        }
        /// Clears `friends` and returns `self`.
        #[must_use]
        pub fn without_friends(mut self,) -> Self {
            self.friends = ::core::default::Default::default();
            self
        }
        /// Takes `friends` out, leaving its default value.
        pub fn take_friends(&mut self,) -> ::core::primitive::i32 {
            ::core::mem::take(&mut self.friends)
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
    impl super::Typename for super::app::User {
        fn typename(&self) -> &'static ::core::primitive::str {
            "User"
        }
    }
    impl super::app::Node for super::app::User {
        fn id(&self) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.id)
        }
        fn related(&self) -> ::core::primitive::i32 {
            self.related
        }
    }
    impl super::app::NodeExt for super::app::User {
        const TYPENAME: &'static ::core::primitive::str = "User";
        type Value = super::app::NodeValue;
        fn into_value(self) -> super::app::NodeValue {
            super::app::NodeValue::User(self)
        }
    }
    /// The arguments of `User.related`.
    #[derive(Debug, Clone)]
    pub struct UserRelatedArgs {
        first: ::core::primitive::i32,
        by: ::core::option::Option<super::app::Order> ,
    }
    impl UserRelatedArgs {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_0() -> ::core::primitive::i32 {
            8i32
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { first: Self::__vitrina_ctor_0_0(), by: ::core::option::Option::None, }
        }
        /// Creates a new `UserRelatedArgs`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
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
        /// Returns a copy of `by`.
        pub const fn by(&self,) -> ::core::option::Option<super::app::Order> {
            self.by
        }
        /// Returns `by` as an `Option` of a mutable reference.
        pub const fn by_mut(&mut self,) -> ::core::option::Option< &mut super::app::Order> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            ::core::option::Option::as_mut(&mut self.by)
        }
        /// Returns `by` as an `Option` of a reference.
        pub const fn by_ref(&self,) -> ::core::option::Option< &super::app::Order> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            ::core::option::Option::as_ref(&self.by)
        }
        /// Returns `by` as an `Option` of a mutable reference.
        pub const fn by_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::Order> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            ::core::option::Option::as_mut(&mut self.by)
        }
        /// Returns `by` by value, consuming `self`.
        pub fn into_by(self,) -> ::core::option::Option<super::app::Order> {
            self.by
        }
        /// Sets `by`.
        pub const fn set_by(&mut self, __vitrina_value: super::app::Order) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            self.by = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `by` and returns `self`.
        #[must_use]
        pub const fn with_by(mut self, __vitrina_value: super::app::Order) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            self.by = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `by`.
        pub const fn clear_by(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            self.by = ::core::option::Option::None;
            self
        }
        /// Updates `by` in place with `f`.
        pub fn update_by(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<super::app::Order>)
        ) -> &mut Self {
            __vitrina_f(&mut self.by);
            self
        }
        /// Sets `by` to `value` (or `None` to clear it).
        pub const fn maybe_set_by(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Order>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            self.by = __vitrina_value;
            self
        }
        /// Sets `by` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub const fn maybe_with_by(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Order>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            self.by = __vitrina_value;
            self
        }
        /// Clears `by` and returns `self`.
        #[must_use]
        pub const fn without_by(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Order> >();
            self.by = ::core::option::Option::None;
            self
        }
        /// Takes `by` out, leaving its default value.
        pub fn take_by(&mut self,) -> ::core::option::Option<super::app::Order> {
            ::core::mem::take(&mut self.by)
        }
    }
    impl ::vitrina::Viewable for UserRelatedArgs {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for UserRelatedArgs {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for UserRelatedArgs {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for UserRelatedArgs {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for UserRelatedArgs {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for UserRelatedArgs {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    /// The arguments of `User.orders`.
    #[derive(Debug, Clone)]
    pub struct UserOrdersArgs {
        first: ::core::primitive::i32,
        after: ::core::option::Option<crate::Cursor> ,
        by: super::app::Order,
        tags: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
        within: super::app::Range,
        near: ::core::option::Option< ::std::boxed::Box<super::app::Range> > ,
        note: ::vitrina::Presence< ::packvec::Utf8Bytes> ,
        #[deprecated(note = "use `within`")]
        old: ::core::option::Option< ::core::primitive::bool> ,
    }
    impl UserOrdersArgs {
        #[inline(always)]
        const fn __vitrina_ctor_0_0() -> ::core::primitive::i32 {
            10i32
        }
        #[inline(always)]
        const fn __vitrina_ctor_0_2() -> super::app::Order {
            super::app::Order::Newest
        }
        #[inline(always)]
        const fn __vitrina_ctor_0_4() -> super::app::Range {
            super::app::Range::new().with_from(1i32)
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0_build(
            __vitrina_f0: ::core::primitive::i32,
            __vitrina_f1: ::core::option::Option<crate::Cursor> ,
            __vitrina_f2: super::app::Order,
            __vitrina_f3: ::std::vec::Vec< ::packvec::Utf8Bytes> ,
            __vitrina_f4: super::app::Range,
            __vitrina_f5: ::core::option::Option< ::std::boxed::Box<super::app::Range> > ,
            __vitrina_f6: ::vitrina::Presence< ::packvec::Utf8Bytes> ,
            __vitrina_f7: ::core::option::Option< ::core::primitive::bool>
        ) -> Self {
            Self {
                first: __vitrina_f0,
                after: __vitrina_f1,
                by: __vitrina_f2,
                tags: __vitrina_f3,
                within: __vitrina_f4,
                near: __vitrina_f5,
                note: __vitrina_f6,
                #[allow(deprecated)]
                old: __vitrina_f7,
            }
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_tags: ::std::vec::Vec< ::packvec::Utf8Bytes>) -> Self {
            Self::__vitrina_ctor_0_build(
                Self::__vitrina_ctor_0_0(),
                ::core::option::Option::None,
                Self::__vitrina_ctor_0_2(),
                __vitrina_tags,
                Self::__vitrina_ctor_0_4(),
                ::core::option::Option::None,
                ::vitrina::Presence::Absent,
                ::core::option::Option::None
            )
        }
        /// Creates a new `UserOrdersArgs`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(tags: ::std::vec::Vec< ::packvec::Utf8Bytes>) -> Self {
            Self::__vitrina_ctor_0(tags)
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
        /// Returns `after` as an `Option` of a reference.
        pub const fn after(&self,) -> ::core::option::Option< &crate::Cursor> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            ::core::option::Option::as_ref(&self.after)
        }
        /// Returns `after` as an `Option` of a mutable reference.
        pub const fn after_mut(&mut self,) -> ::core::option::Option< &mut crate::Cursor> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            ::core::option::Option::as_mut(&mut self.after)
        }
        /// Returns `after` as an `Option` of a reference.
        pub const fn after_ref(&self,) -> ::core::option::Option< &crate::Cursor> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            ::core::option::Option::as_ref(&self.after)
        }
        /// Returns `after` as an `Option` of a mutable reference.
        pub const fn after_ref_mut(&mut self,) -> ::core::option::Option< &mut crate::Cursor> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            ::core::option::Option::as_mut(&mut self.after)
        }
        /// Returns `after` by value, consuming `self`.
        pub fn into_after(self,) -> ::core::option::Option<crate::Cursor> {
            self.after
        }
        /// Sets `after`.
        pub fn set_after(&mut self, __vitrina_value: crate::Cursor) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            self.after = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `after` and returns `self`.
        #[must_use]
        pub fn with_after(mut self, __vitrina_value: crate::Cursor) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            self.after = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `after`.
        pub fn clear_after(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            self.after = ::core::option::Option::None;
            self
        }
        /// Updates `after` in place with `f`.
        pub fn update_after(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<crate::Cursor>)
        ) -> &mut Self {
            __vitrina_f(&mut self.after);
            self
        }
        /// Sets `after` to `value` (or `None` to clear it).
        pub fn maybe_set_after(
            &mut self,
            __vitrina_value: ::core::option::Option<crate::Cursor>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            self.after = __vitrina_value;
            self
        }
        /// Sets `after` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_after(
            mut self,
            __vitrina_value: ::core::option::Option<crate::Cursor>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            self.after = __vitrina_value;
            self
        }
        /// Clears `after` and returns `self`.
        #[must_use]
        pub fn without_after(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<crate::Cursor> >();
            self.after = ::core::option::Option::None;
            self
        }
        /// Takes `after` out, leaving its default value.
        pub fn take_after(&mut self,) -> ::core::option::Option<crate::Cursor> {
            ::core::mem::take(&mut self.after)
        }
        /// Returns a copy of `by`.
        pub const fn by(&self,) -> super::app::Order {
            self.by
        }
        /// Returns a mutable reference to `by`.
        pub const fn by_mut(&mut self,) -> &mut super::app::Order {
            &mut self.by
        }
        /// Returns a reference to `by`.
        pub const fn by_ref(&self,) -> &super::app::Order {
            &self.by
        }
        /// Returns a mutable reference to `by`.
        pub const fn by_ref_mut(&mut self,) -> &mut super::app::Order {
            &mut self.by
        }
        /// Returns `by` by value, consuming `self`.
        pub fn into_by(self,) -> super::app::Order {
            self.by
        }
        /// Sets `by`.
        pub const fn set_by(&mut self, __vitrina_value: super::app::Order) -> &mut Self {
            self.by = __vitrina_value;
            self
        }
        /// Sets `by` and returns `self`.
        #[must_use]
        pub const fn with_by(mut self, __vitrina_value: super::app::Order) -> Self {
            self.by = __vitrina_value;
            self
        }
        /// Updates `by` in place with `f`.
        pub fn update_by(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Order)
        ) -> &mut Self {
            __vitrina_f(&mut self.by);
            self
        }
        /// Returns the pinned view of `tags`.
        pub const fn tags(&self,) -> &[::packvec::Utf8Bytes] {
            ::std::vec::Vec::as_slice(&self.tags)
        }
        /// Returns the pinned mutable view of `tags`.
        pub const fn tags_mut(&mut self,) -> &mut [::packvec::Utf8Bytes] {
            ::std::vec::Vec::as_mut_slice(&mut self.tags)
        }
        /// Returns a reference to `tags`.
        pub const fn tags_ref(&self,) -> & ::std::vec::Vec< ::packvec::Utf8Bytes> {
            &self.tags
        }
        /// Returns a mutable reference to `tags`.
        pub const fn tags_ref_mut(&mut self,) -> &mut ::std::vec::Vec< ::packvec::Utf8Bytes> {
            &mut self.tags
        }
        /// Returns `tags` by value, consuming `self`.
        pub fn into_tags(self,) -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            self.tags
        }
        /// Sets `tags`.
        pub fn set_tags(
            &mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.tags = __vitrina_value;
            self
        }
        /// Sets `tags` and returns `self`.
        #[must_use]
        pub fn with_tags(
            mut self,
            __vitrina_value: ::std::vec::Vec< ::packvec::Utf8Bytes>
        ) -> Self {
            self.tags = __vitrina_value;
            self
        }
        /// Clears `tags`.
        pub fn clear_tags(&mut self,) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.tags,
                0
            );
            self
        }
        /// Updates `tags` in place with `f`.
        pub fn update_tags(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec< ::packvec::Utf8Bytes>)
        ) -> &mut Self {
            __vitrina_f(&mut self.tags);
            self
        }
        /// Clears `tags` and returns `self`.
        #[must_use]
        pub fn without_tags(mut self,) -> Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.tags,
                0
            );
            self
        }
        /// Takes `tags` out, leaving its default value.
        pub fn take_tags(&mut self,) -> ::std::vec::Vec< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.tags)
        }
        /// Returns the number of items in `tags`.
        pub fn tags_len(&self,) -> ::core::primitive::usize {
            <[
                ::packvec::Utf8Bytes
            ]> ::len(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.tags
                )
            )
        }
        /// Returns whether `tags` is empty.
        pub fn tags_is_empty(&self,) -> ::core::primitive::bool {
            <[
                ::packvec::Utf8Bytes
            ]> ::is_empty(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.tags
                )
            )
        }
        /// Returns the item of `tags` at `index`, if any.
        pub fn tag_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::get(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.tags
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `tags` at `index`, mutably, if any.
        pub fn tag_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::get_mut(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.tags
                ),
                __vitrina_index
            )
        }
        /// Returns whether `tags` contains `value`.
        pub fn contains_tag<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec< ::packvec::Utf8Bytes> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.tags,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `tags`.
        pub fn tags_iter(&self,) -> ::core::slice::Iter<'_, ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::iter(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_slice(
                    &self.tags
                )
            )
        }
        /// Returns a mutable iterator over the items of `tags`.
        pub fn tags_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, ::packvec::Utf8Bytes> {
            <[
                ::packvec::Utf8Bytes
            ]> ::iter_mut(
                < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.tags
                )
            )
        }
        /// Appends `value` to `tags`.
        pub fn push_tag(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::push(
                &mut self.tags,
                __vitrina_value
            );
            self
        }
        /// Appends `value` to `tags` and returns `self`.
        #[must_use]
        pub fn with_tag(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::push(
                &mut self.tags,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `tags`.
        pub fn tags_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = ::packvec::Utf8Bytes>
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::extend_from(
                &mut self.tags,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `tags` at `index`.
        pub fn insert_tag(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: ::packvec::Utf8Bytes
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::insert(
                &mut self.tags,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `tags` at `index`.
        pub fn remove_tag(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::packvec::Utf8Bytes {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::remove(
                &mut self.tags,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `tags`, if any.
        pub fn pop_tag(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::pop(&mut self.tags)
        }
        /// Keeps only the items of `tags` for which `f` returns `true`.
        pub fn tags_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(& ::packvec::Utf8Bytes) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::retain(
                &mut self.tags,
                __vitrina_f
            );
            self
        }
        /// Shortens `tags` to at most `len` items.
        pub fn tags_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec< ::packvec::Utf8Bytes> as ::vitrina::Sequence> ::truncate(
                &mut self.tags,
                __vitrina_len
            );
            self
        }
        /// Returns a reference to `within`.
        pub const fn within(&self,) -> &super::app::Range {
            &self.within
        }
        /// Returns a mutable reference to `within`.
        pub const fn within_mut(&mut self,) -> &mut super::app::Range {
            &mut self.within
        }
        /// Returns a reference to `within`.
        pub const fn within_ref(&self,) -> &super::app::Range {
            &self.within
        }
        /// Returns a mutable reference to `within`.
        pub const fn within_ref_mut(&mut self,) -> &mut super::app::Range {
            &mut self.within
        }
        /// Returns `within` by value, consuming `self`.
        pub fn into_within(self,) -> super::app::Range {
            self.within
        }
        /// Sets `within`.
        pub fn set_within(&mut self, __vitrina_value: super::app::Range) -> &mut Self {
            self.within = __vitrina_value;
            self
        }
        /// Sets `within` and returns `self`.
        #[must_use]
        pub fn with_within(mut self, __vitrina_value: super::app::Range) -> Self {
            self.within = __vitrina_value;
            self
        }
        /// Updates `within` in place with `f`.
        pub fn update_within(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::Range)
        ) -> &mut Self {
            __vitrina_f(&mut self.within);
            self
        }
        /// Returns the view of `near`.
        pub const fn near(&self,) -> ::vitrina::View<'_, ::core::option::Option< ::std::boxed::Box<super::app::Range> > > {
            << ::core::option::Option< ::std::boxed::Box<super::app::Range> > as ::vitrina::ConstViewable> ::Viewer> ::view(
                & < ::core::option::Option< ::std::boxed::Box<super::app::Range> > as ::vitrina::ConstViewable> ::VIEWER,
                &self.near
            )
        }
        /// Returns the mutable view of `near`.
        pub const fn near_mut(&mut self,) -> ::vitrina::ViewMut<'_, ::core::option::Option< ::std::boxed::Box<super::app::Range> > > {
            << ::core::option::Option< ::std::boxed::Box<super::app::Range> > as ::vitrina::ConstViewableMut> ::ViewerMut> ::view_mut(
                & < ::core::option::Option< ::std::boxed::Box<super::app::Range> > as ::vitrina::ConstViewableMut> ::VIEWER_MUT,
                &mut self.near
            )
        }
        /// Returns `near` as an `Option` of a reference.
        pub const fn near_ref(
            &self,
        ) -> ::core::option::Option< & ::std::boxed::Box<super::app::Range> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Range> > >();
            ::core::option::Option::as_ref(&self.near)
        }
        /// Returns `near` as an `Option` of a mutable reference.
        pub const fn near_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::boxed::Box<super::app::Range> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Range> > >();
            ::core::option::Option::as_mut(&mut self.near)
        }
        /// Returns `near` by value, consuming `self`.
        pub fn into_near(self,) -> ::core::option::Option< ::std::boxed::Box<super::app::Range> > {
            self.near
        }
        /// Sets `near`.
        pub fn set_near(
            &mut self,
            __vitrina_value: ::std::boxed::Box<super::app::Range>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Range> > >();
            self.near = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `near` and returns `self`.
        #[must_use]
        pub fn with_near(mut self, __vitrina_value: ::std::boxed::Box<super::app::Range>) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Range> > >();
            self.near = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `near`.
        pub fn clear_near(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Range> > >();
            self.near = ::core::option::Option::None;
            self
        }
        /// Updates `near` in place with `f`.
        pub fn update_near(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::std::boxed::Box<super::app::Range> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.near);
            self
        }
        /// Sets `near` to `value` (or `None` to clear it).
        pub fn maybe_set_near(
            &mut self,
            __vitrina_value: ::core::option::Option< ::std::boxed::Box<super::app::Range> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Range> > >();
            self.near = __vitrina_value;
            self
        }
        /// Sets `near` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_near(
            mut self,
            __vitrina_value: ::core::option::Option< ::std::boxed::Box<super::app::Range> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Range> > >();
            self.near = __vitrina_value;
            self
        }
        /// Clears `near` and returns `self`.
        #[must_use]
        pub fn without_near(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::Range> > >();
            self.near = ::core::option::Option::None;
            self
        }
        /// Takes `near` out, leaving its default value.
        pub fn take_near(
            &mut self,
        ) -> ::core::option::Option< ::std::boxed::Box<super::app::Range> > {
            ::core::mem::take(&mut self.near)
        }
        /// Returns the pinned view of `note`.
        pub fn note(&self,) -> ::vitrina::Presence< & ::core::primitive::str> {
            ::vitrina::Presence::as_deref(&self.note)
        }
        /// Returns the pinned mutable view of `note`.
        pub const fn note_mut(&mut self,) -> ::vitrina::Presence< &mut ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_mut(&mut self.note)
        }
        /// Returns the pinned view of `note`.
        pub const fn note_ref(&self,) -> ::vitrina::Presence< & ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_ref(&self.note)
        }
        /// Returns the pinned mutable view of `note`.
        pub const fn note_ref_mut(&mut self,) -> ::vitrina::Presence< &mut ::packvec::Utf8Bytes> {
            ::vitrina::Presence::as_mut(&mut self.note)
        }
        /// Returns `note` by value, consuming `self`.
        pub fn into_note(self,) -> ::vitrina::Presence< ::packvec::Utf8Bytes> {
            self.note
        }
        /// Sets `note`.
        pub fn set_note(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.note = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `note` to `value`: absent, null or a value.
        pub fn maybe_set_note(
            &mut self,
            __vitrina_value: ::vitrina::Presence< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            self.note = __vitrina_value;
            self
        }
        /// Sets `note` and returns `self`.
        #[must_use]
        pub fn with_note(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.note = ::vitrina::Presence::Value(__vitrina_value);
            self
        }
        /// Sets `note` to `value`: absent, null or a value, and returns `self`.
        #[must_use]
        pub fn maybe_with_note(
            mut self,
            __vitrina_value: ::vitrina::Presence< ::packvec::Utf8Bytes>
        ) -> Self {
            self.note = __vitrina_value;
            self
        }
        /// Leaves `note` out: absent, not null.
        pub fn clear_note(&mut self,) -> &mut Self {
            self.note = ::core::default::Default::default();
            self
        }
        /// Updates `note` in place with `f`.
        pub fn update_note(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::vitrina::Presence< ::packvec::Utf8Bytes>)
        ) -> &mut Self {
            __vitrina_f(&mut self.note);
            self
        }
        /// Leaves `note` out: absent, not null, and returns `self`.
        #[must_use]
        pub fn without_note(mut self,) -> Self {
            self.note = ::core::default::Default::default();
            self
        }
        /// Takes `note` out and leaves it absent.
        pub fn take_note(&mut self,) -> ::vitrina::Presence< ::packvec::Utf8Bytes> {
            ::core::mem::take(&mut self.note)
        }
        /// Returns a copy of `old`.
        #[deprecated(note = "use `within`")]
        pub const fn old(&self,) -> ::core::option::Option< ::core::primitive::bool> {
            {
                #[allow(deprecated)]
                let __vitrina_dep = self.old;
                __vitrina_dep
            }
        }
        /// Returns `old` as an `Option` of a mutable reference.
        #[deprecated(note = "use `within`")]
        pub const fn old_mut(&mut self,) -> ::core::option::Option< &mut ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_mut(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.old;
                    __vitrina_dep
                }
            )
        }
        /// Returns `old` as an `Option` of a reference.
        #[deprecated(note = "use `within`")]
        pub const fn old_ref(&self,) -> ::core::option::Option< & ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_ref(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &self.old;
                    __vitrina_dep
                }
            )
        }
        /// Returns `old` as an `Option` of a mutable reference.
        #[deprecated(note = "use `within`")]
        pub const fn old_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::core::primitive::bool> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            ::core::option::Option::as_mut(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.old;
                    __vitrina_dep
                }
            )
        }
        /// Returns `old` by value, consuming `self`.
        #[deprecated(note = "use `within`")]
        pub fn into_old(self,) -> ::core::option::Option< ::core::primitive::bool> {
            {
                #[allow(deprecated)]
                let __vitrina_dep = self.old;
                __vitrina_dep
            }
        }
        /// Sets `old`.
        #[deprecated(note = "use `within`")]
        pub const fn set_old(&mut self, __vitrina_value: ::core::primitive::bool) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.old = ::core::option::Option::Some(__vitrina_rhs);
            }
            self
        }
        /// Sets `old` and returns `self`.
        #[deprecated(note = "use `within`")]
        #[must_use]
        pub const fn with_old(mut self, __vitrina_value: ::core::primitive::bool) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.old = ::core::option::Option::Some(__vitrina_rhs);
            }
            self
        }
        /// Clears `old`.
        #[deprecated(note = "use `within`")]
        pub const fn clear_old(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            let __vitrina_rhs = ::core::option::Option::None;
            #[allow(deprecated)]
            {
                self.old = __vitrina_rhs;
            }
            self
        }
        /// Updates `old` in place with `f`.
        #[deprecated(note = "use `within`")]
        pub fn update_old(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::core::primitive::bool>
            )
        ) -> &mut Self {
            __vitrina_f(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.old;
                    __vitrina_dep
                }
            );
            self
        }
        /// Sets `old` to `value` (or `None` to clear it).
        #[deprecated(note = "use `within`")]
        pub const fn maybe_set_old(
            &mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::bool>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.old = __vitrina_rhs;
            }
            self
        }
        /// Sets `old` to `value` (or `None` to clear it) and returns `self`.
        #[deprecated(note = "use `within`")]
        #[must_use]
        pub const fn maybe_with_old(
            mut self,
            __vitrina_value: ::core::option::Option< ::core::primitive::bool>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.old = __vitrina_rhs;
            }
            self
        }
        /// Clears `old` and returns `self`.
        #[deprecated(note = "use `within`")]
        #[must_use]
        pub const fn without_old(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::core::primitive::bool> >();
            let __vitrina_rhs = ::core::option::Option::None;
            #[allow(deprecated)]
            {
                self.old = __vitrina_rhs;
            }
            self
        }
        /// Takes `old` out, leaving its default value.
        #[deprecated(note = "use `within`")]
        pub fn take_old(&mut self,) -> ::core::option::Option< ::core::primitive::bool> {
            ::core::mem::take(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.old;
                    __vitrina_dep
                }
            )
        }
    }
    impl ::vitrina::Viewable for UserOrdersArgs {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for UserOrdersArgs {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for UserOrdersArgs {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for UserOrdersArgs {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for UserOrdersArgs {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for UserOrdersArgs {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Query {
        user: ::core::option::Option<super::app::User> ,
        users: ::std::vec::Vec<super::app::User> ,
    }
    impl Query {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(__vitrina_users: ::std::vec::Vec<super::app::User>) -> Self {
            Self { user: ::core::option::Option::None, users: __vitrina_users, }
        }
        /// Creates a new `Query`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(users: ::std::vec::Vec<super::app::User>) -> Self {
            Self::__vitrina_ctor_0(users)
        }
        /// Returns `user` as an `Option` of a reference.
        pub const fn user(&self,) -> ::core::option::Option< &super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_ref(&self.user)
        }
        /// Returns `user` as an `Option` of a mutable reference.
        pub const fn user_mut(&mut self,) -> ::core::option::Option< &mut super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_mut(&mut self.user)
        }
        /// Returns `user` as an `Option` of a reference.
        pub const fn user_ref(&self,) -> ::core::option::Option< &super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_ref(&self.user)
        }
        /// Returns `user` as an `Option` of a mutable reference.
        pub const fn user_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_mut(&mut self.user)
        }
        /// Returns `user` by value, consuming `self`.
        pub fn into_user(self,) -> ::core::option::Option<super::app::User> {
            self.user
        }
        /// Sets `user`.
        pub fn set_user(&mut self, __vitrina_value: super::app::User) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.user = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `user` and returns `self`.
        #[must_use]
        pub fn with_user(mut self, __vitrina_value: super::app::User) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.user = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `user`.
        pub fn clear_user(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.user = ::core::option::Option::None;
            self
        }
        /// Updates `user` in place with `f`.
        pub fn update_user(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<super::app::User>)
        ) -> &mut Self {
            __vitrina_f(&mut self.user);
            self
        }
        /// Sets `user` to `value` (or `None` to clear it).
        pub fn maybe_set_user(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::User>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.user = __vitrina_value;
            self
        }
        /// Sets `user` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_user(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::User>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.user = __vitrina_value;
            self
        }
        /// Clears `user` and returns `self`.
        #[must_use]
        pub fn without_user(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.user = ::core::option::Option::None;
            self
        }
        /// Takes `user` out, leaving its default value.
        pub fn take_user(&mut self,) -> ::core::option::Option<super::app::User> {
            ::core::mem::take(&mut self.user)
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
    /// The arguments of `Query.user`.
    #[derive(Debug, Clone)]
    pub struct QueryUserArgs {
        id: ::packvec::Utf8Bytes,
    }
    impl QueryUserArgs {
        /// Creates a new `QueryUserArgs`.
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
    impl ::vitrina::Viewable for QueryUserArgs {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for QueryUserArgs {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for QueryUserArgs {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for QueryUserArgs {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for QueryUserArgs {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for QueryUserArgs {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
