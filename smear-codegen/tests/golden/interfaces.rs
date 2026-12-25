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
    /// A thing with an identity.
    pub trait Node: super::Typename {
        /// Its identity.
        fn id(&self) -> & ::core::primitive::str;
        fn name(&self) -> ::core::option::Option< & ::core::primitive::str> ;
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
    /// A thing with an identity.
    ///
    /// A value of any object type that implements `Node`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum NodeValue {
        User(super::app::User),
        Repo(super::app::Repo),
    }
    #[allow(clippy::large_enum_variant)]
    impl NodeValue {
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
                super::app::NodeValue::Repo(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Node for super::app::NodeValue {
        fn id(&self) -> & ::core::primitive::str {
            match self {
                super::app::NodeValue::User(__value) => super::app::Node::id(__value),
                super::app::NodeValue::Repo(__value) => super::app::Node::id(__value),
            }
        }
        fn name(&self) -> ::core::option::Option< & ::core::primitive::str> {
            match self {
                super::app::NodeValue::User(__value) => super::app::Node::name(__value),
                super::app::NodeValue::Repo(__value) => super::app::Node::name(__value),
            }
        }
    }
    pub trait Resource: super::Typename + super::app::Node {
        fn url(&self) -> & ::core::primitive::str;
        /// Those who watch it.
        fn watchers(&self) -> &[super::app::User];
        #[deprecated(note = "read `name`")]
        fn label(&self) -> ::core::option::Option< & ::core::primitive::str> ;
    }
    /// What every object that implements `Resource` has and no trait object can carry.
    pub trait ResourceExt: super::app::Resource {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// A value of any object type that implements `Resource`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum ResourceValue {
        Repo(super::app::Repo),
    }
    #[allow(clippy::large_enum_variant)]
    impl ResourceValue {
        /// Returns whether `self` is `Repo`.
        pub const fn is_repo(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `Repo`, panicking on any other variant.
        pub fn unwrap_repo(self,) -> super::app::Repo {
            match self {
                Self::Repo(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `Repo`, panicking on any other variant.
        pub const fn unwrap_repo_ref(&self,) -> &super::app::Repo {
            match *self {
                Self::Repo(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `Repo`, panicking on any other variant.
        pub const fn unwrap_repo_mut(&mut self,) -> &mut super::app::Repo {
            match *self {
                Self::Repo(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `Repo`, or `Err(self)` on any other variant.
        pub fn try_unwrap_repo(self,) -> ::core::result::Result<super::app::Repo, Self> {
            match self {
                Self::Repo(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `Repo`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_repo_ref(&self,) -> ::core::result::Result< &super::app::Repo, &Self> {
            match *self {
                Self::Repo(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `Repo`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_repo_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Repo, &mut Self> {
            match *self {
                Self::Repo(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for ResourceValue {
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
    impl ::vitrina::ViewableMut for ResourceValue {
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
    impl ::vitrina::ConstViewable for ResourceValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for ResourceValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for ResourceValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for ResourceValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::ResourceValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::ResourceValue::Repo(__value) => super::Typename::typename(__value),
            }
        }
    }
    #[allow(deprecated)]
    impl super::app::Resource for super::app::ResourceValue {
        fn url(&self) -> & ::core::primitive::str {
            match self {
                super::app::ResourceValue::Repo(__value) => super::app::Resource::url(__value),
            }
        }
        fn watchers(&self) -> &[super::app::User] {
            match self {
                super::app::ResourceValue::Repo(__value) => super::app::Resource::watchers(__value),
            }
        }
        fn label(&self) -> ::core::option::Option< & ::core::primitive::str> {
            match self {
                super::app::ResourceValue::Repo(__value) => super::app::Resource::label(__value),
            }
        }
    }
    impl super::app::Node for super::app::ResourceValue {
        fn id(&self) -> & ::core::primitive::str {
            match self {
                super::app::ResourceValue::Repo(__value) => super::app::Node::id(__value),
            }
        }
        fn name(&self) -> ::core::option::Option< & ::core::primitive::str> {
            match self {
                super::app::ResourceValue::Repo(__value) => super::app::Node::name(__value),
            }
        }
    }
    /// Nothing implements it.
    pub trait Lonely: super::Typename {
        fn n(&self) -> ::core::primitive::i32;
    }
    /// What every object that implements `Lonely` has and no trait object can carry.
    pub trait LonelyExt: super::app::Lonely {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// Nothing implements it.
    ///
    /// A value of any object type that implements `Lonely`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum LonelyValue {}
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for LonelyValue {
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
    impl ::vitrina::ViewableMut for LonelyValue {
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
    impl ::vitrina::ConstViewable for LonelyValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for LonelyValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for LonelyValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for LonelyValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::LonelyValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match *self {}
        }
    }
    impl super::app::Lonely for super::app::LonelyValue {
        fn n(&self) -> ::core::primitive::i32 {
            match *self {}
        }
    }
    /// Someone.
    #[derive(Debug, Clone)]
    pub struct User {
        id: ::packvec::Utf8Bytes,
        name: ::packvec::Utf8Bytes,
    }
    impl User {
        /// Creates a new `User`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(id: ::packvec::Utf8Bytes, name: ::packvec::Utf8Bytes) -> Self {
            Self { id, name, }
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
        /// Sets `name`.
        pub fn set_name(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.name = __vitrina_value;
            self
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
        pub fn take_name(&mut self,) -> ::packvec::Utf8Bytes { ::core::mem::take(&mut self.name) }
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
        fn name(&self) -> ::core::option::Option< & ::core::primitive::str> {
            ::core::option::Option::Some(< ::packvec::Utf8Bytes> ::as_str(&self.name))
        }
    }
    impl super::app::NodeExt for super::app::User {
        const TYPENAME: &'static ::core::primitive::str = "User";
        type Value = super::app::NodeValue;
        fn into_value(self) -> super::app::NodeValue {
            super::app::NodeValue::User(self)
        }
    }
    #[derive(Debug, Clone)]
    pub struct Repo {
        id: ::packvec::Utf8Bytes,
        name: ::core::option::Option< ::packvec::Utf8Bytes> ,
        url: ::packvec::Utf8Bytes,
        watchers: ::std::vec::Vec<super::app::User> ,
        #[deprecated(note = "read `name`")]
        label: ::core::option::Option< ::packvec::Utf8Bytes> ,
        owner: ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > ,
    }
    impl Repo {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0_build(
            __vitrina_f0: ::packvec::Utf8Bytes,
            __vitrina_f1: ::core::option::Option< ::packvec::Utf8Bytes> ,
            __vitrina_f2: ::packvec::Utf8Bytes,
            __vitrina_f3: ::std::vec::Vec<super::app::User> ,
            __vitrina_f4: ::core::option::Option< ::packvec::Utf8Bytes> ,
            __vitrina_f5: ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> >
        ) -> Self {
            Self {
                id: __vitrina_f0,
                name: __vitrina_f1,
                url: __vitrina_f2,
                watchers: __vitrina_f3,
                #[allow(deprecated)]
                label: __vitrina_f4,
                owner: __vitrina_f5,
            }
        }
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_id: ::packvec::Utf8Bytes,
            __vitrina_url: ::packvec::Utf8Bytes,
            __vitrina_watchers: ::std::vec::Vec<super::app::User>
        ) -> Self {
            Self::__vitrina_ctor_0_build(
                __vitrina_id,
                ::core::option::Option::None,
                __vitrina_url,
                __vitrina_watchers,
                ::core::option::Option::None,
                ::core::option::Option::None
            )
        }
        /// Creates a new `Repo`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            id: ::packvec::Utf8Bytes,
            url: ::packvec::Utf8Bytes,
            watchers: ::std::vec::Vec<super::app::User>
        ) -> Self {
            Self::__vitrina_ctor_0(id, url, watchers)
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
        /// Returns the pinned view of `url`.
        pub fn url(&self,) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.url)
        }
        /// Returns a mutable reference to `url`.
        pub const fn url_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.url
        }
        /// Returns a reference to `url`.
        pub const fn url_ref(&self,) -> & ::packvec::Utf8Bytes {
            &self.url
        }
        /// Returns a mutable reference to `url`.
        pub const fn url_ref_mut(&mut self,) -> &mut ::packvec::Utf8Bytes {
            &mut self.url
        }
        /// Returns `url` by value, consuming `self`.
        pub fn into_url(self,) -> ::packvec::Utf8Bytes {
            self.url
        }
        /// Sets `url`.
        pub fn set_url(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            self.url = __vitrina_value;
            self
        }
        /// Sets `url` and returns `self`.
        #[must_use]
        pub fn with_url(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            self.url = __vitrina_value;
            self
        }
        /// Clears `url`.
        pub fn clear_url(&mut self,) -> &mut Self {
            self.url = ::core::default::Default::default();
            self
        }
        /// Updates `url` in place with `f`.
        pub fn update_url(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::packvec::Utf8Bytes)
        ) -> &mut Self {
            __vitrina_f(&mut self.url);
            self
        }
        /// Clears `url` and returns `self`.
        #[must_use]
        pub fn without_url(mut self,) -> Self {
            self.url = ::core::default::Default::default();
            self
        }
        /// Takes `url` out, leaving its default value.
        pub fn take_url(&mut self,) -> ::packvec::Utf8Bytes {
            ::core::mem::take(&mut self.url)
        }
        /// Returns the pinned view of `watchers`.
        pub const fn watchers(&self,) -> &[super::app::User] {
            ::std::vec::Vec::as_slice(&self.watchers)
        }
        /// Returns the pinned mutable view of `watchers`.
        pub const fn watchers_mut(&mut self,) -> &mut [super::app::User] {
            ::std::vec::Vec::as_mut_slice(&mut self.watchers)
        }
        /// Returns a reference to `watchers`.
        pub const fn watchers_ref(&self,) -> & ::std::vec::Vec<super::app::User> {
            &self.watchers
        }
        /// Returns a mutable reference to `watchers`.
        pub const fn watchers_ref_mut(&mut self,) -> &mut ::std::vec::Vec<super::app::User> {
            &mut self.watchers
        }
        /// Returns `watchers` by value, consuming `self`.
        pub fn into_watchers(self,) -> ::std::vec::Vec<super::app::User> {
            self.watchers
        }
        /// Sets `watchers`.
        pub fn set_watchers(
            &mut self,
            __vitrina_value: ::std::vec::Vec<super::app::User>
        ) -> &mut Self {
            self.watchers = __vitrina_value;
            self
        }
        /// Sets `watchers` and returns `self`.
        #[must_use]
        pub fn with_watchers(mut self, __vitrina_value: ::std::vec::Vec<super::app::User>) -> Self {
            self.watchers = __vitrina_value;
            self
        }
        /// Clears `watchers`.
        pub fn clear_watchers(&mut self,) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.watchers,
                0
            );
            self
        }
        /// Updates `watchers` in place with `f`.
        pub fn update_watchers(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec<super::app::User>)
        ) -> &mut Self {
            __vitrina_f(&mut self.watchers);
            self
        }
        /// Clears `watchers` and returns `self`.
        #[must_use]
        pub fn without_watchers(mut self,) -> Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.watchers,
                0
            );
            self
        }
        /// Takes `watchers` out, leaving its default value.
        pub fn take_watchers(&mut self,) -> ::std::vec::Vec<super::app::User> {
            ::core::mem::take(&mut self.watchers)
        }
        /// Returns the number of items in `watchers`.
        pub fn watchers_len(&self,) -> ::core::primitive::usize {
            <[
                super::app::User
            ]> ::len(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(
                    &self.watchers
                )
            )
        }
        /// Returns whether `watchers` is empty.
        pub fn watchers_is_empty(&self,) -> ::core::primitive::bool {
            <[
                super::app::User
            ]> ::is_empty(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(
                    &self.watchers
                )
            )
        }
        /// Returns the item of `watchers` at `index`, if any.
        pub fn watchers_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &super::app::User> {
            <[
                super::app::User
            ]> ::get(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(
                    &self.watchers
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `watchers` at `index`, mutably, if any.
        pub fn watchers_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut super::app::User> {
            <[
                super::app::User
            ]> ::get_mut(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.watchers
                ),
                __vitrina_index
            )
        }
        /// Returns whether `watchers` contains `value`.
        pub fn watchers_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec<super::app::User> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec<super::app::User> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.watchers,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `watchers`.
        pub fn watchers_iter(&self,) -> ::core::slice::Iter<'_, super::app::User> {
            <[
                super::app::User
            ]> ::iter(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(
                    &self.watchers
                )
            )
        }
        /// Returns a mutable iterator over the items of `watchers`.
        pub fn watchers_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, super::app::User> {
            <[
                super::app::User
            ]> ::iter_mut(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.watchers
                )
            )
        }
        /// Appends `value` to `watchers`.
        pub fn watchers_push(&mut self, __vitrina_value: super::app::User) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::push(
                &mut self.watchers,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `watchers`.
        pub fn watchers_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = super::app::User>
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::extend_from(
                &mut self.watchers,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `watchers` at `index`.
        pub fn watchers_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: super::app::User
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::insert(
                &mut self.watchers,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `watchers` at `index`.
        pub fn watchers_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> super::app::User {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::remove(
                &mut self.watchers,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `watchers`, if any.
        pub fn watchers_pop(&mut self,) -> ::core::option::Option<super::app::User> {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::pop(&mut self.watchers)
        }
        /// Keeps only the items of `watchers` for which `f` returns `true`.
        pub fn watchers_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(&super::app::User) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::retain(
                &mut self.watchers,
                __vitrina_f
            );
            self
        }
        /// Shortens `watchers` to at most `len` items.
        pub fn watchers_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.watchers,
                __vitrina_len
            );
            self
        }
        /// Returns the pinned view of `label`.
        #[deprecated(note = "read `name`")]
        #[allow(clippy::unnecessary_unwrap)]
        pub fn label(&self,) -> ::core::option::Option< & ::core::primitive::str> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            if ::core::option::Option::is_some(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &self.label;
                    __vitrina_dep
                }
            ) {
                ::core::option::Option::Some(
                    < ::packvec::Utf8Bytes> ::as_str(
                        ::core::option::Option::unwrap(
                            ::core::option::Option::as_ref(
                                {
                                    #[allow(deprecated)]
                                    let __vitrina_dep = &self.label;
                                    __vitrina_dep
                                }
                            )
                        )
                    )
                )
            } else { ::core::option::Option::None }
        }
        /// Returns `label` as an `Option` of a mutable reference.
        #[deprecated(note = "read `name`")]
        pub const fn label_mut(&mut self,) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.label;
                    __vitrina_dep
                }
            )
        }
        /// Returns `label` as an `Option` of a reference.
        #[deprecated(note = "read `name`")]
        pub const fn label_ref(&self,) -> ::core::option::Option< & ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_ref(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &self.label;
                    __vitrina_dep
                }
            )
        }
        /// Returns `label` as an `Option` of a mutable reference.
        #[deprecated(note = "read `name`")]
        pub const fn label_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::packvec::Utf8Bytes> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            ::core::option::Option::as_mut(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.label;
                    __vitrina_dep
                }
            )
        }
        /// Returns `label` by value, consuming `self`.
        #[deprecated(note = "read `name`")]
        pub fn into_label(self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            {
                #[allow(deprecated)]
                let __vitrina_dep = self.label;
                __vitrina_dep
            }
        }
        /// Sets `label`.
        #[deprecated(note = "read `name`")]
        pub fn set_label(&mut self, __vitrina_value: ::packvec::Utf8Bytes) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.label = ::core::option::Option::Some(__vitrina_rhs);
            }
            self
        }
        /// Sets `label` and returns `self`.
        #[deprecated(note = "read `name`")]
        #[must_use]
        pub fn with_label(mut self, __vitrina_value: ::packvec::Utf8Bytes) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.label = ::core::option::Option::Some(__vitrina_rhs);
            }
            self
        }
        /// Clears `label`.
        #[deprecated(note = "read `name`")]
        pub fn clear_label(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = ::core::option::Option::None;
            #[allow(deprecated)]
            {
                self.label = __vitrina_rhs;
            }
            self
        }
        /// Updates `label` in place with `f`.
        #[deprecated(note = "read `name`")]
        pub fn update_label(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::packvec::Utf8Bytes>
            )
        ) -> &mut Self {
            __vitrina_f(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.label;
                    __vitrina_dep
                }
            );
            self
        }
        /// Sets `label` to `value` (or `None` to clear it).
        #[deprecated(note = "read `name`")]
        pub fn maybe_set_label(
            &mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.label = __vitrina_rhs;
            }
            self
        }
        /// Sets `label` to `value` (or `None` to clear it) and returns `self`.
        #[deprecated(note = "read `name`")]
        #[must_use]
        pub fn maybe_with_label(
            mut self,
            __vitrina_value: ::core::option::Option< ::packvec::Utf8Bytes>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = __vitrina_value;
            #[allow(deprecated)]
            {
                self.label = __vitrina_rhs;
            }
            self
        }
        /// Clears `label` and returns `self`.
        #[deprecated(note = "read `name`")]
        #[must_use]
        pub fn without_label(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::packvec::Utf8Bytes> >();
            let __vitrina_rhs = ::core::option::Option::None;
            #[allow(deprecated)]
            {
                self.label = __vitrina_rhs;
            }
            self
        }
        /// Takes `label` out, leaving its default value.
        #[deprecated(note = "read `name`")]
        pub fn take_label(&mut self,) -> ::core::option::Option< ::packvec::Utf8Bytes> {
            ::core::mem::take(
                {
                    #[allow(deprecated)]
                    let __vitrina_dep = &mut self.label;
                    __vitrina_dep
                }
            )
        }
        /// Returns the view of `owner`.
        pub const fn owner(&self,) -> ::vitrina::View<'_, ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > > {
            << ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > as ::vitrina::ConstViewable> ::Viewer> ::view(
                & < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > as ::vitrina::ConstViewable> ::VIEWER,
                &self.owner
            )
        }
        /// Returns the mutable view of `owner`.
        pub const fn owner_mut(&mut self,) -> ::vitrina::ViewMut<'_, ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > > {
            << ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > as ::vitrina::ConstViewableMut> ::ViewerMut> ::view_mut(
                & < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > as ::vitrina::ConstViewableMut> ::VIEWER_MUT,
                &mut self.owner
            )
        }
        /// Returns `owner` as an `Option` of a reference.
        pub const fn owner_ref(
            &self,
        ) -> ::core::option::Option< & ::std::boxed::Box<super::app::NodeValue> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > >();
            ::core::option::Option::as_ref(&self.owner)
        }
        /// Returns `owner` as an `Option` of a mutable reference.
        pub const fn owner_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut ::std::boxed::Box<super::app::NodeValue> > {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > >();
            ::core::option::Option::as_mut(&mut self.owner)
        }
        /// Returns `owner` by value, consuming `self`.
        pub fn into_owner(
            self,
        ) -> ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > {
            self.owner
        }
        /// Sets `owner`.
        pub fn set_owner(
            &mut self,
            __vitrina_value: ::std::boxed::Box<super::app::NodeValue>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > >();
            self.owner = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `owner` and returns `self`.
        #[must_use]
        pub fn with_owner(
            mut self,
            __vitrina_value: ::std::boxed::Box<super::app::NodeValue>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > >();
            self.owner = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `owner`.
        pub fn clear_owner(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > >();
            self.owner = ::core::option::Option::None;
            self
        }
        /// Updates `owner` in place with `f`.
        pub fn update_owner(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.owner);
            self
        }
        /// Sets `owner` to `value` (or `None` to clear it).
        pub fn maybe_set_owner(
            &mut self,
            __vitrina_value: ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> >
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > >();
            self.owner = __vitrina_value;
            self
        }
        /// Sets `owner` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_owner(
            mut self,
            __vitrina_value: ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> >
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > >();
            self.owner = __vitrina_value;
            self
        }
        /// Clears `owner` and returns `self`.
        #[must_use]
        pub fn without_owner(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > >();
            self.owner = ::core::option::Option::None;
            self
        }
        /// Takes `owner` out, leaving its default value.
        pub fn take_owner(
            &mut self,
        ) -> ::core::option::Option< ::std::boxed::Box<super::app::NodeValue> > {
            ::core::mem::take(&mut self.owner)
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
    impl super::Typename for super::app::Repo {
        fn typename(&self) -> &'static ::core::primitive::str {
            "Repo"
        }
    }
    impl super::app::Node for super::app::Repo {
        fn id(&self) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.id)
        }
        fn name(&self) -> ::core::option::Option< & ::core::primitive::str> {
            match &self.name {
                ::core::option::Option::Some(
                    __value
                ) => ::core::option::Option::Some(< ::packvec::Utf8Bytes> ::as_str(__value)),
                ::core::option::Option::None => ::core::option::Option::None,
            }
        }
    }
    impl super::app::NodeExt for super::app::Repo {
        const TYPENAME: &'static ::core::primitive::str = "Repo";
        type Value = super::app::NodeValue;
        fn into_value(self) -> super::app::NodeValue {
            super::app::NodeValue::Repo(self)
        }
    }
    #[allow(deprecated)]
    impl super::app::Resource for super::app::Repo {
        fn url(&self) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.url)
        }
        fn watchers(&self) -> &[super::app::User] {
            ::std::vec::Vec::as_slice(&self.watchers)
        }
        fn label(&self) -> ::core::option::Option< & ::core::primitive::str> {
            match &self.label {
                ::core::option::Option::Some(
                    __value
                ) => ::core::option::Option::Some(< ::packvec::Utf8Bytes> ::as_str(__value)),
                ::core::option::Option::None => ::core::option::Option::None,
            }
        }
    }
    impl super::app::ResourceExt for super::app::Repo {
        const TYPENAME: &'static ::core::primitive::str = "Repo";
        type Value = super::app::ResourceValue;
        fn into_value(self) -> super::app::ResourceValue {
            super::app::ResourceValue::Repo(self)
        }
    }
}
