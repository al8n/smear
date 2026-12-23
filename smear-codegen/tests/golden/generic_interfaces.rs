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
impl ::vitrina::Nullness<self::Scope> for self::app::User {
    type NonNull = Self;
}
pub mod app {
    /// A thing with an identity.
    pub trait Node: super::Typename {
        fn id(&self) -> & ::core::primitive::str;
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
    }
    /// What leads to one thing.
    pub trait Edge<T> : super::Typename {
        fn node(&self) -> &T;
    }
    /// What every object that implements `Edge` has and no trait object can carry.
    pub trait EdgeExt<T> : super::app::Edge<T> {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// What leads to one thing.
    ///
    /// A value of any object type that implements `Edge<User>`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum EdgeUserValue {
        UserEdge(super::app::UserEdge),
    }
    #[allow(clippy::large_enum_variant)]
    impl EdgeUserValue {
        /// Returns whether `self` is `UserEdge`.
        pub const fn is_user_edge(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `UserEdge`, panicking on any other variant.
        pub fn unwrap_user_edge(self,) -> super::app::UserEdge {
            match self {
                Self::UserEdge(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `UserEdge`, panicking on any other variant.
        pub const fn unwrap_user_edge_ref(&self,) -> &super::app::UserEdge {
            match *self {
                Self::UserEdge(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `UserEdge`, panicking on any other variant.
        pub const fn unwrap_user_edge_mut(&mut self,) -> &mut super::app::UserEdge {
            match *self {
                Self::UserEdge(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `UserEdge`, or `Err(self)` on any other variant.
        pub fn try_unwrap_user_edge(self,) -> ::core::result::Result<super::app::UserEdge, Self> {
            match self {
                Self::UserEdge(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `UserEdge`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_user_edge_ref(
            &self,
        ) -> ::core::result::Result< &super::app::UserEdge, &Self> {
            match *self {
                Self::UserEdge(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `UserEdge`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_user_edge_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::UserEdge, &mut Self> {
            match *self {
                Self::UserEdge(
                    ref mut __vitrina_value
                ) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for EdgeUserValue {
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
    impl ::vitrina::ViewableMut for EdgeUserValue {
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
    impl ::vitrina::ConstViewable for EdgeUserValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for EdgeUserValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for EdgeUserValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for EdgeUserValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::EdgeUserValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::EdgeUserValue::UserEdge(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Edge<super::app::User> for super::app::EdgeUserValue {
        fn node(&self) -> &super::app::User {
            match self {
                super::app::EdgeUserValue::UserEdge(
                    __value
                ) => <super::app::UserEdge as super::app::Edge<super::app::User> > ::node(__value),
            }
        }
    }
    /// What holds things of one kind.
    pub trait Holder<T: ::vitrina::Nullness<super::Scope> > : super::Typename {
        fn item(&self) -> &T::NonNull;
        fn maybe(&self) -> &T;
        fn items(&self) -> &[T::NonNull];
    }
    /// What every object that implements `Holder` has and no trait object can carry.
    pub trait HolderExt<T: ::vitrina::Nullness<super::Scope> > : super::app::Holder<T> {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
    }
    pub trait Shelf<T: ::vitrina::Nullness<super::Scope> > : super::Typename + super::app::Holder<T>
    where
        T::NonNull: super::app::Node {}
    /// What every object that implements `Shelf` has and no trait object can carry.
    pub trait ShelfExt<T: ::vitrina::Nullness<super::Scope> > : super::app::Shelf<T>
    where
        T::NonNull: super::app::Node {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
    }
    pub trait Count<T> : super::Typename {
        fn n(&self) -> ::core::option::Option< ::core::primitive::i32> ;
    }
    /// What every object that implements `Count` has and no trait object can carry.
    pub trait CountExt<T> : super::app::Count<T> {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// A value of any object type that implements `Count<Int>`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum CountI32Value {
        Twice(super::app::Twice),
    }
    #[allow(clippy::large_enum_variant)]
    impl CountI32Value {
        /// Returns whether `self` is `Twice`.
        pub const fn is_twice(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `Twice`, panicking on any other variant.
        pub fn unwrap_twice(self,) -> super::app::Twice {
            match self {
                Self::Twice(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `Twice`, panicking on any other variant.
        pub const fn unwrap_twice_ref(&self,) -> &super::app::Twice {
            match *self {
                Self::Twice(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `Twice`, panicking on any other variant.
        pub const fn unwrap_twice_mut(&mut self,) -> &mut super::app::Twice {
            match *self {
                Self::Twice(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `Twice`, or `Err(self)` on any other variant.
        pub fn try_unwrap_twice(self,) -> ::core::result::Result<super::app::Twice, Self> {
            match self {
                Self::Twice(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `Twice`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_twice_ref(&self,) -> ::core::result::Result< &super::app::Twice, &Self> {
            match *self {
                Self::Twice(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `Twice`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_twice_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Twice, &mut Self> {
            match *self {
                Self::Twice(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for CountI32Value {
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
    impl ::vitrina::ViewableMut for CountI32Value {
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
    impl ::vitrina::ConstViewable for CountI32Value {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for CountI32Value {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for CountI32Value {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for CountI32Value {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::CountI32Value {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::CountI32Value::Twice(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Count< ::core::option::Option< ::core::primitive::i32> > for super::app::CountI32Value {
        fn n(&self) -> ::core::option::Option< ::core::primitive::i32> {
            match self {
                super::app::CountI32Value::Twice(
                    __value
                ) => <super::app::Twice as super::app::Count< ::core::option::Option< ::core::primitive::i32> > > ::n(
                    __value
                ),
            }
        }
    }
    /// A value of any object type that implements `Count<Int!>`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum CountI32NonNullValue {
        Twice(super::app::Twice),
    }
    #[allow(clippy::large_enum_variant)]
    impl CountI32NonNullValue {
        /// Returns whether `self` is `Twice`.
        pub const fn is_twice(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `Twice`, panicking on any other variant.
        pub fn unwrap_twice(self,) -> super::app::Twice {
            match self {
                Self::Twice(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `Twice`, panicking on any other variant.
        pub const fn unwrap_twice_ref(&self,) -> &super::app::Twice {
            match *self {
                Self::Twice(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `Twice`, panicking on any other variant.
        pub const fn unwrap_twice_mut(&mut self,) -> &mut super::app::Twice {
            match *self {
                Self::Twice(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `Twice`, or `Err(self)` on any other variant.
        pub fn try_unwrap_twice(self,) -> ::core::result::Result<super::app::Twice, Self> {
            match self {
                Self::Twice(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `Twice`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_twice_ref(&self,) -> ::core::result::Result< &super::app::Twice, &Self> {
            match *self {
                Self::Twice(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `Twice`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_twice_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Twice, &mut Self> {
            match *self {
                Self::Twice(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for CountI32NonNullValue {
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
    impl ::vitrina::ViewableMut for CountI32NonNullValue {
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
    impl ::vitrina::ConstViewable for CountI32NonNullValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for CountI32NonNullValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for CountI32NonNullValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for CountI32NonNullValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::CountI32NonNullValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::CountI32NonNullValue::Twice(
                    __value
                ) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Count< ::core::primitive::i32> for super::app::CountI32NonNullValue {
        fn n(&self) -> ::core::option::Option< ::core::primitive::i32> {
            match self {
                super::app::CountI32NonNullValue::Twice(
                    __value
                ) => <super::app::Twice as super::app::Count< ::core::primitive::i32> > ::n(
                    __value
                ),
            }
        }
    }
    pub trait Named: super::Typename + super::app::Count< ::core::option::Option< ::core::primitive::i32> > {}
    /// What every object that implements `Named` has and no trait object can carry.
    pub trait NamedExt: super::app::Named {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// A value of any object type that implements `Named`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum NamedValue {
        Twice(super::app::Twice),
    }
    #[allow(clippy::large_enum_variant)]
    impl NamedValue {
        /// Returns whether `self` is `Twice`.
        pub const fn is_twice(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `Twice`, panicking on any other variant.
        pub fn unwrap_twice(self,) -> super::app::Twice {
            match self {
                Self::Twice(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `Twice`, panicking on any other variant.
        pub const fn unwrap_twice_ref(&self,) -> &super::app::Twice {
            match *self {
                Self::Twice(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `Twice`, panicking on any other variant.
        pub const fn unwrap_twice_mut(&mut self,) -> &mut super::app::Twice {
            match *self {
                Self::Twice(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `Twice`, or `Err(self)` on any other variant.
        pub fn try_unwrap_twice(self,) -> ::core::result::Result<super::app::Twice, Self> {
            match self {
                Self::Twice(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `Twice`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_twice_ref(&self,) -> ::core::result::Result< &super::app::Twice, &Self> {
            match *self {
                Self::Twice(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `Twice`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_twice_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Twice, &mut Self> {
            match *self {
                Self::Twice(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for NamedValue {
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
    impl ::vitrina::ViewableMut for NamedValue {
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
    impl ::vitrina::ConstViewable for NamedValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for NamedValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for NamedValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for NamedValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::NamedValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::NamedValue::Twice(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Named for super::app::NamedValue {}
    impl super::app::Count< ::core::option::Option< ::core::primitive::i32> > for super::app::NamedValue {
        fn n(&self) -> ::core::option::Option< ::core::primitive::i32> {
            match self {
                super::app::NamedValue::Twice(
                    __value
                ) => <super::app::Twice as super::app::Count< ::core::option::Option< ::core::primitive::i32> > > ::n(
                    __value
                ),
            }
        }
    }
    /// What lends another.
    pub trait Rack: super::Typename {
        fn count(
            &self
        ) -> ::core::option::Option< &dyn super::app::Count< ::core::option::Option< ::core::primitive::i32> > > ;
    }
    /// What every object that implements `Rack` has and no trait object can carry.
    pub trait RackExt: super::app::Rack {
        /// The name of the object type in the schema.
        const TYPENAME: &'static ::core::primitive::str;
        /// The enum that holds any object that implements the interface.
        type Value;
        /// This object, as a value of that enum.
        fn into_value(self) -> Self::Value
        where
            Self: ::core::marker::Sized;
    }
    /// What lends another.
    ///
    /// A value of any object type that implements `Rack`.
    #[derive(Debug, Clone)]
    #[allow(clippy::large_enum_variant)]
    pub enum RackValue {
        Stand(super::app::Stand),
    }
    #[allow(clippy::large_enum_variant)]
    impl RackValue {
        /// Returns whether `self` is `Stand`.
        pub const fn is_stand(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the payload of `Stand`, panicking on any other variant.
        pub fn unwrap_stand(self,) -> super::app::Stand {
            match self {
                Self::Stand(__vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a reference to the payload of `Stand`, panicking on any other variant.
        pub const fn unwrap_stand_ref(&self,) -> &super::app::Stand {
            match *self {
                Self::Stand(ref __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns a mutable reference to the payload of `Stand`, panicking on any other variant.
        pub const fn unwrap_stand_mut(&mut self,) -> &mut super::app::Stand {
            match *self {
                Self::Stand(ref mut __vitrina_value) => __vitrina_value,
            }
        }
        /// Returns the payload of `Stand`, or `Err(self)` on any other variant.
        pub fn try_unwrap_stand(self,) -> ::core::result::Result<super::app::Stand, Self> {
            match self {
                Self::Stand(__vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a reference to the payload of `Stand`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_stand_ref(&self,) -> ::core::result::Result< &super::app::Stand, &Self> {
            match *self {
                Self::Stand(ref __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
        /// Returns a mutable reference to the payload of `Stand`, or `Err(self)` on any other variant.
        pub const fn try_unwrap_stand_mut(
            &mut self,
        ) -> ::core::result::Result< &mut super::app::Stand, &mut Self> {
            match *self {
                Self::Stand(ref mut __vitrina_value) => ::core::result::Result::Ok(__vitrina_value),
            }
        }
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::Viewable for RackValue {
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
    impl ::vitrina::ViewableMut for RackValue {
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
    impl ::vitrina::ConstViewable for RackValue {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstViewableMut for RackValue {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewable for RackValue {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::large_enum_variant)]
    impl ::vitrina::ConstOptionViewableMut for RackValue {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::RackValue {
        fn typename(&self) -> &'static ::core::primitive::str {
            match self {
                super::app::RackValue::Stand(__value) => super::Typename::typename(__value),
            }
        }
    }
    impl super::app::Rack for super::app::RackValue {
        fn count(
            &self
        ) -> ::core::option::Option< &dyn super::app::Count< ::core::option::Option< ::core::primitive::i32> > > {
            match self {
                super::app::RackValue::Stand(__value) => super::app::Rack::count(__value),
            }
        }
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
    impl super::Typename for super::app::User {
        fn typename(&self) -> &'static ::core::primitive::str {
            "User"
        }
    }
    impl super::app::Node for super::app::User {
        fn id(&self) -> & ::core::primitive::str {
            < ::packvec::Utf8Bytes> ::as_str(&self.id)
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
    pub struct UserEdge {
        node: super::app::User,
    }
    impl UserEdge {
        /// Creates a new `UserEdge`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(node: super::app::User) -> Self {
            Self { node, }
        }
        /// Returns a reference to `node`.
        pub const fn node(&self,) -> &super::app::User {
            &self.node
        }
        /// Returns a mutable reference to `node`.
        pub const fn node_mut(&mut self,) -> &mut super::app::User {
            &mut self.node
        }
        /// Returns a reference to `node`.
        pub const fn node_ref(&self,) -> &super::app::User {
            &self.node
        }
        /// Returns a mutable reference to `node`.
        pub const fn node_ref_mut(&mut self,) -> &mut super::app::User {
            &mut self.node
        }
        /// Returns `node` by value, consuming `self`.
        pub fn into_node(self,) -> super::app::User {
            self.node
        }
        /// Sets `node`.
        pub fn set_node(&mut self, __vitrina_value: super::app::User) -> &mut Self {
            self.node = __vitrina_value;
            self
        }
        /// Sets `node` and returns `self`.
        #[must_use]
        pub fn with_node(mut self, __vitrina_value: super::app::User) -> Self {
            self.node = __vitrina_value;
            self
        }
        /// Updates `node` in place with `f`.
        pub fn update_node(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::User)
        ) -> &mut Self {
            __vitrina_f(&mut self.node);
            self
        }
    }
    impl ::vitrina::Viewable for UserEdge {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for UserEdge {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for UserEdge {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for UserEdge {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for UserEdge {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for UserEdge {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::UserEdge {
        fn typename(&self) -> &'static ::core::primitive::str {
            "UserEdge"
        }
    }
    impl super::app::Edge<super::app::User> for super::app::UserEdge {
        fn node(&self) -> &super::app::User {
            &self.node
        }
    }
    impl super::app::EdgeExt<super::app::User> for super::app::UserEdge {
        const TYPENAME: &'static ::core::primitive::str = "UserEdge";
        type Value = super::app::EdgeUserValue;
        fn into_value(self) -> super::app::EdgeUserValue {
            super::app::EdgeUserValue::UserEdge(self)
        }
    }
    #[derive(Debug, Clone)]
    pub struct Users {
        item: super::app::User,
        maybe: ::core::option::Option<super::app::User> ,
        items: ::std::vec::Vec<super::app::User> ,
    }
    impl Users {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_item: super::app::User,
            __vitrina_items: ::std::vec::Vec<super::app::User>
        ) -> Self {
            Self {
                item: __vitrina_item,
                maybe: ::core::option::Option::None,
                items: __vitrina_items,
            }
        }
        /// Creates a new `Users`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(item: super::app::User, items: ::std::vec::Vec<super::app::User>) -> Self {
            Self::__vitrina_ctor_0(item, items)
        }
        /// Returns a reference to `item`.
        pub const fn item(&self,) -> &super::app::User {
            &self.item
        }
        /// Returns a mutable reference to `item`.
        pub const fn item_mut(&mut self,) -> &mut super::app::User {
            &mut self.item
        }
        /// Returns a reference to `item`.
        pub const fn item_ref(&self,) -> &super::app::User {
            &self.item
        }
        /// Returns a mutable reference to `item`.
        pub const fn item_ref_mut(&mut self,) -> &mut super::app::User {
            &mut self.item
        }
        /// Returns `item` by value, consuming `self`.
        pub fn into_item(self,) -> super::app::User {
            self.item
        }
        /// Sets `item`.
        pub fn set_item(&mut self, __vitrina_value: super::app::User) -> &mut Self {
            self.item = __vitrina_value;
            self
        }
        /// Sets `item` and returns `self`.
        #[must_use]
        pub fn with_item(mut self, __vitrina_value: super::app::User) -> Self {
            self.item = __vitrina_value;
            self
        }
        /// Updates `item` in place with `f`.
        pub fn update_item(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut super::app::User)
        ) -> &mut Self {
            __vitrina_f(&mut self.item);
            self
        }
        /// Returns `maybe` as an `Option` of a reference.
        pub const fn maybe(&self,) -> ::core::option::Option< &super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_ref(&self.maybe)
        }
        /// Returns `maybe` as an `Option` of a mutable reference.
        pub const fn maybe_mut(&mut self,) -> ::core::option::Option< &mut super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_mut(&mut self.maybe)
        }
        /// Returns `maybe` as an `Option` of a reference.
        pub const fn maybe_ref(&self,) -> ::core::option::Option< &super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_ref(&self.maybe)
        }
        /// Returns `maybe` as an `Option` of a mutable reference.
        pub const fn maybe_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::User> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            ::core::option::Option::as_mut(&mut self.maybe)
        }
        /// Returns `maybe` by value, consuming `self`.
        pub fn into_maybe(self,) -> ::core::option::Option<super::app::User> {
            self.maybe
        }
        /// Sets `maybe`.
        pub fn set_maybe(&mut self, __vitrina_value: super::app::User) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.maybe = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `maybe` and returns `self`.
        #[must_use]
        pub fn with_maybe(mut self, __vitrina_value: super::app::User) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.maybe = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `maybe`.
        pub fn clear_maybe(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.maybe = ::core::option::Option::None;
            self
        }
        /// Updates `maybe` in place with `f`.
        pub fn update_maybe(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<super::app::User>)
        ) -> &mut Self {
            __vitrina_f(&mut self.maybe);
            self
        }
        /// Sets `maybe` to `value` (or `None` to clear it).
        pub fn maybe_set_maybe(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::User>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.maybe = __vitrina_value;
            self
        }
        /// Sets `maybe` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_maybe(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::User>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.maybe = __vitrina_value;
            self
        }
        /// Clears `maybe` and returns `self`.
        #[must_use]
        pub fn without_maybe(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::User> >();
            self.maybe = ::core::option::Option::None;
            self
        }
        /// Takes `maybe` out, leaving its default value.
        pub fn take_maybe(&mut self,) -> ::core::option::Option<super::app::User> {
            ::core::mem::take(&mut self.maybe)
        }
        /// Returns the pinned view of `items`.
        pub const fn items(&self,) -> &[super::app::User] {
            ::std::vec::Vec::as_slice(&self.items)
        }
        /// Returns the pinned mutable view of `items`.
        pub const fn items_mut(&mut self,) -> &mut [super::app::User] {
            ::std::vec::Vec::as_mut_slice(&mut self.items)
        }
        /// Returns a reference to `items`.
        pub const fn items_ref(&self,) -> & ::std::vec::Vec<super::app::User> {
            &self.items
        }
        /// Returns a mutable reference to `items`.
        pub const fn items_ref_mut(&mut self,) -> &mut ::std::vec::Vec<super::app::User> {
            &mut self.items
        }
        /// Returns `items` by value, consuming `self`.
        pub fn into_items(self,) -> ::std::vec::Vec<super::app::User> {
            self.items
        }
        /// Sets `items`.
        pub fn set_items(
            &mut self,
            __vitrina_value: ::std::vec::Vec<super::app::User>
        ) -> &mut Self {
            self.items = __vitrina_value;
            self
        }
        /// Sets `items` and returns `self`.
        #[must_use]
        pub fn with_items(mut self, __vitrina_value: ::std::vec::Vec<super::app::User>) -> Self {
            self.items = __vitrina_value;
            self
        }
        /// Clears `items`.
        pub fn clear_items(&mut self,) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.items,
                0
            );
            self
        }
        /// Updates `items` in place with `f`.
        pub fn update_items(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec<super::app::User>)
        ) -> &mut Self {
            __vitrina_f(&mut self.items);
            self
        }
        /// Clears `items` and returns `self`.
        #[must_use]
        pub fn without_items(mut self,) -> Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.items,
                0
            );
            self
        }
        /// Takes `items` out, leaving its default value.
        pub fn take_items(&mut self,) -> ::std::vec::Vec<super::app::User> {
            ::core::mem::take(&mut self.items)
        }
        /// Returns the number of items in `items`.
        pub fn items_len(&self,) -> ::core::primitive::usize {
            <[
                super::app::User
            ]> ::len(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(&self.items)
            )
        }
        /// Returns whether `items` is empty.
        pub fn items_is_empty(&self,) -> ::core::primitive::bool {
            <[
                super::app::User
            ]> ::is_empty(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(&self.items)
            )
        }
        /// Returns the item of `items` at `index`, if any.
        pub fn items_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &super::app::User> {
            <[
                super::app::User
            ]> ::get(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(&self.items),
                __vitrina_index
            )
        }
        /// Returns the item of `items` at `index`, mutably, if any.
        pub fn items_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut super::app::User> {
            <[
                super::app::User
            ]> ::get_mut(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_mut_slice(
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
            ::std::vec::Vec<super::app::User> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec<super::app::User> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.items,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `items`.
        pub fn items_iter(&self,) -> ::core::slice::Iter<'_, super::app::User> {
            <[
                super::app::User
            ]> ::iter(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_slice(&self.items)
            )
        }
        /// Returns a mutable iterator over the items of `items`.
        pub fn items_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, super::app::User> {
            <[
                super::app::User
            ]> ::iter_mut(
                < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.items
                )
            )
        }
        /// Appends `value` to `items`.
        pub fn items_push(&mut self, __vitrina_value: super::app::User) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::push(
                &mut self.items,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `items`.
        pub fn items_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = super::app::User>
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::extend_from(
                &mut self.items,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `items` at `index`.
        pub fn items_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: super::app::User
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::insert(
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
        ) -> super::app::User {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::remove(
                &mut self.items,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `items`, if any.
        pub fn items_pop(&mut self,) -> ::core::option::Option<super::app::User> {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::pop(&mut self.items)
        }
        /// Keeps only the items of `items` for which `f` returns `true`.
        pub fn items_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(&super::app::User) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::retain(
                &mut self.items,
                __vitrina_f
            );
            self
        }
        /// Shortens `items` to at most `len` items.
        pub fn items_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec<super::app::User> as ::vitrina::Sequence> ::truncate(
                &mut self.items,
                __vitrina_len
            );
            self
        }
    }
    impl ::vitrina::Viewable for Users {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Users {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Users {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Users {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Users {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Users {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::Users {
        fn typename(&self) -> &'static ::core::primitive::str {
            "Users"
        }
    }
    impl super::app::Holder< ::core::option::Option<super::app::User> >
    for super::app::Users {
        fn item(&self) -> &super::app::User {
            &self.item
        }
        fn maybe(&self) -> & ::core::option::Option<super::app::User> {
            &self.maybe
        }
        fn items(&self) -> &[super::app::User] {
            ::std::vec::Vec::as_slice(&self.items)
        }
    }
    impl super::app::HolderExt< ::core::option::Option<super::app::User> >
    for super::app::Users {
        const TYPENAME: &'static ::core::primitive::str = "Users";
    }
    #[derive(Debug, Clone)]
    pub struct Row<T: ::vitrina::Nullness<super::Scope> > where T::NonNull: super::app::Node {
        item: T::NonNull,
        maybe: T,
        items: ::std::vec::Vec<T::NonNull> ,
        __phantom: ::core::marker::PhantomData<fn() ->(T, T::NonNull)> ,
    }
    impl<T: ::vitrina::Nullness<super::Scope> > Row<T> where T::NonNull: super::app::Node {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_item: T::NonNull,
            __vitrina_maybe: T,
            __vitrina_items: ::std::vec::Vec<T::NonNull>
        ) -> Self where T::NonNull: ::core::marker::Sized, T: ::core::marker::Sized {
            Self {
                item: __vitrina_item,
                maybe: __vitrina_maybe,
                items: __vitrina_items,
                __phantom: ::core::marker::PhantomData,
            }
        }
        /// Creates a new `Row`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            item: T::NonNull,
            maybe: T,
            items: ::std::vec::Vec<T::NonNull>
        ) -> Self where T::NonNull: ::core::marker::Sized, T: ::core::marker::Sized {
            Self::__vitrina_ctor_0(item, maybe, items)
        }
        /// Returns a reference to `item`.
        pub const fn item(&self,) -> &T::NonNull {
            &self.item
        }
        /// Returns a mutable reference to `item`.
        pub const fn item_mut(&mut self,) -> &mut T::NonNull {
            &mut self.item
        }
        /// Returns a reference to `item`.
        pub const fn item_ref(&self,) -> &T::NonNull {
            &self.item
        }
        /// Returns a mutable reference to `item`.
        pub const fn item_ref_mut(&mut self,) -> &mut T::NonNull {
            &mut self.item
        }
        /// Returns `item` by value, consuming `self`.
        pub fn into_item(self,) -> T::NonNull
        where
            T::NonNull: ::core::marker::Sized,
            Self: ::core::marker::Sized {
            self.item
        }
        /// Sets `item`.
        pub fn set_item(
            &mut self,
            __vitrina_value: T::NonNull
        ) -> &mut Self where T::NonNull: ::core::marker::Sized {
            self.item = __vitrina_value;
            self
        }
        /// Sets `item` and returns `self`.
        #[must_use]
        pub fn with_item(
            mut self,
            __vitrina_value: T::NonNull
        ) -> Self where T::NonNull: ::core::marker::Sized, Self: ::core::marker::Sized {
            self.item = __vitrina_value;
            self
        }
        /// Clears `item`.
        pub fn clear_item(&mut self,) -> &mut Self where T::NonNull: ::core::default::Default {
            self.item = ::core::default::Default::default();
            self
        }
        /// Updates `item` in place with `f`.
        pub fn update_item(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut T::NonNull)
        ) -> &mut Self {
            __vitrina_f(&mut self.item);
            self
        }
        /// Clears `item` and returns `self`.
        #[must_use]
        pub fn without_item(mut self,) -> Self
        where
            T::NonNull: ::core::default::Default,
            Self: ::core::marker::Sized {
            self.item = ::core::default::Default::default();
            self
        }
        /// Takes `item` out, leaving its default value.
        pub fn take_item(&mut self,) -> T::NonNull where T::NonNull: ::core::default::Default {
            ::core::mem::take(&mut self.item)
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
        pub const fn items(&self,) -> &[T::NonNull] {
            ::std::vec::Vec::as_slice(&self.items)
        }
        /// Returns the pinned mutable view of `items`.
        pub const fn items_mut(&mut self,) -> &mut [T::NonNull] {
            ::std::vec::Vec::as_mut_slice(&mut self.items)
        }
        /// Returns a reference to `items`.
        pub const fn items_ref(&self,) -> & ::std::vec::Vec<T::NonNull> {
            &self.items
        }
        /// Returns a mutable reference to `items`.
        pub const fn items_ref_mut(&mut self,) -> &mut ::std::vec::Vec<T::NonNull> {
            &mut self.items
        }
        /// Returns `items` by value, consuming `self`.
        pub fn into_items(self,) -> ::std::vec::Vec<T::NonNull> where Self: ::core::marker::Sized {
            self.items
        }
        /// Sets `items`.
        pub fn set_items(&mut self, __vitrina_value: ::std::vec::Vec<T::NonNull>) -> &mut Self {
            self.items = __vitrina_value;
            self
        }
        /// Sets `items` and returns `self`.
        #[must_use]
        pub fn with_items(
            mut self,
            __vitrina_value: ::std::vec::Vec<T::NonNull>
        ) -> Self where Self: ::core::marker::Sized {
            self.items = __vitrina_value;
            self
        }
        /// Clears `items`.
        pub fn clear_items(&mut self,) -> &mut Self {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::truncate(&mut self.items, 0);
            self
        }
        /// Updates `items` in place with `f`.
        pub fn update_items(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec<T::NonNull>)
        ) -> &mut Self {
            __vitrina_f(&mut self.items);
            self
        }
        /// Clears `items` and returns `self`.
        #[must_use]
        pub fn without_items(mut self,) -> Self where Self: ::core::marker::Sized {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::truncate(&mut self.items, 0);
            self
        }
        /// Takes `items` out, leaving its default value.
        pub fn take_items(
            &mut self,
        ) -> ::std::vec::Vec<T::NonNull>
        where
            ::std::vec::Vec<T::NonNull> : ::core::default::Default {
            ::core::mem::take(&mut self.items)
        }
        /// Returns the number of items in `items`.
        pub fn items_len(&self,) -> ::core::primitive::usize {
            <[
                T::NonNull
            ]> ::len(
                < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::as_slice(&self.items)
            )
        }
        /// Returns whether `items` is empty.
        pub fn items_is_empty(&self,) -> ::core::primitive::bool {
            <[
                T::NonNull
            ]> ::is_empty(
                < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::as_slice(&self.items)
            )
        }
        /// Returns the item of `items` at `index`, if any.
        pub fn items_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &T::NonNull> {
            <[
                T::NonNull
            ]> ::get(
                < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::as_slice(&self.items),
                __vitrina_index
            )
        }
        /// Returns the item of `items` at `index`, mutably, if any.
        pub fn items_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut T::NonNull> {
            <[
                T::NonNull
            ]> ::get_mut(
                < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::as_mut_slice(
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
            ::std::vec::Vec<T::NonNull> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.items,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `items`.
        pub fn items_iter(&self,) -> ::core::slice::Iter<'_, T::NonNull> {
            <[
                T::NonNull
            ]> ::iter(
                < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::as_slice(&self.items)
            )
        }
        /// Returns a mutable iterator over the items of `items`.
        pub fn items_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, T::NonNull> {
            <[
                T::NonNull
            ]> ::iter_mut(
                < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.items
                )
            )
        }
        /// Appends `value` to `items`.
        pub fn items_push(&mut self, __vitrina_value: T::NonNull) -> &mut Self {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::push(
                &mut self.items,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `items`.
        pub fn items_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = T::NonNull>
        ) -> &mut Self {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::extend_from(
                &mut self.items,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `items` at `index`.
        pub fn items_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: T::NonNull
        ) -> &mut Self {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::insert(
                &mut self.items,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `items` at `index`.
        pub fn items_remove(&mut self, __vitrina_index: ::core::primitive::usize) -> T::NonNull {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::remove(
                &mut self.items,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `items`, if any.
        pub fn items_pop(&mut self,) -> ::core::option::Option<T::NonNull> {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::pop(&mut self.items)
        }
        /// Keeps only the items of `items` for which `f` returns `true`.
        pub fn items_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(&T::NonNull) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::retain(
                &mut self.items,
                __vitrina_f
            );
            self
        }
        /// Shortens `items` to at most `len` items.
        pub fn items_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec<T::NonNull> as ::vitrina::Sequence> ::truncate(
                &mut self.items,
                __vitrina_len
            );
            self
        }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::Viewable for Row<T>
    where
        T::NonNull: super::app::Node {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> { self }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ViewableMut for Row<T>
    where
        T::NonNull: super::app::Node {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> { self }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewable for Row<T>
    where
        T::NonNull: super::app::Node {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstViewableMut for Row<T>
    where
        T::NonNull: super::app::Node {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewable for Row<T>
    where
        T::NonNull: super::app::Node {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > ::vitrina::ConstOptionViewableMut for Row<T>
    where
        T::NonNull: super::app::Node {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl<T: ::vitrina::Nullness<super::Scope> > super::Typename for super::app::Row<T>
    where
        T::NonNull: super::app::Node {
        fn typename(&self) -> &'static ::core::primitive::str { "Row" }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > super::app::Holder<T> for super::app::Row<T>
    where
        T::NonNull: super::app::Node {
        fn item(&self) -> &T::NonNull { &self.item }
        fn maybe(&self) -> &T { &self.maybe }
        fn items(&self) -> &[T::NonNull] { ::std::vec::Vec::as_slice(&self.items) }
    }
    impl<T: ::vitrina::Nullness<super::Scope> > super::app::HolderExt<T> for super::app::Row<T>
    where
        T::NonNull: super::app::Node {
        const TYPENAME: &'static ::core::primitive::str = "Row";
    }
    impl<T: ::vitrina::Nullness<super::Scope> > super::app::Shelf<T> for super::app::Row<T>
    where
        T::NonNull: super::app::Node {}
    impl<T: ::vitrina::Nullness<super::Scope> > super::app::ShelfExt<T> for super::app::Row<T>
    where
        T::NonNull: super::app::Node {
        const TYPENAME: &'static ::core::primitive::str = "Row";
    }
    #[derive(Debug, Clone)]
    pub struct Twice {
        n: ::core::option::Option< ::core::primitive::i32> ,
    }
    impl Twice {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { n: ::core::option::Option::None, }
        }
        /// Creates a new `Twice`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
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
    impl ::vitrina::Viewable for Twice {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Twice {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Twice {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Twice {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Twice {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Twice {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::Twice {
        fn typename(&self) -> &'static ::core::primitive::str {
            "Twice"
        }
    }
    impl super::app::Named for super::app::Twice {}
    impl super::app::NamedExt for super::app::Twice {
        const TYPENAME: &'static ::core::primitive::str = "Twice";
        type Value = super::app::NamedValue;
        fn into_value(self) -> super::app::NamedValue {
            super::app::NamedValue::Twice(self)
        }
    }
    impl super::app::Count< ::core::option::Option< ::core::primitive::i32> >
    for super::app::Twice {
        fn n(&self) -> ::core::option::Option< ::core::primitive::i32> {
            self.n
        }
    }
    impl super::app::CountExt< ::core::option::Option< ::core::primitive::i32> >
    for super::app::Twice {
        const TYPENAME: &'static ::core::primitive::str = "Twice";
        type Value = super::app::CountI32Value;
        fn into_value(self) -> super::app::CountI32Value {
            super::app::CountI32Value::Twice(self)
        }
    }
    impl super::app::Count< ::core::primitive::i32> for super::app::Twice {
        fn n(&self) -> ::core::option::Option< ::core::primitive::i32> {
            self.n
        }
    }
    impl super::app::CountExt< ::core::primitive::i32> for super::app::Twice {
        const TYPENAME: &'static ::core::primitive::str = "Twice";
        type Value = super::app::CountI32NonNullValue;
        fn into_value(self) -> super::app::CountI32NonNullValue {
            super::app::CountI32NonNullValue::Twice(self)
        }
    }
    #[derive(Debug, Clone)]
    pub struct Stand {
        count: ::core::option::Option<super::app::Twice> ,
    }
    impl Stand {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0() -> Self {
            Self { count: ::core::option::Option::None, }
        }
        /// Creates a new `Stand`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self::__vitrina_ctor_0()
        }
        /// Returns `count` as an `Option` of a reference.
        pub const fn count(&self,) -> ::core::option::Option< &super::app::Twice> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            ::core::option::Option::as_ref(&self.count)
        }
        /// Returns `count` as an `Option` of a mutable reference.
        pub const fn count_mut(&mut self,) -> ::core::option::Option< &mut super::app::Twice> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            ::core::option::Option::as_mut(&mut self.count)
        }
        /// Returns `count` as an `Option` of a reference.
        pub const fn count_ref(&self,) -> ::core::option::Option< &super::app::Twice> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            ::core::option::Option::as_ref(&self.count)
        }
        /// Returns `count` as an `Option` of a mutable reference.
        pub const fn count_ref_mut(&mut self,) -> ::core::option::Option< &mut super::app::Twice> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            ::core::option::Option::as_mut(&mut self.count)
        }
        /// Returns `count` by value, consuming `self`.
        pub fn into_count(self,) -> ::core::option::Option<super::app::Twice> {
            self.count
        }
        /// Sets `count`.
        pub fn set_count(&mut self, __vitrina_value: super::app::Twice) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            self.count = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `count` and returns `self`.
        #[must_use]
        pub fn with_count(mut self, __vitrina_value: super::app::Twice) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            self.count = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `count`.
        pub fn clear_count(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            self.count = ::core::option::Option::None;
            self
        }
        /// Updates `count` in place with `f`.
        pub fn update_count(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::core::option::Option<super::app::Twice>)
        ) -> &mut Self {
            __vitrina_f(&mut self.count);
            self
        }
        /// Sets `count` to `value` (or `None` to clear it).
        pub fn maybe_set_count(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::Twice>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            self.count = __vitrina_value;
            self
        }
        /// Sets `count` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_count(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::Twice>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            self.count = __vitrina_value;
            self
        }
        /// Clears `count` and returns `self`.
        #[must_use]
        pub fn without_count(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::Twice> >();
            self.count = ::core::option::Option::None;
            self
        }
        /// Takes `count` out, leaving its default value.
        pub fn take_count(&mut self,) -> ::core::option::Option<super::app::Twice> {
            ::core::mem::take(&mut self.count)
        }
    }
    impl ::vitrina::Viewable for Stand {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Stand {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Stand {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Stand {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Stand {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Stand {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    impl super::Typename for super::app::Stand {
        fn typename(&self) -> &'static ::core::primitive::str {
            "Stand"
        }
    }
    impl super::app::Rack for super::app::Stand {
        fn count(
            &self
        ) -> ::core::option::Option< &dyn super::app::Count< ::core::option::Option< ::core::primitive::i32> > > {
            match &self.count {
                ::core::option::Option::Some(__value) => ::core::option::Option::Some(__value),
                ::core::option::Option::None => ::core::option::Option::None,
            }
        }
    }
    impl super::app::RackExt for super::app::Stand {
        const TYPENAME: &'static ::core::primitive::str = "Stand";
        type Value = super::app::RackValue;
        fn into_value(self) -> super::app::RackValue {
            super::app::RackValue::Stand(self)
        }
    }
    #[derive(Debug, Clone)]
    pub struct Page {
        rows: super::app::Row< ::core::option::Option<super::app::User> > ,
        named: ::core::option::Option<super::app::NamedValue> ,
    }
    impl Page {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_rows: super::app::Row< ::core::option::Option<super::app::User> >
        ) -> Self {
            Self { rows: __vitrina_rows, named: ::core::option::Option::None, }
        }
        /// Creates a new `Page`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(
            rows: super::app::Row< ::core::option::Option<super::app::User> >
        ) -> Self {
            Self::__vitrina_ctor_0(rows)
        }
        /// Returns a reference to `rows`.
        pub const fn rows(&self,) -> &super::app::Row< ::core::option::Option<super::app::User> > {
            &self.rows
        }
        /// Returns a mutable reference to `rows`.
        pub const fn rows_mut(
            &mut self,
        ) -> &mut super::app::Row< ::core::option::Option<super::app::User> > {
            &mut self.rows
        }
        /// Returns a reference to `rows`.
        pub const fn rows_ref(
            &self,
        ) -> &super::app::Row< ::core::option::Option<super::app::User> > {
            &self.rows
        }
        /// Returns a mutable reference to `rows`.
        pub const fn rows_ref_mut(
            &mut self,
        ) -> &mut super::app::Row< ::core::option::Option<super::app::User> > {
            &mut self.rows
        }
        /// Returns `rows` by value, consuming `self`.
        pub fn into_rows(self,) -> super::app::Row< ::core::option::Option<super::app::User> > {
            self.rows
        }
        /// Sets `rows`.
        pub fn set_rows(
            &mut self,
            __vitrina_value: super::app::Row< ::core::option::Option<super::app::User> >
        ) -> &mut Self {
            self.rows = __vitrina_value;
            self
        }
        /// Sets `rows` and returns `self`.
        #[must_use]
        pub fn with_rows(
            mut self,
            __vitrina_value: super::app::Row< ::core::option::Option<super::app::User> >
        ) -> Self {
            self.rows = __vitrina_value;
            self
        }
        /// Updates `rows` in place with `f`.
        pub fn update_rows(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut super::app::Row< ::core::option::Option<super::app::User> >
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.rows);
            self
        }
        /// Returns `named` as an `Option` of a reference.
        pub const fn named(&self,) -> ::core::option::Option< &super::app::NamedValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            ::core::option::Option::as_ref(&self.named)
        }
        /// Returns `named` as an `Option` of a mutable reference.
        pub const fn named_mut(&mut self,) -> ::core::option::Option< &mut super::app::NamedValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            ::core::option::Option::as_mut(&mut self.named)
        }
        /// Returns `named` as an `Option` of a reference.
        pub const fn named_ref(&self,) -> ::core::option::Option< &super::app::NamedValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            ::core::option::Option::as_ref(&self.named)
        }
        /// Returns `named` as an `Option` of a mutable reference.
        pub const fn named_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::NamedValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            ::core::option::Option::as_mut(&mut self.named)
        }
        /// Returns `named` by value, consuming `self`.
        pub fn into_named(self,) -> ::core::option::Option<super::app::NamedValue> {
            self.named
        }
        /// Sets `named`.
        pub fn set_named(&mut self, __vitrina_value: super::app::NamedValue) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            self.named = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `named` and returns `self`.
        #[must_use]
        pub fn with_named(mut self, __vitrina_value: super::app::NamedValue) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            self.named = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `named`.
        pub fn clear_named(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            self.named = ::core::option::Option::None;
            self
        }
        /// Updates `named` in place with `f`.
        pub fn update_named(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::NamedValue>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.named);
            self
        }
        /// Sets `named` to `value` (or `None` to clear it).
        pub fn maybe_set_named(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::NamedValue>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            self.named = __vitrina_value;
            self
        }
        /// Sets `named` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_named(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::NamedValue>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            self.named = __vitrina_value;
            self
        }
        /// Clears `named` and returns `self`.
        #[must_use]
        pub fn without_named(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::NamedValue> >();
            self.named = ::core::option::Option::None;
            self
        }
        /// Takes `named` out, leaving its default value.
        pub fn take_named(&mut self,) -> ::core::option::Option<super::app::NamedValue> {
            ::core::mem::take(&mut self.named)
        }
    }
    impl ::vitrina::Viewable for Page {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Page {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Page {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Page {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Page {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Page {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    pub struct Tally {
        one: ::core::option::Option<super::app::CountI32Value> ,
        other: ::core::option::Option<super::app::CountI32NonNullValue> ,
        edges: ::std::vec::Vec<super::app::EdgeUserValue> ,
    }
    impl Tally {
        #[inline(always)]
        #[allow(clippy::too_many_arguments)]
        const fn __vitrina_ctor_0(
            __vitrina_edges: ::std::vec::Vec<super::app::EdgeUserValue>
        ) -> Self {
            Self {
                one: ::core::option::Option::None,
                other: ::core::option::Option::None,
                edges: __vitrina_edges,
            }
        }
        /// Creates a new `Tally`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        pub const fn new(edges: ::std::vec::Vec<super::app::EdgeUserValue>) -> Self {
            Self::__vitrina_ctor_0(edges)
        }
        /// Returns `one` as an `Option` of a reference.
        pub const fn one(&self,) -> ::core::option::Option< &super::app::CountI32Value> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            ::core::option::Option::as_ref(&self.one)
        }
        /// Returns `one` as an `Option` of a mutable reference.
        pub const fn one_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::CountI32Value> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            ::core::option::Option::as_mut(&mut self.one)
        }
        /// Returns `one` as an `Option` of a reference.
        pub const fn one_ref(&self,) -> ::core::option::Option< &super::app::CountI32Value> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            ::core::option::Option::as_ref(&self.one)
        }
        /// Returns `one` as an `Option` of a mutable reference.
        pub const fn one_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::CountI32Value> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            ::core::option::Option::as_mut(&mut self.one)
        }
        /// Returns `one` by value, consuming `self`.
        pub fn into_one(self,) -> ::core::option::Option<super::app::CountI32Value> {
            self.one
        }
        /// Sets `one`.
        pub fn set_one(&mut self, __vitrina_value: super::app::CountI32Value) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            self.one = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `one` and returns `self`.
        #[must_use]
        pub fn with_one(mut self, __vitrina_value: super::app::CountI32Value) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            self.one = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `one`.
        pub fn clear_one(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            self.one = ::core::option::Option::None;
            self
        }
        /// Updates `one` in place with `f`.
        pub fn update_one(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::CountI32Value>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.one);
            self
        }
        /// Sets `one` to `value` (or `None` to clear it).
        pub fn maybe_set_one(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::CountI32Value>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            self.one = __vitrina_value;
            self
        }
        /// Sets `one` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_one(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::CountI32Value>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            self.one = __vitrina_value;
            self
        }
        /// Clears `one` and returns `self`.
        #[must_use]
        pub fn without_one(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32Value> >();
            self.one = ::core::option::Option::None;
            self
        }
        /// Takes `one` out, leaving its default value.
        pub fn take_one(&mut self,) -> ::core::option::Option<super::app::CountI32Value> {
            ::core::mem::take(&mut self.one)
        }
        /// Returns `other` as an `Option` of a reference.
        pub const fn other(&self,) -> ::core::option::Option< &super::app::CountI32NonNullValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            ::core::option::Option::as_ref(&self.other)
        }
        /// Returns `other` as an `Option` of a mutable reference.
        pub const fn other_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::CountI32NonNullValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            ::core::option::Option::as_mut(&mut self.other)
        }
        /// Returns `other` as an `Option` of a reference.
        pub const fn other_ref(
            &self,
        ) -> ::core::option::Option< &super::app::CountI32NonNullValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            ::core::option::Option::as_ref(&self.other)
        }
        /// Returns `other` as an `Option` of a mutable reference.
        pub const fn other_ref_mut(
            &mut self,
        ) -> ::core::option::Option< &mut super::app::CountI32NonNullValue> {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            ::core::option::Option::as_mut(&mut self.other)
        }
        /// Returns `other` by value, consuming `self`.
        pub fn into_other(self,) -> ::core::option::Option<super::app::CountI32NonNullValue> {
            self.other
        }
        /// Sets `other`.
        pub fn set_other(
            &mut self,
            __vitrina_value: super::app::CountI32NonNullValue
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            self.other = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Sets `other` and returns `self`.
        #[must_use]
        pub fn with_other(mut self, __vitrina_value: super::app::CountI32NonNullValue) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            self.other = ::core::option::Option::Some(__vitrina_value);
            self
        }
        /// Clears `other`.
        pub fn clear_other(&mut self,) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            self.other = ::core::option::Option::None;
            self
        }
        /// Updates `other` in place with `f`.
        pub fn update_other(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut ::core::option::Option<super::app::CountI32NonNullValue>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.other);
            self
        }
        /// Sets `other` to `value` (or `None` to clear it).
        pub fn maybe_set_other(
            &mut self,
            __vitrina_value: ::core::option::Option<super::app::CountI32NonNullValue>
        ) -> &mut Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            self.other = __vitrina_value;
            self
        }
        /// Sets `other` to `value` (or `None` to clear it) and returns `self`.
        #[must_use]
        pub fn maybe_with_other(
            mut self,
            __vitrina_value: ::core::option::Option<super::app::CountI32NonNullValue>
        ) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            self.other = __vitrina_value;
            self
        }
        /// Clears `other` and returns `self`.
        #[must_use]
        pub fn without_other(mut self,) -> Self {
            ::vitrina::__private::__assert_optional:: < ::core::option::Option<super::app::CountI32NonNullValue> >();
            self.other = ::core::option::Option::None;
            self
        }
        /// Takes `other` out, leaving its default value.
        pub fn take_other(&mut self,) -> ::core::option::Option<super::app::CountI32NonNullValue> {
            ::core::mem::take(&mut self.other)
        }
        /// Returns the pinned view of `edges`.
        pub const fn edges(&self,) -> &[super::app::EdgeUserValue] {
            ::std::vec::Vec::as_slice(&self.edges)
        }
        /// Returns the pinned mutable view of `edges`.
        pub const fn edges_mut(&mut self,) -> &mut [super::app::EdgeUserValue] {
            ::std::vec::Vec::as_mut_slice(&mut self.edges)
        }
        /// Returns a reference to `edges`.
        pub const fn edges_ref(&self,) -> & ::std::vec::Vec<super::app::EdgeUserValue> {
            &self.edges
        }
        /// Returns a mutable reference to `edges`.
        pub const fn edges_ref_mut(&mut self,) -> &mut ::std::vec::Vec<super::app::EdgeUserValue> {
            &mut self.edges
        }
        /// Returns `edges` by value, consuming `self`.
        pub fn into_edges(self,) -> ::std::vec::Vec<super::app::EdgeUserValue> {
            self.edges
        }
        /// Sets `edges`.
        pub fn set_edges(
            &mut self,
            __vitrina_value: ::std::vec::Vec<super::app::EdgeUserValue>
        ) -> &mut Self {
            self.edges = __vitrina_value;
            self
        }
        /// Sets `edges` and returns `self`.
        #[must_use]
        pub fn with_edges(
            mut self,
            __vitrina_value: ::std::vec::Vec<super::app::EdgeUserValue>
        ) -> Self {
            self.edges = __vitrina_value;
            self
        }
        /// Clears `edges`.
        pub fn clear_edges(&mut self,) -> &mut Self {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::truncate(
                &mut self.edges,
                0
            );
            self
        }
        /// Updates `edges` in place with `f`.
        pub fn update_edges(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut ::std::vec::Vec<super::app::EdgeUserValue>)
        ) -> &mut Self {
            __vitrina_f(&mut self.edges);
            self
        }
        /// Clears `edges` and returns `self`.
        #[must_use]
        pub fn without_edges(mut self,) -> Self {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::truncate(
                &mut self.edges,
                0
            );
            self
        }
        /// Takes `edges` out, leaving its default value.
        pub fn take_edges(&mut self,) -> ::std::vec::Vec<super::app::EdgeUserValue> {
            ::core::mem::take(&mut self.edges)
        }
        /// Returns the number of items in `edges`.
        pub fn edges_len(&self,) -> ::core::primitive::usize {
            <[
                super::app::EdgeUserValue
            ]> ::len(
                < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::as_slice(
                    &self.edges
                )
            )
        }
        /// Returns whether `edges` is empty.
        pub fn edges_is_empty(&self,) -> ::core::primitive::bool {
            <[
                super::app::EdgeUserValue
            ]> ::is_empty(
                < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::as_slice(
                    &self.edges
                )
            )
        }
        /// Returns the item of `edges` at `index`, if any.
        pub fn edges_at(
            &self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &super::app::EdgeUserValue> {
            <[
                super::app::EdgeUserValue
            ]> ::get(
                < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::as_slice(
                    &self.edges
                ),
                __vitrina_index
            )
        }
        /// Returns the item of `edges` at `index`, mutably, if any.
        pub fn edges_at_mut(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> ::core::option::Option< &mut super::app::EdgeUserValue> {
            <[
                super::app::EdgeUserValue
            ]> ::get_mut(
                < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.edges
                ),
                __vitrina_index
            )
        }
        /// Returns whether `edges` contains `value`.
        pub fn edges_contains<__VitrinaI>(
            &self,
            __vitrina_value: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            ::std::vec::Vec<super::app::EdgeUserValue> : ::vitrina::__private::SequenceContains<__VitrinaI> {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::__private::SequenceContains<__VitrinaI>> ::contains(
                &self.edges,
                __vitrina_value,
            )
        }
        /// Returns an iterator over the items of `edges`.
        pub fn edges_iter(&self,) -> ::core::slice::Iter<'_, super::app::EdgeUserValue> {
            <[
                super::app::EdgeUserValue
            ]> ::iter(
                < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::as_slice(
                    &self.edges
                )
            )
        }
        /// Returns a mutable iterator over the items of `edges`.
        pub fn edges_iter_mut(&mut self,) -> ::core::slice::IterMut<'_, super::app::EdgeUserValue> {
            <[
                super::app::EdgeUserValue
            ]> ::iter_mut(
                < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::as_mut_slice(
                    &mut self.edges
                )
            )
        }
        /// Appends `value` to `edges`.
        pub fn edges_push(&mut self, __vitrina_value: super::app::EdgeUserValue) -> &mut Self {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::push(
                &mut self.edges,
                __vitrina_value
            );
            self
        }
        /// Appends every item of `iter` to `edges`.
        pub fn edges_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = super::app::EdgeUserValue>
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::extend_from(
                &mut self.edges,
                __vitrina_iter
            );
            self
        }
        /// Inserts `value` into `edges` at `index`.
        pub fn edges_insert(
            &mut self,
            __vitrina_index: ::core::primitive::usize,
            __vitrina_value: super::app::EdgeUserValue
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::insert(
                &mut self.edges,
                __vitrina_index,
                __vitrina_value
            );
            self
        }
        /// Removes and returns the item of `edges` at `index`.
        pub fn edges_remove(
            &mut self,
            __vitrina_index: ::core::primitive::usize
        ) -> super::app::EdgeUserValue {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::remove(
                &mut self.edges,
                __vitrina_index
            )
        }
        /// Removes and returns the last item of `edges`, if any.
        pub fn edges_pop(&mut self,) -> ::core::option::Option<super::app::EdgeUserValue> {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::pop(
                &mut self.edges
            )
        }
        /// Keeps only the items of `edges` for which `f` returns `true`.
        pub fn edges_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                &super::app::EdgeUserValue
            ) -> ::core::primitive::bool
        ) -> &mut Self {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::retain(
                &mut self.edges,
                __vitrina_f
            );
            self
        }
        /// Shortens `edges` to at most `len` items.
        pub fn edges_truncate(&mut self, __vitrina_len: ::core::primitive::usize) -> &mut Self {
            < ::std::vec::Vec<super::app::EdgeUserValue> as ::vitrina::Sequence> ::truncate(
                &mut self.edges,
                __vitrina_len
            );
            self
        }
    }
    impl ::vitrina::Viewable for Tally {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Tally {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Tally {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Tally {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Tally {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Tally {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    /// What a type is told apart by.
    pub trait Tag<X> {}
    impl super::app::Tag<super::app::Level> for super::app::Level {}
    impl super::app::Tag< ::core::option::Option< ::core::primitive::i32> >
    for super::app::Level {}
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub enum Level {
        Low,
    }
    impl Level {
        /// Returns whether `self` is `Low`.
        pub const fn is_low(&self,) -> ::core::primitive::bool {
            true
        }
        /// Returns the string form of this variant.
        pub const fn as_str(&self,) -> &'static ::core::primitive::str {
            match *self {
                Self::Low => "LOW",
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
}
