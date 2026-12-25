/// The scope of this tree's `vitrina::Nullness` impls.
///
/// A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this tree
/// does not implement, takes `impl vitrina::Nullness<Scope> for MyType { type NonNull = Self; }`
/// in this crate, or in the crate that defines `MyType`.
pub enum Scope {}
pub mod app {
    #[derive(Debug, Clone)]
    pub struct Price {
        amount: crate::facts_types::Cents,
    }
    impl Price {
        #[inline(always)]
        #[allow(clippy::new_without_default)]
        const fn __vitrina_ctor_0_0() -> crate::facts_types::Cents {
            const { crate::facts_types::cents("5") }
        }
        /// Creates a new `Price`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        #[allow(clippy::new_without_default)]
        pub const fn new() -> Self {
            Self { amount: Self::__vitrina_ctor_0_0(), }
        }
        /// Returns a copy of `amount`.
        pub const fn amount(&self,) -> crate::facts_types::Cents {
            self.amount
        }
        /// Returns a mutable reference to `amount`.
        pub const fn amount_mut(&mut self,) -> &mut crate::facts_types::Cents {
            &mut self.amount
        }
        /// Returns a reference to `amount`.
        pub const fn amount_ref(&self,) -> &crate::facts_types::Cents {
            &self.amount
        }
        /// Returns a mutable reference to `amount`.
        pub const fn amount_ref_mut(&mut self,) -> &mut crate::facts_types::Cents {
            &mut self.amount
        }
        /// Returns `amount` by value, consuming `self`.
        pub fn into_amount(self,) -> crate::facts_types::Cents {
            self.amount
        }
        /// Sets `amount`.
        pub const fn set_amount(
            &mut self,
            __vitrina_value: crate::facts_types::Cents
        ) -> &mut Self {
            self.amount = __vitrina_value;
            self
        }
        /// Sets `amount` and returns `self`.
        #[must_use]
        pub const fn with_amount(mut self, __vitrina_value: crate::facts_types::Cents) -> Self {
            self.amount = __vitrina_value;
            self
        }
        /// Updates `amount` in place with `f`.
        pub fn update_amount(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut crate::facts_types::Cents)
        ) -> &mut Self {
            __vitrina_f(&mut self.amount);
            self
        }
    }
    impl ::vitrina::Viewable for Price {
        type View<'a> = &'a Self where Self: 'a;
        type Ref<'a> = &'a Self where Self: 'a;
        fn view(&self) -> <Self as ::vitrina::Viewable> ::View<'_> {
            self
        }
        fn view_ref(&self) -> <Self as ::vitrina::Viewable> ::Ref<'_> {
            self
        }
    }
    impl ::vitrina::ViewableMut for Price {
        type ViewMut<'a> = &'a mut Self where Self: 'a;
        type RefMut<'a> = &'a mut Self where Self: 'a;
        fn view_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::ViewMut<'_> {
            self
        }
        fn view_ref_mut(&mut self) -> <Self as ::vitrina::ViewableMut> ::RefMut<'_> {
            self
        }
    }
    impl ::vitrina::ConstViewable for Price {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    impl ::vitrina::ConstViewableMut for Price {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    impl ::vitrina::ConstOptionViewable for Price {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    impl ::vitrina::ConstOptionViewableMut for Price {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
    #[derive(Debug, Clone)]
    #[allow(clippy::mutable_key_type)]
    pub struct Page {
        home: crate::facts_types::Url,
        price: crate::facts_types::Cents,
        tagged: crate::facts_types::Tagged< ::core::primitive::i32> ,
        table: crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> ,
    }
    #[allow(clippy::mutable_key_type)]
    impl Page {
        #[inline(always)]
        fn __vitrina_ctor_0_0() -> crate::facts_types::Url {
            crate::facts_types::url("https://a.example")
        }
        #[inline(always)]
        fn __vitrina_ctor_0_1() -> crate::facts_types::Cents {
            const { crate::facts_types::cents("5") }
        }
        #[inline(always)]
        fn __vitrina_ctor_0_2() -> crate::facts_types::Tagged< ::core::primitive::i32> {
            crate::facts_types::tagged("x")
        }
        /// Creates a new `Page`.
        ///
        /// Parameters follow the field order of the schema; reordering fields of the same Rust type changes the argument order without a compile error.
        ///
        /// Not `const`, because the default of `home` is not `const`.
        pub fn new(
            table: crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> Self {
            Self {
                home: Self::__vitrina_ctor_0_0(),
                price: Self::__vitrina_ctor_0_1(),
                tagged: Self::__vitrina_ctor_0_2(),
                table,
            }
        }
        /// Returns the pinned view of `home`.
        pub fn home(&self,) -> & ::core::primitive::str {
            crate::facts_types::Url::as_str(&self.home)
        }
        /// Returns a mutable reference to `home`.
        pub const fn home_mut(&mut self,) -> &mut crate::facts_types::Url {
            &mut self.home
        }
        /// Returns a reference to `home`.
        pub const fn home_ref(&self,) -> &crate::facts_types::Url {
            &self.home
        }
        /// Returns a mutable reference to `home`.
        pub const fn home_ref_mut(&mut self,) -> &mut crate::facts_types::Url {
            &mut self.home
        }
        /// Returns `home` by value, consuming `self`.
        pub fn into_home(self,) -> crate::facts_types::Url {
            self.home
        }
        /// Sets `home`.
        pub fn set_home(&mut self, __vitrina_value: crate::facts_types::Url) -> &mut Self {
            self.home = __vitrina_value;
            self
        }
        /// Sets `home` and returns `self`.
        #[must_use]
        pub fn with_home(mut self, __vitrina_value: crate::facts_types::Url) -> Self {
            self.home = __vitrina_value;
            self
        }
        /// Updates `home` in place with `f`.
        pub fn update_home(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut crate::facts_types::Url)
        ) -> &mut Self {
            __vitrina_f(&mut self.home);
            self
        }
        /// Returns a copy of `price`.
        pub const fn price(&self,) -> crate::facts_types::Cents {
            self.price
        }
        /// Returns a mutable reference to `price`.
        pub const fn price_mut(&mut self,) -> &mut crate::facts_types::Cents {
            &mut self.price
        }
        /// Returns a reference to `price`.
        pub const fn price_ref(&self,) -> &crate::facts_types::Cents {
            &self.price
        }
        /// Returns a mutable reference to `price`.
        pub const fn price_ref_mut(&mut self,) -> &mut crate::facts_types::Cents {
            &mut self.price
        }
        /// Returns `price` by value, consuming `self`.
        pub fn into_price(self,) -> crate::facts_types::Cents {
            self.price
        }
        /// Sets `price`.
        pub const fn set_price(&mut self, __vitrina_value: crate::facts_types::Cents) -> &mut Self {
            self.price = __vitrina_value;
            self
        }
        /// Sets `price` and returns `self`.
        #[must_use]
        pub const fn with_price(mut self, __vitrina_value: crate::facts_types::Cents) -> Self {
            self.price = __vitrina_value;
            self
        }
        /// Updates `price` in place with `f`.
        pub fn update_price(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(&mut crate::facts_types::Cents)
        ) -> &mut Self {
            __vitrina_f(&mut self.price);
            self
        }
        /// Returns a reference to `tagged`.
        pub const fn tagged(&self,) -> &crate::facts_types::Tagged< ::core::primitive::i32> {
            &self.tagged
        }
        /// Returns a mutable reference to `tagged`.
        pub const fn tagged_mut(
            &mut self,
        ) -> &mut crate::facts_types::Tagged< ::core::primitive::i32> {
            &mut self.tagged
        }
        /// Returns a reference to `tagged`.
        pub const fn tagged_ref(&self,) -> &crate::facts_types::Tagged< ::core::primitive::i32> {
            &self.tagged
        }
        /// Returns a mutable reference to `tagged`.
        pub const fn tagged_ref_mut(
            &mut self,
        ) -> &mut crate::facts_types::Tagged< ::core::primitive::i32> {
            &mut self.tagged
        }
        /// Returns `tagged` by value, consuming `self`.
        pub fn into_tagged(self,) -> crate::facts_types::Tagged< ::core::primitive::i32> {
            self.tagged
        }
        /// Sets `tagged`.
        pub fn set_tagged(
            &mut self,
            __vitrina_value: crate::facts_types::Tagged< ::core::primitive::i32>
        ) -> &mut Self {
            self.tagged = __vitrina_value;
            self
        }
        /// Sets `tagged` and returns `self`.
        #[must_use]
        pub fn with_tagged(
            mut self,
            __vitrina_value: crate::facts_types::Tagged< ::core::primitive::i32>
        ) -> Self {
            self.tagged = __vitrina_value;
            self
        }
        /// Updates `tagged` in place with `f`.
        pub fn update_tagged(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut crate::facts_types::Tagged< ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.tagged);
            self
        }
        /// Returns a reference to `table`.
        pub const fn table(&self,) -> &crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &self.table
        }
        /// Returns a mutable reference to `table`.
        pub const fn table_mut(&mut self,) -> &mut crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &mut self.table
        }
        /// Returns a reference to `table`.
        pub const fn table_ref(&self,) -> &crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &self.table
        }
        /// Returns a mutable reference to `table`.
        pub const fn table_ref_mut(
            &mut self,
        ) -> &mut crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            &mut self.table
        }
        /// Returns `table` by value, consuming `self`.
        pub fn into_table(self,) -> crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            self.table
        }
        /// Sets `table`.
        pub fn set_table(
            &mut self,
            __vitrina_value: crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> &mut Self {
            self.table = __vitrina_value;
            self
        }
        /// Sets `table` and returns `self`.
        #[must_use]
        pub fn with_table(
            mut self,
            __vitrina_value: crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32>
        ) -> Self {
            self.table = __vitrina_value;
            self
        }
        /// Clears `table`.
        pub fn clear_table(&mut self,) -> &mut Self {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::clear(
                &mut self.table
            );
            self
        }
        /// Updates `table` in place with `f`.
        pub fn update_table(
            &mut self,
            __vitrina_f: impl ::core::ops::FnOnce(
                &mut crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32>
            )
        ) -> &mut Self {
            __vitrina_f(&mut self.table);
            self
        }
        /// Clears `table` and returns `self`.
        #[must_use]
        pub fn without_table(mut self,) -> Self {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::clear(
                &mut self.table
            );
            self
        }
        /// Takes `table` out, leaving its default value.
        pub fn take_table(&mut self,) -> crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::__private::TakeDefault> ::take_default(
                &mut self.table
            )
        }
        /// Returns the number of entries in `table`.
        pub fn table_len(&self,) -> ::core::primitive::usize {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::len(
                &self.table
            )
        }
        /// Returns whether `table` has no entry.
        pub fn table_is_empty(&self,) -> ::core::primitive::bool {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::is_empty(
                &self.table
            )
        }
        /// Returns the value under `key` in `table`, if any.
        pub fn get_row<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< & ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::get(
                &self.table,
                __vitrina_key
            )
        }
        /// Returns the value under `key` in `table`, mutably, if any.
        pub fn get_row_mut<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< &mut ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::get_mut(
                &mut self.table,
                __vitrina_key
            )
        }
        /// Returns whether `table` has an entry under `key`.
        pub fn contains_row<__VitrinaI: ? ::core::marker::Sized>(
            &self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::primitive::bool
        where
            crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::contains_key(
                &self.table,
                __vitrina_key
            )
        }
        /// Inserts `value` under `key` in `table`, and returns the value it replaces, if any.
        pub fn insert_row(
            &mut self,
            __vitrina_key: ::vitrina::Key<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
            __vitrina_value: ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> >
        ) -> ::core::option::Option< ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::insert(
                &mut self.table,
                __vitrina_key,
                __vitrina_value
            )
        }
        /// Inserts `value` under `key` in `table` and returns `self`. A value it replaces is dropped.
        #[must_use]
        pub fn with_row(
            mut self,
            __vitrina_key: ::vitrina::Key<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
            __vitrina_value: ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> >
        ) -> Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::insert(
                &mut self.table,
                __vitrina_key,
                __vitrina_value
            );
            self
        }
        /// Inserts every entry of `iter` into `table`.
        pub fn table_extend(
            &mut self,
            __vitrina_iter: impl ::core::iter::IntoIterator<Item = (
                ::vitrina::Key<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
                ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> >
            )>
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::extend_from(
                &mut self.table,
                __vitrina_iter
            );
            self
        }
        /// Removes the entry under `key` from `table`, and returns its value, if any.
        pub fn remove_row<__VitrinaI: ? ::core::marker::Sized>(
            &mut self,
            __vitrina_key: &__VitrinaI
        ) -> ::core::option::Option< ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > >
        where
            crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> : ::vitrina::MapLookup<__VitrinaI> ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::MapLookup<__VitrinaI> > ::remove(
                &mut self.table,
                __vitrina_key
            )
        }
        /// Keeps only the entries of `table` for which `f` returns `true`.
        pub fn table_retain(
            &mut self,
            __vitrina_f: impl ::core::ops::FnMut(
                & ::vitrina::Key<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > ,
                &mut ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> >
            ) -> ::core::primitive::bool
        ) -> &mut Self
        where
            ::vitrina::__private::KeyCtx<Self> : ::vitrina::__private::Witness< ::packvec::Utf8Bytes, Out = ::vitrina::Key<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > ,
            ::vitrina::__private::ValueCtx<Self> : ::vitrina::__private::Witness< ::core::primitive::i32, Out = ::vitrina::Value<crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> > > {
            <crate::facts_types::Table< ::packvec::Utf8Bytes, ::core::primitive::i32> as ::vitrina::Mapping> ::retain(
                &mut self.table,
                __vitrina_f
            );
            self
        }
    }
    #[allow(clippy::mutable_key_type)]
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
    #[allow(clippy::mutable_key_type)]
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
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstViewable for Page {
        type Viewer = ::vitrina::RefViewer<Self> ;
        const VIEWER: ::vitrina::RefViewer<Self> = ::vitrina::RefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstViewableMut for Page {
        type ViewerMut = ::vitrina::RefMutViewer<Self> ;
        const VIEWER_MUT: ::vitrina::RefMutViewer<Self> = ::vitrina::RefMutViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewable for Page {
        type OptionViewer = ::vitrina::OptionRefViewer<Self> ;
        const OPTION_VIEWER: ::vitrina::OptionRefViewer<Self> = ::vitrina::OptionRefViewer::new();
    }
    #[allow(clippy::mutable_key_type)]
    impl ::vitrina::ConstOptionViewableMut for Page {
        type OptionViewerMut = ::vitrina::OptionRefMutViewer<Self> ;
        const OPTION_VIEWER_MUT: ::vitrina::OptionRefMutViewer<Self> = ::vitrina::OptionRefMutViewer::new();
    }
}
