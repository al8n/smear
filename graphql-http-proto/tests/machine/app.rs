//! An application with no values, no principals and no peers, which is all a request's head needs.

use core::fmt;

use graphql_http_proto::{App, Principal, SchemaClass, WriteLeaf};
use graphql_proto::{
  Leaf,
  coerce::{Build, Input, Literal, Refusal},
  json::{Error, Json},
  session::Space,
};

pub enum TestApp {}

impl App for TestApp {
  type Value = ();
  type Space = NoSpace;
  type Principal = Nobody;
  type Peer = ();
}

#[derive(Clone)]
pub enum Nobody {}

impl Principal for Nobody {
  fn class(&self) -> SchemaClass {
    match *self {}
  }

  fn share_key(&self) -> &[u8] {
    match *self {}
  }
}

pub enum NoSpace {}

impl Build for NoSpace {
  type Value = ();

  fn null(&mut self) {
    match *self {}
  }

  fn int(&mut self, _: i32) {
    match *self {}
  }

  fn float(&mut self, _: f64) {
    match *self {}
  }

  fn string(&mut self, _: &str) {
    match *self {}
  }

  fn boolean(&mut self, _: bool) {
    match *self {}
  }

  fn enum_value(&mut self, _: &str) {
    match *self {}
  }

  fn list(&mut self, _: Vec<()>) {
    match *self {}
  }

  fn object(&mut self, _: Vec<(&str, ())>) {
    match *self {}
  }

  fn custom_scalar(&mut self, _: &str, _: &impl Input) -> Result<(), Refusal> {
    match *self {}
  }

  fn custom_scalar_literal(&mut self, _: &str, _: &impl Literal) -> Result<(), Refusal> {
    match *self {}
  }
}

impl Space for NoSpace {
  fn is_null(&self, (): &()) -> bool {
    match *self {}
  }

  fn as_bool(&self, (): &()) -> Option<bool> {
    match *self {}
  }

  fn as_str<'a>(&'a self, (): &'a ()) -> Option<&'a str> {
    match *self {}
  }

  fn list_len(&self, (): &()) -> Option<usize> {
    match *self {}
  }

  fn list_item(&mut self, (): &(), _: usize) {
    match *self {}
  }

  fn type_name<'a>(&'a self, (): &'a ()) -> Option<&'a str> {
    match *self {}
  }

  fn coerce_leaf(&mut self, (): (), _: Leaf<'_>) -> Option<()> {
    match *self {}
  }
}

impl WriteLeaf for NoSpace {
  fn write_leaf<W: fmt::Write>(&self, (): &(), _: &mut Json<W>) -> Result<(), Error> {
    match *self {}
  }
}
