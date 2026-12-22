#![allow(deprecated)] // TODO: Remove
#![doc = include_str!("../README.md")]
#![warn(missing_docs)]

pub mod prelude {
    //! Prelude module to import the most essential types and traits.

    pub use crate::{
        tag_filter, tags, AsTagPattern, Tag, TagFilter, TagPath, TagPattern, TagPlugin, Tags,
    };

    pub use crate::{ComponentTags, WithTags};
}

mod filter;
mod path;

pub extern crate inventory;

use std::borrow::Cow;
use std::fmt::{self, Debug, Display};
use std::hash::{Hash, Hasher};
use std::marker::PhantomData;

use bevy_app::{App, Plugin};
use bevy_ecs::lifecycle::HookContext;
use bevy_ecs::prelude::*;
use bevy_ecs::world::DeferredWorld;
use bevy_platform::collections::{HashMap, HashSet};
use bevy_reflect::prelude::*;
use itertools::Itertools;
use once_cell::sync::Lazy;
use serde::{Deserialize, Serialize};

use moonshine_util::prelude::*;

pub use self::filter::*;
pub use self::path::*;

/// A wildcard [`Tag`] which matches any non-empty tag. See [`Tag::matches_tag`].
pub const ANY: Tag = Tag::new("*");

/// An empty [`Tag`] which matches nothing, not even itself. See [`Tag::matches_tag`].
pub const EMPTY: Tag = Tag::new("");

/// A [`Plugin`] required to register tag related types for reflection.
pub struct TagPlugin;

impl Plugin for TagPlugin {
    fn build(&self, app: &mut App) {
        app.init_resource::<TagNames>()
            .register_type::<Tag>()
            .register_type::<Tags>()
            .register_type::<HashSet<Tag>>()
            .register_type_data::<HashSet<Tag>, ReflectSerialize>()
            .register_type_data::<HashSet<Tag>, ReflectDeserialize>()
            .register_type::<TagFilter>()
            .register_type::<Box<TagFilter>>()
            .register_type_data::<Box<TagFilter>, ReflectSerialize>()
            .register_type_data::<Box<TagFilter>, ReflectDeserialize>();
    }
}

/// Macro used to define new tags.
///
/// See [`Tag`] for more information.
#[macro_export]
macro_rules! tags {
    ($(#[$meta:meta])* $v:vis $name:ident $(,)?) => {
        $(#[$meta])*
        $v const $name: $crate::Tag = $crate::Tag::new(stringify!($name));
        $crate::inventory::submit! {
            $crate::TagMeta { tag: $name, name: stringify!($name) }
        }
    };

    ($(#[$meta:meta])* $v0:vis $n0:ident, $($v:vis $n:ident),* $(,)?) => {
        $(#[$meta])*
        $v0 const $n0: $crate::Tag = $crate::Tag::new(stringify!($n0));
        $crate::inventory::submit! {
            $crate::TagMeta { tag: $n0, name: stringify!($n0) }
        }
        $crate::tags!($(#[$meta])* $($v $n),*);
    };
}

/// A generic, cheap, and mostly unique identifier.
///
///
/// # Usage
///
/// A tag is a hashed representation of some string key (i.e. its name). Two tags are equal if their hash values are equal.
///
/// Tags are defined to be very cheap to create, copy, and compare. However, they do not guarantee uniqueness.
/// In most application domains, the chance of tag collision within a single subsystem is very low.
///
/// Internally, tags are hashed using a 64-bit [FNV-1a](https://softwareengineering.stackexchange.com/a/145633) algorithm.
///
/// # Example
/// ```rust
/// use moonshine_tag::prelude::*;
///
/// tags! { A, pub B };
///
/// assert_eq!(A, A);
/// assert_ne!(A, B);
/// ```
///
/// # String Representation
///
/// The string representation of a tag (i.e. its name) is never stored in memory unless required.
/// You may use any of the following ways to present a [`Tag`] as a [`String`]:
///
/// - [`pretty_hash`](Tag::pretty_hash) displays the tag as a base31 string number.
///   This is very cheap and useful if you only need to differentiate tags in a text format.
/// - [`resolve_name`](Tag::resolve_name)
///   This is expensive and only works if the tag is defined using the [`tags!`] macro.
/// - [`pretty_name`](Tag::pretty_name)
///   This calls [`resolve_name`](Tag::resolve_name), and falls back to [`pretty_hash`](Tag::pretty_hash) on failure.
///   This is expensive, but it is guaranteed to return the best possible human-friendly output.
/// - [`pretty_name_cached`](Tag::pretty_name_cached)
///   This tries to recover the name from the global name cache, which lazily invokes the cache generation on first call.
///   It is much more expensive on first call, but very cheap on subsequent calls.
///   It also loads all available tag names into memory, which may be a concern if you have a large number of registered tags.
///
/// ## ⚠️ Warning
///
/// Never serialize the string representation of a [`Tag`].
/// The output of these functions is not guaranteed to deserialize back into the original tag.
/// Instead, serialize the tag directly and enable "pretty-serde" feature for human-friendly serialization.
///
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Reflect)]
#[cfg_attr(not(feature = "pretty-serde"), derive(Serialize, Deserialize))]
#[reflect(Hash, PartialEq)]
pub struct Tag(u64);

impl Tag {
    /// Creates a new tag from a string key.
    ///
    /// # Example
    /// ```rust
    /// use moonshine_tag::prelude::*;
    ///
    /// tags! { A };
    ///
    /// assert_eq!(Tag::new("A"), A);
    /// ```
    pub const fn new(source: &str) -> Self {
        Self::from_hash(const_fnv1a_hash::fnv1a_hash_str_64(source))
    }

    /// Creates a new tag from a hash value.
    pub const fn from_hash(hash: u64) -> Self {
        Self(hash)
    }

    /// Returns the hash value of this tag.
    pub const fn hash(&self) -> u64 {
        self.0
    }

    /// Returns a human-friendly representation of this tag's hash.
    ///
    /// This is a [base31](https://github.com/kmanley/base31)-encoded string representation of the tag's hash value.
    ///
    /// This is, on average, faster than [`resolve_name`](Tag::resolve_name) for human-friendly identification.
    pub fn pretty_hash(&self) -> String {
        base31::encode(self.0)
    }

    /// Returns `true` if this tag matches the given [`TagFilter`].
    pub fn matches(&self, filter: &TagFilter) -> bool {
        use TagFilter::*;
        match filter {
            Equal(a) => a
                .iter()
                .exactly_one()
                .is_ok_and(|tag| tag.matches_tag(self)),
            AllOf(a) => {
                a.is_empty()
                    || a.iter()
                        .exactly_one()
                        .is_ok_and(|tag| tag.matches_tag(self))
            }
            AnyOf(a) => a.iter().any(|tag| tag.matches_tag(self)),
            And(a, b) => self.matches(a) && self.matches(b),
            Or(a, b) => self.matches(a) || self.matches(b),
            Not(a) => !self.matches(a),
        }
    }

    /// Returns `true` if this tag matches another tag, accounting for [`ANY`] and [`EMPTY`].
    ///
    /// Unlike `==`, which compares hashes exactly:
    /// - [`EMPTY`] matches nothing, not even itself.
    /// - [`ANY`] matches any non-empty tag, including itself.
    pub const fn matches_tag(&self, other: &Self) -> bool {
        const EMPTY: u64 = crate::EMPTY.hash();
        const ANY: u64 = crate::ANY.hash();

        let a = self.hash();
        let b = other.hash();

        a != EMPTY && b != EMPTY && (a == ANY || b == ANY || a == b)
    }

    /// Resolves the name of this tag if it has been defined using the `tags!` macro.
    ///
    /// Note that this function is very slow and should not be used in performance-critical code.
    /// It performs a linear search over all registered tags to find a match and it is mainly designed for debugging and editor purposes.
    ///
    /// If performance is a concern, consider using [`pretty_hash`](Tag::pretty_hash) or cache the result of this function.
    /// See [`iter_names`](Tag::iter_names) for an iterator over all registered tag names.
    ///
    /// Tags must be defined using the [`tags!`] macro to be registered.
    pub fn resolve_name(&self) -> Option<&'static str> {
        if *self == EMPTY {
            return Some("");
        } else if *self == ANY {
            return Some("*");
        }

        TagMeta::iter()
            .find(|meta| meta.tag == *self)
            .map(|meta| meta.name)
    }

    /// Returns the name of this tag if it has been defined using the `tags!` macro.
    /// Otherwise, it returns the [`pretty_hash`](Tag::pretty_hash) as a fallback.
    ///
    /// Use this when you just want to display the most human-friendly format of the tag and
    /// do not care for handling any errors due to unregistered tags.
    ///
    /// If performance is a concern, consider using [`pretty_hash`](Tag::pretty_hash) or cache the result of this function.
    /// See [`iter_names`](Tag::iter_names) for an iterator over all registered tag names.
    ///
    /// See:
    /// - [`Tag::resolve_name`]
    /// - [`Tag::pretty_hash`]
    /// - [`Tag::pretty_name_cached`]
    pub fn pretty_name(&self) -> Cow<'static, str> {
        self.resolve_name()
            .map(|name| name.into())
            .unwrap_or_else(|| self.pretty_hash().into())
    }

    /// Returns the name of this tag if it has been defined using the `tags!` macro from the global [`TagNames`] cache.
    /// Otherwise, it returns the [`pretty_hash`](Tag::pretty_hash) as a fallback.
    ///
    /// Use this when you just want to display the most human-friendly format of the tag and
    /// do not care for handling any errors due to unregistered tags.
    ///
    /// Because this function invokes the global cache, it is always relatively expensive the first time
    /// it is called and incurs some memory cost.
    /// However, it is much faster than [`pretty_name`](Tag::pretty_name) for all subsequent calls.
    ///
    /// See:
    /// - [`Tag::resolve_name`]
    /// - [`Tag::pretty_hash`]
    /// - [`Tag::pretty_name`]
    pub fn pretty_name_cached(&self) -> Cow<'static, str> {
        if let Some(name) = TagNames::global().get_cached(*self) {
            return name;
        }

        self.pretty_hash().into()
    }

    /// Returns an iterator over all registered tag names.
    ///
    /// Tags must be defined using the [`tags!`] macro to be registered.
    pub fn iter_names() -> impl Iterator<Item = &'static str> {
        TagMeta::iter().map(|meta| meta.name)
    }
}

impl Debug for Tag {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Tag({})", self.0)
    }
}

impl Display for Tag {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.pad(&self.pretty_name_cached())
    }
}

impl Hash for Tag {
    fn hash<H: Hasher>(&self, state: &mut H) {
        state.write_u64(self.0)
    }
}

impl IntoIterator for Tag {
    type Item = Tag;

    type IntoIter = std::iter::Once<Tag>;

    fn into_iter(self) -> Self::IntoIter {
        std::iter::once(self)
    }
}

#[cfg(feature = "pretty-serde")]
impl Serialize for Tag {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        if let Some(name) = TagNames::global().get_cached(*self) {
            serializer.serialize_str(&name)
        } else {
            serializer.serialize_u64(self.0)
        }
    }
}

#[cfg(feature = "pretty-serde")]
impl<'de> Deserialize<'de> for Tag {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        deserializer.deserialize_any(TagVisitor)
    }
}

#[cfg(feature = "pretty-serde")]
struct TagVisitor;

#[cfg(feature = "pretty-serde")]
impl<'de> serde::de::Visitor<'de> for TagVisitor {
    type Value = Tag;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        write!(formatter, "string or numeric hash")
    }

    fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Tag::new(v))
    }

    fn visit_string<E>(self, v: String) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Tag::new(&v))
    }

    fn visit_u64<E>(self, v: u64) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Tag::from_hash(v))
    }
}

/// The metadata associated with a [`Tag`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Reflect)]
pub struct TagMeta {
    /// The tag itself.
    pub tag: Tag,
    /// The name of the tag.
    pub name: &'static str,
}

impl TagMeta {
    /// Iterates over all registered tag metadata.
    pub fn iter() -> impl Iterator<Item = &'static TagMeta> {
        inventory::iter::<TagMeta>()
    }
}

inventory::collect!(TagMeta);

/// A [`Resource`] which may be used to cache [`Tag`] names.
///
/// # Usage
///
/// When managing tags, it is often required to represent a [`Tag`] in a human-friendly way.
/// While [`Tag::pretty_name`] exists, it is not cheap to use because it requires a linear search
/// over all registered tags.
///
/// This is fine for small projects, but this method does not scale well as the numebr of tags increases.
///
/// One solution around this problem is to cache the tag names.
#[derive(Resource, Default)]
pub struct TagNames(HashMap<Tag, Cow<'static, str>>);

impl TagNames {
    /// Creates a new [`TagNames`] and preloads it with all existing tag names.
    ///
    /// The cost of this function increases linearly relative to the number of tags in your project.
    /// This function is useful if you are willing to spend the initial cost of caching all tag names to
    /// ensure no cache misses during lookup.
    ///
    /// # Example
    /// ```rust
    /// use bevy::prelude::*;
    /// use moonshine_tag::{prelude::*, TagNames};
    ///
    /// let mut app = App::new();
    ///
    /// app.add_plugins((MinimalPlugins, TagPlugin));
    /// app.insert_resource(TagNames::generate());
    /// ```
    pub fn generate() -> Self {
        let mut inner = HashMap::new();

        // Special Tags:
        inner.insert(ANY, "*".into());
        inner.insert(EMPTY, "".into());

        for &TagMeta { tag, name } in TagMeta::iter() {
            inner.insert(tag, name.into());
        }

        Self(inner)
    }

    /// Returns a global instance of [`TagNames`].
    ///
    /// This global instance is lazily initialized and internally calls [`generate`](TagNames::generate)
    /// on first execution which can be expensive depending on the number of registered tags.
    pub fn global() -> &'static Self {
        static GLOBAL: Lazy<TagNames> = Lazy::new(TagNames::generate);
        &GLOBAL
    }

    /// Returns the name of the given [`Tag`] and stores a copy of it to speed up future calls.
    pub fn get(&mut self, tag: Tag) -> Cow<'static, str> {
        self.0
            .entry(tag)
            .or_insert_with(|| tag.pretty_name())
            .clone()
    }

    /// Returns the name of the given [`Tag`] if it exists in the cache.
    pub fn get_cached(&self, tag: Tag) -> Option<Cow<'static, str>> {
        self.0.get(&tag).cloned()
    }

    /// Iterates over all [`Tag`]/name pairs saved in this cache.
    pub fn iter(&self) -> impl Iterator<Item = (&Tag, &Cow<'static, str>)> {
        self.0.iter()
    }
}

/// A collection of tags.
///
/// # Examples
///
/// ```rust
/// use moonshine_tag::prelude::*;
///
/// tags! { A, B };
///
/// let tags: Tags = [A, B].into();
///
/// assert_eq!(tags, [B, A]);
/// ```
///
/// You may use this type on its own, or as a [`Component`]:
///
/// ```rust
/// use bevy::prelude::*;
/// use moonshine_tag::prelude::*;
///
/// tags! { A, B };
///
/// let mut world = World::new();
/// let entity = world.spawn(Tags::from([A, B])).id();
/// assert_eq!(world.get::<Tags>(entity).unwrap(), [A, B]);
/// ```
#[derive(Component, Default, Debug, Clone, PartialEq, Eq, Reflect)]
#[cfg_attr(not(feature = "pretty-serde"), derive(Serialize, Deserialize))]
#[reflect(Component)]
pub struct Tags(HashSet<Tag>);

impl Tags {
    /// A static empty set of [`Tags`].
    ///
    /// # Usage
    ///
    /// This is convenient for cases when the absence of `Tags` implies "no tags", for example:
    ///
    /// ```
    /// use bevy::prelude::*;
    /// use moonshine_tag::prelude::*;
    ///
    /// let mut world = World::new();
    ///
    /// // Spawn an entity with no tags:
    /// let entity = world.spawn_empty().id();
    ///
    /// // Get tags, or just use the global empty set.
    /// let tags = world.get::<Tags>(entity).unwrap_or(Tags::empty());
    ///
    /// assert!(tags.is_empty());
    /// ```
    pub fn static_empty() -> &'static Tags {
        static EMPTY: Lazy<Tags> = Lazy::new(Tags::new);
        &EMPTY
    }

    #[doc(hidden)]
    #[deprecated(since = "0.3.0", note = "use `static_empty` instead")]
    pub fn empty() -> &'static Tags {
        Self::static_empty()
    }

    /// Creates a new empty set of tags.
    pub fn new() -> Self {
        Self::default()
    }

    /// Returns the number of tags in this set.
    pub fn len(&self) -> usize {
        self.0.len()
    }

    /// Returns `true` if this set is empty.
    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// Returns `true` if this set contains the given tag.
    pub fn contains(&self, tag: Tag) -> bool {
        self.0.contains(&tag)
    }

    /// Inserts a tag into this set.
    pub fn insert(&mut self, tag: Tag) -> bool {
        self.0.insert(tag)
    }

    /// Removes a tag from this set.
    pub fn remove(&mut self, tag: Tag) -> bool {
        self.0.remove(&tag)
    }

    /// See [`HashSet::retain`].
    pub fn retain(&mut self, f: impl FnMut(&Tag) -> bool) {
        self.0.retain(f)
    }

    /// Returns an iterator over the tags in this set.
    pub fn iter(&self) -> impl Iterator<Item = Tag> + '_ {
        self.0.iter().copied()
    }

    /// Returns the union of this and another set of tags.
    #[must_use]
    pub fn union(mut self, other: impl Into<Tags>) -> Self {
        self.extend(other.into());
        self
    }

    /// Adds all tags from another set to this one.
    pub fn extend(&mut self, other: impl Into<Tags>) {
        self.0.extend(other.into());
    }

    /// Returns `true` if this set has no tags in common with another set.
    pub fn is_disjoint(&self, tags: &Tags) -> bool {
        self.0.is_disjoint(&tags.0)
    }

    /// Returns `true` if the tags in this set are all present in another set.
    pub fn is_subset(&self, tags: &Tags) -> bool {
        self.0.is_subset(&tags.0)
    }

    /// Returns `true` if the tags in another set are all present in this set.
    pub fn is_superset(&self, tags: &Tags) -> bool {
        self.0.is_superset(&tags.0)
    }

    /// Returns `true` if this set matches the given filter.
    pub fn matches(&self, filter: &TagFilter) -> bool {
        use TagFilter::*;
        match filter {
            Equal(a) => a == self,
            AllOf(a) => a.is_subset(self),
            AnyOf(a) => !a.is_disjoint(self),
            And(a, b) => self.matches(a) && self.matches(b),
            Or(a, b) => self.matches(a) || self.matches(b),
            Not(a) => !self.matches(a),
        }
    }

    /// Returns a string representation of this set of tags.
    ///
    /// Note that this function is slow and should not be used in performance-critical code.
    /// It is mainly designed for debugging and editor purposes.
    pub fn to_pretty_string(&self) -> String {
        self.0
            .iter()
            .map(|tag| {
                tag.resolve_name()
                    .map(|name| name.to_string())
                    .unwrap_or_else(|| tag.pretty_hash())
            })
            .join(", ")
    }
}

impl From<Tag> for Tags {
    fn from(tag: Tag) -> Self {
        let mut tags = Tags::new();
        tags.insert(tag);
        tags
    }
}

impl FromIterator<Tag> for Tags {
    fn from_iter<T: IntoIterator<Item = Tag>>(iter: T) -> Self {
        Self(HashSet::from_iter(iter))
    }
}

impl<const N: usize> From<[Tag; N]> for Tags {
    fn from(tags: [Tag; N]) -> Self {
        Tags::from_iter(tags)
    }
}

impl<const N: usize> PartialEq<[Tag; N]> for Tags {
    fn eq(&self, other: &[Tag; N]) -> bool {
        self.0.len() == N && other.iter().all(|tag| self.0.contains(tag))
    }
}

impl<const N: usize> PartialEq<[Tag; N]> for &Tags {
    fn eq(&self, other: &[Tag; N]) -> bool {
        self.0.len() == N && other.iter().all(|tag| self.0.contains(tag))
    }
}

impl<const N: usize> PartialEq<Tags> for [Tag; N] {
    fn eq(&self, other: &Tags) -> bool {
        other == self
    }
}

impl MergeComponent for Tags {
    fn merge(&mut self, other: Self) {
        self.0.extend(other);
    }
}

impl IntoIterator for Tags {
    type Item = Tag;
    type IntoIter = bevy_platform::collections::hash_set::IntoIter<Self::Item>;

    fn into_iter(self) -> Self::IntoIter {
        self.0.into_iter()
    }
}

#[cfg(feature = "pretty-serde")]
impl Serialize for Tags {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        use serde::ser::SerializeSeq;
        let mut seq = serializer.serialize_seq(Some(self.len()))?;
        for tag in self.iter() {
            seq.serialize_element(&tag)?;
        }
        seq.end()
    }
}

#[cfg(feature = "pretty-serde")]
impl<'de> Deserialize<'de> for Tags {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        deserializer.deserialize_any(TagsVisitor)
    }
}

#[cfg(feature = "pretty-serde")]
struct TagsVisitor;

#[cfg(feature = "pretty-serde")]
impl<'de> serde::de::Visitor<'de> for TagsVisitor {
    type Value = Tags;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        write!(formatter, "string or numeric hash")
    }

    fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Tag::new(v).into())
    }

    fn visit_string<E>(self, v: String) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Tag::new(&v).into())
    }

    fn visit_u64<E>(self, v: u64) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Tag::from_hash(v).into())
    }

    fn visit_seq<A>(self, mut seq: A) -> Result<Self::Value, A::Error>
    where
        A: serde::de::SeqAccess<'de>,
    {
        let mut tags = Tags::new();
        while let Ok(Some(tag)) = seq.next_element::<Tag>() {
            tags.insert(tag);
        }
        Ok(tags)
    }
}

/// A [`Component`] which merges a set of tags into single [`Tags`] component.
///
/// # Usage
///
/// This is useful for adding tags to entities which may or may not have a `Tags` component
/// already without replacing the existing tags, especially when spawning bundles.
///
/// This implementation takes advantage of the unique type signature of Rust lambda functions
/// to avoid conflicts when used in bundles. While more flexible, this usage is not possible
/// as component requirements. For that, see [`ComponentTags`].
///
/// # Examples
/// ```
/// use bevy::prelude::*;
/// use moonshine_tag::prelude::*;
/// use moonshine_util::prelude::*;
///
/// tags! { A, B, C };
///
/// let mut world = World::new();
/// let entity = world.spawn((
///     Merge::<Tags>::with(|| [A, B].into()),
///     Merge::<Tags>::with(|| [B, C].into()),
/// ));
/// assert_eq!(entity.get::<Tags>().unwrap(), [A, B, C]);
/// ```
#[derive(Component)]
#[component(storage = "SparseSet")]
#[component(on_add = Self::on_add)]
#[deprecated(since = "0.3.0", note = "use `AddWith` from `moonshine-util` instead")]
pub struct WithTags<I: IntoIterator<Item = Tag>, F: FnOnce() -> I>(pub F)
where
    F: 'static + Send + Sync,
    I: 'static + Send + Sync;

impl<I: IntoIterator<Item = Tag>, F: FnOnce() -> I> WithTags<I, F>
where
    F: 'static + Send + Sync,
    I: 'static + Send + Sync,
{
    fn on_add(mut world: DeferredWorld, ctx: HookContext) {
        let entity = ctx.entity;
        world.commands().queue(move |world: &mut World| {
            let mut entity = world.entity_mut(entity);
            let this = entity.take::<Self>().unwrap();
            let new_tags = Tags::from_iter(this.0());
            if let Some(mut tags) = entity.get_mut::<Tags>() {
                tags.extend(new_tags);
            } else {
                entity.insert(new_tags);
            }
        });
    }
}

/// A [`Component`] which merges a set of tags into single [`Tags`] component.
///
/// # Usage
///
/// This is similar to [`WithTags`], except that it may be used as a component requirement.
///
/// Note that `T` can be anything. By convention, it is best to use `Self` to avoid requirement conflicts.
///
/// # Examples
/// ```
/// use bevy::prelude::*;
/// use moonshine_tag::prelude::*;
/// use moonshine_util::prelude::*;
///
/// tags! { A, B, C };
///
/// #[derive(Component)]
/// #[require(MergeFrom<Self, Tags> = Tags::from(A))]
/// struct Foo;
///
/// #[derive(Component)]
/// #[require(MergeFrom<Self, Tags> = Tags::from([B, C]))]
/// struct Bar;
///
/// let mut world = World::new();
/// let entity = world.spawn((Foo, Bar));
/// assert_eq!(entity.get::<Tags>().unwrap(), [A, B, C]);
/// ```
#[derive(Component)]
#[component(storage = "SparseSet")]
#[component(on_add = Self::on_add)]
#[deprecated(since = "0.3.0", note = "use `AddFrom` from `moonshine-util` instead")]
pub struct ComponentTags<T: Component>(Tags, PhantomData<T>);

impl<T: Component> ComponentTags<T> {
    fn on_add(mut world: DeferredWorld, ctx: HookContext) {
        let entity = ctx.entity;
        world.commands().queue(move |world: &mut World| {
            let mut entity = world.entity_mut(entity);
            let ComponentTags(new_tags, ..) = entity.take::<Self>().unwrap();
            if let Some(mut tags) = entity.get_mut::<Tags>() {
                tags.extend(new_tags);
            } else {
                entity.insert(new_tags);
            }
        });
    }
}

impl<T: Component, I: Into<Tags>> From<I> for ComponentTags<T> {
    fn from(tags: I) -> Self {
        Self(tags.into(), PhantomData)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    tags!(A, B, C);

    #[test]
    fn match_eq() {
        assert_eq!(A, A);
        assert_ne!(A, B);
    }

    pub fn matches(tags: impl Into<Tags>, filter: &TagFilter) -> bool {
        tags.into().matches(filter)
    }

    #[test]
    fn match_any_none() {
        assert!(ANY == ANY);
        assert!(EMPTY == EMPTY);
        assert!(ANY != EMPTY);
        assert!(ANY != A);

        assert!(ANY.matches_tag(&ANY));
        assert!(ANY.matches_tag(&A));
        assert!(A.matches_tag(&ANY));
        assert!(A.matches_tag(&A));
        assert!(!A.matches_tag(&B));
        assert!(!ANY.matches_tag(&EMPTY));
        assert!(!EMPTY.matches_tag(&ANY));
        assert!(!EMPTY.matches_tag(&EMPTY));
        assert!(!EMPTY.matches_tag(&A));

        assert!(ANY.matches(&tag_filter!(ANY)));
        assert!(ANY.matches(&tag_filter!([ANY])));
        assert!(ANY.matches(&tag_filter!([ANY, ANY])));
        assert!(ANY.matches(&tag_filter!([A])));

        assert!(!ANY.matches(&tag_filter!([])));
        assert!(!ANY.matches(&tag_filter!([EMPTY])));
        assert!(!ANY.matches(&tag_filter!([A, B])));

        assert!(!EMPTY.matches(&tag_filter!(EMPTY)));
        assert!(!EMPTY.matches(&tag_filter!(ANY)));
        assert!(!EMPTY.matches(&tag_filter!([EMPTY])));
        assert!(!EMPTY.matches(&tag_filter!([EMPTY, EMPTY])));
        assert!(!EMPTY.matches(&tag_filter!([A])));
    }

    #[test]
    fn match_empty() {
        assert!(matches([], &tag_filter!([])));
        assert!(matches([], &tag_filter!([..])));
        assert!(matches([], &tag_filter!([..] | [])));
        assert!(matches([], &tag_filter!([..] & [])));

        assert!(!matches([], &tag_filter!(![])));
        assert!(!matches([], &tag_filter!([A])));
        assert!(!matches([], &tag_filter!([A, ..])));
        assert!(!matches([], &tag_filter!([A, B])));
        assert!(!matches([], &tag_filter!([A | B])));
    }

    #[test]
    fn match_tag() {
        assert!(matches(A, &tag_filter!([..])));
        assert!(matches(A, &tag_filter!([..] | [])));
        assert!(matches(A, &tag_filter!(![])));
        assert!(matches(A, &tag_filter!([A])));
        assert!(matches(A, &tag_filter!([A | B])));
        assert!(matches(A, &tag_filter!([B | A])));
        assert!(matches(A, &tag_filter!(![B])));
        assert!(matches(A, &tag_filter!([A, ..])));
        assert!(matches(A, &tag_filter!([A, ..] | [B])));

        assert!(A.matches(&tag_filter!([..])));
        assert!(A.matches(&tag_filter!([..] | [])));
        assert!(A.matches(&tag_filter!(![])));
        assert!(A.matches(&tag_filter!([A])));
        assert!(A.matches(&tag_filter!([A | B])));
        assert!(A.matches(&tag_filter!([B | A])));
        assert!(A.matches(&tag_filter!(![B])));
        assert!(A.matches(&tag_filter!([A, ..])));
        assert!(A.matches(&tag_filter!([A, ..] | [B])));

        assert!(!matches(A, &tag_filter!([])));
        assert!(!matches(A, &tag_filter!(![A])));
        assert!(!matches(A, &tag_filter!([B])));
        assert!(!matches(A, &tag_filter!([A, B, ..])));
        assert!(!matches(A, &tag_filter!([B, A, ..])));
        assert!(!matches(A, &tag_filter!([B | C])));
        assert!(!matches(A, &tag_filter!([B, C, ..])));

        assert!(!A.matches(&tag_filter!([])));
        assert!(!A.matches(&tag_filter!(![A])));
        assert!(!A.matches(&tag_filter!([B])));
        assert!(!A.matches(&tag_filter!([A, B, ..])));
        assert!(!A.matches(&tag_filter!([B, A, ..])));
        assert!(!A.matches(&tag_filter!([B | C])));
        assert!(!A.matches(&tag_filter!([B, C, ..])));
    }

    #[test]
    fn match_tags() {
        assert!(matches([A, B], &tag_filter!([..])));
        assert!(matches([A, B], &tag_filter!([..] | [])));
        assert!(matches([A, B], &tag_filter!(![])));
        assert!(matches([A, B], &tag_filter!([A, B])));
        assert!(matches([A, B], &tag_filter!([B, A])));
        assert!(matches([A, B], &tag_filter!([A, ..])));
        assert!(matches([A, B], &tag_filter!([A, B, ..])));
        assert!(matches([A, B], &tag_filter!([A, B, ..] | [B, C])));

        assert!(!matches([A, B], &tag_filter!([])));
        assert!(!matches([A, B], &tag_filter!([A])));
        assert!(!matches([A, B], &tag_filter!([A, B, C])));
        assert!(!matches([A, B], &tag_filter!(![A, B])));
        assert!(!matches([A, B], &tag_filter!([A, C])));
        assert!(!matches([A, B], &tag_filter!([A, C, ..])));
        assert!(!matches([A, B], &tag_filter!([A, B, C, ..])));
        assert!(!matches([A, B], &tag_filter!([A, C, ..] | [B, C])));
        assert!(!matches([A, B], &tag_filter!([C, ..])));
    }

    #[test]
    fn with_tags() {
        let mut world = World::new();
        let entity = world
            .spawn((WithTags(|| [A]), WithTags(|| [A, B]), WithTags(|| [B, C])))
            .id();
        world.flush();
        assert_eq!(
            world.get::<Tags>(entity).unwrap_or(Tags::static_empty()),
            [A, B, C]
        );
    }

    #[test]
    fn with_tags_existing() {
        let mut world = World::new();
        let entity = world
            .spawn((Tags::from(A), WithTags(|| [A, B]), WithTags(|| [B, C])))
            .id();
        world.flush();
        assert_eq!(
            world.get::<Tags>(entity).unwrap_or(Tags::static_empty()),
            [A, B, C]
        );
    }

    #[test]
    fn tags_macro_usage() {
        tags! {
            pub N00,
        }
        tags! {
            pub N01,
            N02,
        }
        tags! {
            pub N03,
            pub N04,
        }
        tags! {
            #[allow(non_upper_case_globals)]
            pub n05,
        }
        tags! {
            #[allow(non_upper_case_globals)]
            n06,
        }
        tags! {
            #[allow(non_upper_case_globals)] // Meta applies to all entries
            n07,
            n08,
        }
        tags! {
            #[allow(non_upper_case_globals)]
            pub n09,
            n10,
        }
    }

    #[cfg(feature = "pretty-serde")]
    #[test]
    fn test_pretty_serde() {
        let ux = tag_filter![A, B, ..];
        let sx = "AllOf([\"A\",\"B\"])";

        let s = ron::to_string(&ux).unwrap();
        assert_eq!(s, sx);

        let u: TagFilter = ron::from_str(&s).unwrap();
        assert_eq!(u, ux);
    }
}
