use std::borrow::Cow;

use bevy_reflect::Reflect;
use itertools::Itertools;

use crate::Tag;

const ANY: Tag = Tag::new("*");

const NONE: Tag = Tag::new("");

/// A hierarchical sequence of up to `N` [`Tag`] segments, loosely inspired by [Unreal Gameplay Tags].
///
/// Each segment of a path is a [`Tag`]. Unused trailing segments are empty. Segments do not have to be unique.
///
/// A path may not contain `*` wildcards. Use [`TagPattern`] to match paths against wildcards.
///
/// # Example
/// ```rust
/// use moonshine_tag::prelude::*;
///
/// let path = TagPath::<3>::from_str("A.B.C");
///
/// assert!(path.matches("A"));
/// assert!(path.matches("A.*.C"));
/// assert!(!path.matches("B"));
/// ```
///
/// [Unreal Gameplay Tags]: https://dev.epicgames.com/documentation/unreal-engine/using-gameplay-tags-in-unreal-engine
#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, Reflect)]
#[reflect(Hash, PartialEq)]
#[repr(transparent)]
pub struct TagPath<const N: usize>([Tag; N]);

impl<const N: usize> Default for TagPath<N> {
    fn default() -> Self {
        Self([NONE; N])
    }
}

impl<const N: usize> From<&str> for TagPath<N> {
    fn from(value: &str) -> Self {
        Self::from_str(value)
    }
}

impl<const N: usize> From<String> for TagPath<N> {
    fn from(value: String) -> Self {
        Self::from_str(&value)
    }
}

impl<const N: usize> AsRef<TagPattern<N>> for TagPath<N> {
    fn as_ref(&self) -> &TagPattern<N> {
        // SAFETY: Both types are `repr(transparent)` over `[Tag; N]`, and every valid path is a valid pattern.
        unsafe { &*(self as *const Self as *const TagPattern<N>) }
    }
}

impl<const N: usize> TagPath<N> {
    // TODO: Proper error handling
    pub fn from_str(path: &str) -> Self {
        // TODO: Register tag names in global meta data
        Self::from_tags(parse::<N>(path))
    }

    pub const fn from_tags<const M: usize>(prefix: [Tag; M]) -> Self {
        let mut i = 0;
        while i < M {
            assert!(
                prefix[i].hash() != ANY.hash(),
                "tag paths may not contain wildcards"
            );
            i += 1;
        }

        Self(copy_prefix(prefix))
    }

    pub fn matches(&self, pattern: impl AsTagPattern<N>) -> bool {
        let pattern = pattern.as_pattern();
        for (&v, &p) in self.0.iter().zip(&pattern.0) {
            match p {
                NONE => return true,
                ANY if v != NONE => continue,
                _ if v == p => continue,
                _ => return false,
            }
        }
        true
    }

    pub fn matches_exact(&self, pattern: impl AsTagPattern<N>) -> bool {
        let pattern = pattern.as_pattern();
        self.0.iter().zip(&pattern.0).all(|(&v, &p)| match p {
            ANY => v != NONE,
            _ => v == p,
        })
    }

    pub fn pretty_name(&self) -> String {
        pretty_name(&self.0)
    }
}

/// A [`TagPath`] which may contain `*` wildcards, used to match paths.
///
/// A `*` segment matches any non-empty segment.
/// See [`TagPath::matches`] and [`TagPath::matches_exact`] for details.
///
/// # Example
/// ```rust
/// use moonshine_tag::prelude::*;
///
/// let pattern = TagPattern::<3>::from_str("A.*.C");
///
/// assert!(TagPath::<3>::from_str("A.B.C").matches(&pattern));
/// assert!(!TagPath::<3>::from_str("A.B").matches(&pattern));
/// ```
#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, Reflect)]
#[reflect(Hash, PartialEq)]
#[repr(transparent)]
pub struct TagPattern<const N: usize>([Tag; N]);

impl<const N: usize> Default for TagPattern<N> {
    fn default() -> Self {
        Self([NONE; N])
    }
}

impl<const N: usize> From<&str> for TagPattern<N> {
    fn from(value: &str) -> Self {
        Self::from_str(value)
    }
}

impl<const N: usize> From<String> for TagPattern<N> {
    fn from(value: String) -> Self {
        Self::from_str(&value)
    }
}

impl<const N: usize> From<TagPath<N>> for TagPattern<N> {
    fn from(value: TagPath<N>) -> Self {
        Self(value.0)
    }
}

impl<const N: usize> AsRef<TagPattern<N>> for TagPattern<N> {
    fn as_ref(&self) -> &TagPattern<N> {
        self
    }
}

impl<const N: usize> TagPattern<N> {
    // TODO: Proper error handling
    pub fn from_str(pattern: &str) -> Self {
        Self(parse(pattern))
    }

    pub const fn from_tags<const M: usize>(prefix: [Tag; M]) -> Self {
        Self(copy_prefix(prefix))
    }

    /// Returns `true` if this pattern contains any `*` wildcards.
    pub fn has_wildcards(&self) -> bool {
        self.0.iter().any(|t| *t == ANY)
    }

    /// Returns this pattern as a [`TagPath`] if it contains no wildcards.
    pub fn to_path(&self) -> Option<TagPath<N>> {
        (!self.has_wildcards()).then_some(TagPath(self.0))
    }

    pub fn pretty_name(&self) -> String {
        pretty_name(&self.0)
    }
}

/// A type which can be viewed as a [`TagPattern`].
pub trait AsTagPattern<const N: usize> {
    /// Returns this value as a [`TagPattern`], borrowed if possible.
    fn as_pattern(&self) -> Cow<'_, TagPattern<N>>;
}

impl<const N: usize> AsTagPattern<N> for TagPath<N> {
    fn as_pattern(&self) -> Cow<'_, TagPattern<N>> {
        Cow::Borrowed(self.as_ref())
    }
}

impl<const N: usize> AsTagPattern<N> for TagPattern<N> {
    fn as_pattern(&self) -> Cow<'_, TagPattern<N>> {
        Cow::Borrowed(self)
    }
}

impl<const N: usize> AsTagPattern<N> for str {
    fn as_pattern(&self) -> Cow<'_, TagPattern<N>> {
        Cow::Owned(TagPattern::from_str(self))
    }
}

impl<const N: usize> AsTagPattern<N> for String {
    fn as_pattern(&self) -> Cow<'_, TagPattern<N>> {
        self.as_str().as_pattern()
    }
}

impl<const N: usize, T: AsTagPattern<N> + ?Sized> AsTagPattern<N> for &T {
    fn as_pattern(&self) -> Cow<'_, TagPattern<N>> {
        (**self).as_pattern()
    }
}

fn parse<const N: usize>(path: &str) -> [Tag; N] {
    let mut tokens = path.split(".");
    let mut tags = [NONE; N];
    for i in 0..N {
        if let Some(token) = tokens.next() {
            tags[i] = Tag::new(token);
        } else {
            break;
        }
    }

    assert!(tokens.next().is_none());

    tags
}

const fn copy_prefix<const N: usize, const M: usize>(prefix: [Tag; M]) -> [Tag; N] {
    assert!(M <= N);

    let mut tags = [NONE; N];
    let mut i = 0;

    // TODO: Handle `NONE` gaps
    while i < M {
        tags[i] = prefix[i];
        i += 1;
    }

    tags
}

fn pretty_name(tags: &[Tag]) -> String {
    tags.iter()
        .filter_map(|tag| -> Option<Cow<'static, str>> {
            match *tag {
                NONE => None,
                ANY => Some("*".into()),
                t => Some(t.pretty_name()),
            }
        })
        .join(".")
}

#[cfg(test)]
mod tests {
    use crate::tags;

    use super::*;

    tags! {
        A, B, C, D
    }

    #[test]
    fn path_pretty_name() {
        assert_eq!(TagPath::<4>::from_str("A").pretty_name(), "A");
        assert_eq!(TagPath::<4>::from_str("A.").pretty_name(), "A");
        assert_eq!(TagPath::<4>::from_str("A..").pretty_name(), "A");
        assert_eq!(TagPath::<4>::from_str("A...").pretty_name(), "A");
        assert_eq!(TagPath::<4>::from_str("A.B").pretty_name(), "A.B");
        assert_eq!(TagPath::<4>::from_str("A.B.").pretty_name(), "A.B");
        assert_eq!(TagPath::<4>::from_str("A.B..").pretty_name(), "A.B");
        assert_eq!(TagPath::<4>::from_str("A.B.C").pretty_name(), "A.B.C");
        assert_eq!(TagPath::<4>::from_str("A.B.C.").pretty_name(), "A.B.C");
        assert_eq!(TagPath::<4>::from_str("A.B.C.D").pretty_name(), "A.B.C.D");

        assert_eq!(TagPattern::<4>::from_str("*").pretty_name(), "*");
        assert_eq!(TagPattern::<4>::from_str("*.").pretty_name(), "*");
        assert_eq!(TagPattern::<4>::from_str("*.B").pretty_name(), "*.B");
        assert_eq!(TagPattern::<4>::from_str("A.B.*").pretty_name(), "A.B.*");
    }

    #[test]
    #[should_panic]
    fn path_rejects_wildcards() {
        TagPath::<4>::from_str("A.*");
    }

    #[test]
    fn pattern_to_path() {
        assert_eq!(
            TagPattern::<4>::from_str("A.B").to_path(),
            Some(TagPath::from_str("A.B"))
        );
        assert_eq!(TagPattern::<4>::from_str("A.*").to_path(), None);
    }

    #[test]
    fn match_path() {
        // Paths (x = empty)
        let axxx = TagPath::<4>::from_str("A");
        let abxx = TagPath::<4>::from_str("A.B");
        let abcx = TagPath::<4>::from_str("A.B.C");
        let abcd = TagPath::<4>::from_str("A.B.C.D");
        let bxxx = TagPath::<4>::from_str("B");
        let baxx = TagPath::<4>::from_str("B.A");
        let bacx = TagPath::<4>::from_str("B.A.C");
        let bacd = TagPath::<4>::from_str("B.A.C.D");

        // Patterns (_ = wildcard)
        let ____ = TagPattern::<4>::from_str("*.*.*.*");
        let a___ = TagPattern::<4>::from_str("A.*");
        let ab__ = TagPattern::<4>::from_str("A.B.*");
        let abc_ = TagPattern::<4>::from_str("A.B.C.*");
        let b___ = TagPattern::<4>::from_str("B.*");
        let ba__ = TagPattern::<4>::from_str("B.A.*");
        let bac_ = TagPattern::<4>::from_str("B.A.C.*");

        assert!(abcd.matches(&____));
        assert!(abcd.matches(&axxx));
        assert!(abcd.matches(&a___));
        assert!(abcd.matches(&abxx));
        assert!(abcd.matches(&ab__));
        assert!(abcd.matches(&abcx));
        assert!(abcd.matches(&abc_));
        assert!(abcd.matches(&abcd));

        assert!(!axxx.matches(&abcd));
        assert!(!abxx.matches(&abcd));
        assert!(!abcx.matches(&abcd));

        assert!(!abcd.matches(&bxxx));
        assert!(!abcd.matches(&b___));
        assert!(!abcd.matches(&baxx));
        assert!(!abcd.matches(&ba__));
        assert!(!abcd.matches(&bacx));
        assert!(!abcd.matches(&bac_));
        assert!(!abcd.matches(&bacd));

        assert!(!bxxx.matches(&abcd));
        assert!(!baxx.matches(&abcd));
        assert!(!bacx.matches(&abcd));
        assert!(!bacd.matches(&abcd));

        assert!(!axxx.matches_exact(&____));
        assert!(axxx.matches_exact(&axxx));
        assert!(!axxx.matches_exact(&a___));
        assert!(!axxx.matches_exact(&abxx));
        assert!(!axxx.matches_exact(&ab__));
        assert!(!axxx.matches_exact(&abcx));
        assert!(!axxx.matches_exact(&abc_));
        assert!(!axxx.matches_exact(&abcd));

        assert!(!abxx.matches_exact(&____));
        assert!(!abxx.matches_exact(&axxx));
        assert!(abxx.matches_exact(&a___));
        assert!(abxx.matches_exact(&abxx));
        assert!(!abxx.matches_exact(&ab__));
        assert!(!abxx.matches_exact(&abcx));
        assert!(!abxx.matches_exact(&abc_));
        assert!(!abxx.matches_exact(&abcd));

        assert!(!abcx.matches_exact(&____));
        assert!(!abcx.matches_exact(&axxx));
        assert!(!abcx.matches_exact(&a___));
        assert!(!abcx.matches_exact(&abxx));
        assert!(abcx.matches_exact(&ab__));
        assert!(abcx.matches_exact(&abcx));
        assert!(!abcx.matches_exact(&abc_));
        assert!(!abcx.matches_exact(&abcd));

        assert!(abcd.matches_exact(&____));
        assert!(!abcd.matches_exact(&axxx));
        assert!(!abcd.matches_exact(&a___));
        assert!(!abcd.matches_exact(&abxx));
        assert!(!abcd.matches_exact(&ab__));
        assert!(!abcd.matches_exact(&abcx));
        assert!(abcd.matches_exact(&abc_));
        assert!(abcd.matches_exact(&abcd));
    }

    #[test]
    #[allow(non_snake_case)]
    fn match_path_inner_wildcards() {
        // Paths (x = empty)
        let axxx = TagPath::<4>::from_str("A");
        let abxx = TagPath::<4>::from_str("A.B");
        let bxxx = TagPath::<4>::from_str("B");
        let cbxx = TagPath::<4>::from_str("C.B");
        let abcx = TagPath::<4>::from_str("A.B.C");
        let abdx = TagPath::<4>::from_str("A.B.D");
        let adcx = TagPath::<4>::from_str("A.D.C");
        let bacx = TagPath::<4>::from_str("B.A.C");
        let abcc = TagPath::<4>::from_str("A.B.C.C");
        let abcd = TagPath::<4>::from_str("A.B.C.D");
        let abdd = TagPath::<4>::from_str("A.B.D.D");
        let adcb = TagPath::<4>::from_str("A.D.C.B");

        // Patterns (_ = wildcard)
        let _bxx = TagPattern::<4>::from_str("*.B");
        let a_cx = TagPattern::<4>::from_str("A.*.C");
        let __cx = TagPattern::<4>::from_str("*.*.C");
        let a__d = TagPattern::<4>::from_str("A.*.*.D");
        let ab_d = TagPattern::<4>::from_str("A.B.*.D");

        assert!(abxx.matches(&_bxx));
        assert!(cbxx.matches(&_bxx));
        assert!(abcd.matches(&_bxx));
        assert!(!bxxx.matches(&_bxx));
        assert!(!adcx.matches(&_bxx));

        assert!(abcx.matches(&a_cx));
        assert!(adcx.matches(&a_cx));
        assert!(abcd.matches(&a_cx));
        assert!(adcb.matches(&a_cx));
        assert!(!axxx.matches(&a_cx));
        assert!(!abxx.matches(&a_cx));
        assert!(!abdx.matches(&a_cx));
        assert!(!bacx.matches(&a_cx));

        assert!(abcx.matches(&__cx));
        assert!(adcx.matches(&__cx));
        assert!(bacx.matches(&__cx));
        assert!(abcd.matches(&__cx));
        assert!(!abxx.matches(&__cx));
        assert!(!cbxx.matches(&__cx));
        assert!(!abdx.matches(&__cx));

        assert!(abcd.matches(&a__d));
        assert!(abdd.matches(&a__d));
        assert!(!abcx.matches(&a__d));
        assert!(!abcc.matches(&a__d));
        assert!(!adcb.matches(&a__d));

        assert!(abcd.matches(&ab_d));
        assert!(abdd.matches(&ab_d));
        assert!(!abcx.matches(&ab_d));
        assert!(!abcc.matches(&ab_d));
        assert!(!adcb.matches(&ab_d));

        assert!(abxx.matches_exact(&_bxx));
        assert!(cbxx.matches_exact(&_bxx));
        assert!(!bxxx.matches_exact(&_bxx));
        assert!(!abcd.matches_exact(&_bxx));

        assert!(abcx.matches_exact(&a_cx));
        assert!(adcx.matches_exact(&a_cx));
        assert!(!abxx.matches_exact(&a_cx));
        assert!(!abdx.matches_exact(&a_cx));
        assert!(!abcd.matches_exact(&a_cx));
        assert!(!adcb.matches_exact(&a_cx));

        assert!(abcx.matches_exact(&__cx));
        assert!(adcx.matches_exact(&__cx));
        assert!(bacx.matches_exact(&__cx));
        assert!(!abxx.matches_exact(&__cx));
        assert!(!abcd.matches_exact(&__cx));

        assert!(abcd.matches_exact(&a__d));
        assert!(abdd.matches_exact(&a__d));
        assert!(!abcx.matches_exact(&a__d));
        assert!(!adcb.matches_exact(&a__d));

        assert!(abcd.matches_exact(&ab_d));
        assert!(abdd.matches_exact(&ab_d));
        assert!(!abcc.matches_exact(&ab_d));
        assert!(!abcx.matches_exact(&ab_d));
    }

    #[test]
    fn match_path_inputs() {
        let path = TagPath::<4>::from_str("A.B.C");
        let pattern = TagPattern::<4>::from_str("A.*");
        let string = String::from("A.*");

        assert!(path.matches("A.*"));
        assert!(path.matches(string.clone()));
        assert!(path.matches(&string));
        assert!(path.matches(path));
        assert!(path.matches(&path));
        assert!(path.matches(pattern));
        assert!(path.matches(&pattern));
    }
}
