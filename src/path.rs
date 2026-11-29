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
/// When used as a pattern (see [`matches`](TagPath::matches) and [`matches_exact`](TagPath::matches_exact)),
/// a `*` segment matches any non-empty segment.
///
/// # Example
/// ```rust
/// use moonshine_tag::prelude::*;
///
/// let path = TagPath::<3>::from_str("A.B.C");
///
/// assert!(path.matches(&"A".into()));
/// assert!(path.matches(&"A.*.C".into()));
/// assert!(!path.matches(&"B".into()));
/// ```
///
/// [Unreal Gameplay Tags]: https://dev.epicgames.com/documentation/unreal-engine/using-gameplay-tags-in-unreal-engine
#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, Reflect)]
#[reflect(Hash, PartialEq)]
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

impl<const N: usize> TagPath<N> {
    // TODO: Proper error handling
    pub fn from_str(path: &str) -> Self {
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

        Self::from_tags(tags)
    }

    pub const fn from_tags<const M: usize>(prefix: [Tag; M]) -> Self {
        assert!(M <= N);

        let mut tags = [NONE; N];
        let mut i = 0;

        // TODO: Handle `NONE` gaps
        while i < M {
            tags[i] = prefix[i];
            i += 1;
        }

        Self(tags)
    }

    pub fn matches(&self, pattern: &TagPath<N>) -> bool {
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

    pub fn matches_exact(&self, pattern: &TagPath<N>) -> bool {
        self.0.iter().zip(&pattern.0).all(|(&v, &p)| match p {
            ANY => v != NONE,
            _ => v == p,
        })
    }

    pub fn is_pattern(&self) -> bool {
        self.0.iter().any(|t| *t == ANY)
    }

    pub fn pretty_name(&self) -> String {
        self.0
            .iter()
            .filter_map(|tag| -> Option<Cow<'static, str>> {
                match *tag {
                    NONE => None,
                    ANY => Some("*".into()),
                    t => Some(t.pretty_name()),
                }
            })
            .join(".")
    }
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

        assert_eq!(TagPath::<4>::from_str("*").pretty_name(), "*");
        assert_eq!(TagPath::<4>::from_str("*.").pretty_name(), "*");
        assert_eq!(TagPath::<4>::from_str("*.B").pretty_name(), "*.B");
        assert_eq!(TagPath::<4>::from_str("A.B.*").pretty_name(), "A.B.*");
    }

    #[test]
    fn match_path() {
        let ____ = TagPath::<4>::from_str("*.*.*.*");
        let axxx = TagPath::<4>::from_str("A");
        let a___ = TagPath::<4>::from_str("A.*");
        let abxx = TagPath::<4>::from_str("A.B");
        let ab__ = TagPath::<4>::from_str("A.B.*");
        let abcx = TagPath::<4>::from_str("A.B.C");
        let abc_ = TagPath::<4>::from_str("A.B.C.*");
        let abcd = TagPath::<4>::from_str("A.B.C.D");
        let bxxx = TagPath::<4>::from_str("B.*");
        let b___ = TagPath::<4>::from_str("B");
        let baxx = TagPath::<4>::from_str("B.A.*");
        let ba__ = TagPath::<4>::from_str("B.A");
        let bacx = TagPath::<4>::from_str("B.A.C.*");
        let bac_ = TagPath::<4>::from_str("B.A.C");
        let bacd = TagPath::<4>::from_str("B.A.C.D");

        assert!(abcd.matches(&____));
        assert!(abcd.matches(&axxx));
        assert!(abcd.matches(&a___));
        assert!(abcd.matches(&abxx));
        assert!(abcd.matches(&ab__));
        assert!(abcd.matches(&abcx));
        assert!(abcd.matches(&abc_));
        assert!(abcd.matches(&abcd));

        assert!(!____.matches(&abcd));
        assert!(!axxx.matches(&abcd));
        assert!(!a___.matches(&abcd));
        assert!(!abxx.matches(&abcd));
        assert!(!ab__.matches(&abcd));
        assert!(!abcx.matches(&abcd));
        assert!(!abc_.matches(&abcd));

        assert!(!abcd.matches(&bxxx));
        assert!(!abcd.matches(&b___));
        assert!(!abcd.matches(&baxx));
        assert!(!abcd.matches(&ba__));
        assert!(!abcd.matches(&bacx));
        assert!(!abcd.matches(&bac_));
        assert!(!abcd.matches(&bacd));

        assert!(!bxxx.matches(&abcd));
        assert!(!b___.matches(&abcd));
        assert!(!baxx.matches(&abcd));
        assert!(!ba__.matches(&abcd));
        assert!(!bacx.matches(&abcd));
        assert!(!bac_.matches(&abcd));
        assert!(!bacd.matches(&abcd));

        assert!(____.matches_exact(&____));
        assert!(!____.matches_exact(&axxx));
        assert!(!____.matches_exact(&a___));
        assert!(!____.matches_exact(&abxx));
        assert!(!____.matches_exact(&ab__));
        assert!(!____.matches_exact(&abcx));
        assert!(!____.matches_exact(&abc_));
        assert!(!____.matches_exact(&abcd));

        assert!(!axxx.matches_exact(&____));
        assert!(axxx.matches_exact(&axxx));
        assert!(!axxx.matches_exact(&a___));
        assert!(!axxx.matches_exact(&abxx));
        assert!(!axxx.matches_exact(&ab__));
        assert!(!axxx.matches_exact(&abcx));
        assert!(!axxx.matches_exact(&abc_));
        assert!(!axxx.matches_exact(&abcd));

        assert!(!a___.matches_exact(&____));
        assert!(!a___.matches_exact(&axxx));
        assert!(a___.matches_exact(&a___));
        assert!(!a___.matches_exact(&abxx));
        assert!(!a___.matches_exact(&ab__));
        assert!(!a___.matches_exact(&abcx));
        assert!(!a___.matches_exact(&abc_));
        assert!(!a___.matches_exact(&abcd));

        assert!(!abxx.matches_exact(&____));
        assert!(!abxx.matches_exact(&axxx));
        assert!(abxx.matches_exact(&a___));
        assert!(abxx.matches_exact(&abxx));
        assert!(!abxx.matches_exact(&ab__));
        assert!(!abxx.matches_exact(&abcx));
        assert!(!abxx.matches_exact(&abc_));
        assert!(!abxx.matches_exact(&abcd));

        assert!(!ab__.matches_exact(&____));
        assert!(!ab__.matches_exact(&axxx));
        assert!(!ab__.matches_exact(&a___));
        assert!(!ab__.matches_exact(&abxx));
        assert!(ab__.matches_exact(&ab__));
        assert!(!ab__.matches_exact(&abcx));
        assert!(!ab__.matches_exact(&abc_));
        assert!(!ab__.matches_exact(&abcd));

        assert!(!abcx.matches_exact(&____));
        assert!(!abcx.matches_exact(&axxx));
        assert!(!abcx.matches_exact(&a___));
        assert!(!abcx.matches_exact(&abxx));
        assert!(abcx.matches_exact(&ab__));
        assert!(abcx.matches_exact(&abcx));
        assert!(!abcx.matches_exact(&abc_));
        assert!(!abcx.matches_exact(&abcd));

        assert!(abc_.matches_exact(&____));
        assert!(!abc_.matches_exact(&axxx));
        assert!(!abc_.matches_exact(&a___));
        assert!(!abc_.matches_exact(&abxx));
        assert!(!abc_.matches_exact(&ab__));
        assert!(!abc_.matches_exact(&abcx));
        assert!(abc_.matches_exact(&abc_));
        assert!(!abc_.matches_exact(&abcd));

        assert!(abcd.matches_exact(&____));
        assert!(!abcd.matches_exact(&axxx));
        assert!(!abcd.matches_exact(&a___));
        assert!(!abcd.matches_exact(&abxx));
        assert!(!abcd.matches_exact(&ab__));
        assert!(!abcd.matches_exact(&abcx));
        assert!(abcd.matches_exact(&abc_));
        assert!(abcd.matches_exact(&abcd));
    }
}
