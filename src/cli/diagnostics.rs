use diagnostics::{Context, Diag};
use rasur::{
    error::{Error, ErrorKind, InvalidScalarPlace, List1},
    lexer::IdentKind,
    parser::Fragment,
    span::At as _,
    token::{Repr, Token, TokenKind},
};
use std::borrow::Cow;

impl IntoDiag for Error {
    fn into_diag(self, cx: &Context<'_>) -> Diag {
        match self.kind {
            ErrorKind::AbiStrSuffix => Diag::error("suffix on ABI string"),
            ErrorKind::AmbiguousPlus => Diag::error("ambiguous `+`"),
            ErrorKind::AutoTraitAlias => Diag::error("trait aliases cannot be marked `auto`"),
            ErrorKind::BareLifetimeInTy => Diag::error("bare lifetime in type"),
            ErrorKind::ChainedComparison => Diag::error("comparison operators cannot be chained"),
            ErrorKind::DefaultOnInvalidItem => {
                Diag::error("this item kind may not be marked with `default`")
            }
            ErrorKind::EmptyCharLit => Diag::error("empty char literal"),
            ErrorKind::EmptyExponent => Diag::error("empty exponent"),
            ErrorKind::EmptyNumLit => Diag::error("empty number literal"),
            ErrorKind::FinalOnInvalidItem => {
                Diag::error("this item kind may not be marked with `final`")
            }
            ErrorKind::ForbiddenInnerAttrs => {
                Diag::error("inner attributes are forbidden in this context")
            }
            ErrorKind::ForbiddenOuterAttrs => {
                Diag::error("outer attributes are forbidden in this context")
            }
            ErrorKind::FrontmatterOpeningTooLarge => Diag::error("frontmatter opening too large"),
            ErrorKind::GenericArgsOnFieldExpr => Diag::error("generic args on field expression"),
            ErrorKind::ImplRestrictedTraitAlias => {
                Diag::error("trait aliases cannot be impl-restricted")
            }
            ErrorKind::InvalidAbiStr => Diag::error("invalid ABI string"),
            ErrorKind::InvalidAssocItemKind => Diag::error("invalid associated item kind"),
            ErrorKind::InvalidDigit => Diag::error("invalid digit"),
            ErrorKind::InvalidEscapeSequence => Diag::error("invalid escape sequence"),
            ErrorKind::InvalidExprPrefix => Diag::error("invalid expression modifiers"),
            ErrorKind::InvalidExternItemKind => Diag::error("invalid extern item kind"),
            ErrorKind::InvalidExtraFieldProjections => Diag::error("invalid extra field accesses"),
            ErrorKind::InvalidFrontmatterInfostring => {
                Diag::error("invalid frontmatter infostring")
            }
            ErrorKind::InvalidFrontmatterTrailer => {
                Diag::error("extra characters after frontmatter closing")
            }
            ErrorKind::InvalidItemPrefix => Diag::error("invalid item modifiers"),
            ErrorKind::InvalidLetChain => Diag::error("invalid let-chain"),
            ErrorKind::InvalidLitSuffix => Diag::error("invalid literal suffix"),
            ErrorKind::InvalidNumericIdent => Diag::error("invalid numeric identifier"),
            ErrorKind::InvalidOpAfterBoundary => {
                Diag::error("invalid operator following a boundary")
            }
            ErrorKind::InvalidOpAfterCast => Diag::error("invalid operator following a cast"),
            ErrorKind::InvalidRawIdent(IdentKind::Normal) => Diag::error("invalid raw identifier"),
            ErrorKind::InvalidRawIdent(IdentKind::Ticked) => {
                Diag::error("invalid raw ticked identifier")
            }
            ErrorKind::InvalidScalar(char, place) => {
                let place = match place {
                    InvalidScalarPlace::File => "",
                    InvalidScalarPlace::FrontmatterBody => " in frontmatter body",
                    InvalidScalarPlace::DocComment => " in doc comment",
                    InvalidScalarPlace::Lit => " in literal",
                };
                Diag::error(format!("invalid scalar U+{:04X}{place}", char as u32))
            }
            ErrorKind::InvalidStrLitDelimiter => Diag::error("invalid string literal delimiter"),
            ErrorKind::InvalidStroppedKeyword => Diag::error("invalid stropped keyword"),
            ErrorKind::InvalidTraitBoundModifier => Diag::error("invalid trait bound modifier"),
            ErrorKind::InvalidTyPat => Diag::error("invalid type pattern"),
            ErrorKind::InvalidTyPrefix => Diag::error("invalid type modifiers"),
            ErrorKind::MisplacedReceiver => Diag::error("misplaced receiver"),
            ErrorKind::MissingClosingDelimiters => {
                Diag::error("missing closing delimiter(s)").label("missing delimiter(s)")
            }
            ErrorKind::MultiScalarCharLit => Diag::error("multi-scalar char literal"),
            ErrorKind::NonDecFloatLit => Diag::error("non-decimal float literal"),
            ErrorKind::ParametrizedWhereClause => {
                Diag::error("generic parameter lists on where-clauses are reserved")
            }
            ErrorKind::ReservedLabel => Diag::error("reserved label"),
            ErrorKind::ReservedLifetime => Diag::error("reserved lifetime"),
            ErrorKind::ReservedMultiHash => Diag::error("reserved multi-hash"),
            ErrorKind::ReservedPrefix => Diag::error("reserved prefix"),
            ErrorKind::ReuseInherentImpl => Diag::error("inherent impls cannot be reused"),
            ErrorKind::StrLitGuardTooLarge => Diag::error("string literal guard too large"),
            ErrorKind::TickFollowingRawTickedIdent => {
                Diag::error("tick immediately following raw ticked identifier")
            }
            ErrorKind::TraitImplModifierInInherentImpl(modifier) => {
                Diag::error(format!("trait impl modifier `{modifier}` in inherent impl"))
            }
            ErrorKind::UnexpectedClosingDelimiter(actual) => {
                let actual = Token { kind: actual, span: self.span }
                    .to_diag_str(cx.file.as_ref().map(|file| file.source));
                Diag::error(format!("found unexpected closing delimiter {actual}"))
                    .label("unexpected delimiter")
            }
            ErrorKind::UnexpectedToken(actual, expected) => {
                let actual = Token { kind: actual, span: self.span }
                    .to_diag_str(cx.file.as_ref().map(|file| file.source));
                let expected = expected.to_diag_str(());
                Diag::error(format!("found {actual} but expected {expected}"))
                    .label("unexpected token")
            }
            ErrorKind::UnsafeTraitAlias => Diag::error("trait aliases cannot be marked `unsafe`"),
            ErrorKind::UnterminatedBlockComment => Diag::error("unterminated block comment"),
            ErrorKind::UnterminatedCharLit => Diag::error("unterminated char literal"),
            ErrorKind::UnterminatedFrontmatter => Diag::error("unterminated frontmatter"),
            ErrorKind::UnterminatedStrLit => Diag::error("unterminated string literal"),
            ErrorKind::VisibilityOnInvalidItem => {
                Diag::error("this item kind may not be marked with visibility")
            }
        }
        .range(self.span)
    }
}

pub(super) trait IntoDiag {
    fn into_diag(self, cx: &Context<'_>) -> Diag;
}

pub(super) trait ToDiagStr {
    type Cx<'a>;

    fn to_diag_str(&self, cx: Self::Cx<'_>) -> Cow<'static, str>;
}

impl ToDiagStr for Token {
    type Cx<'a> = Option<&'a str>;

    fn to_diag_str(&self, source: Option<&str>) -> Cow<'static, str> {
        match (self.kind, source) {
            (TokenKind::CommonIdent, Some(source)) => {
                format!("identifier `{}`", source.at(self.span)).into()
            }
            _ => self.kind.to_diag_str(()),
        }
    }
}

impl ToDiagStr for TokenKind {
    type Cx<'a> = ();

    fn to_diag_str(&self, _: ()) -> Cow<'static, str> {
        match self.repr() {
            Repr::Src(src) => format!("`{src}`").into(),
            Repr::Tag(tag) => tag.into(),
        }
    }
}

impl<T: for<'a> ToDiagStr<Cx<'a> = ()>> ToDiagStr for List1<T> {
    type Cx<'a> = ();

    fn to_diag_str(&self, _: ()) -> Cow<'static, str> {
        self.iter()
            .map(|frag| frag.to_diag_str(()))
            .intersperse(Cow::Borrowed(" or "))
            .collect::<String>()
            .into()
    }
}

impl ToDiagStr for Fragment {
    type Cx<'a> = ();

    fn to_diag_str(&self, _: ()) -> Cow<'static, str> {
        match self {
            Self::Bound => "bound",
            Self::ConstArg => "const argument",
            Self::Expr => "expression",
            Self::ExtPath => "extended path",
            Self::GenericArg => "generic argument",
            Self::GenericParam => "generic parameter",
            Self::Item => "item",
            Self::Label => "label",
            Self::Lit => "literal",
            Self::Pat => "pattern",
            Self::PathSegIdent => "path segment",
            Self::Predicate => "predicate",
            Self::Stmt => "statement",
            Self::Term => "type or const argument",
            Self::Token(token) => return token.to_diag_str(()),
            Self::Ty => "type",
            Self::WeakKeyword(src) => return format!("`{src}`").into(),
        }
        .into()
    }
}
