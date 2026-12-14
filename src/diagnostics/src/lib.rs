#![deny(unused_must_use, rust_2018_idioms)]

use painter::{AnsiColor, Effects, Painter};
use std::{
    borrow::Cow,
    cell::LazyCell,
    io::{self, Write as _},
    path::Path,
    range::Range,
};
use unicode_segmentation::UnicodeSegmentation as _;
use unicode_width::UnicodeWidthStr as _;

type Str = Cow<'static, str>;

pub struct Diag {
    severity: Severity,
    title: Str,
    range: Option<Range<usize>>,
    label: Option<Str>,
    subs: Vec<(SubSeverity, Str)>,
}

impl Diag {
    pub fn new(severity: Severity, title: impl Into<Str>) -> Self {
        Self { severity, title: title.into(), range: None, label: None, subs: Vec::new() }
    }

    pub fn error(title: impl Into<Str>) -> Self {
        Self::new(Severity::Error, title)
    }

    pub fn range(mut self, range: impl Into<Range<usize>>) -> Self {
        self.range = Some(range.into());
        self
    }

    pub fn label(mut self, label: impl Into<Str>) -> Self {
        self.label = Some(label.into());
        self
    }

    pub fn note(mut self, note: impl Into<Str>) -> Self {
        self.subs.push((SubSeverity::Note, note.into()));
        self
    }

    pub fn help(mut self, message: impl Into<Str>) -> Self {
        self.subs.push((SubSeverity::Help, message.into()));
        self
    }

    pub fn emit(self, cx: &Context<'_>) {
        let mut p = Painter::new(io::stderr().lock(), io::BufWriter::new);
        self.render(cx, &mut p).unwrap();
    }

    fn render(self, cx: &Context<'_>, p: &mut Painter<impl io::Write>) -> io::Result<()> {
        let Self { severity, title, range, mut label, subs } = self;

        p.with(Effects::BOLD, |p| {
            const SEP: &str = ": ";
            let severity_s = severity.name();

            p.with(severity.color().on_default().invert(), |p| write!(p, "{severity_s}"))?;
            write!(p, "{SEP}")?;
            render_text_across_lines(&title, || severity_s.len() + SEP.len(), p)
        })?;

        if let Some(range) = range
            && let Some(file) = &cx.file
        {
            let (first_line, last_line) = lines(file.source, range);

            let column_number =
                first_line.content[..first_line.highlight.start as usize].graphemes(true).count()
                    + 1;

            write!(p, "    ")?;
            p.with(Effects::ITALIC, |p| {
                match file.path {
                    SourcePath::Anon => {}
                    SourcePath::Real(path) => write!(p, "{}", path.display())?,
                }
                write!(p, ":{}:{column_number}", first_line.number)
            })?;

            if !cx.short {
                first_line.render(severity, label.take(), last_line.is_some(), p)?;

                if let Some(last_line) = last_line {
                    last_line.render(severity, None, false, p)?;
                }
            }
        }
        for (severity, message) in
            std::iter::chain(label.map(|label| (SubSeverity::Note, label)), subs)
        {
            const SEP: &str = ": ";
            let severity_s = severity.name();

            writeln!(p)?;
            p.with(SubSeverity::COLOR.on_default().bold(), |p| write!(p, "{INDENT}{severity_s}"))?;
            write!(p, "{SEP}")?;
            render_text_across_lines(&message, || INDENT.len() + severity_s.len() + SEP.len(), p)?;
        }
        writeln!(p)?;
        p.flush()?;
        Ok(())
    }
}

fn render_text_across_lines(
    source: &str,
    padding: impl FnOnce() -> usize,
    p: &mut Painter<impl io::Write>,
) -> io::Result<()> {
    let padding = LazyCell::new(|| " ".repeat(padding()));
    let mut lines = source.split('\n');
    write!(p, "{}", lines.next().unwrap())?;
    for line in lines {
        writeln!(p)?;
        write!(p, "{}{line}", *padding)?;
    }
    Ok(())
}

const INDENT: &str = "  ";

#[derive(Clone, Copy)]
pub enum Severity {
    Bug,
    Error,
    Warning,
    Debug,
}

impl Severity {
    fn name(self) -> &'static str {
        match self {
            Self::Bug => "internal error",
            Self::Error => "error",
            Self::Warning => "warning",
            Self::Debug => "debug",
        }
    }

    fn color(self) -> AnsiColor {
        match self {
            Self::Bug | Self::Error => AnsiColor::BrightRed,
            Self::Warning => AnsiColor::BrightYellow,
            Self::Debug => AnsiColor::BrightMagenta,
        }
    }
}

pub enum SubSeverity {
    Note,
    Help,
}

impl SubSeverity {
    const COLOR: AnsiColor = AnsiColor::BrightWhite;

    fn name(self) -> &'static str {
        match self {
            Self::Note => "note",
            Self::Help => "help",
        }
    }
}

fn lines(source: &str, range: Range<usize>) -> (Line<'_>, Option<Line<'_>>) {
    let mut needles = source[range].split('\n');
    let mut needle = needles.next().unwrap();

    let mut first = None;
    let mut last = None;

    for (index, line) in source.split('\n').enumerate() {
        if let Some(highlight) = line.substr_range(needle) {
            let line = Line { number: index + 1, content: line, highlight };
            *if first.is_none() { &mut first } else { &mut last } = Some(line);
            needle = match needles.next() {
                Some(needle) => needle,
                None => break,
            }
        }
    }

    (first.unwrap(), last)
}

struct Line<'a> {
    number: usize,
    content: &'a str,
    highlight: Range<usize>,
}

impl Line<'_> {
    fn render(
        self,
        severity: Severity,
        label: Option<Str>,
        incomplete: bool,
        p: &mut Painter<impl io::Write>,
    ) -> io::Result<()> {
        let Self { number: _, content, highlight } = self;

        struct Underline {
            string: String,
            offset: usize,
        }

        let underline =
            match (content[..highlight.start as usize].width(), content[highlight].width()) {
                (0, 0) => Underline { string: "\\".into(), offset: 0 },
                (offset, 0) => Underline { string: "/\\".into(), offset: offset - 1 },
                (offset, width) => {
                    let mut string = "^".repeat(width);
                    if incomplete {
                        string += "...";
                    }
                    Underline { string, offset }
                }
            };

        writeln!(p)?;
        writeln!(p, "{INDENT}{}", self.content)?;

        write!(p, "{INDENT}{}", " ".repeat(underline.offset))?;
        p.with(severity.color().on_default().bold(), |p| {
            write!(p, "{}", underline.string)?;
            if let Some(label) = label {
                const GAP: &str = " ";
                write!(p, "{GAP}")?;
                render_text_across_lines(
                    &label,
                    || INDENT.len() + underline.offset + underline.string.len() + GAP.len(),
                    p,
                )?;
            }
            Ok(())
        })?;

        io::Result::Ok(())
    }
}

pub struct Context<'a> {
    pub short: bool,
    pub file: Option<SourceFile<'a>>,
}

pub struct SourceFile<'a> {
    pub path: SourcePath<'a>,
    pub source: &'a str,
}

#[derive(Clone, Copy)]
pub enum SourcePath<'a> {
    Real(&'a Path),
    Anon,
}

#[cfg(test)]
mod tests {
    use super::*;

    trait IntoCx<'a> {
        fn into_cx(self) -> Context<'a>;
    }

    impl<'a> IntoCx<'a> for () {
        fn into_cx(self) -> Context<'a> {
            Context { short: false, file: None }
        }
    }

    impl<'a> IntoCx<'a> for &'a str {
        fn into_cx(self) -> Context<'a> {
            let file = SourceFile { path: SourcePath::Anon, source: self };
            Context { short: false, file: Some(file) }
        }
    }

    fn range(needle: &str, source: &str) -> Range<usize> {
        let start = source.find(needle).unwrap();
        Range { start, end: start + needle.len() }
    }

    fn render(diag: Diag, cx: &Context<'_>) -> Vec<u8> {
        let mut buf = Vec::new();
        let mut p = Painter::new(&mut buf, std::convert::identity);
        diag.render(cx, &mut p).unwrap();
        buf
    }

    #[track_caller]
    fn t<'a>(diag: Diag, cx: impl IntoCx<'a>, expectation: &[u8]) {
        let reality = render(diag, &cx.into_cx());

        if reality != expectation {
            panic!(
                "rendered diagnostic doesn't match expectation:
        reality: {:?}
    expectation: {:?}",
                String::from_utf8_lossy_owned(reality),
                String::from_utf8_lossy(expectation),
            );
        }
    }

    #[test]
    fn title_only() {
        let diag = Diag::error("title");

        t(diag, (), b"error: title\n");
    }

    #[test]
    fn multiline_title() {
        let diag = Diag::new(Severity::Bug, "first\nsecond\nthird");

        t(
            diag,
            (),
            b"\
internal error: first
                second
                third\n",
        );
    }

    #[test]
    fn note() {
        let diag = Diag::new(Severity::Warning, "title").note("note #0").note("note #1");

        t(
            diag,
            (),
            b"\
warning: title
  note: note #0
  note: note #1\n",
        );
    }

    #[test]
    fn multiline_note() {
        let diag = Diag::error("title").note("note #0\nnote #1").help("help #0\nhelp #1");

        t(
            diag,
            (),
            b"\
error: title
  note: note #0
        note #1
  help: help #0
        help #1\n",
        );
    }

    #[test]
    fn highlight() {
        let source = "something problematic is written here";
        let diag = Diag::error("title").range(range("problematic", source));

        t(
            diag,
            source,
            b"\
error: title    :1:11
  something problematic is written here
            ^^^^^^^^^^^\n",
        );
    }

    #[test]
    fn zero_length_highlight() {
        let source = "abrupt end to.";
        let diag = Diag::error("title").range(13..13);

        t(
            diag,
            source,
            b"\
error: title    :1:14
  abrupt end to.
              /\\\n",
        );
    }

    #[test]
    fn multiline_label() {
        let source = "text!";
        let diag =
            Diag::error("title").range(range("!", source)).label("line #0\nline #1\nline #2");

        t(
            diag,
            source,
            b"\
error: title    :1:5
  text!
      ^ line #0
        line #1
        line #2\n",
        );
    }
}
