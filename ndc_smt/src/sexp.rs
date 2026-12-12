//! The s-expressions a solver answers with: `sat`, `((x 4) (y (- 2)))`,
//! `(error "...")`.

use std::fmt;
use std::io::{self, BufRead};

use num::{BigInt, BigRational, One};

#[derive(PartialEq, Eq, Debug)]
pub enum Sexp {
    Atom(String),
    /// A string literal, without its quotes.
    String(String),
    List(Vec<Self>),
}

impl Sexp {
    pub fn atom(&self) -> Option<&str> {
        match self {
            Self::Atom(atom) => Some(atom),
            _ => None,
        }
    }

    /// The integer a numeral such as `4` or `(- 4)` stands for.
    pub fn int(&self) -> Option<BigInt> {
        match self {
            Self::Atom(atom) => atom.parse().ok(),
            Self::List(list) => match &list[..] {
                [minus, value] if minus.atom() == Some("-") => value.int().map(|int| -int),
                _ => None,
            },
            Self::String(_) => None,
        }
    }

    /// The rational a real numeral such as `2.0`, `1.25`, `(/ 1.0 3.0)` or
    /// `(- 2.0)` stands for. An algebraic number (`root-obj`) has none.
    pub fn rational(&self) -> Option<BigRational> {
        match self {
            Self::Atom(atom) => {
                let (whole, fraction) = atom.split_once('.').unwrap_or((atom, ""));
                let digits: BigInt = format!("{whole}{fraction}").parse().ok()?;
                let scale = (0..fraction.len()).fold(BigInt::one(), |scale, _| scale * 10);
                Some(BigRational::new(digits, scale))
            }
            Self::List(list) => match &list[..] {
                [minus, value] if minus.atom() == Some("-") => value.rational().map(|r| -r),
                [slash, numerator, denominator] if slash.atom() == Some("/") => {
                    let denominator = denominator.rational()?;
                    if denominator == BigRational::from_integer(BigInt::from(0)) {
                        return None;
                    }
                    Some(numerator.rational()? / denominator)
                }
                _ => None,
            },
            Self::String(_) => None,
        }
    }
}

impl fmt::Display for Sexp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Atom(atom) => write!(f, "{atom}"),
            Self::String(text) => write!(f, "{text:?}"),
            Self::List(items) => {
                write!(f, "(")?;
                for (i, item) in items.iter().enumerate() {
                    if i > 0 {
                        write!(f, " ")?;
                    }
                    write!(f, "{item}")?;
                }
                write!(f, ")")
            }
        }
    }
}

/// Reads one s-expression, or `None` at the end of the input.
pub fn read(input: &mut impl BufRead) -> io::Result<Option<Sexp>> {
    skip_whitespace(input)?;
    let Some(first) = peek(input)? else {
        return Ok(None);
    };
    match first {
        b'(' => {
            input.consume(1);
            let mut items = Vec::new();
            loop {
                skip_whitespace(input)?;
                match peek(input)? {
                    None => return Err(unexpected_end()),
                    Some(b')') => {
                        input.consume(1);
                        return Ok(Some(Sexp::List(items)));
                    }
                    Some(_) => items.push(read(input)?.ok_or_else(unexpected_end)?),
                }
            }
        }
        b')' => Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "the solver wrote an unmatched `)`",
        )),
        b'"' => {
            input.consume(1);
            let mut text = Vec::new();
            loop {
                let byte = next(input)?.ok_or_else(unexpected_end)?;
                // A quote is written twice inside a string.
                if byte == b'"' {
                    if peek(input)? == Some(b'"') {
                        input.consume(1);
                    } else {
                        break;
                    }
                }
                text.push(byte);
            }
            Ok(Some(Sexp::String(String::from_utf8_lossy(&text).into())))
        }
        b'|' => {
            input.consume(1);
            let mut text = Vec::new();
            loop {
                match next(input)?.ok_or_else(unexpected_end)? {
                    b'|' => break,
                    byte => text.push(byte),
                }
            }
            Ok(Some(Sexp::Atom(String::from_utf8_lossy(&text).into())))
        }
        _ => {
            let mut text = Vec::new();
            while let Some(byte) = peek(input)?
                && !byte.is_ascii_whitespace()
                && byte != b'('
                && byte != b')'
            {
                input.consume(1);
                text.push(byte);
            }
            Ok(Some(Sexp::Atom(String::from_utf8_lossy(&text).into())))
        }
    }
}

fn unexpected_end() -> io::Error {
    io::Error::new(
        io::ErrorKind::UnexpectedEof,
        "the solver stopped in the middle of an answer",
    )
}

fn peek(input: &mut impl BufRead) -> io::Result<Option<u8>> {
    Ok(input.fill_buf()?.first().copied())
}

fn next(input: &mut impl BufRead) -> io::Result<Option<u8>> {
    let byte = peek(input)?;
    if byte.is_some() {
        input.consume(1);
    }
    Ok(byte)
}

fn skip_whitespace(input: &mut impl BufRead) -> io::Result<()> {
    while let Some(byte) = peek(input)?
        && byte.is_ascii_whitespace()
    {
        input.consume(1);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(text: &str) -> Sexp {
        read(&mut text.as_bytes()).unwrap().unwrap()
    }

    #[test]
    fn numerals() {
        assert_eq!(parse("(- 4)").int(), Some(BigInt::from(-4)));
        assert_eq!(
            parse("(- (/ 1.0 2.0))").rational(),
            Some(BigRational::new((-1).into(), 2.into()))
        );
        assert_eq!(
            parse("1.25").rational(),
            Some(BigRational::new(5.into(), 4.into()))
        );
    }

    #[test]
    fn answers() {
        let mut input = "sat\n((v0 (- 4))\n (v1 (/ 1.0 2.0)))\n(error \"a \"\"b\"\"\")".as_bytes();
        assert_eq!(read(&mut input).unwrap(), Some(Sexp::Atom("sat".into())));
        let Some(Sexp::List(pairs)) = read(&mut input).unwrap() else {
            panic!()
        };
        assert_eq!(pairs.len(), 2);
        let Some(Sexp::List(error)) = read(&mut input).unwrap() else {
            panic!()
        };
        assert_eq!(error[1], Sexp::String("a \"b\"".into()));
        assert_eq!(read(&mut input).unwrap(), None);
    }
}
