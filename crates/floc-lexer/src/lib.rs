use logos::Logos;
use std::fmt;

#[derive(Debug, Clone, PartialEq, Logos)]
#[logos(skip r"[ \t\r\n\f]+")]
pub enum Token<'source> {
    // Sentinel substituted for lexing errors so parsing stays recoverable.
    Error,

    #[regex(r"#[^\n]*", logos::skip, allow_greedy = true)]
    Comment,

    #[token("+")]
    Add,

    #[token("-")]
    Sub,

    #[token("*")]
    Mul,

    #[token("/")]
    Div,

    #[token("%")]
    Mod,

    #[token("==")]
    Eq,

    #[token("!=")]
    Neq,

    #[token("<=")]
    Lte,

    #[token(">=")]
    Gte,

    #[token("<")]
    Lt,

    #[token(">")]
    Gt,

    #[token("ou")]
    LogicOr,

    #[token("et")]
    LogicAnd,

    #[token("non")]
    LogicNot,

    #[token("(")]
    LParen,

    #[token(")")]
    RParen,

    #[token("{")]
    LBrace,

    #[token("}")]
    RBrace,

    #[token("=")]
    Assignment,

    #[token(",")]
    Comma,

    #[token(";")]
    SemiColon,

    #[token("entier")]
    IntegerType,

    #[token("booleen")]
    BooleanType,

    #[token("lire")]
    Read,

    #[token("ecrire")]
    Write,

    #[token("si")]
    If,

    #[token("sinon")]
    Else,

    #[token("retourner")]
    Return,

    #[token("tantque")]
    While,

    #[token("Vrai", |_| true)]
    #[token("Faux", |_| false)]
    Boolean(bool),

    // Saturate on overflow; the analyzer rejects anything above i64::MAX.
    #[regex("[0-9]+", |lex| lex.slice().parse::<u64>().unwrap_or(u64::MAX))]
    Integer(u64),

    #[regex("[A-Za-z_][A-Za-z0-9_]*", |lex| lex.slice())]
    Identifier(&'source str),
}

/// Whether `text` is exactly one identifier, keywords excluded.
#[must_use]
pub fn is_identifier(text: &str) -> bool {
    let mut lexer = Token::lexer(text);
    matches!(lexer.next(), Some(Ok(Token::Identifier(ident))) if ident == text)
        && lexer.next().is_none()
}

impl fmt::Display for Token<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Token::Error => write!(f, "<invalid token>"),
            Token::Comment => write!(f, "<comment>"),
            Token::Add => write!(f, "+"),
            Token::Sub => write!(f, "-"),
            Token::Mul => write!(f, "*"),
            Token::Div => write!(f, "/"),
            Token::Mod => write!(f, "%"),
            Token::Eq => write!(f, "=="),
            Token::Neq => write!(f, "!="),
            Token::Lte => write!(f, "<="),
            Token::Gte => write!(f, ">="),
            Token::Lt => write!(f, "<"),
            Token::Gt => write!(f, ">"),
            Token::LogicOr => write!(f, "ou"),
            Token::LogicAnd => write!(f, "et"),
            Token::LogicNot => write!(f, "non"),
            Token::LParen => write!(f, "("),
            Token::RParen => write!(f, ")"),
            Token::LBrace => write!(f, "{{"),
            Token::RBrace => write!(f, "}}"),
            Token::Assignment => write!(f, "="),
            Token::Comma => write!(f, ","),
            Token::SemiColon => write!(f, ";"),
            Token::IntegerType => write!(f, "entier"),
            Token::BooleanType => write!(f, "booleen"),
            Token::Read => write!(f, "lire"),
            Token::Write => write!(f, "ecrire"),
            Token::If => write!(f, "si"),
            Token::Else => write!(f, "sinon"),
            Token::Return => write!(f, "retourner"),
            Token::While => write!(f, "tantque"),
            Token::Boolean(b) => write!(f, "{}", if *b { "Vrai" } else { "Faux" }),
            Token::Integer(n) => write!(f, "{n}"),
            Token::Identifier(name) => write!(f, "{name}"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn overflowing_integer_does_not_panic() {
        let tokens = Token::lexer("99999999999999999999").collect::<Vec<_>>();
        assert_eq!(tokens, [Ok(Token::Integer(u64::MAX))]);
    }

    #[test]
    fn is_identifier_rejects_keywords_and_extra_tokens() {
        assert!(is_identifier("total_2"));
        for text in ["", "si", "Vrai", "2x", "a b", "a#b", "é"] {
            assert!(!is_identifier(text), "{text:?}");
        }
    }
}
