
use core::fmt;
use std::{iter::Peekable, vec::IntoIter};

use crate::{block_definitions::TrailingGroup, lexer::{Span, Token, TokenKind}, parser::{Expression, Parser, blocks::{Block, BlockTag, BodyKind}}, utils::{Result, ThrowablePosition}};

impl TokenKind {
    pub fn is_operator(&self) -> bool {
        OperatorKind::from(self).is_some()
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
enum OperatorPosition {
    Prefix,
    Binary,
}

#[derive(Debug, PartialEq, Eq, Clone, Hash)]
pub enum OperatorKind {
    Dot,
    Not,
    Star, Slash,
    Plus, Dash,
    EqEq, Neq, 
    Less, LessEq,
    Great, GreatEq,
    Range,
    ColonColon,
}

impl OperatorKind {
    pub fn from(token: &TokenKind) -> Option<Self> {
        match token {
            TokenKind::Dot => Some(OperatorKind::Dot),
            TokenKind::Plus => Some(OperatorKind::Plus),
            TokenKind::Dash => Some(OperatorKind::Dash),
            TokenKind::Star => Some(OperatorKind::Star),
            TokenKind::Slash => Some(OperatorKind::Slash),
            TokenKind::EqEq => Some(OperatorKind::EqEq),
            TokenKind::Neq => Some(OperatorKind::Neq),
            TokenKind::Not => Some(OperatorKind::Not),
            TokenKind::Less => Some(OperatorKind::Less),
            TokenKind::LessEq => Some(OperatorKind::LessEq),
            TokenKind::Great => Some(OperatorKind::Great),
            TokenKind::GreatEq => Some(OperatorKind::GreatEq),
            TokenKind::Range => Some(OperatorKind::Range),
            TokenKind::ColonColon => Some(OperatorKind::ColonColon),
            _ => None,
        }
    }    
    
    pub fn as_str(&self) -> &'static str {
        match self {
            OperatorKind::Not => "!",
            OperatorKind::Dash => "-",
            OperatorKind::Dot => ".",
            OperatorKind::Star => "*",
            OperatorKind::Slash => "/",
            OperatorKind::Plus => "+",
            OperatorKind::EqEq => "==",
            OperatorKind::Neq => "!=",
            OperatorKind::Less => "<",
            OperatorKind::LessEq => "<=",
            OperatorKind::Great => ">",
            OperatorKind::GreatEq => ">=",
            OperatorKind::Range => "..",
            OperatorKind::ColonColon => "::",
        }
    }

    fn precedence(&self, position: OperatorPosition) -> Option<u8> {
        use OperatorKind::*;
        use OperatorPosition::*;
        match (position, self) {
            (Binary, ColonColon) => Some(1),
            (Prefix, Dot) => Some(2),
            (Binary, Dot) => Some(3),
            (Prefix, _) => Some(4),
            (Binary, Star | Slash) => Some(5),
            (Binary, Plus | Dash) => Some(6),
            (Binary, EqEq | Neq | Less | LessEq | Great | GreatEq) => Some(7),
            (Binary, Range) => Some(8),
            (Binary, Not) => None,
        }
    }
}

impl fmt::Display for OperatorKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

pub fn parse_operators(block: Block, parser: &Parser) -> Result<Expression> {
    assert!(block.is_operator());
    let span = block.span.clone();
    let (items, rest) = OpsItem::from_block(block)?;
    parse_items(items, rest, span, parser)
}

pub fn parse_chained_operators(block: Block, input: Expression, parser: &Parser) -> Result<Expression> {
    assert!(block.is_operator());
    let span = block.span.clone();
    let (mut items, rest) = OpsItem::from_block(block)?;
    items.insert(0, OpsItem::Operand(Operand::Parsed(input)));
    parse_items(items, rest, span, parser)
}

fn parse_items(items: Vec<OpsItem>, rest: Option<Block>, span: Span, parser: &Parser) -> Result<Expression> {
    let tree = OpsTree::new(items, span.clone())?;
    let expr = tree.parse(parser, &span)?;
    match rest {
        Some(rest) => parser.parse_chained_block_expression(rest, expr),
        None => Ok(expr),
    }
}

#[derive(Debug, PartialEq, Clone)]
enum Operand {
    Tokens(Vec<Token>),
    WithBody(Vec<Token>, Vec<Token>),
    Parsed(Expression),
}

impl Operand {
    fn span(&self) -> Span {
        match self {
            Operand::Tokens(tokens) | Operand::WithBody(tokens, _) => tokens[0].span.clone(),
            Operand::Parsed(expr) => expr.span.clone(),
        }
    }

    fn parse(self, parser: &Parser, operator_span: &Span) -> Result<Expression> {
        match self {
            Operand::Tokens(tokens) if tokens.is_empty() => operator_span.syntax("Expected an operand".into()),
            Operand::Tokens(tokens) => parser.parse_anonymous_block(Block::anonymous_block(tokens)),
            Operand::WithBody(..) => operator_span.syntax("A `{…}` body can only follow a struct name, as in `.Name{…}`".into()),
            Operand::Parsed(expr) => Ok(expr),
        }
    }

    fn take_trailing_groups(&mut self, parser: &Parser, do_collect: bool) -> Result<Vec<TrailingGroup>> {
        match self {
            Operand::Tokens(tokens) => TrailingGroup::collect_trailing_groups(tokens, None, parser, do_collect),
            Operand::WithBody(..) if !do_collect => Ok(vec![]),
            Operand::WithBody(tokens, body) => {
                let mut tokens = std::mem::take(tokens);
                let body = std::mem::take(body);
                let trailing_groups = TrailingGroup::collect_trailing_groups(&mut tokens, Some(body), parser, do_collect)?;
                *self = Operand::Tokens(tokens);
                Ok(trailing_groups)
            }
            Operand::Parsed(_) => Ok(vec![]),
        }
    }
}

#[derive(Debug, PartialEq, Clone)]
enum OpsItem {
    Operand(Operand),
    Operator(OperatorKind, Span),
}

impl OpsItem {
    /// Flattens a chain of anonymous and operator blocks. Returns the first block of the chain
    /// that is tagged with an identifier, which has to be chained to the parsed operators.
    fn from_block(block: Block) -> Result<(Vec<OpsItem>, Option<Block>)> {
        let mut items = vec![];
        let mut next = Some(block);
        while let Some(mut block) = next {
            if block.is_id_tagged() {
                return Ok((items, Some(block)));
            }
            next = block.chain.take().map(|chain| *chain);
            match block.tag {
                BlockTag::Anonymous => items.push(OpsItem::Operand(Operand::Tokens(block.header))),
                BlockTag::Operator(kind) => {
                    items.push(OpsItem::Operator(kind, block.span.clone()));
                    match (block.body_kind, block.header.is_empty()) {
                        (BodyKind::Empty, true) => {}
                        (BodyKind::Empty, false) => items.push(OpsItem::Operand(Operand::Tokens(block.header))),
                        (BodyKind::Braced, false) => items.push(OpsItem::Operand(Operand::WithBody(block.header, block.body))),
                        (BodyKind::Braced, true) => return block.span.syntax("Expected a name before the `{…}` body".into()),
                        (BodyKind::OneLine | BodyKind::Assignment, _) => return block.span.syntax("An operator can only have a `{…}` body".into()),
                    }
                }
                BlockTag::Ident(_) => unreachable!(),
            }
        }
        Ok((items, None))
    }
}

#[derive(Debug, PartialEq, Clone)]
enum OpsTree {
    Leaf(Operand),
    UnOp(OperatorKind, Span, Box<OpsTree>),
    BinOp(OperatorKind, Span, Box<OpsTree>, Box<OpsTree>),
}

impl OpsTree {
    fn new(items: Vec<OpsItem>, span: Span) -> Result<Self> {
        let mut items = items.into_iter().peekable();
        let tree = OpsTree::climb(&mut items, u8::MAX, &span)?;
        match items.next() {
            None => Ok(tree),
            Some(OpsItem::Operand(operand)) => operand.span().syntax("Expected an operator".into()),
            Some(OpsItem::Operator(kind, span)) => span.syntax(format!("Operator '{}' can't be used as binary operator", kind)),
        }
    }

    /// Precedence climbing: only binary operators that bind tighter than `limit` are added to
    /// this subtree. Operators with equal precedence are grouped from left to right.
    fn climb(items: &mut Peekable<IntoIter<OpsItem>>, limit: u8, span: &Span) -> Result<Self> {
        let mut left = match items.next() {
            Some(OpsItem::Operand(operand)) => OpsTree::Leaf(operand),
            Some(OpsItem::Operator(kind, span)) => {
                let Some(precedence) = kind.precedence(OperatorPosition::Prefix) else { unreachable!() };
                let operand = OpsTree::climb(items, precedence, &span)?;
                OpsTree::UnOp(kind, span, Box::new(operand))
            }
            None => return span.syntax("Expected an operand".into()),
        };

        while let Some(OpsItem::Operator(kind, _)) = items.peek() {
            let Some(precedence) = kind.precedence(OperatorPosition::Binary) else { break };
            if precedence >= limit {
                break;
            }
            let Some(OpsItem::Operator(kind, span)) = items.next() else { unreachable!() };
            let right = OpsTree::climb(items, precedence, &span)?;
            left = OpsTree::BinOp(kind, span, Box::new(left), Box::new(right));
        }
        Ok(left)
    }

    fn parse(self, parser: &Parser, span: &Span) -> Result<Expression> {
        match self {
            OpsTree::Leaf(operand) => operand.parse(parser, span),
            OpsTree::UnOp(kind, span, mut operand) => {
                let definition = parser.blockdefs.get_operator(&kind, &span)?;
                let trailing_groups = operand.take_trailing_groups(parser, definition.allow_trailing_groups())?;
                let operand = operand.parse(parser, &span)?;
                definition.parse_unary_operator(&span, operand, trailing_groups)
                    .map(|kind| Expression::new(kind, span))
            }
            OpsTree::BinOp(kind, span, left, mut right) => {
                let definition = parser.blockdefs.get_operator(&kind, &span)?;
                let left = left.parse(parser, &span)?;
                let trailing_groups = right.take_trailing_groups(parser, definition.allow_trailing_groups())?;
                let right = right.parse(parser, &span)?;
                definition.parse_binary_operator(&span, left, right, trailing_groups)
                    .map(|kind| Expression::new(kind, span))
            }
        }
    }

    fn take_trailing_groups(&mut self, parser: &Parser, do_collect: bool) -> Result<Vec<TrailingGroup>> {
        match self {
            OpsTree::Leaf(operand) => operand.take_trailing_groups(parser, do_collect),
            OpsTree::UnOp(_, _, operand) => operand.take_trailing_groups(parser, do_collect),
            OpsTree::BinOp(_, _, _, right) => right.take_trailing_groups(parser, do_collect),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{lexer::{Delimeter, Literal, Position, Span}, parser::blocks::BlockStream, utils::Result};

    fn ops_tree_from(s: &str) -> Result<OpsTree> {
        let block = BlockStream::from(s).collect_operators(true).next().expect("Should form block with chains")?;
        let span = block.span.clone();
        let (items, rest) = OpsItem::from_block(block)?;
        assert!(rest.is_none());
        OpsTree::new(items, span)
    }

    fn int_leaf(n: i64, start: u32, end: u32) -> Box<OpsTree> {
        Box::new(OpsTree::Leaf(Operand::Tokens(vec![Token::new(TokenKind::Literal(Literal::Int(n)), Span::new(Position::new(0, start), Position::new(0, end)))])))
    }

    fn to_s_expr(tree: &OpsTree) -> String {
        let token = |token: &Token| match &token.kind {
            TokenKind::Ident(name) => name.clone(),
            TokenKind::Literal(Literal::Int(n)) => n.to_string(),
            kind => OperatorKind::from(kind).map(|op| op.to_string()).unwrap_or(format!("{:?}", kind)),
        };
        match tree {
            OpsTree::Leaf(Operand::Tokens(tokens)) if tokens.len() == 1 => token(&tokens[0]),
            OpsTree::Leaf(Operand::Tokens(tokens)) => format!("[{}]", tokens.iter().map(token).collect::<Vec<_>>().join(" ")),
            OpsTree::Leaf(Operand::WithBody(tokens, _)) => format!("[{} {{…}}]", tokens.iter().map(token).collect::<Vec<_>>().join(" ")),
            OpsTree::Leaf(Operand::Parsed(_)) => "<expr>".into(),
            OpsTree::UnOp(kind, _, operand) => format!("({} {})", kind, to_s_expr(operand)),
            OpsTree::BinOp(kind, _, left, right) => format!("({} {} {})", kind, to_s_expr(left), to_s_expr(right)),
        }
    }

    #[test]
    fn ops_tree_tagged_operand() -> Result<()> {
        assert_eq!(to_s_expr(&ops_tree_from("variant == new Option::Some")?), "(== variant [new Option :: Some])");
        assert_eq!(to_s_expr(&ops_tree_from("a * new X::Y + 1")?), "(+ (* a [new X :: Y]) 1)");
        Ok(())
    }

    #[test]
    fn ops_tree_errors() {
        assert!(ops_tree_from("1 +").is_err());
        assert!(ops_tree_from("1 ! 2").is_err());
    }

    #[test]
    fn operator_statement() -> Result<()> {
        use crate::parser::{BinOpKind, ExpressionKind, UnOpKind};
        let block = BlockStream::from("-1 + 2;").next().expect("Should form a block")?;
        let expr = Parser::new().parse_block_expression(block)?;
        let ExpressionKind::BinOp(BinOpKind::Add, left, right, _) = expr.kind else {
            panic!("Expected an addition, got {:?}", expr.kind);
        };
        assert!(matches!(left.kind, ExpressionKind::UnOp(UnOpKind::Neg, _, _)));
        assert!(matches!(right.kind, ExpressionKind::Literal(Literal::Int(2))));
        Ok(())
    }

    #[test]
    fn keyword_followed_by_operator() -> Result<()> {
        use crate::parser::{BinOpKind, ExpressionKind};
        let parse = |s: &str| -> Result<ExpressionKind> {
            let block = BlockStream::from(s).collect_operators(true).next().expect("Should form a block")?;
            Ok(Parser::new().parse_block_expression(block)?.kind)
        };
        assert!(matches!(parse("return -1")?, ExpressionKind::Return(_)));
        assert!(matches!(parse("if .g() { 1 } else { 2 }")?, ExpressionKind::If(..)));
        assert!(matches!(parse("x - 1")?, ExpressionKind::BinOp(BinOpKind::Sub, ..)));
        Ok(())
    }

    #[test]
    fn parenthesized_operand() -> Result<()> {
        use crate::parser::{BinOpKind, ExpressionKind};
        let block = BlockStream::from("(1 + 2) * 3").collect_operators(true).next().expect("Should form a block")?;
        let expr = Parser::new().parse_block_expression(block)?;
        let ExpressionKind::BinOp(BinOpKind::Mul, left, right, _) = expr.kind else {
            panic!("Expected a multiplication, got {:?}", expr.kind);
        };
        assert!(matches!(left.kind, ExpressionKind::BinOp(BinOpKind::Add, _, _, _)));
        assert!(matches!(right.kind, ExpressionKind::Literal(Literal::Int(3))));
        Ok(())
    }

    #[test]
    fn ops_tree_left_to_right() -> Result<()> {
        let ops_tree = ops_tree_from("10 - 4 - 3")?;
        let reference = OpsTree::BinOp(OperatorKind::Dash, Span::new(Position::new(0, 6), Position::new(0, 15)),
            Box::new(OpsTree::BinOp(OperatorKind::Dash, Span::new(Position::new(0, 2), Position::new(0, 6)),
                int_leaf(10, 0, 2),
                int_leaf(4, 4, 6),
            )),
            int_leaf(3, 8, 15),
        );
        assert_eq!(ops_tree, reference);
        Ok(())
    }

    #[test]
    fn ops_tree() -> Result<()> {
        let s = r#".Data::new().a()*3 + 3/R"#;
        let ops_tree = ops_tree_from(s)?;
        let reference = 
            OpsTree::BinOp(OperatorKind::Plus, Span::new(Position::new(0, 18), Position::new(0, 22)), 
                Box::new(OpsTree::BinOp(OperatorKind::Star, Span::new(Position::new(0, 16), Position::new(0, 18)),
                    Box::new(OpsTree::BinOp(OperatorKind::Dot, Span::new(Position::new(0, 12), Position::new(0, 16)), 
                        Box::new(OpsTree::UnOp(OperatorKind::Dot, Span::new(Position::new(0, 0), Position::new(0, 5)), 
                            Box::new(OpsTree::BinOp(OperatorKind::ColonColon, Span::new(Position::new(0, 5), Position::new(0, 12)), 
                                Box::new(OpsTree::Leaf(Operand::Tokens(vec![Token::new(TokenKind::Ident("Data".into()), Span::new(Position::new(0, 1), Position::new(0, 5)))]))), 
                                Box::new(OpsTree::Leaf(Operand::Tokens(vec![
                                    Token::new(TokenKind::Ident("new".into()), Span::new(Position::new(0, 7), Position::new(0, 10))),
                                    Token::new(TokenKind::Group(Delimeter::Parens, vec![]), Span::new(Position::new(0, 10), Position::new(0, 12)))
                                ])))
                            ))
                        )), 
                        Box::new(OpsTree::Leaf(Operand::Tokens(vec![
                            Token::new(TokenKind::Ident("a".into()), Span::new(Position::new(0, 13), Position::new(0, 14))),
                            Token::new(TokenKind::Group(Delimeter::Parens, vec![]), Span::new(Position::new(0, 14), Position::new(0, 16)))
                        ])))
                    )),
                    Box::new(OpsTree::Leaf(Operand::Tokens(vec![Token::new(TokenKind::Literal(Literal::Int(3)), Span::new(Position::new(0, 17), Position::new(0, 18)))])))
                )), 
                Box::new(OpsTree::BinOp(OperatorKind::Slash, Span::new(Position::new(0, 22), Position::new(0, 28)), 
                    Box::new(OpsTree::Leaf(Operand::Tokens(vec![Token::new(TokenKind::Literal(Literal::Int(3)), Span::new(Position::new(0, 20), Position::new(0, 22)))]))), 
                    Box::new(OpsTree::Leaf(Operand::Tokens(vec![Token::new(TokenKind::Ident("R".into()), Span::new(Position::new(0, 24), Position::new(0, 28)))])))
                ))
            );
        assert_eq!(ops_tree, reference);
        Ok(())
    }

}