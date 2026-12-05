use std::{collections::{HashMap, HashSet}, rc::Rc};

use itertools::Itertools;

use crate::{
    lexer::{Delimeter, Span, Token, TokenKind}, parser::{BinOpKind, BlockTag, Expression, ExpressionKind, OperatorKind, Parser, Type, UnOpKind}, utils::{ErrorKind, Result, ThrowablePosition}
};

mod dot;
mod call;
mod path;
mod fn_def;
mod print;
mod assign;
mod operators;
mod returns;
mod bools;
mod conditional;
mod loops;
mod group;
mod array;
mod iter;
mod iter_transforms;
mod range;
mod data;
mod traits;
mod pattern_match;

pub trait BlockDefinition {
    fn id(&self) -> &str;
    fn tag(&self) -> BlockTag {
        assert!(!self.id().is_empty());
        BlockTag::Ident(self.id().to_owned())
    }

    /// Whether the header after the tag can start with an operator, as in `return -1` (tag `return`,
    /// header `-1`) or `if .f() { … }`. Inside an expression, the tag of such a block followed by an
    /// operator then starts the block, instead of being read as a variable.
    fn header_can_start_with_operator(&self) -> bool {
        false
    }

    fn parse(&self, span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind>;
    fn parse_chained(&self, span: &Span, header: Vec<Token>, body: Vec<Token>, input: Expression, parser: &Parser) -> Result<ExpressionKind>;

    fn parse_expression(&self, span: Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<Expression> {
        self.parse(&span, header, body, parser)
            .map(|kind| Expression::new(kind, span))
    }
    fn parse_chained_expression(&self, span: Span, header: Vec<Token>, body: Vec<Token>, input: Expression, parser: &Parser) -> Result<Expression> {
        self.parse_chained(&span, header, body, input, parser)
            .map(|kind| Expression::new(kind, span))
    }
}

pub trait OperatorBlockDefintion : BlockDefinition {
    fn operator(&self) -> OperatorKind;

    fn unary_operator(&self) -> Option<UnOpKind> { None }
    fn binary_operator(&self) -> Option<BinOpKind> { None }

    fn parse_unary_operator(&self, span: &Span, operand: Expression, trailing_groups: Vec<TrailingGroup>) -> Result<ExpressionKind> {
        assert!(trailing_groups.is_empty() || self.allow_trailing_groups());
        let Some(op_kind) = self.unary_operator() else {
            return span.syntax("Operator cannot be used as unary operator".into());
        };
        Ok( ExpressionKind::UnOp(op_kind, Box::new(operand), Type::Inferred) )
    }
    fn parse_binary_operator(&self, span: &Span, left: Expression, right: Expression, trailing_groups: Vec<TrailingGroup>) -> Result<ExpressionKind> {
        assert!(trailing_groups.is_empty() || self.allow_trailing_groups());
        let Some(op_kind) = self.binary_operator() else {
            return span.syntax("Operator cannot be used as binary operator".into());
        };
        Ok( ExpressionKind::BinOp(op_kind, Box::new(left), Box::new(right), Type::Inferred) )
    }

    fn allow_trailing_groups(&self) -> bool {
        false
    }
}

impl<T: OperatorBlockDefintion> BlockDefinition for T {
    fn id(&self) -> &str {
        self.operator().as_str()
    }
    fn tag(&self) -> BlockTag {
        BlockTag::Operator(self.operator())
    }

    fn parse(&self, span: &Span, mut header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        if !body.is_empty() {
            return span.syntax("Operator can't have a body here".into());
        }
        let trailing_groups = TrailingGroup::collect_trailing_groups(&mut header, None, parser, self.allow_trailing_groups())?;
        let mut operands: Vec<_> = parser.iter_expression(header).try_collect()?;
        match operands.len() {
            1 => self.parse_unary_operator(span, operands.remove(0), trailing_groups),
            2 => self.parse_binary_operator(span, operands.remove(0), operands.remove(0), trailing_groups),
            _ => span.syntax("Operator expects 1 or 2 operands".into())
        }
    }

    fn parse_chained(&self, span: &Span, mut header: Vec<Token>, body: Vec<Token>, input: Expression, parser: &Parser) -> Result<ExpressionKind> {
        if !body.is_empty() {
            return span.syntax("Operator can't have a body here".into());
        }
        let trailing_groups = TrailingGroup::collect_trailing_groups(&mut header, None, parser, self.allow_trailing_groups())?;
        let mut operands: Vec<_> = parser.iter_expression(header).try_collect()?;
        match operands.len() {
            1 => self.parse_binary_operator(span, input, operands.remove(0), trailing_groups),
            _ => span.syntax("Operator expects 1 or 2 operands".into())
        }
    }
}

pub struct TrailingGroup {
    delimeter: Delimeter,
    expressions: Vec<Expression>,
}

impl TrailingGroup {
    fn expressions(self) -> Vec<Expression> {
        self.expressions
    }

    /// Collects the `(…)` and `[…]` groups at the end of `tokens`, and the braced `body` that follows
    /// them. The returned groups are in reverse order, so the group right after the name is last.
    pub fn collect_trailing_groups(tokens: &mut Vec<Token>, body: Option<Vec<Token>>, parser: &Parser, do_collect: bool) -> Result<Vec<Self>> {
        if !do_collect {
            return Ok(vec![]);
        }

        let mut trailing_groups = vec![];
        if let Some(body) = body {
            let expressions = parser.iter_parameter(body)
                .map(|parameter| parameter.and_then(|(_, tokens)| parser.parse_expression(tokens)))
                .try_collect()?;
            trailing_groups.push(Self { delimeter: Delimeter::Braces, expressions });
        }
        while let Some(Token { kind: TokenKind::Group(Delimeter::Brackets | Delimeter::Parens, _), .. }) = tokens.last() {
            let group = tokens.pop().unwrap();
            let group = match group.kind {
                TokenKind::Group(delimeter, tokens) => {
                    Self { delimeter, expressions: parser.iter_expression(tokens).try_collect()? }
                },
                _ => unreachable!()
            };
            trailing_groups.push(group);
        }
        Ok(trailing_groups)
    }
}

pub struct BlockDefinitions {
    named_blocks: HashMap<String, Rc<dyn BlockDefinition>>,
    operators: HashMap<OperatorKind, Rc<dyn OperatorBlockDefintion>>,
}

/// Whether `name` is a block whose header can start with an operator, see
/// [`BlockDefinition::header_can_start_with_operator`].
pub fn header_can_start_with_operator(name: &str) -> bool {
    thread_local! {
        static NAMES: HashSet<String> = BlockDefinitions::default().named_blocks.iter()
            .filter(|(_, definition)| definition.header_can_start_with_operator())
            .map(|(name, _)| name.clone())
            .collect();
    }
    NAMES.with(|names| names.contains(name))
}

impl BlockDefinitions {
    pub fn new() -> BlockDefinitions {
        BlockDefinitions {
            named_blocks: HashMap::new(),
            operators: HashMap::new(),
        }
    }

    pub fn get(&self, tag: &BlockTag, span: &Span) -> Result<Rc<dyn BlockDefinition>> {
        match tag {
            BlockTag::Anonymous => return span.syntax("Can't search for an anonymous block".into()),
            BlockTag::Ident(name) => {
                self.named_blocks.get(name)
                    .cloned()
                    .ok_or(span.error(ErrorKind::Syntax, format!("Definition for block not found: {}", tag)))
            }
            BlockTag::Operator(operator_kind) => {
                self.operators.get(operator_kind)
                    .cloned()
                    .map(|d| d as Rc<dyn BlockDefinition>)
                    .ok_or(span.error(ErrorKind::Syntax, format!("Definition for operator not found: {}", tag)))
            }
        }
    }

    pub fn get_operator(&self, operator: &OperatorKind, span: &Span) -> Result<Rc<dyn OperatorBlockDefintion>> {
        self.operators
            .get(operator)
            .cloned()
            .ok_or(span.error(ErrorKind::Syntax, format!("Definition for operator not found: {}", operator)))
    }

    pub fn add_block<T: BlockDefinition + Default + 'static>(&mut self) {
        let definition: Rc<dyn BlockDefinition> = Rc::new(T::default());
        let name = match definition.tag() {
            BlockTag::Ident(name) => name,
            BlockTag::Operator(_) => panic!("Operator \"{}\" has to be added with `add_operator`", definition.id()),
            BlockTag::Anonymous => panic!("Block \"{}\" can't be added with an anonymous tag", definition.id()),
        };
        if self.named_blocks.contains_key(&name) {
            println!("Definition of block \"{}\" was overidden.", name);
        }
        self.named_blocks.insert(name, definition);
    }

    pub fn add_operator<T: OperatorBlockDefintion + Default + 'static>(&mut self) {
        let definition: Rc<dyn OperatorBlockDefintion> = Rc::new(T::default());
        let operator = definition.operator();
        if self.operators.contains_key(&operator) {
            println!("Definition of operator \"{}\" was overidden.", operator);
        }
        self.operators.insert(operator, definition);
    }
}

impl Default for BlockDefinitions {
    fn default() -> Self {
        let mut blockdefs = BlockDefinitions::new();
        blockdefs.add_block::<call::Call>();
        blockdefs.add_block::<returns::Return>();
        blockdefs.add_block::<returns::Forward>();
        blockdefs.add_block::<fn_def::FnDef>();
        blockdefs.add_block::<fn_def::Impl>();
        blockdefs.add_block::<traits::TraitBlock>();
        blockdefs.add_block::<data::Struct>();
        blockdefs.add_block::<data::Enum>();
        blockdefs.add_block::<data::New>();
        blockdefs.add_block::<data::Field>();
        blockdefs.add_block::<print::Print>();
        blockdefs.add_block::<print::PrintLn>();
        blockdefs.add_block::<assign::Let>();
        blockdefs.add_block::<assign::Mut>();
        blockdefs.add_block::<bools::True>();
        blockdefs.add_block::<bools::False>();
        blockdefs.add_block::<conditional::If>();
        blockdefs.add_block::<conditional::Else>();
        blockdefs.add_block::<loops::While>();
        blockdefs.add_block::<loops::For>();
        blockdefs.add_block::<loops::Fold>();
        blockdefs.add_block::<group::Group>();
        blockdefs.add_block::<array::Array>();
        blockdefs.add_block::<array::Index>();
        blockdefs.add_block::<iter::Iter>();
        blockdefs.add_block::<iter_transforms::Map>();
        blockdefs.add_block::<iter_transforms::Filter>();
        blockdefs.add_block::<pattern_match::Match>();
        blockdefs.add_block::<pattern_match::Case>();

        blockdefs.add_operator::<dot::Dot>();
        blockdefs.add_operator::<path::PathBlock>();
        blockdefs.add_operator::<operators::Not>();
        blockdefs.add_operator::<operators::Add>();
        blockdefs.add_operator::<operators::Dash>();
        blockdefs.add_operator::<operators::Multiply>();
        blockdefs.add_operator::<operators::Divide>();
        blockdefs.add_operator::<operators::Equals>();
        blockdefs.add_operator::<operators::NotEquals>();
        blockdefs.add_operator::<operators::LessThan>();
        blockdefs.add_operator::<operators::LessEquals>();
        blockdefs.add_operator::<operators::GreatThan>();
        blockdefs.add_operator::<operators::GreatEquals>();
        blockdefs.add_operator::<range::Range>();
        blockdefs
    }
}