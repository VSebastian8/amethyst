use std::rc::Rc;

use crate::info::Error;
use crate::token::Token;

#[derive(Debug, Clone, PartialEq)]
pub struct ErrorTokens {
    pub error: Error,
    pub location: Option<usize>, // report error at specific token
    pub tokens: Vec<Token>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Move {
    L,
    R,
    N,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Transition {
    // symbol w* / w* symbol w* , w* move w* -> w* (state|component.state) w* ;
    pub read: char,
    pub write: char,
    pub mov: Move,
    pub state: (Rc<str>, Option<Rc<str>>),
    pub w: [u32; 7],
}

#[derive(Debug, Clone, PartialEq)]
pub enum TransitionScope {
    Whitespace,
    Newline,
    LineComment(Rc<str>),
    BlockComment(Rc<str>),
    ErrorTokens(ErrorTokens),
    Transition(Transition),
}

#[derive(Debug, Clone, PartialEq)]
pub struct FinalState {
    // (accept|reject) w* state w* (state) w*;
    pub accept: bool,
    pub state: Rc<str>,
    pub desc: Rc<str>,
    pub w: [u32; 3],
}

#[derive(Debug, Clone, PartialEq)]
pub struct TransitionState {
    // (initial?) w* state w* (state|component.state) w*
    pub initial: bool,
    pub state: (Rc<str>, Option<Rc<str>>),
    pub desc: Rc<str>,
    pub w: [u32; 3],
}

#[derive(Debug, Clone, PartialEq)]
pub struct ArrowState {
    // (initial?) w* state w* (state|component.state) w* -> w* (state|component.state) w* ;
    pub initial: bool,
    pub state: (Rc<str>, Option<Rc<str>>),
    pub new_state: (Rc<str>, Option<Rc<str>>),
    pub desc: Rc<str>,
    pub w: [u32; 5],
}

#[derive(Debug, Clone, PartialEq)]
pub enum StateScope {
    Whitespace,
    Newline,
    LineComment(Rc<str>),
    BlockComment(Rc<str>),
    ErrorTokens(ErrorTokens),
    FinalState(FinalState),
    TransitionState(TransitionState),
    ArrowState(ArrowState),
    Transitions(Vec<TransitionScope>),
}

#[derive(Debug, Clone, PartialEq)]
pub struct Component {
    // (ident.?)(ident.?)(ident) w* as w* (ident)
    pub geode: Option<Rc<str>>,
    pub gem: Option<Rc<str>>,
    pub blueprint: Rc<str>,
    pub alias: Rc<str>,
    pub w: [u32; 2],
}

#[derive(Debug, Clone, PartialEq)]
pub enum ComponentScope {
    Whitespace,
    Newline,
    Comma,
    ErrorTokens(ErrorTokens),
    Component(Component),
}

#[derive(Debug, Clone, PartialEq)]
pub struct Automaton {
    // automaton w* (ident)
    pub name: Rc<str>,
    pub desc: Rc<str>,
    pub w: u32,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Geode {
    // geode w* (ident)(.ident?) w* ;
    pub geode: Rc<str>,
    pub gem: Option<Rc<str>>,
    pub w: [u32; 2],
}

#[derive(Debug, Clone, PartialEq)]
pub struct Gem {
    // gem w* (ident) w* ;
    pub gem: Rc<str>,
    pub w: [u32; 2],
}

#[derive(Debug, Clone, PartialEq)]
pub enum GlobalScope {
    Whitespace,
    Newline,
    LineComment(Rc<str>),
    BlockComment(Rc<str>),
    ErrorTokens(ErrorTokens),
    Automaton(Automaton),
    Components(Vec<ComponentScope>),
    States(Vec<StateScope>),
    Geode(Geode),
    Gem(Gem),
}

pub type Cst = Vec<GlobalScope>;
