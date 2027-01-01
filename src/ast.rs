use std::rc::Rc;

use crate::info::ErrorInfo;
use crate::info::StringInfo;

#[derive(Debug, Clone, PartialEq)]
pub enum Move {
    L,
    R,
    N,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Transition {
    pub read: char,
    pub write: char,
    pub mov: Move,
    pub state: (StringInfo, Option<StringInfo>),
}

#[derive(Debug, Clone, PartialEq)]
pub enum StateType {
    Accept,
    Reject,
    State(Option<StringInfo>, bool, Vec<Transition>), //  parent, initial, transitions
}

#[derive(Debug, Clone, PartialEq)]
pub struct State {
    pub name: StringInfo,
    pub typ: StateType,
    pub desc: Rc<str>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Component {
    pub geode: Option<StringInfo>,
    pub gem: Option<StringInfo>,
    pub blueprint: StringInfo,
    pub alias: StringInfo,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Automaton {
    pub name: StringInfo,
    pub components: Vec<Component>,
    pub states: Vec<State>,
    pub desc: Rc<str>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Import {
    pub geode: Option<StringInfo>,
    pub gem: Option<StringInfo>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Ast {
    pub automata: Vec<Automaton>,
    pub imports: Vec<Import>,
    pub errors: Vec<ErrorInfo>,
}
