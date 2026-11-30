// cinterp - A C interpreter in Rust
// Usage: cargo run -- <file.c>
//        cargo run -- --eval 'int main(){printf("%d\n",42);return 0;}'

use std::collections::HashMap;
use std::fmt;

// ═══════════════════════════════════════════════════════════════════════════════
// LEXER
// ═══════════════════════════════════════════════════════════════════════════════

#[derive(Debug, Clone, PartialEq)]
enum Token {
    Int(i64), Float(f64), Str(String), Char(u8), Ident(String),
    // keywords
    KwInt, KwChar, KwLong, KwVoid, KwReturn, KwIf, KwElse, KwWhile,
    KwFor, KwDo, KwBreak, KwContinue, KwStruct, KwSizeof, KwTypedef,
    KwUnsigned, KwSigned, KwStatic, KwExtern, KwConst, KwDouble, KwFloat,
    KwEnum, KwSwitch, KwCase, KwDefault, KwNull,
    // operators
    Plus, Minus, Star, Slash, Percent, Amp, Pipe, Caret, Tilde, Bang,
    AmpAmp, PipePipe, Eq, EqEq, BangEq, Lt, LtEq, Gt, GtEq, LtLt, GtGt,
    PlusEq, MinusEq, StarEq, SlashEq, PercentEq, AmpEq, PipeEq, CaretEq,
    LtLtEq, GtGtEq, PlusPlus, MinusMinus, Arrow, Dot, Question, Colon,
    // delimiters
    LParen, RParen, LBrace, RBrace, LBracket, RBracket,
    Semi, Comma, Ellipsis,
    Eof,
}

struct Lexer { src: Vec<char>, pos: usize, line: usize }

impl Lexer {
    fn new(s: &str) -> Self { Lexer { src: s.chars().collect(), pos: 0, line: 1 } }
    fn peek(&self) -> Option<char> { self.src.get(self.pos).copied() }
    fn peek2(&self) -> Option<char> { self.src.get(self.pos+1).copied() }
    fn adv(&mut self) -> Option<char> {
        let c = self.src.get(self.pos).copied();
        if let Some(ch) = c { self.pos += 1; if ch=='\n' { self.line+=1; } }
        c
    }
    fn skip_ws(&mut self) {
        loop {
            while self.peek().map(|c| c.is_whitespace()).unwrap_or(false) { self.adv(); }
            if self.peek()==Some('/') && self.peek2()==Some('/') {
                while self.peek().map(|c| c!='\n').unwrap_or(false) { self.adv(); }
                continue;
            }
            if self.peek()==Some('/') && self.peek2()==Some('*') {
                self.adv(); self.adv();
                loop {
                    if self.peek()==Some('*') && self.peek2()==Some('/') { self.adv(); self.adv(); break; }
                    if self.adv().is_none() { break; }
                }
                continue;
            }
            if self.peek()==Some('#') {
                while self.peek().map(|c| c!='\n').unwrap_or(false) { self.adv(); }
                continue;
            }
            break;
        }
    }
    fn read_str(&mut self) -> Token {
        let mut s = String::new();
        loop {
            match self.adv() {
                None | Some('"') => break,
                Some('\\') => match self.adv() {
                    Some('n') => s.push('\n'), Some('t') => s.push('\t'),
                    Some('r') => s.push('\r'), Some('0') => s.push('\0'),
                    Some('"') => s.push('"'),  Some('\\') => s.push('\\'),
                    Some(c)   => { s.push('\\'); s.push(c); }
                    None => break,
                },
                Some(c) => s.push(c),
            }
        }
        Token::Str(s)
    }
    fn read_char_lit(&mut self) -> Token {
        let c = match self.adv() {
            Some('\\') => match self.adv() {
                Some('n') => b'\n', Some('t') => b'\t', Some('0') => b'\0',
                Some('\'') => b'\'', Some('\\') => b'\\',
                Some(c) => c as u8, None => 0,
            },
            Some(c) => c as u8, None => 0,
        };
        self.adv(); // closing '
        Token::Char(c)
    }
    fn read_num(&mut self, first: char) -> Token {
        let mut s = String::new(); s.push(first);
        let hex = first=='0' && self.peek().map(|c| c=='x'||c=='X').unwrap_or(false);
        if hex {
            s.push(self.adv().unwrap());
            while self.peek().map(|c| c.is_ascii_hexdigit()).unwrap_or(false) { s.push(self.adv().unwrap()); }
            return Token::Int(i64::from_str_radix(&s[2..], 16).unwrap_or(0));
        }
        let mut is_float = false;
        while self.peek().map(|c| c.is_ascii_digit()).unwrap_or(false) { s.push(self.adv().unwrap()); }
        if self.peek()==Some('.') { is_float=true; s.push(self.adv().unwrap());
            while self.peek().map(|c| c.is_ascii_digit()).unwrap_or(false) { s.push(self.adv().unwrap()); }
        }
        if self.peek().map(|c| c=='e'||c=='E').unwrap_or(false) { is_float=true; s.push(self.adv().unwrap());
            if self.peek().map(|c| c=='+'||c=='-').unwrap_or(false) { s.push(self.adv().unwrap()); }
            while self.peek().map(|c| c.is_ascii_digit()).unwrap_or(false) { s.push(self.adv().unwrap()); }
        }
        while self.peek().map(|c| matches!(c,'u'|'U'|'l'|'L'|'f'|'F')).unwrap_or(false) { self.adv(); }
        if is_float { Token::Float(s.parse().unwrap_or(0.0)) } else { Token::Int(s.parse().unwrap_or(0)) }
    }
    fn read_ident(&mut self, first: char) -> Token {
        let mut s = String::new(); s.push(first);
        while self.peek().map(|c| c.is_alphanumeric()||c=='_').unwrap_or(false) { s.push(self.adv().unwrap()); }
        match s.as_str() {
            "int"=>Token::KwInt,"char"=>Token::KwChar,"long"=>Token::KwLong,
            "void"=>Token::KwVoid,"return"=>Token::KwReturn,"if"=>Token::KwIf,
            "else"=>Token::KwElse,"while"=>Token::KwWhile,"for"=>Token::KwFor,
            "do"=>Token::KwDo,"break"=>Token::KwBreak,"continue"=>Token::KwContinue,
            "struct"=>Token::KwStruct,"sizeof"=>Token::KwSizeof,"typedef"=>Token::KwTypedef,
            "unsigned"=>Token::KwUnsigned,"signed"=>Token::KwSigned,"static"=>Token::KwStatic,
            "extern"=>Token::KwExtern,"const"=>Token::KwConst,"double"=>Token::KwDouble,
            "float"=>Token::KwFloat,"enum"=>Token::KwEnum,"switch"=>Token::KwSwitch,
            "case"=>Token::KwCase,"default"=>Token::KwDefault,
            "NULL"|"nullptr"=>Token::KwNull,
            _=>Token::Ident(s),
        }
    }
    fn tokenize(&mut self) -> Vec<(Token,usize)> {
        let mut out = Vec::new();
        loop {
            self.skip_ws();
            let line = self.line;
            let c = match self.adv() { None => { out.push((Token::Eof,line)); break; } Some(c)=>c };
            let tok = match c {
                '"'  => self.read_str(),
                '\'' => self.read_char_lit(),
                '0'..='9' => self.read_num(c),
                'a'..='z'|'A'..='Z'|'_' => self.read_ident(c),
                '+' => match self.peek() { Some('+')=>{self.adv();Token::PlusPlus} Some('=')=>{self.adv();Token::PlusEq} _=>Token::Plus },
                '-' => match self.peek() { Some('-')=>{self.adv();Token::MinusMinus} Some('=')=>{self.adv();Token::MinusEq} Some('>')=>{self.adv();Token::Arrow} _=>Token::Minus },
                '*' => if self.peek()==Some('='){self.adv();Token::StarEq} else{Token::Star},
                '/' => if self.peek()==Some('='){self.adv();Token::SlashEq} else{Token::Slash},
                '%' => if self.peek()==Some('='){self.adv();Token::PercentEq} else{Token::Percent},
                '&' => match self.peek() { Some('&')=>{self.adv();Token::AmpAmp} Some('=')=>{self.adv();Token::AmpEq} _=>Token::Amp },
                '|' => match self.peek() { Some('|')=>{self.adv();Token::PipePipe} Some('=')=>{self.adv();Token::PipeEq} _=>Token::Pipe },
                '^' => if self.peek()==Some('='){self.adv();Token::CaretEq} else{Token::Caret},
                '~' => Token::Tilde,
                '!' => if self.peek()==Some('='){self.adv();Token::BangEq} else{Token::Bang},
                '=' => if self.peek()==Some('='){self.adv();Token::EqEq} else{Token::Eq},
                '<' => match self.peek() {
                    Some('=')=>{self.adv();Token::LtEq}
                    Some('<')=>{self.adv(); if self.peek()==Some('='){self.adv();Token::LtLtEq}else{Token::LtLt}}
                    _=>Token::Lt },
                '>' => match self.peek() {
                    Some('=')=>{self.adv();Token::GtEq}
                    Some('>')=>{self.adv(); if self.peek()==Some('='){self.adv();Token::GtGtEq}else{Token::GtGt}}
                    _=>Token::Gt },
                '.' => if self.peek()==Some('.')&&self.peek2()==Some('.'){self.adv();self.adv();Token::Ellipsis} else{Token::Dot},
                '('=>Token::LParen,')'=>Token::RParen,'{'=>Token::LBrace,'}'=>Token::RBrace,
                '['=>Token::LBracket,']'=>Token::RBracket,';'=>Token::Semi,','=>Token::Comma,
                '?'=>Token::Question,':'=>Token::Colon,
                _ => continue,
            };
            out.push((tok,line));
        }
        out
    }
}

// ═══════════════════════════════════════════════════════════════════════════════
// AST
// ═══════════════════════════════════════════════════════════════════════════════

#[derive(Debug,Clone,PartialEq)]
enum CType {
    Void, Char, Int, Long, UInt, ULong, Float, Double,
    Pointer(Box<CType>), Array(Box<CType>, Option<usize>),
    Struct(String), Func(Box<CType>, Vec<CType>),
}
impl CType {
    fn size(&self) -> usize {
        match self {
            CType::Void=>0, CType::Char=>1, CType::Int=>4, CType::Long=>8,
            CType::UInt=>4, CType::ULong=>8, CType::Float=>4, CType::Double=>8,
            CType::Pointer(_)=>8, CType::Array(t,Some(n))=>t.size()*n,
            CType::Array(t,None)=>t.size(), CType::Struct(_)=>8, CType::Func(..)=>8,
        }
    }
    fn is_int(&self) -> bool { matches!(self,CType::Char|CType::Int|CType::Long|CType::UInt|CType::ULong) }
    fn is_ptr(&self) -> bool { matches!(self,CType::Pointer(_)|CType::Array(..)) }
}

#[derive(Debug,Clone)]
enum BinOp {
    Add,Sub,Mul,Div,Mod,BitAnd,BitOr,BitXor,Shl,Shr,
    And,Or,Eq,Ne,Lt,Le,Gt,Ge,
    Assign,AddA,SubA,MulA,DivA,ModA,AndA,OrA,XorA,ShlA,ShrA,
}
#[derive(Debug,Clone)]
enum UnOp { Neg,Not,BitNot,Deref,Addr,PreInc,PreDec,PostInc,PostDec }

#[derive(Debug,Clone)]
enum Expr {
    Int(i64), Float(f64), Str(String), Char(u8), Null,
    Ident(String),
    BinOp(BinOp, Box<Expr>, Box<Expr>),
    UnOp(UnOp, Box<Expr>),
    Call(Box<Expr>, Vec<Expr>),
    Index(Box<Expr>, Box<Expr>),
    Member(Box<Expr>, String),
    Arrow(Box<Expr>, String),
    Ternary(Box<Expr>, Box<Expr>, Box<Expr>),
    Cast(CType, Box<Expr>),
    Sizeof(CType),
    InitList(Vec<Expr>),
}

#[derive(Debug,Clone)]
enum Stmt {
    Expr(Expr), Return(Option<Expr>), Block(Vec<Stmt>),
    If(Expr, Box<Stmt>, Option<Box<Stmt>>),
    While(Expr, Box<Stmt>), DoWhile(Box<Stmt>, Expr),
    For(Option<Box<Stmt>>, Option<Expr>, Option<Expr>, Box<Stmt>),
    Break, Continue,
    Decl(CType, String, Option<Expr>),
    Switch(Expr, Vec<(Option<Expr>, Vec<Stmt>)>),
}

#[derive(Debug,Clone)]
struct Param { ty: CType, name: String }

#[derive(Debug,Clone)]
enum Decl {
    Func { ret: CType, name: String, params: Vec<Param>, variadic: bool, body: Option<Vec<Stmt>> },
    Global { ty: CType, name: String, init: Option<Expr> },
    Struct { name: String, fields: Vec<(CType,String)> },
    Typedef(CType, String),
    Enum { name: Option<String>, variants: Vec<(String, Option<i64>)> },
}

// ═══════════════════════════════════════════════════════════════════════════════
// PARSER
// ═══════════════════════════════════════════════════════════════════════════════

struct Parser { tokens: Vec<(Token,usize)>, pos: usize }

impl Parser {
    fn new(tokens: Vec<(Token,usize)>) -> Self { Parser { tokens, pos:0 } }
    fn peek(&self) -> &Token { &self.tokens[self.pos].0 }
    fn peek2(&self) -> &Token { if self.pos+1<self.tokens.len(){&self.tokens[self.pos+1].0}else{&Token::Eof} }
    fn line(&self) -> usize { self.tokens[self.pos].1 }
    fn adv(&mut self) -> &Token { let t=&self.tokens[self.pos].0; if self.pos+1<self.tokens.len(){self.pos+=1;} t }
    fn eat(&mut self, t: &Token) -> bool { if self.peek()==t{self.adv();true}else{false} }
    fn expect(&mut self, t: &Token) -> Result<(),String> {
        if self.peek()==t { self.adv(); Ok(()) }
        else { Err(format!("line {}: expected {:?} got {:?}", self.line(), t, self.peek())) }
    }
    fn at_eof(&self) -> bool { *self.peek()==Token::Eof }

    fn is_type(&self) -> bool {
        matches!(self.peek(),
            Token::KwInt|Token::KwChar|Token::KwLong|Token::KwVoid|Token::KwDouble|
            Token::KwFloat|Token::KwUnsigned|Token::KwSigned|Token::KwStruct|
            Token::KwConst|Token::KwStatic|Token::KwExtern|Token::KwTypedef)
        || (matches!(self.peek(), Token::Ident(_)) && self.is_typedef_name())
    }
    fn is_typedef_name(&self) -> bool { false } // simplified: typedefs treated as structs

    fn parse_base_type(&mut self) -> Result<CType,String> {
        // skip qualifiers/storage
        loop {
            match self.peek() {
                Token::KwConst|Token::KwStatic|Token::KwExtern|Token::KwTypedef => { self.adv(); }
                _ => break,
            }
        }
        let unsigned = self.eat(&Token::KwUnsigned);
        let _signed  = self.eat(&Token::KwSigned);
        // skip qualifiers again after unsigned
        loop { match self.peek() { Token::KwConst=>{ self.adv(); } _=>break } }

        let base = match self.peek().clone() {
            Token::KwVoid   => { self.adv(); CType::Void }
            Token::KwChar   => { self.adv(); if unsigned{CType::UInt}else{CType::Char} }
            Token::KwInt    => { self.adv(); if unsigned{CType::UInt}else{CType::Int} }
            Token::KwLong   => {
                self.adv(); let _=self.eat(&Token::KwLong); let _=self.eat(&Token::KwInt);
                if unsigned{CType::ULong}else{CType::Long}
            }
            Token::KwFloat  => { self.adv(); CType::Float }
            Token::KwDouble => { self.adv(); CType::Double }
            Token::KwStruct => {
                self.adv();
                let name = if let Token::Ident(n)=self.peek().clone(){self.adv();n}else{"_anon".into()};
                if self.peek()==&Token::LBrace {
                    let mut depth=0usize;
                    loop { match self.adv() { Token::LBrace=>depth+=1, Token::RBrace=>{depth-=1;if depth==0{break;}} Token::Eof=>break, _=>{} } }
                }
                CType::Struct(name)
            }
            Token::KwEnum => {
                self.adv();
                if let Token::Ident(_)=self.peek().clone(){self.adv();}
                if self.peek()==&Token::LBrace {
                    let mut depth=0usize;
                    loop { match self.adv() { Token::LBrace=>depth+=1, Token::RBrace=>{depth-=1;if depth==0{break;}} Token::Eof=>break, _=>{} } }
                }
                CType::Int
            }
            Token::Ident(n) => { self.adv(); CType::Struct(n) }
            _ => return Err(format!("line {}: expected type, got {:?}", self.line(), self.peek())),
        };
        Ok(base)
    }

    fn parse_type(&mut self) -> Result<CType,String> {
        let mut base = self.parse_base_type()?;
        while self.eat(&Token::Star) {
            while let Token::Ident(s)=self.peek().clone() { if s=="const"||s=="volatile"||s=="restrict"{self.adv();}else{break;} }
            let _=self.eat(&Token::KwConst);
            base = CType::Pointer(Box::new(base));
        }
        Ok(base)
    }

    fn array_suffix(&mut self, base: CType) -> CType {
        if self.eat(&Token::LBracket) {
            if self.eat(&Token::RBracket) { return CType::Array(Box::new(base),None); }
            let sz = if let Token::Int(n)=self.peek().clone(){self.adv();Some(n as usize)}else{None};
            let _=self.expect(&Token::RBracket);
            CType::Array(Box::new(base),sz)
        } else { base }
    }

    // ── expressions ──────────────────────────────────────────────────────────

    fn primary(&mut self) -> Result<Expr,String> {
        match self.peek().clone() {
            Token::Int(n)   => { self.adv(); Ok(Expr::Int(n)) }
            Token::Float(f) => { self.adv(); Ok(Expr::Float(f)) }
            Token::Char(c)  => { self.adv(); Ok(Expr::Char(c)) }
            Token::KwNull   => { self.adv(); Ok(Expr::Null) }
            Token::Str(s)   => {
                self.adv();
                // adjacent string concatenation
                let mut full = s;
                while let Token::Str(s2)=self.peek().clone() { self.adv(); full.push_str(&s2); }
                Ok(Expr::Str(full))
            }
            Token::Ident(name) => { self.adv(); Ok(Expr::Ident(name)) }
            Token::LParen => {
                self.adv();
                if self.is_type() {
                    let ty=self.parse_type()?; self.expect(&Token::RParen)?;
                    let e=self.unary()?; return Ok(Expr::Cast(ty,Box::new(e)));
                }
                let e=self.expr()?; self.expect(&Token::RParen)?; Ok(e)
            }
            Token::KwSizeof => {
                self.adv(); self.expect(&Token::LParen)?;
                let ty=self.parse_type()?; self.expect(&Token::RParen)?;
                Ok(Expr::Sizeof(ty))
            }
            Token::LBrace => {
                // initializer list
                self.adv();
                let mut items=Vec::new();
                while self.peek()!=&Token::RBrace && !self.at_eof() {
                    items.push(self.assign()?);
                    if !self.eat(&Token::Comma) { break; }
                }
                self.expect(&Token::RBrace)?;
                Ok(Expr::InitList(items))
            }
            t => Err(format!("line {}: unexpected {:?} in expression", self.line(), t)),
        }
    }

    fn postfix(&mut self) -> Result<Expr,String> {
        let mut e=self.primary()?;
        loop {
            match self.peek().clone() {
                Token::LParen => {
                    self.adv(); let mut args=Vec::new();
                    while self.peek()!=&Token::RParen && !self.at_eof() {
                        args.push(self.assign()?); if !self.eat(&Token::Comma){break;}
                    }
                    self.expect(&Token::RParen)?; e=Expr::Call(Box::new(e),args);
                }
                Token::LBracket => {
                    self.adv(); let i=self.expr()?; self.expect(&Token::RBracket)?;
                    e=Expr::Index(Box::new(e),Box::new(i));
                }
                Token::Dot   => { self.adv(); if let Token::Ident(f)=self.peek().clone(){self.adv();e=Expr::Member(Box::new(e),f);} }
                Token::Arrow => { self.adv(); if let Token::Ident(f)=self.peek().clone(){self.adv();e=Expr::Arrow(Box::new(e),f);} }
                Token::PlusPlus  => { self.adv(); e=Expr::UnOp(UnOp::PostInc,Box::new(e)); }
                Token::MinusMinus=> { self.adv(); e=Expr::UnOp(UnOp::PostDec,Box::new(e)); }
                _ => break,
            }
        }
        Ok(e)
    }

    fn unary(&mut self) -> Result<Expr,String> {
        match self.peek().clone() {
            Token::Minus     => { self.adv(); Ok(Expr::UnOp(UnOp::Neg,    Box::new(self.unary()?))) }
            Token::Bang      => { self.adv(); Ok(Expr::UnOp(UnOp::Not,    Box::new(self.unary()?))) }
            Token::Tilde     => { self.adv(); Ok(Expr::UnOp(UnOp::BitNot, Box::new(self.unary()?))) }
            Token::Star      => { self.adv(); Ok(Expr::UnOp(UnOp::Deref,  Box::new(self.unary()?))) }
            Token::Amp       => { self.adv(); Ok(Expr::UnOp(UnOp::Addr,   Box::new(self.unary()?))) }
            Token::PlusPlus  => { self.adv(); Ok(Expr::UnOp(UnOp::PreInc, Box::new(self.unary()?))) }
            Token::MinusMinus=> { self.adv(); Ok(Expr::UnOp(UnOp::PreDec, Box::new(self.unary()?))) }
            Token::Plus      => { self.adv(); self.unary() }
            _ => self.postfix(),
        }
    }

    fn binary(&mut self, min_prec: u8) -> Result<Expr,String> {
        let mut left = self.unary()?;
        loop {
            let (op, prec) = match self.peek() {
                Token::Star=>   (BinOp::Mul,12), Token::Slash=>(BinOp::Div,12), Token::Percent=>(BinOp::Mod,12),
                Token::Plus=>   (BinOp::Add,11), Token::Minus=>(BinOp::Sub,11),
                Token::LtLt=>   (BinOp::Shl,10), Token::GtGt=>(BinOp::Shr,10),
                Token::Lt=>     (BinOp::Lt,9),   Token::LtEq=>(BinOp::Le,9),
                Token::Gt=>     (BinOp::Gt,9),   Token::GtEq=>(BinOp::Ge,9),
                Token::EqEq=>   (BinOp::Eq,8),   Token::BangEq=>(BinOp::Ne,8),
                Token::Amp=>    (BinOp::BitAnd,7),
                Token::Caret=>  (BinOp::BitXor,6),
                Token::Pipe=>   (BinOp::BitOr,5),
                Token::AmpAmp=> (BinOp::And,4),
                Token::PipePipe=>(BinOp::Or,3),
                _ => break,
            };
            if prec < min_prec { break; }
            self.adv();
            let right = self.binary(prec+1)?;
            left = Expr::BinOp(op, Box::new(left), Box::new(right));
        }
        Ok(left)
    }

    fn ternary(&mut self) -> Result<Expr,String> {
        let c=self.binary(0)?;
        if self.eat(&Token::Question) {
            let t=self.expr()?; self.expect(&Token::Colon)?; let e=self.ternary()?;
            Ok(Expr::Ternary(Box::new(c),Box::new(t),Box::new(e)))
        } else { Ok(c) }
    }

    fn assign(&mut self) -> Result<Expr,String> {
        let lhs=self.ternary()?;
        let op = match self.peek() {
            Token::Eq=>BinOp::Assign, Token::PlusEq=>BinOp::AddA, Token::MinusEq=>BinOp::SubA,
            Token::StarEq=>BinOp::MulA, Token::SlashEq=>BinOp::DivA, Token::PercentEq=>BinOp::ModA,
            Token::AmpEq=>BinOp::AndA, Token::PipeEq=>BinOp::OrA, Token::CaretEq=>BinOp::XorA,
            Token::LtLtEq=>BinOp::ShlA, Token::GtGtEq=>BinOp::ShrA,
            _ => return Ok(lhs),
        };
        self.adv(); let rhs=self.assign()?;
        Ok(Expr::BinOp(op,Box::new(lhs),Box::new(rhs)))
    }

    fn expr(&mut self) -> Result<Expr,String> {
        // comma: just evaluate both, return last
        let mut e=self.assign()?;
        while self.eat(&Token::Comma) {
            let r=self.assign()?;
            e = r; // comma operator: evaluate both, keep last
        }
        Ok(e)
    }

    // ── statements ────────────────────────────────────────────────────────────

    fn stmt(&mut self) -> Result<Stmt,String> {
        match self.peek().clone() {
            Token::KwReturn => {
                self.adv();
                if self.eat(&Token::Semi) { return Ok(Stmt::Return(None)); }
                let e=self.expr()?; self.expect(&Token::Semi)?; Ok(Stmt::Return(Some(e)))
            }
            Token::KwIf => {
                self.adv(); self.expect(&Token::LParen)?; let c=self.expr()?; self.expect(&Token::RParen)?;
                let t=Box::new(self.stmt()?);
                let e=if self.eat(&Token::KwElse){Some(Box::new(self.stmt()?))}else{None};
                Ok(Stmt::If(c,t,e))
            }
            Token::KwWhile => {
                self.adv(); self.expect(&Token::LParen)?; let c=self.expr()?; self.expect(&Token::RParen)?;
                Ok(Stmt::While(c,Box::new(self.stmt()?)))
            }
            Token::KwDo => {
                self.adv(); let body=Box::new(self.stmt()?);
                self.expect(&Token::KwWhile)?; self.expect(&Token::LParen)?;
                let c=self.expr()?; self.expect(&Token::RParen)?; self.expect(&Token::Semi)?;
                Ok(Stmt::DoWhile(body,c))
            }
            Token::KwFor => {
                self.adv(); self.expect(&Token::LParen)?;
                let init = if self.peek()==&Token::Semi { self.adv(); None }
                           else if self.is_type() { Some(Box::new(self.local_decl()?)) }
                           else { let e=self.expr()?; self.expect(&Token::Semi)?; Some(Box::new(Stmt::Expr(e))) };
                let cond = if self.peek()==&Token::Semi{self.adv();None}else{let e=self.expr()?;self.expect(&Token::Semi)?;Some(e)};
                let post = if self.peek()==&Token::RParen{None}else{Some(self.expr()?)};
                self.expect(&Token::RParen)?;
                Ok(Stmt::For(init,cond,post,Box::new(self.stmt()?)))
            }
            Token::KwSwitch => {
                self.adv(); self.expect(&Token::LParen)?; let e=self.expr()?; self.expect(&Token::RParen)?;
                self.expect(&Token::LBrace)?;
                let mut cases: Vec<(Option<Expr>,Vec<Stmt>)> = Vec::new();
                while self.peek()!=&Token::RBrace && !self.at_eof() {
                    if self.eat(&Token::KwCase) {
                        let ce=self.expr()?; self.expect(&Token::Colon)?;
                        cases.push((Some(ce),Vec::new()));
                    } else if self.eat(&Token::KwDefault) {
                        self.expect(&Token::Colon)?; cases.push((None,Vec::new()));
                    } else {
                        let s=self.stmt()?;
                        if let Some(last)=cases.last_mut(){last.1.push(s);}
                    }
                }
                self.expect(&Token::RBrace)?;
                Ok(Stmt::Switch(e,cases))
            }
            Token::KwBreak    => { self.adv(); self.expect(&Token::Semi)?; Ok(Stmt::Break) }
            Token::KwContinue => { self.adv(); self.expect(&Token::Semi)?; Ok(Stmt::Continue) }
            Token::LBrace => {
                self.adv(); let mut ss=Vec::new();
                while self.peek()!=&Token::RBrace && !self.at_eof() { ss.push(self.stmt()?); }
                self.expect(&Token::RBrace)?; Ok(Stmt::Block(ss))
            }
            Token::Semi => { self.adv(); Ok(Stmt::Block(vec![])) }
            _ if self.is_type() => self.local_decl(),
            _ => { let e=self.expr()?; self.expect(&Token::Semi)?; Ok(Stmt::Expr(e)) }
        }
    }

    fn local_decl(&mut self) -> Result<Stmt,String> {
        let mut ty=self.parse_type()?;
        let name = if let Token::Ident(n)=self.peek().clone(){self.adv();n}
                   else{return Err(format!("line {}: expected var name",self.line()));};
        ty=self.array_suffix(ty);
        let init = if self.eat(&Token::Eq){Some(self.assign()?)}else{None};
        // handle multiple decls in one statement (int a=1, b=2;) - simplified: stop here
        self.expect(&Token::Semi)?;
        Ok(Stmt::Decl(ty,name,init))
    }

    fn block_body(&mut self) -> Result<Vec<Stmt>,String> {
        let mut ss=Vec::new();
        while self.peek()!=&Token::RBrace && !self.at_eof() { ss.push(self.stmt()?); }
        self.expect(&Token::RBrace)?; Ok(ss)
    }

    // ── top-level ─────────────────────────────────────────────────────────────

    fn params(&mut self) -> Result<(Vec<Param>,bool),String> {
        let mut params=Vec::new(); let mut variadic=false;
        self.expect(&Token::LParen)?;
        if self.peek()==&Token::RParen{self.adv();return Ok((params,variadic));}
        loop {
            if self.eat(&Token::Ellipsis){variadic=true;break;}
            if !self.is_type(){break;}
            let ty=self.parse_type()?;
            if ty==CType::Void && self.peek()==&Token::RParen{self.adv();return Ok((vec![],false));}
            let name=if let Token::Ident(n)=self.peek().clone(){self.adv();n}else{format!("_p{}",params.len())};
            let ty=self.array_suffix(ty);
            params.push(Param{ty,name});
            if !self.eat(&Token::Comma){break;}
        }
        self.expect(&Token::RParen)?; Ok((params,variadic))
    }

    fn top_level(&mut self) -> Result<Decl,String> {
        // typedef
        if self.eat(&Token::KwTypedef) {
            let ty=self.parse_type()?;
            let name=if let Token::Ident(n)=self.peek().clone(){self.adv();n}else{"_t".into()};
            self.expect(&Token::Semi)?; return Ok(Decl::Typedef(ty,name));
        }
        // enum at top level
        if self.peek()==&Token::KwEnum {
            self.adv();
            let ename=if let Token::Ident(n)=self.peek().clone(){self.adv();Some(n)}else{None};
            if self.eat(&Token::LBrace) {
                let mut variants=Vec::new(); let mut next_val:i64=0;
                while self.peek()!=&Token::RBrace && !self.at_eof() {
                    let n=if let Token::Ident(n)=self.peek().clone(){self.adv();n}else{break;};
                    let val=if self.eat(&Token::Eq){
                        if let Token::Int(v)=self.peek().clone(){self.adv();next_val=v;v}else{next_val}
                    }else{next_val};
                    next_val=val+1;
                    variants.push((n,Some(val))); self.eat(&Token::Comma);
                }
                self.expect(&Token::RBrace)?; self.eat(&Token::Semi);
                return Ok(Decl::Enum{name:ename,variants});
            }
        }
        // struct def at top level
        if self.peek()==&Token::KwStruct {
            let saved=self.pos;
            self.adv();
            if let Token::Ident(sname)=self.peek().clone() {
                self.adv();
                if self.peek()==&Token::LBrace {
                    self.adv(); let mut fields=Vec::new();
                    while self.peek()!=&Token::RBrace && !self.at_eof() {
                        let fty=self.parse_type()?;
                        let fname=if let Token::Ident(n)=self.peek().clone(){self.adv();n}else{"_f".into()};
                        let _=self.array_suffix(fty.clone());
                        fields.push((fty,fname)); self.expect(&Token::Semi)?;
                    }
                    self.expect(&Token::RBrace)?; self.eat(&Token::Semi);
                    return Ok(Decl::Struct{name:sname,fields});
                }
            }
            self.pos=saved;
        }

        let ty=self.parse_type()?;
        let name=if let Token::Ident(n)=self.peek().clone(){self.adv();n}
                 else{return Err(format!("line {}: expected decl name, got {:?}",self.line(),self.peek()));};

        if self.peek()==&Token::LParen {
            let (params,variadic)=self.params()?;
            if self.eat(&Token::Semi) { return Ok(Decl::Func{ret:ty,name,params,variadic,body:None}); }
            if self.peek()==&Token::LBrace {
                self.adv(); let body=self.block_body()?;
                return Ok(Decl::Func{ret:ty,name,params,variadic,body:Some(body)});
            }
            return Err(format!("line {}: expected ; or {{",self.line()));
        }
        // global var
        let ty=self.array_suffix(ty);
        let init=if self.eat(&Token::Eq) {
            if self.peek()==&Token::LBrace {
                let mut depth=0usize; loop { match self.adv() { Token::LBrace=>depth+=1, Token::RBrace=>{depth-=1;if depth==0{break;}} Token::Eof=>break, _=>{} } } None
            } else { Some(self.assign()?) }
        } else { None };
        self.expect(&Token::Semi)?;
        Ok(Decl::Global{ty,name,init})
    }

    fn parse(&mut self) -> Vec<Decl> {
        let mut decls=Vec::new();
        while !self.at_eof() {
            match self.top_level() {
                Ok(d) => decls.push(d),
                Err(e) => {
                    eprintln!("parse error: {}",e);
                    // recover: skip to next ; or }
                    loop { match self.adv() { Token::Semi|Token::Eof=>break, Token::RBrace=>break, _=>{} } }
                }
            }
        }
        decls
    }
}

// ═══════════════════════════════════════════════════════════════════════════════
// VALUES & HEAP
// ═══════════════════════════════════════════════════════════════════════════════

#[derive(Debug,Clone)]
enum Value {
    Int(i64),
    Float(f64),
    Ptr(usize),     // heap address
    Str(usize),     // string pool address
    Void,
    Undef,
}

impl Value {
    fn to_int(&self) -> i64 {
        match self { Value::Int(n)=>*n, Value::Float(f)=>*f as i64,
                     Value::Ptr(p)|Value::Str(p)=>*p as i64, Value::Void|Value::Undef=>0 }
    }
    fn to_float(&self) -> f64 {
        match self { Value::Float(f)=>*f, Value::Int(n)=>*n as f64, _=>0.0 }
    }
    fn to_bool(&self) -> bool { self.to_int() != 0 }
    fn is_truthy(&self) -> bool { self.to_bool() }
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self { Value::Int(n)=>write!(f,"{}",n), Value::Float(x)=>write!(f,"{}",x),
                     Value::Ptr(p)|Value::Str(p)=>write!(f,"0x{:x}",p), Value::Void=>write!(f,""),
                     Value::Undef=>write!(f,"<undef>") }
    }
}

// Heap: a vector of Option<Value> — address 0 = null
struct Heap {
    cells: Vec<Option<Value>>,
    // string interning: raw bytes stored in a separate pool
    string_data: Vec<u8>,
    string_addrs: HashMap<String,usize>,
}

impl Heap {
    fn new() -> Self {
        let mut h = Heap { cells: vec![None], string_data: Vec::new(), string_addrs: HashMap::new() };
        h.cells.push(None); // addr 0 = NULL sentinel
        h
    }
    fn alloc(&mut self, n: usize) -> usize {
        let addr = self.cells.len();
        for _ in 0..n.max(1) { self.cells.push(Some(Value::Int(0))); }
        addr
    }
    fn get(&self, addr: usize) -> Value {
        self.cells.get(addr).and_then(|c| c.as_ref()).cloned().unwrap_or(Value::Undef)
    }
    fn set(&mut self, addr: usize, v: Value) {
        if addr < self.cells.len() { self.cells[addr] = Some(v); }
    }
    fn intern_str(&mut self, s: &str) -> usize {
        if let Some(&a) = self.string_addrs.get(s) { return a; }
        let addr = 0x8000_0000 + self.string_data.len();
        self.string_data.extend_from_slice(s.as_bytes());
        self.string_data.push(0);
        self.string_addrs.insert(s.to_string(), addr);
        addr
    }
    fn read_str(&self, mut addr: usize) -> String {
        // Check string pool
        if addr >= 0x8000_0000 {
            let off = addr - 0x8000_0000;
            let mut s = String::new();
            let mut i = off;
            while i < self.string_data.len() && self.string_data[i] != 0 {
                s.push(self.string_data[i] as char);
                i += 1;
            }
            return s;
        }
        // heap-allocated string
        let mut s = String::new();
        loop {
            match self.cells.get(addr).and_then(|c| c.as_ref()) {
                Some(Value::Int(0)) | None => break,
                Some(Value::Int(n)) => { s.push(*n as u8 as char); addr+=1; }
                _ => break,
            }
        }
        s
    }
    fn write_str(&mut self, addr: usize, s: &str) {
        for (i, b) in s.bytes().enumerate() { self.set(addr+i, Value::Int(b as i64)); }
        self.set(addr+s.len(), Value::Int(0));
    }
}

// ═══════════════════════════════════════════════════════════════════════════════
// INTERPRETER
// ═══════════════════════════════════════════════════════════════════════════════

#[derive(Debug)]
enum Signal { Return(Value), Break, Continue, Exit(i32) }

type Env = Vec<HashMap<String,usize>>; // stack of scope -> var_name -> heap_addr

struct Interp {
    heap:    Heap,
    env:     Env,
    globals: HashMap<String,usize>,   // global name -> heap addr
    funcs:   HashMap<String,(Vec<Param>,bool,Vec<Stmt>)>,
    structs: HashMap<String,Vec<(CType,String,usize)>>, // layout
    typedefs:HashMap<String,CType>,
    enum_vals:HashMap<String,i64>,
}

impl Interp {
    fn new() -> Self {
        Interp {
            heap: Heap::new(), env: Vec::new(), globals: HashMap::new(),
            funcs: HashMap::new(), structs: HashMap::new(),
            typedefs: HashMap::new(), enum_vals: HashMap::new(),
        }
    }

    // ── variable lookup ───────────────────────────────────────────────────────
    fn lookup_addr(&self, name: &str) -> Option<usize> {
        for scope in self.env.iter().rev() {
            if let Some(&a) = scope.get(name) { return Some(a); }
        }
        self.globals.get(name).copied()
    }

    fn lookup(&self, name: &str) -> Value {
        if let Some(a) = self.lookup_addr(name) { self.heap.get(a) }
        else if let Some(&v) = self.enum_vals.get(name) { Value::Int(v) }
        else { Value::Undef }
    }

    fn define(&mut self, name: String, val: Value) {
        let addr = self.heap.alloc(1);
        self.heap.set(addr, val);
        if let Some(scope) = self.env.last_mut() { scope.insert(name, addr); }
        else { self.globals.insert(name, addr); }
    }

    fn assign_to(&mut self, name: &str, val: Value) {
        if let Some(a) = self.lookup_addr(name) { self.heap.set(a, val); }
    }

    fn push_scope(&mut self) { self.env.push(HashMap::new()); }
    fn pop_scope(&mut self)  { self.env.pop(); }

    // ── struct layout ─────────────────────────────────────────────────────────
    fn register_struct(&mut self, name: &str, fields: &[(CType,String)]) {
        let mut off=0usize; let mut layout=Vec::new();
        for (ty,fname) in fields {
            let sz=ty.size().max(1);
            if off%sz!=0 { off=(off/sz+1)*sz; }
            layout.push((ty.clone(),fname.clone(),off)); off+=sz;
        }
        self.structs.insert(name.to_string(),layout);
    }

    fn field_offset(&self, sname: &str, field: &str) -> Option<usize> {
        self.structs.get(sname)?.iter().find(|(_,f,_)| f==field).map(|(_,_,o)| *o)
    }

    // ── lvalue (returns heap address) ─────────────────────────────────────────
    fn lvalue(&mut self, e: &Expr) -> Result<usize,String> {
        match e {
            Expr::Ident(n) => self.lookup_addr(n).ok_or_else(|| format!("undefined: {}",n)),
            Expr::UnOp(UnOp::Deref, inner) => {
                let v = self.eval(inner)?;
                Ok(v.to_int() as usize)
            }
            Expr::Index(arr, idx) => {
                let base = self.eval(arr)?.to_int() as usize;
                let i    = self.eval(idx)?.to_int() as usize;
                Ok(base + i)
            }
            Expr::Member(obj, field) => {
                let addr = self.lvalue(obj)?;
                // Determine struct name from var type — simplified: scan all structs
                for (_sname, layout) in &self.structs {
                    if let Some((_,_,off)) = layout.iter().find(|(_,f,_)| f==field) {
                        return Ok(addr + off);
                    }
                }
                Ok(addr) // fallback
            }
            Expr::Arrow(ptr, field) => {
                let p = self.eval(ptr)?.to_int() as usize;
                for (_sname, layout) in &self.structs {
                    if let Some((_,_,off)) = layout.iter().find(|(_,f,_)| f==field) {
                        return Ok(p + off);
                    }
                }
                Ok(p)
            }
            _ => Err(format!("not an lvalue: {:?}",e)),
        }
    }

    // ── expression evaluator ──────────────────────────────────────────────────
    fn eval(&mut self, e: &Expr) -> Result<Value,String> {
        match e {
            Expr::Int(n)   => Ok(Value::Int(*n)),
            Expr::Float(f) => Ok(Value::Float(*f)),
            Expr::Char(c)  => Ok(Value::Int(*c as i64)),
            Expr::Null     => Ok(Value::Ptr(0)),
            Expr::Str(s)   => {
                let a = self.heap.intern_str(s);
                Ok(Value::Str(a))
            }
            Expr::Sizeof(ty) => Ok(Value::Int(ty.size().max(1) as i64)),
            Expr::Cast(ty, inner) => {
                let v = self.eval(inner)?;
                Ok(match ty {
                    CType::Float|CType::Double => Value::Float(v.to_float()),
                    CType::Pointer(_)|CType::Array(..) => Value::Ptr(v.to_int() as usize),
                    _ => Value::Int(v.to_int()),
                })
            }
            Expr::InitList(items) => {
                // Allocate array on heap, return pointer to first element
                let n = items.len();
                let addr = self.heap.alloc(n);
                for (i, item) in items.iter().enumerate() {
                    let v = self.eval(item)?;
                    self.heap.set(addr + i, v);
                }
                Ok(Value::Ptr(addr))
            }
            Expr::Ident(name) => {
                // check if it's a function name -> return a sentinel pointer
                if self.funcs.contains_key(name.as_str()) {
                    Ok(Value::Int(0)) // function pointer placeholder
                } else {
                    Ok(self.lookup(name))
                }
            }
            Expr::UnOp(op, inner) => self.eval_unop(op, inner),
            Expr::BinOp(op, lhs, rhs) => self.eval_binop(op, lhs, rhs),
            Expr::Call(callee, args) => self.eval_call(callee, args),
            Expr::Index(arr, idx) => {
                let base = self.eval(arr)?.to_int() as usize;
                let i    = self.eval(idx)?.to_int() as usize;
                Ok(self.heap.get(base + i))
            }
            Expr::Member(obj, field) => {
                let addr = self.lvalue(e)?;
                Ok(self.heap.get(addr))
            }
            Expr::Arrow(ptr, field) => {
                let addr = self.lvalue(e)?;
                Ok(self.heap.get(addr))
            }
            Expr::Ternary(c, t, el) => {
                if self.eval(c)?.is_truthy() { self.eval(t) } else { self.eval(el) }
            }
        }
    }

    fn eval_unop(&mut self, op: &UnOp, inner: &Expr) -> Result<Value,String> {
        match op {
            UnOp::Neg    => Ok(match self.eval(inner)? { Value::Float(f)=>Value::Float(-f), v=>Value::Int(-v.to_int()) }),
            UnOp::Not    => Ok(Value::Int(if self.eval(inner)?.is_truthy(){0}else{1})),
            UnOp::BitNot => Ok(Value::Int(!self.eval(inner)?.to_int())),
            UnOp::Deref  => { let p=self.eval(inner)?.to_int() as usize; Ok(self.heap.get(p)) }
            UnOp::Addr   => { let a=self.lvalue(inner)?; Ok(Value::Ptr(a)) }
            UnOp::PreInc => {
                let a=self.lvalue(inner)?; let v=self.heap.get(a).to_int()+1;
                self.heap.set(a,Value::Int(v)); Ok(Value::Int(v))
            }
            UnOp::PreDec => {
                let a=self.lvalue(inner)?; let v=self.heap.get(a).to_int()-1;
                self.heap.set(a,Value::Int(v)); Ok(Value::Int(v))
            }
            UnOp::PostInc => {
                let a=self.lvalue(inner)?; let old=self.heap.get(a).to_int();
                self.heap.set(a,Value::Int(old+1)); Ok(Value::Int(old))
            }
            UnOp::PostDec => {
                let a=self.lvalue(inner)?; let old=self.heap.get(a).to_int();
                self.heap.set(a,Value::Int(old-1)); Ok(Value::Int(old))
            }
        }
    }

    fn eval_binop(&mut self, op: &BinOp, lhs: &Expr, rhs: &Expr) -> Result<Value,String> {
        // short-circuit
        if matches!(op, BinOp::And) {
            return Ok(Value::Int(if !self.eval(lhs)?.is_truthy(){0}else if self.eval(rhs)?.is_truthy(){1}else{0}));
        }
        if matches!(op, BinOp::Or) {
            return Ok(Value::Int(if self.eval(lhs)?.is_truthy(){1}else if self.eval(rhs)?.is_truthy(){1}else{0}));
        }
        // assignments
        if matches!(op, BinOp::Assign|BinOp::AddA|BinOp::SubA|BinOp::MulA|BinOp::DivA|
                        BinOp::ModA|BinOp::AndA|BinOp::OrA|BinOp::XorA|BinOp::ShlA|BinOp::ShrA) {
            let addr = self.lvalue(lhs)?;
            let cur  = self.heap.get(addr);
            let rval = self.eval(rhs)?;
            let new = match op {
                BinOp::Assign => rval,
                BinOp::AddA => Value::Int(cur.to_int()+rval.to_int()),
                BinOp::SubA => Value::Int(cur.to_int()-rval.to_int()),
                BinOp::MulA => Value::Int(cur.to_int()*rval.to_int()),
                BinOp::DivA => { let d=rval.to_int(); if d==0{return Err("division by zero".into());}  Value::Int(cur.to_int()/d) }
                BinOp::ModA => { let d=rval.to_int(); if d==0{return Err("modulo by zero".into());}   Value::Int(cur.to_int()%d) }
                BinOp::AndA => Value::Int(cur.to_int()&rval.to_int()),
                BinOp::OrA  => Value::Int(cur.to_int()|rval.to_int()),
                BinOp::XorA => Value::Int(cur.to_int()^rval.to_int()),
                BinOp::ShlA => Value::Int(cur.to_int()<<(rval.to_int()&63)),
                BinOp::ShrA => Value::Int(cur.to_int()>>(rval.to_int()&63)),
                _ => unreachable!(),
            };
            self.heap.set(addr, new.clone()); return Ok(new);
        }

        let l = self.eval(lhs)?;
        let r = self.eval(rhs)?;

        // float promotion
        if matches!((&l,&r),(Value::Float(_),_)|(_,Value::Float(_))) {
            let a=l.to_float(); let b=r.to_float();
            return Ok(match op {
                BinOp::Add=>Value::Float(a+b), BinOp::Sub=>Value::Float(a-b),
                BinOp::Mul=>Value::Float(a*b), BinOp::Div=>Value::Float(a/b),
                BinOp::Eq=>Value::Int((a==b) as i64), BinOp::Ne=>Value::Int((a!=b) as i64),
                BinOp::Lt=>Value::Int((a<b) as i64),  BinOp::Le=>Value::Int((a<=b) as i64),
                BinOp::Gt=>Value::Int((a>b) as i64),  BinOp::Ge=>Value::Int((a>=b) as i64),
                _ => Value::Float(a+b),
            });
        }

        let a=l.to_int(); let b=r.to_int();
        Ok(match op {
            BinOp::Add => Value::Int(a.wrapping_add(b)),
            BinOp::Sub => Value::Int(a.wrapping_sub(b)),
            BinOp::Mul => Value::Int(a.wrapping_mul(b)),
            BinOp::Div => { if b==0{return Err("division by zero".into());} Value::Int(a/b) }
            BinOp::Mod => { if b==0{return Err("modulo by zero".into());}   Value::Int(a%b) }
            BinOp::BitAnd=>Value::Int(a&b), BinOp::BitOr=>Value::Int(a|b), BinOp::BitXor=>Value::Int(a^b),
            BinOp::Shl=>Value::Int(a.wrapping_shl((b&63) as u32)),
            BinOp::Shr=>Value::Int(a.wrapping_shr((b&63) as u32)),
            BinOp::Eq=>Value::Int((a==b)as i64), BinOp::Ne=>Value::Int((a!=b)as i64),
            BinOp::Lt=>Value::Int((a<b) as i64),  BinOp::Le=>Value::Int((a<=b)as i64),
            BinOp::Gt=>Value::Int((a>b) as i64),  BinOp::Ge=>Value::Int((a>=b)as i64),
            BinOp::And|BinOp::Or => unreachable!(),
            _ => Value::Int(a),
        })
    }

    // ── built-in functions ────────────────────────────────────────────────────
    fn call_builtin(&mut self, name: &str, args: &[Value]) -> Option<Result<Value,String>> {
        let r = match name {
            // ── I/O ──────────────────────────────────────────────────────────
            "printf" | "fprintf" => {
                let fmt_idx = if name=="fprintf" { 1 } else { 0 };
                let fmt_addr = args.get(fmt_idx).map(|v| v.to_int() as usize).unwrap_or(0);
                let fmt_str = self.heap.read_str(fmt_addr);
                let s = self.format_string(&fmt_str, args, fmt_idx+1);
                print!("{}", s);
                Ok(Value::Int(s.len() as i64))
            }
            "sprintf" => {
                let dst = args.get(0).map(|v| v.to_int() as usize).unwrap_or(0);
                let fmt_addr = args.get(1).map(|v| v.to_int() as usize).unwrap_or(0);
                let fmt_str = self.heap.read_str(fmt_addr);
                let s = self.format_string(&fmt_str, args, 2);
                self.heap.write_str(dst, &s);
                Ok(Value::Int(s.len() as i64))
            }
            "snprintf" => {
                let dst = args.get(0).map(|v| v.to_int() as usize).unwrap_or(0);
                let _n  = args.get(1).map(|v| v.to_int()).unwrap_or(0);
                let fmt_addr = args.get(2).map(|v| v.to_int() as usize).unwrap_or(0);
                let fmt_str = self.heap.read_str(fmt_addr);
                let s = self.format_string(&fmt_str, args, 3);
                self.heap.write_str(dst, &s);
                Ok(Value::Int(s.len() as i64))
            }
            "puts" => {
                let addr = args.get(0).map(|v| v.to_int() as usize).unwrap_or(0);
                println!("{}", self.heap.read_str(addr));
                Ok(Value::Int(1))
            }
            "putchar" => {
                let c = args.get(0).map(|v| v.to_int()).unwrap_or(0) as u8;
                print!("{}", c as char);
                Ok(Value::Int(c as i64))
            }
            "fputs" => {
                let addr = args.get(0).map(|v| v.to_int() as usize).unwrap_or(0);
                print!("{}", self.heap.read_str(addr));
                Ok(Value::Int(1))
            }
            "fflush" => Ok(Value::Int(0)),
            "scanf" | "sscanf" => Ok(Value::Int(0)), // stub
            "getchar" => Ok(Value::Int(-1)), // EOF
            // ── memory ───────────────────────────────────────────────────────
            "malloc" | "calloc" => {
                let sz = if name=="calloc" {
                    args.get(0).map(|v| v.to_int()).unwrap_or(1)*
                    args.get(1).map(|v| v.to_int()).unwrap_or(1)
                } else { args.get(0).map(|v| v.to_int()).unwrap_or(0) };
                let addr = self.heap.alloc(sz as usize);
                Ok(Value::Ptr(addr))
            }
            "realloc" => {
                let ptr  = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let sz   = args.get(1).map(|v| v.to_int()).unwrap_or(0) as usize;
                let new  = self.heap.alloc(sz);
                // copy old data (best-effort)
                for i in 0..sz { let v=self.heap.get(ptr+i); self.heap.set(new+i,v); }
                Ok(Value::Ptr(new))
            }
            "free" => Ok(Value::Void), // GC'd by Rust anyway
            "memset" => {
                let ptr = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let val = args.get(1).map(|v| v.to_int()).unwrap_or(0);
                let n   = args.get(2).map(|v| v.to_int()).unwrap_or(0) as usize;
                for i in 0..n { self.heap.set(ptr+i, Value::Int(val)); }
                Ok(Value::Ptr(ptr))
            }
            "memcpy" | "memmove" => {
                let dst = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let src = args.get(1).map(|v| v.to_int()).unwrap_or(0) as usize;
                let n   = args.get(2).map(|v| v.to_int()).unwrap_or(0) as usize;
                for i in 0..n { let v=self.heap.get(src+i); self.heap.set(dst+i,v); }
                Ok(Value::Ptr(dst))
            }
            "memcmp" => {
                let a = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let b = args.get(1).map(|v| v.to_int()).unwrap_or(0) as usize;
                let n = args.get(2).map(|v| v.to_int()).unwrap_or(0) as usize;
                for i in 0..n {
                    let x=self.heap.get(a+i).to_int();
                    let y=self.heap.get(b+i).to_int();
                    if x!=y { return Some(Ok(Value::Int(x-y))); }
                }
                Ok(Value::Int(0))
            }
            // ── string ───────────────────────────────────────────────────────
            "strlen" => {
                let addr = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                Ok(Value::Int(self.heap.read_str(addr).len() as i64))
            }
            "strcpy" | "strncpy" => {
                let dst = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let src = args.get(1).map(|v| v.to_int()).unwrap_or(0) as usize;
                let s   = self.heap.read_str(src);
                self.heap.write_str(dst, &s);
                Ok(Value::Ptr(dst))
            }
            "strcat" | "strncat" => {
                let dst = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let src = args.get(1).map(|v| v.to_int()).unwrap_or(0) as usize;
                let ds  = self.heap.read_str(dst);
                let ss  = self.heap.read_str(src);
                let combined = ds + &ss;
                self.heap.write_str(dst, &combined);
                Ok(Value::Ptr(dst))
            }
            "strcmp" | "strncmp" => {
                let a = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let b = args.get(1).map(|v| v.to_int()).unwrap_or(0) as usize;
                let sa = self.heap.read_str(a);
                let sb = self.heap.read_str(b);
                Ok(Value::Int(match sa.cmp(&sb) { std::cmp::Ordering::Less=>-1, std::cmp::Ordering::Equal=>0, std::cmp::Ordering::Greater=>1 }))
            }
            "strchr" => {
                let s_addr = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let ch     = args.get(1).map(|v| v.to_int()).unwrap_or(0) as u8;
                let s      = self.heap.read_str(s_addr);
                if let Some(i) = s.bytes().position(|b| b==ch) { Ok(Value::Ptr(s_addr+i)) }
                else { Ok(Value::Ptr(0)) }
            }
            "strstr" => {
                let hay_addr = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let needle   = args.get(1).map(|v| v.to_int()).unwrap_or(0) as usize;
                let hay = self.heap.read_str(hay_addr);
                let ndl = self.heap.read_str(needle);
                if let Some(i) = hay.find(&ndl) { Ok(Value::Ptr(hay_addr+i)) }
                else { Ok(Value::Ptr(0)) }
            }
            "strdup" => {
                let src = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let s   = self.heap.read_str(src);
                let dst = self.heap.alloc(s.len()+1);
                self.heap.write_str(dst, &s);
                Ok(Value::Ptr(dst))
            }
            "atoi" => {
                let addr = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let s    = self.heap.read_str(addr);
                Ok(Value::Int(s.trim().parse().unwrap_or(0)))
            }
            "atof" => {
                let addr = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let s    = self.heap.read_str(addr);
                Ok(Value::Float(s.trim().parse().unwrap_or(0.0)))
            }
            "strtol" => {
                let addr = args.get(0).map(|v| v.to_int()).unwrap_or(0) as usize;
                let base = args.get(2).map(|v| v.to_int()).unwrap_or(10);
                let s    = self.heap.read_str(addr).trim().to_string();
                let v = if base==16 { i64::from_str_radix(s.trim_start_matches("0x"),16).unwrap_or(0) }
                        else { s.parse().unwrap_or(0) };
                Ok(Value::Int(v))
            }
            // ── math ─────────────────────────────────────────────────────────
            "abs" | "labs" => Ok(Value::Int(args.get(0).map(|v| v.to_int().abs()).unwrap_or(0))),
            "fabs" => Ok(Value::Float(args.get(0).map(|v| v.to_float().abs()).unwrap_or(0.0))),
            "sqrt"  => Ok(Value::Float(args.get(0).map(|v| v.to_float().sqrt()).unwrap_or(0.0))),
            "pow"   => Ok(Value::Float(args.get(0).map(|v| v.to_float()).unwrap_or(0.0).powf(args.get(1).map(|v| v.to_float()).unwrap_or(0.0)))),
            "sin"   => Ok(Value::Float(args.get(0).map(|v| v.to_float().sin()).unwrap_or(0.0))),
            "cos"   => Ok(Value::Float(args.get(0).map(|v| v.to_float().cos()).unwrap_or(0.0))),
            "tan"   => Ok(Value::Float(args.get(0).map(|v| v.to_float().tan()).unwrap_or(0.0))),
            "floor" => Ok(Value::Float(args.get(0).map(|v| v.to_float().floor()).unwrap_or(0.0))),
            "ceil"  => Ok(Value::Float(args.get(0).map(|v| v.to_float().ceil()).unwrap_or(0.0))),
            "round" => Ok(Value::Float(args.get(0).map(|v| v.to_float().round()).unwrap_or(0.0))),
            "log"   => Ok(Value::Float(args.get(0).map(|v| v.to_float().ln()).unwrap_or(0.0))),
            "log2"  => Ok(Value::Float(args.get(0).map(|v| v.to_float().log2()).unwrap_or(0.0))),
            "log10" => Ok(Value::Float(args.get(0).map(|v| v.to_float().log10()).unwrap_or(0.0))),
            "exp"   => Ok(Value::Float(args.get(0).map(|v| v.to_float().exp()).unwrap_or(0.0))),
            "fmod"  => Ok(Value::Float(args.get(0).map(|v| v.to_float()).unwrap_or(0.0) % args.get(1).map(|v| v.to_float()).unwrap_or(1.0))),
            "rand"  => Ok(Value::Int((std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).unwrap_or_default().subsec_nanos() as i64) & 0x7FFF)),
            "srand" => Ok(Value::Void),
            // ── misc ─────────────────────────────────────────────────────────
            "exit" => {
                let code = args.get(0).map(|v| v.to_int()).unwrap_or(0);
                Err(format!("__exit__{}", code)) // signal exit
            }
            "abort" => Err("__exit__1".into()),
            "assert" => {
                if args.get(0).map(|v| !v.is_truthy()).unwrap_or(true) {
                    Err("assertion failed".into())
                } else { Ok(Value::Void) }
            }
            "isdigit"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).is_ascii_digit() as i64).unwrap_or(0))),
            "isalpha"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).is_ascii_alphabetic() as i64).unwrap_or(0))),
            "isalnum"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).is_ascii_alphanumeric() as i64).unwrap_or(0))),
            "isspace"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).is_ascii_whitespace() as i64).unwrap_or(0))),
            "isupper"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).is_ascii_uppercase() as i64).unwrap_or(0))),
            "islower"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).is_ascii_lowercase() as i64).unwrap_or(0))),
            "toupper"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).to_ascii_uppercase() as i64).unwrap_or(0))),
            "tolower"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).to_ascii_lowercase() as i64).unwrap_or(0))),
            "isprint"  => Ok(Value::Int(args.get(0).map(|v| (v.to_int() as u8).is_ascii_graphic() as i64).unwrap_or(0))),
            "time"     => Ok(Value::Int(std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).unwrap_or_default().as_secs() as i64)),
            _ => return None,
        };
        Some(r)
    }

    // ── printf formatter ──────────────────────────────────────────────────────
    fn format_string(&self, fmt: &str, args: &[Value], start: usize) -> String {
        let mut out = String::new();
        let mut chars = fmt.chars().peekable();
        let mut arg_i = start;
        while let Some(c) = chars.next() {
            if c != '%' { out.push(c); continue; }
            match chars.next() {
                None => break,
                Some('%') => out.push('%'),
                Some(spec) => {
                    // collect flags/width/precision
                    let mut flags = String::new();
                    let mut width = String::new();
                    let mut prec  = String::new();
                    let mut in_prec = false;
                    let mut sc = spec;
                    // flags
                    while matches!(sc, '-'|'+'|' '|'0'|'#') { flags.push(sc); sc=chars.next().unwrap_or('d'); }
                    // width
                    while sc.is_ascii_digit() { width.push(sc); sc=chars.next().unwrap_or('d'); }
                    if sc=='.' { in_prec=true; sc=chars.next().unwrap_or('d'); while sc.is_ascii_digit(){prec.push(sc);sc=chars.next().unwrap_or('d');} }
                    // length modifier
                    if matches!(sc,'l'|'h'|'L'|'z'|'t') { sc=chars.next().unwrap_or('d'); if sc=='l'{sc=chars.next().unwrap_or('d');} }
                    let w: usize = width.parse().unwrap_or(0);
                    let p: usize = prec.parse().unwrap_or(6);
                    let arg = args.get(arg_i).unwrap_or(&Value::Int(0));
                    arg_i += 1;
                    let left = flags.contains('-');
                    let zero = flags.contains('0') && !left;
                    let piece = match sc {
                        'd'|'i' => format!("{}", arg.to_int()),
                        'u'     => format!("{}", arg.to_int() as u64),
                        'o'     => format!("{:o}", arg.to_int() as u64),
                        'x'     => format!("{:x}", arg.to_int() as u64),
                        'X'     => format!("{:X}", arg.to_int() as u64),
                        'f'|'F' => { if in_prec { format!("{:.prec$}", arg.to_float(),prec=p) } else { format!("{:.6}", arg.to_float()) } }
                        'e'     => { if in_prec { format!("{:.prec$e}", arg.to_float(),prec=p) } else { format!("{:e}", arg.to_float()) } }
                        'g'|'G' => format!("{}", arg.to_float()),
                        'c'     => { let ch=(arg.to_int() as u8) as char; format!("{}",ch) }
                        's'     => {
                            let addr=arg.to_int() as usize;
                            let s=self.heap.read_str(addr);
                            if in_prec && p<s.len() { s[..p].to_string() } else { s }
                        }
                        'p'     => format!("0x{:x}", arg.to_int()),
                        _       => { arg_i-=1; format!("%{}",sc) }
                    };
                    if w>0 && piece.len()<w {
                        let pad=w-piece.len();
                        let fill=if zero{'0'}else{' '};
                        if left { out.push_str(&piece); for _ in 0..pad{out.push(' ');} }
                        else    { for _ in 0..pad{out.push(fill);} out.push_str(&piece); }
                    } else { out.push_str(&piece); }
                }
            }
        }
        out
    }

    // ── function call ─────────────────────────────────────────────────────────
    fn eval_call(&mut self, callee: &Expr, arg_exprs: &[Expr]) -> Result<Value,String> {
        // evaluate args eagerly
        let mut args = Vec::new();
        for a in arg_exprs { args.push(self.eval(a)?); }

        let name = match callee { Expr::Ident(n) => n.clone(), _ => return Ok(Value::Void) };

        // builtins
        if let Some(r) = self.call_builtin(&name, &args) {
            return r.map_err(|e| {
                if e.starts_with("__exit__") {
                    let code: i32 = e[8..].parse().unwrap_or(0);
                    std::process::exit(code);
                }
                e
            });
        }

        // user function
        let (params, _variadic, body) = self.funcs.get(&name)
            .cloned()
            .ok_or_else(|| format!("undefined function: {}", name))?;

        self.push_scope();
        for (i, param) in params.iter().enumerate() {
            let v = args.get(i).cloned().unwrap_or(Value::Int(0));
            self.define(param.name.clone(), v);
        }

        let mut ret = Value::Int(0);
        for stmt in &body.clone() {
            match self.exec(stmt)? {
                Some(Signal::Return(v)) => { ret = v; break; }
                Some(Signal::Exit(c))   => std::process::exit(c),
                _ => {}
            }
        }

        self.pop_scope();
        Ok(ret)
    }

    // ── statement executor ────────────────────────────────────────────────────
    fn exec(&mut self, stmt: &Stmt) -> Result<Option<Signal>,String> {
        match stmt {
            Stmt::Expr(e) => { self.eval(e)?; Ok(None) }

            Stmt::Return(opt) => {
                let v = if let Some(e)=opt { self.eval(e)? } else { Value::Void };
                Ok(Some(Signal::Return(v)))
            }

            Stmt::Block(stmts) => {
                self.push_scope();
                let mut sig = None;
                for s in stmts {
                    if let Some(signal) = self.exec(s)? { sig = Some(signal); break; }
                }
                self.pop_scope();
                Ok(sig)
            }

            Stmt::If(cond, then, els) => {
                if self.eval(cond)?.is_truthy() { self.exec(then) }
                else if let Some(e) = els        { self.exec(e) }
                else { Ok(None) }
            }

            Stmt::While(cond, body) => {
                loop {
                    if !self.eval(cond)?.is_truthy() { break; }
                    match self.exec(body)? {
                        Some(Signal::Return(v)) => return Ok(Some(Signal::Return(v))),
                        Some(Signal::Break)     => break,
                        Some(Signal::Continue)  => continue,
                        Some(s) => return Ok(Some(s)),
                        None => {}
                    }
                }
                Ok(None)
            }

            Stmt::DoWhile(body, cond) => {
                loop {
                    match self.exec(body)? {
                        Some(Signal::Return(v)) => return Ok(Some(Signal::Return(v))),
                        Some(Signal::Break)     => break,
                        Some(Signal::Continue)  => {}
                        Some(s) => return Ok(Some(s)),
                        None => {}
                    }
                    if !self.eval(cond)?.is_truthy() { break; }
                }
                Ok(None)
            }

            Stmt::For(init, cond, post, body) => {
                self.push_scope();
                if let Some(i) = init { self.exec(i)?; }
                loop {
                    if let Some(c)=cond { if !self.eval(c)?.is_truthy() { break; } }
                    match self.exec(body)? {
                        Some(Signal::Return(v)) => { self.pop_scope(); return Ok(Some(Signal::Return(v))); }
                        Some(Signal::Break)     => break,
                        Some(Signal::Continue)  => {}
                        Some(s) => { self.pop_scope(); return Ok(Some(s)); }
                        None => {}
                    }
                    if let Some(p)=post { self.eval(p)?; }
                }
                self.pop_scope();
                Ok(None)
            }

            Stmt::Switch(expr, cases) => {
                let val = self.eval(expr)?.to_int();
                let mut matched = false;
                let mut default_idx: Option<usize> = None;
                for (i, (label, _)) in cases.iter().enumerate() {
                    if label.is_none() { default_idx = Some(i); }
                }
                // find matching case
                let start = cases.iter().position(|(label, _)| {
                    if let Some(e) = label {
                        // eval label — need a workaround since we can't mut borrow here
                        // use simple int literal matching
                        match e { Expr::Int(n) => *n==val, _ => false }
                    } else { false }
                }).or(default_idx);

                if let Some(start_i) = start {
                    matched = true;
                    'outer: for (_label, stmts) in cases.iter().skip(start_i) {
                        for s in stmts {
                            match self.exec(s)? {
                                Some(Signal::Break)     => break 'outer,
                                Some(Signal::Return(v)) => return Ok(Some(Signal::Return(v))),
                                Some(Signal::Continue)  => {}
                                Some(s) => return Ok(Some(s)),
                                None => {}
                            }
                        }
                    }
                }
                Ok(None)
            }

            Stmt::Break    => Ok(Some(Signal::Break)),
            Stmt::Continue => Ok(Some(Signal::Continue)),

            Stmt::Decl(ty, name, init) => {
                let val = if let Some(e)=init {
                    match e {
                        Expr::InitList(items) => {
                            // allocate array
                            let n = items.len();
                            let addr = self.heap.alloc(n.max(1));
                            for (i,item) in items.iter().enumerate() {
                                let v = self.eval(item)?;
                                self.heap.set(addr+i, v);
                            }
                            Value::Ptr(addr)
                        }
                        _ => self.eval(e)?
                    }
                } else {
                    match ty {
                        CType::Array(_, Some(n)) => {
                            let addr = self.heap.alloc(*n);
                            Value::Ptr(addr)
                        }
                        _ => Value::Int(0)
                    }
                };
                self.define(name.clone(), val);
                Ok(None)
            }
        }
    }

    // ── load program ──────────────────────────────────────────────────────────
    fn load(&mut self, decls: &[Decl]) {
        for d in decls {
            match d {
                Decl::Struct { name, fields } => {
                    self.register_struct(name, fields);
                }
                Decl::Typedef(ty, name) => {
                    self.typedefs.insert(name.clone(), ty.clone());
                }
                Decl::Enum { variants, .. } => {
                    for (name, val) in variants {
                        if let Some(v) = val { self.enum_vals.insert(name.clone(), *v); }
                    }
                }
                Decl::Func { name, params, variadic, body: Some(body), .. } => {
                    self.funcs.insert(name.clone(), (params.clone(), *variadic, body.clone()));
                }
                Decl::Func { body: None, .. } => {} // forward decl
                Decl::Global { ty, name, init } => {
                    let val = if let Some(Expr::Str(s))=init {
                        let a=self.heap.intern_str(s); Value::Str(a)
                    } else if let Some(Expr::Int(n))=init {
                        Value::Int(*n)
                    } else if let Some(Expr::Float(f))=init {
                        Value::Float(*f)
                    } else {
                        match ty {
                            CType::Array(_,Some(n)) => { let a=self.heap.alloc(*n); Value::Ptr(a) }
                            _ => Value::Int(0)
                        }
                    };
                    let addr = self.heap.alloc(1);
                    self.heap.set(addr, val);
                    self.globals.insert(name.clone(), addr);
                }
            }
        }
    }

    // ── run ───────────────────────────────────────────────────────────────────
    fn run(&mut self, args: &[&str]) -> i32 {
        // set up argc/argv
        let argv_base = self.heap.alloc(args.len()+1);
        for (i, a) in args.iter().enumerate() {
            let sa = self.heap.intern_str(a);
            self.heap.set(argv_base+i, Value::Str(sa));
        }
        self.heap.set(argv_base+args.len(), Value::Ptr(0));

        let body = match self.funcs.get("main").cloned() {
            Some((_p,_v,b)) => b,
            None => { eprintln!("no main() function"); return 1; }
        };

        let params = self.funcs.get("main").map(|(p,_,_)| p.clone()).unwrap_or_default();
        self.push_scope();
        if params.len() >= 1 { self.define(params[0].name.clone(), Value::Int(args.len() as i64)); }
        if params.len() >= 2 { self.define(params[1].name.clone(), Value::Ptr(argv_base)); }

        let mut ret = 0i32;
        for stmt in &body {
            match self.exec(stmt) {
                Ok(Some(Signal::Return(v))) => { ret = v.to_int() as i32; break; }
                Ok(Some(Signal::Exit(c)))   => { ret = c; break; }
                Ok(_) => {}
                Err(e) => {
                    if e.starts_with("__exit__") { ret=e[8..].parse().unwrap_or(0); break; }
                    eprintln!("runtime error: {}", e); ret=1; break;
                }
            }
        }
        self.pop_scope();
        ret
    }
}

// ═══════════════════════════════════════════════════════════════════════════════
// MAIN
// ═══════════════════════════════════════════════════════════════════════════════

fn main() {
    let args: Vec<String> = std::env::args().collect();

    let (src, prog_args): (String, Vec<&str>) = if args.len() >= 2 {
        if args[1] == "--eval" {
            if args.len() < 3 { eprintln!("usage: cinterp --eval '<code>'"); std::process::exit(1); }
            (args[2].clone(), vec![])
        } else {
            let src = std::fs::read_to_string(&args[1]).unwrap_or_else(|e| {
                eprintln!("error reading {}: {}", args[1], e);
                std::process::exit(1);
            });
            let pa: Vec<&str> = args.iter().skip(1).map(|s| s.as_str()).collect();
            (src, pa)
        }
    } else {
        eprintln!("C Interpreter");
        eprintln!("  usage: cinterp <file.c> [args...]");
        eprintln!("         cinterp --eval '<C code>'");
        std::process::exit(1);
    };

    let mut lex = Lexer::new(&src);
    let tokens  = lex.tokenize();
    let mut parser = Parser::new(tokens);
    let decls   = parser.parse();

    let mut interp = Interp::new();
    interp.load(&decls);

    let exit_code = interp.run(&prog_args);
    std::process::exit(exit_code);
}