use std::fmt;
use std::io::{self, Write};

#[derive(Debug, Clone, PartialEq)]
enum Token {
    Number(f64),
    Str(String),
    Plus,        // +
    Minus,       // -
    Star,        // *
    Slash,       // /
    DoubleSlash, // //
    Mod,         // %
    LParen,      // (
    RParen,      // )
    LBracket,    // [
    RBracket,    // ]
    Comma,       //,
    EOF,
}

impl fmt::Display for Token {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "{}",
            match self {
                Token::Number(n) => n.to_string(),
                Token::Str(s) => s.into(),
                Token::Plus => "+".into(),
                Token::Minus => "-".into(),
                Token::Star => "*".into(),
                Token::Slash => "/".into(),
                Token::DoubleSlash => "//".into(),
                Token::Mod => "%".into(),
                Token::LParen => "(".into(),
                Token::RParen => ")".into(),
                Token::Comma => ",".into(),
                Token::LBracket => "[".into(),
                Token::RBracket => "]".into(),
                Token::EOF => "EOF".into(),
            }
        )
    }
}

#[derive(Debug)]
enum Expr {
    Literal(f64),
    Symbol(Token),
    Unary {
        op: Token,
        arg: Box<Expr>,
    },
    Binary {
        left: Box<Expr>,
        op: Token,
        right: Box<Expr>,
    },
    Func {
        op: Token,
        args: Vec<Box<Expr>>,
    },
    List(Vec<Box<Expr>>),
}

impl fmt::Display for Expr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.format_as_tree(f, "", true)
    }
}

impl Expr {
    fn format_as_tree(
        &self,
        f: &mut fmt::Formatter<'_>,
        prefix: &str,
        is_last: bool,
    ) -> fmt::Result {
        let connector = if is_last { "└── " } else { "├── " };
        write!(f, "{}{}", prefix, connector)?;

        match self {
            Expr::Literal(n) => writeln!(f, "Literal({})", n)?,
            Expr::Symbol(s) => writeln!(f, "Symbol({})", s)?,
            Expr::Unary { op, .. } => writeln!(f, "Unary({})", op)?,
            Expr::Binary { op, .. } => writeln!(f, "Binary({})", op)?,
            Expr::Func { op, .. } => writeln!(f, "Func({})", op)?,
            Expr::List(_) => writeln!(f, "List")?,
        }

        let new_prefix = format!("{}{}", prefix, if is_last { "    " } else { "│   " });

        match self {
            Expr::Unary { arg, .. } => {
                arg.format_as_tree(f, &new_prefix, true)?;
            }
            Expr::Binary { left, right, .. } => {
                left.format_as_tree(f, &new_prefix, false)?;
                right.format_as_tree(f, &new_prefix, true)?;
            }
            Expr::Func { args, .. } | Expr::List(args) => {
                for (i, arg) in args.iter().enumerate() {
                    let last_child = i == args.len() - 1;
                    arg.format_as_tree(f, &new_prefix, last_child)?;
                }
            }
            _ => {}
        }
        Ok(())
    }
}

struct Parser {
    tokens: Vec<Token>,
    pos: usize,
}

impl Parser {
    pub const PREC_NONE: u8 = 0;
    pub const PREC_ADD_DEC: u8 = 10;
    pub const PREC_MUL_DIV: u8 = 20;
    pub const PREC_UNARY: u8 = 30;

    fn new(tokens: Vec<Token>) -> Self {
        Parser { tokens, pos: 0 }
    }

    fn current(&self) -> &Token {
        &self.tokens[self.pos]
    }

    fn advance(&mut self) -> Token {
        let t = self.tokens[self.pos].clone();
        self.pos += 1;
        t
    }

    fn get_lbp(&self, token: &Token) -> u8 {
        match token {
            Token::Plus | Token::Minus => Parser::PREC_ADD_DEC,
            Token::Star | Token::Slash | Token::DoubleSlash | Token::Mod => Parser::PREC_MUL_DIV,
            _ => Parser::PREC_NONE,
        }
    }

    fn parse_list(&mut self, rtoken: &Token) -> Result<Vec<Box<Expr>>, String> {
        let mut args: Vec<Box<Expr>> = Vec::new();
        loop {
            args.push(Box::new(self.parse_expression(0)?));
            let cur = self.current();
            if cur == &Token::Comma {
                self.advance();
            } else if cur == rtoken {
                self.advance();
                break;
            } else {
                return Err(format!(
                    "Expected {}, but got token: {}",
                    rtoken,
                    self.current()
                ));
            }
        }
        Ok(args)
    }

    fn parse_expression(&mut self, rbp: u8) -> Result<Expr, String> {
        let token = self.advance();
        let mut left: Expr = match token {
            Token::Number(n) => Expr::Literal(n),
            Token::Minus | Token::Star => {
                let sub_expr = self.parse_expression(Parser::PREC_UNARY)?;
                Expr::Unary {
                    op: token,
                    arg: Box::new(sub_expr),
                }
            }
            Token::Str(_) => {
                if self.current() == &Token::LParen {
                    self.advance();
                    // Function
                    let args = self.parse_list(&Token::RParen)?;
                    Expr::Func {
                        op: token,
                        args: args,
                    }
                } else {
                    // Symbol
                    Expr::Symbol(token)
                }
            }
            Token::LParen => {
                let sub_expr = self.parse_expression(0)?;
                assert_eq!(self.advance(), Token::RParen);
                sub_expr
            }
            Token::LBracket => {
                // List
                let args = self.parse_list(&Token::RBracket)?;
                Expr::List(args)
            }
            _ => return Err(format!("Unexpected start token: {:?}", token)),
        };

        loop {
            if self.current() == &Token::EOF || self.get_lbp(self.current()) <= rbp {
                break;
            }
            let op = self.advance();
            left = match op {
                Token::Plus
                | Token::Minus
                | Token::Star
                | Token::Slash
                | Token::DoubleSlash
                | Token::Mod => {
                    let right_expr = self.parse_expression(self.get_lbp(&op))?;
                    Expr::Binary {
                        left: Box::new(left),
                        op,
                        right: Box::new(right_expr),
                    }
                }
                _ => return Err(format!("Unexpected infix operator: {:?}", op)),
            }
        }
        Ok(left)
    }
}

struct Lexer {}

impl Lexer {
    fn make_tokens(input: &str) -> Result<Vec<Token>, String> {
        let mut tokens = Vec::new();
        let mut chars = input.chars().peekable();
        while let Some(&c) = chars.peek() {
            match c {
                ' ' | '\t' | '\n' => {
                    chars.next();
                }
                '+' => {
                    chars.next();
                    tokens.push(Token::Plus);
                }
                '-' => {
                    chars.next();
                    tokens.push(Token::Minus);
                }
                '*' => {
                    chars.next();
                    tokens.push(Token::Star);
                }
                '/' => {
                    chars.next();
                    match chars.peek() {
                        Some(&'/') => {
                            chars.next();
                            tokens.push(Token::DoubleSlash);
                        }
                        _ => {
                            tokens.push(Token::Slash);
                        }
                    }
                }
                '%' => {
                    chars.next();
                    tokens.push(Token::Mod);
                }
                '(' => {
                    chars.next();
                    tokens.push(Token::LParen);
                }
                ')' => {
                    chars.next();
                    tokens.push(Token::RParen);
                }
                '[' => {
                    chars.next();
                    tokens.push(Token::LBracket);
                }
                ']' => {
                    chars.next();
                    tokens.push(Token::RBracket);
                }
                ',' => {
                    chars.next();
                    tokens.push(Token::Comma);
                }
                '0'..='9' => {
                    chars.next();
                    let mut num = c.to_digit(10).unwrap() as f64;
                    let mut after_dot = 0;
                    loop {
                        if let Some(&c2) = chars.peek() {
                            if c2.is_ascii_digit() {
                                chars.next();
                                if after_dot == 0 {
                                    num = num * 10. + c2.to_digit(10).unwrap() as f64;
                                } else {
                                    num +=
                                        c2.to_digit(10).unwrap() as f64 * 10_f64.powi(-after_dot);
                                    after_dot += 1;
                                }
                            } else if c2 == '.' {
                                chars.next();
                                after_dot = 1;
                            } else if c == '0' && c2 == 'x' {
                                // hex
                                chars.next();
                                while let Some(&c3) = chars.peek() {
                                    if c3.is_ascii_hexdigit() {
                                        chars.next();
                                        num = num * 16. + c3.to_digit(16).unwrap() as f64;
                                    } else {
                                        break;
                                    }
                                }
                            } else {
                                break;
                            }
                        }
                    }
                    tokens.push(Token::Number(num))
                }
                _ => {
                    let mut symbol = String::new();
                    chars.next();
                    symbol.push(c);
                    loop {
                        if let Some(&c2) = chars.peek() {
                            match c2 {
                                'a'..='z' | 'A'..='Z' | '0'..='9' | '_' => {
                                    chars.next();
                                    symbol.push(c2);
                                }
                                _ => break,
                            }
                        }
                    }
                    tokens.push(Token::Str(symbol))
                }
            }
        }
        tokens.push(Token::EOF);
        Ok(tokens)
    }
}

fn main() {
    loop {
        print!("> ");
        io::stdout().flush().unwrap();

        let mut input = String::new();

        input.clear();
        io::stdin().read_line(&mut input).expect("input error");

        match input.trim() {
            "exit" => {
                println!("Bye");
                break;
            }
            "help" => {
                println!("exit - exit the loop");
            }
            _ => match Lexer::make_tokens(&input) {
                Ok(v) => {
                    println!("Tokens: {:?}", v);
                    let mut parser = Parser::new(v);
                    match parser.parse_expression(0) {
                        Ok(expr) => println!("AST:\n {}", expr),
                        Err(e) => println!("Parser Error: {}, type `help` for more info", e),
                    }
                }
                Err(e) => println!("Lexer Error: {}, type `help` for more info", e),
            },
        }
    }
}
