use proc_macro::{Delimiter, Group, Ident, Literal, Punct, Spacing, Span, TokenStream, TokenTree};

const ARGUMENTS_TO_STRING: [&str; 3] = ["x", "y", "z"];
fn string_to_argument(input: &str) -> Option<usize> {
    match input {
        "x" => Some(0),
        "y" => Some(1),
        "z" => Some(2),
        _ => {
            None
        }
    }
}

// Essentially an AST, but only with certain mathematical functions
#[derive(Clone, Debug)]
enum Function {
    ADD(Box<Function>, Box<Function>),
    // function ^ y
    POWER(Box<Function>, f64),
    // y ^ function
    EXP(Box<Function>, f64),
    // e ^ function
    NAT_EXP(Box<Function>),
    MULTIPLY(Box<Function>, Box<Function>),
    SIN(Box<Function>),
    COS(Box<Function>),
    LOG(Box<Function>),
    ARGUMENT(usize),
    CONSTANT(f64)
}

impl Function {
    fn backwards(&self, argument_id: usize) -> Function {
        match self {
            Function::CONSTANT(_constant) => Function::CONSTANT(0.0),
            Function::ARGUMENT(arg) => {
                if *arg == argument_id {
                    Function::CONSTANT(1.0)
                }
                else {
                    Function::CONSTANT(0.0)
                }
            }
            Function::ADD(x, y) => {
                Function::ADD(Box::new(x.backwards(argument_id)), Box::new(y.backwards(argument_id)))
            }
            Function::MULTIPLY(x, y) => {
                Function::ADD(Box::new(Function::MULTIPLY(Box::new(x.backwards(argument_id)), y.clone())), Box::new(Function::MULTIPLY(x.clone(), Box::new(y.backwards(argument_id)))))
            }
            Function::POWER(x, y) => {
                Function::MULTIPLY(Box::new(Function::CONSTANT(*y)), Box::new(Function::MULTIPLY(Box::new(x.backwards(argument_id)), Box::new(Function::POWER(x.clone(), y - 1.0)))))
            }
            Function::EXP(x, y) => {
                Function::MULTIPLY(Box::new(Function::MULTIPLY(Box::new(Function::EXP(x.clone(), *y)), Box::new(Function::CONSTANT(y.ln())))), Box::new(x.backwards(argument_id)))
            }
            Function::NAT_EXP(x) => {
                Function::MULTIPLY(Box::new(Function::NAT_EXP(x.clone())), Box::new(x.backwards(argument_id)))
            }
            Function::SIN(x) => {
                Function::MULTIPLY(Box::new(Function::COS(x.clone())), Box::new(x.backwards(argument_id)))
            }
            Function::COS(x) => {
                Function::MULTIPLY(Box::new(Function::MULTIPLY(Box::new(Function::SIN(x.clone())), Box::new(x.backwards(argument_id)))), Box::new(Function::CONSTANT(-1.0)))
            }
            Function::LOG(x) => {
                Function::MULTIPLY(Box::new(Function::POWER(x.clone(), -1.0)), Box::new(x.backwards(argument_id)))
            }
        }
    }

    fn forwards(&self, arguments: &Vec<f64>) -> f64 {
        match self {
            Function::CONSTANT(x) => *x,
            Function::ARGUMENT(x) => arguments[*x],
            Function::EXP(x, y) => y.powf(x.forwards(arguments)),
            Function::NAT_EXP(x) => x.forwards(arguments).exp(),
            Function::POWER(x, y) => x.forwards(arguments).powf(*y),
            Function::MULTIPLY(x, y) => x.forwards(arguments) * y.forwards(arguments),
            Function::LOG(x) => x.forwards(arguments).ln(),
            Function::ADD(x, y) => x.forwards(arguments) + y.forwards(arguments),
            Function::SIN(x) => x.forwards(arguments).sin(),
            Function::COS(x) => x.forwards(arguments).cos()
        }
    }

    fn tokenize(&self) -> TokenStream {
        match self {
            Function::CONSTANT(x) => {
                TokenStream::from(TokenTree::Literal(Literal::f64_suffixed(*x)))
            },
            Function::ARGUMENT(x) => {
                TokenStream::from(TokenTree::Ident(Ident::new(ARGUMENTS_TO_STRING[*x], Span::call_site())))
            },
            Function::EXP(x, y) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // 1.0_f64
                token_trees.push(TokenTree::Literal(Literal::f64_suffixed(*y)));
                // 1.0_f64.
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // 1.0_f64.powf
                token_trees.push(TokenTree::Ident(Ident::new("powf", Span::call_site())));
                // 1.0_f64.powf(...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize())));
                ts.extend(token_trees.into_iter());
                ts
            }
            Function::NAT_EXP(x) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize())));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).exp
                token_trees.push(TokenTree::Ident(Ident::new("exp", Span::call_site())));
                // (...).exp()
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::new())));
                ts.extend(token_trees.into_iter());
                ts
            }
            Function::ADD(x, y) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize())));
                // (...) + 
                token_trees.push(TokenTree::Punct(Punct::new('+', Spacing::Alone)));
                // (...) + (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, y.tokenize())));
                ts.extend(token_trees.into_iter());
                ts
            }
            Function::MULTIPLY(x, y) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize())));
                // (...) + 
                token_trees.push(TokenTree::Punct(Punct::new('*', Spacing::Alone)));
                // (...) + (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, y.tokenize())));
                ts.extend(token_trees.into_iter());
                ts
            }
            Function::SIN(x) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize())));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).sin
                token_trees.push(TokenTree::Ident(Ident::new("sin", Span::call_site())));
                // (...).sin()
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::new())));
                ts.extend(token_trees.into_iter());
                ts
            }
            Function::COS(x) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize())));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).sin
                token_trees.push(TokenTree::Ident(Ident::new("cos", Span::call_site())));
                // (...).sin()
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::new())));
                ts.extend(token_trees.into_iter());
                ts
            }
            Function::POWER(x, y) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize())));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).powf
                token_trees.push(TokenTree::Ident(Ident::new("powf", Span::call_site())));
                // (...).powf(1.0)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::from(TokenTree::Literal(Literal::f64_suffixed(*y))))));
                ts.extend(token_trees.into_iter());
                ts
            }
            Function::LOG(x) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize())));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).ln
                token_trees.push(TokenTree::Ident(Ident::new("ln", Span::call_site())));
                // (...).ln()
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::new())));
                ts.extend(token_trees.into_iter());
                ts
            }
        }
    }

    fn from_token_stream(input: &[TokenTree], current_idx: &mut usize) -> Self {
        let mut current_function = Function::CONSTANT(0.0);
        let mut is_negative = false;
        while *current_idx < input.len() {
            let tt = &input[*current_idx];
            *current_idx += 1;
            match tt {
                TokenTree::Ident(ident) => {
                    match string_to_argument(&ident.to_string()) {
                        Some(x) => {
                            current_function = Function::ARGUMENT(x);
                        }
                        None => {}
                    }
                }
                TokenTree::Literal(literal) => {
                    current_function = Function::CONSTANT(literal.to_string().parse().unwrap_or(0.0) * if is_negative {-1.0} else {1.0});
                    is_negative = false;

                }
                TokenTree::Punct(punct) => {
                    match punct.as_char() {
                        '+' => {
                            current_function = Function::ADD(Box::new(current_function), Box::new(Function::from_token_stream(input, current_idx)));
                        }
                        // Calling a function
                        '.' => {
                            let function_ident = &input[*current_idx];
                            *current_idx += 1;
                            match function_ident {
                                TokenTree::Ident(ident) => {
                                    match ident.to_string().as_str() {
                                        "ln" => {
                                            current_function = Function::LOG(Box::new(current_function));
                                        }
                                        "sin" => {
                                            current_function = Function::SIN(Box::new(current_function));
                                        }
                                        "cos" => {
                                            current_function = Function::COS(Box::new(current_function));
                                        }
                                        "exp" => {
                                            current_function = Function::NAT_EXP(Box::new(current_function));
                                        }
                                        _ => {}
                                    }
                                }
                                _ => {}
                            }
                        }
                        '*' => {
                            current_function = Function::MULTIPLY(Box::new(current_function), Box::new(Function::from_token_stream(input, current_idx)));
                        }
                        '/' => {
                            current_function = Function::MULTIPLY(Box::new(current_function), Box::new(Function::POWER(Box::new(Function::from_token_stream(input, current_idx)), -1.0)));
                        }
                        '-' => {
                            is_negative = true;
                        }
                        _ => {}
                    }
                }
                TokenTree::Group(group) => {
                    let new_input = group.stream().into_iter().collect::<Vec<TokenTree>>();
                    if new_input.len() == 0 {
                        continue;
                    }
                    current_function = Function::from_token_stream(&new_input, &mut 0);
                }
            }
        }
        current_function
    }
}

#[proc_macro]
pub fn derive(input: TokenStream) -> TokenStream {
    let token_trees = input.into_iter().collect::<Vec<TokenTree>>();
    // Assume four tts for function ident and comma, derivative variable and another comma
    let function = Function::from_token_stream(&token_trees.split_at(4).1, &mut 0);
    let mut result = TokenStream::new();
    let mut to_add = Vec::new();
    to_add.push(TokenStream::from(TokenTree::Ident(Ident::new("fn", Span::call_site()))));
    to_add.push(TokenStream::from(TokenTree::Ident(Ident::new(&token_trees[0].to_string(), Span::call_site()))));
    let mut args = TokenStream::new();
    let mut to_add_args = Vec::new();
    to_add_args.push(TokenTree::Ident(Ident::new("x", Span::call_site())));
    to_add_args.push(TokenTree::Punct(Punct::new(':', Spacing::Alone)));
    to_add_args.push(TokenTree::Ident(Ident::new("f64", Span::call_site())));
    to_add_args.push(TokenTree::Punct(Punct::new(',', Spacing::Alone)));
    to_add_args.push(TokenTree::Ident(Ident::new("y", Span::call_site())));
    to_add_args.push(TokenTree::Punct(Punct::new(':', Spacing::Alone)));
    to_add_args.push(TokenTree::Ident(Ident::new("f64", Span::call_site())));
    to_add_args.push(TokenTree::Punct(Punct::new(',', Spacing::Alone)));
    to_add_args.push(TokenTree::Ident(Ident::new("z", Span::call_site())));
    to_add_args.push(TokenTree::Punct(Punct::new(':', Spacing::Alone)));
    to_add_args.push(TokenTree::Ident(Ident::new("f64", Span::call_site())));
    args.extend(to_add_args.into_iter());
    to_add.push(TokenStream::from(TokenTree::Group(Group::new(Delimiter::Parenthesis, args))));
    to_add.push(TokenStream::from(TokenTree::Punct(Punct::new('-', Spacing::Joint))));
    to_add.push(TokenStream::from(TokenTree::Punct(Punct::new('>', Spacing::Joint))));
    to_add.push(TokenStream::from(TokenTree::Ident(Ident::new("f64", Span::call_site()))));
    let variable_to_diff = &token_trees[2];
    let variable_numeric;
    match variable_to_diff {
        TokenTree::Ident(ident) => {
            variable_numeric = string_to_argument(&ident.to_string()).unwrap_or(0);
        }
        _ => {
            panic!("Expecting identifier");
        }
    }
    to_add.push(TokenStream::from(TokenTree::Group(Group::new(Delimiter::Brace, function.backwards(variable_numeric).tokenize()))));
    result.extend(to_add.into_iter());
    result
}
