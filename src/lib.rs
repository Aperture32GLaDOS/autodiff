use std::collections::HashMap;

use proc_macro::{Delimiter, Group, Ident, Literal, Punct, Spacing, Span, TokenStream, TokenTree};

// Essentially an AST, but only with certain mathematical functions
#[derive(Clone, Debug)]
enum Function {
    Add(Box<Function>, Box<Function>),
    // function ^ y
    Power(Box<Function>, f64),
    // y ^ function
    Exp(Box<Function>, f64),
    // e ^ function
    NatExp(Box<Function>),
    Multiply(Box<Function>, Box<Function>),
    Sin(Box<Function>),
    Cos(Box<Function>),
    Log(Box<Function>),
    Argument(usize),
    Constant(f64)
}

impl Function {
    fn backwards(&self, argument_id: usize) -> Function {
        match self {
            Function::Constant(_constant) => Function::Constant(0.0),
            Function::Argument(arg) => {
                if *arg == argument_id {
                    Function::Constant(1.0)
                }
                else {
                    Function::Constant(0.0)
                }
            }
            Function::Add(x, y) => {
                Function::Add(Box::new(x.backwards(argument_id)), Box::new(y.backwards(argument_id)))
            }
            Function::Multiply(x, y) => {
                Function::Add(Box::new(Function::Multiply(Box::new(x.backwards(argument_id)), y.clone())), Box::new(Function::Multiply(x.clone(), Box::new(y.backwards(argument_id)))))
            }
            Function::Power(x, y) => {
                Function::Multiply(Box::new(Function::Constant(*y)), Box::new(Function::Multiply(Box::new(x.backwards(argument_id)), Box::new(Function::Power(x.clone(), y - 1.0)))))
            }
            Function::Exp(x, y) => {
                Function::Multiply(Box::new(Function::Multiply(Box::new(Function::Exp(x.clone(), *y)), Box::new(Function::Constant(y.ln())))), Box::new(x.backwards(argument_id)))
            }
            Function::NatExp(x) => {
                Function::Multiply(Box::new(Function::NatExp(x.clone())), Box::new(x.backwards(argument_id)))
            }
            Function::Sin(x) => {
                Function::Multiply(Box::new(Function::Cos(x.clone())), Box::new(x.backwards(argument_id)))
            }
            Function::Cos(x) => {
                Function::Multiply(Box::new(Function::Multiply(Box::new(Function::Sin(x.clone())), Box::new(x.backwards(argument_id)))), Box::new(Function::Constant(-1.0)))
            }
            Function::Log(x) => {
                Function::Multiply(Box::new(Function::Power(x.clone(), -1.0)), Box::new(x.backwards(argument_id)))
            }
        }
    }

    fn forwards(&self, arguments: &Vec<f64>) -> f64 {
        match self {
            Function::Constant(x) => *x,
            Function::Argument(x) => arguments[*x],
            Function::Exp(x, y) => y.powf(x.forwards(arguments)),
            Function::NatExp(x) => x.forwards(arguments).exp(),
            Function::Power(x, y) => x.forwards(arguments).powf(*y),
            Function::Multiply(x, y) => x.forwards(arguments) * y.forwards(arguments),
            Function::Log(x) => x.forwards(arguments).ln(),
            Function::Add(x, y) => x.forwards(arguments) + y.forwards(arguments),
            Function::Sin(x) => x.forwards(arguments).sin(),
            Function::Cos(x) => x.forwards(arguments).cos()
        }
    }

    fn tokenize(&self, variables_to_string: &Vec<String>) -> TokenStream {
        match self {
            Function::Constant(x) => {
                TokenStream::from(TokenTree::Literal(Literal::f64_suffixed(*x)))
            },
            Function::Argument(x) => {
                TokenStream::from(TokenTree::Ident(Ident::new(&variables_to_string[*x], Span::call_site())))
            },
            Function::Exp(x, y) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // 1.0_f64
                token_trees.push(TokenTree::Literal(Literal::f64_suffixed(*y)));
                // 1.0_f64.
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // 1.0_f64.powf
                token_trees.push(TokenTree::Ident(Ident::new("powf", Span::call_site())));
                // 1.0_f64.powf(...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize(variables_to_string))));
                ts.extend(token_trees);
                ts
            }
            Function::NatExp(x) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize(variables_to_string))));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).exp
                token_trees.push(TokenTree::Ident(Ident::new("exp", Span::call_site())));
                // (...).exp()
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::new())));
                ts.extend(token_trees);
                ts
            }
            Function::Add(x, y) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize(variables_to_string))));
                // (...) + 
                token_trees.push(TokenTree::Punct(Punct::new('+', Spacing::Alone)));
                // (...) + (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, y.tokenize(variables_to_string))));
                ts.extend(token_trees);
                ts
            }
            Function::Multiply(x, y) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize(variables_to_string))));
                // (...) + 
                token_trees.push(TokenTree::Punct(Punct::new('*', Spacing::Alone)));
                // (...) + (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, y.tokenize(variables_to_string))));
                ts.extend(token_trees);
                ts
            }
            Function::Sin(x) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize(variables_to_string))));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).sin
                token_trees.push(TokenTree::Ident(Ident::new("sin", Span::call_site())));
                // (...).sin()
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::new())));
                ts.extend(token_trees);
                ts
            }
            Function::Cos(x) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize(variables_to_string))));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).sin
                token_trees.push(TokenTree::Ident(Ident::new("cos", Span::call_site())));
                // (...).sin()
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::new())));
                ts.extend(token_trees);
                ts
            }
            Function::Power(x, y) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize(variables_to_string))));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).powf
                token_trees.push(TokenTree::Ident(Ident::new("powf", Span::call_site())));
                // (...).powf(1.0)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::from(TokenTree::Literal(Literal::f64_suffixed(*y))))));
                ts.extend(token_trees);
                ts
            }
            Function::Log(x) => {
                let mut ts = TokenStream::new();
                let mut token_trees: Vec<TokenTree> = Vec::new();
                // (...)
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, x.tokenize(variables_to_string))));
                // (...).
                token_trees.push(TokenTree::Punct(Punct::new('.', Spacing::Alone)));
                // (...).ln
                token_trees.push(TokenTree::Ident(Ident::new("ln", Span::call_site())));
                // (...).ln()
                token_trees.push(TokenTree::Group(Group::new(Delimiter::Parenthesis, TokenStream::new())));
                ts.extend(token_trees);
                ts
            }
        }
    }

    fn from_token_stream(input: &[TokenTree], current_idx: &mut usize, string_to_variables: &mut HashMap<String, usize>, variables_to_string: &mut Vec<String>) -> Self {
        let mut current_function = Function::Constant(0.0);
        let mut is_negative = false;
        while *current_idx < input.len() {
            let tt = &input[*current_idx];
            *current_idx += 1;
            match tt {
                TokenTree::Ident(ident) => {
                    match string_to_variables.get(&ident.to_string()) {
                        Some(x) => {
                            current_function = Function::Argument(*x);
                        }
                        None => {
                            string_to_variables.insert(ident.to_string(), variables_to_string.len());
                            current_function = Function::Argument(variables_to_string.len());
                            variables_to_string.push(ident.to_string());
                        }
                    }
                }
                TokenTree::Literal(literal) => {
                    current_function = Function::Constant(literal.to_string().parse().unwrap_or(0.0) * if is_negative {-1.0} else {1.0});
                    is_negative = false;

                }
                TokenTree::Punct(punct) => {
                    match punct.as_char() {
                        '+' => {
                            current_function = Function::Add(Box::new(current_function), Box::new(Function::from_token_stream(input, current_idx, string_to_variables, variables_to_string)));
                        }
                        // Calling a function
                        '.' => {
                            let function_ident = &input[*current_idx];
                            *current_idx += 1;
                            if let TokenTree::Ident(ident) = function_ident {
                                match ident.to_string().as_str() {
                                    "ln" => {
                                        current_function = Function::Log(Box::new(current_function));
                                    }
                                    "sin" => {
                                        current_function = Function::Sin(Box::new(current_function));
                                    }
                                    "cos" => {
                                        current_function = Function::Cos(Box::new(current_function));
                                    }
                                    "exp" => {
                                        current_function = Function::NatExp(Box::new(current_function));
                                    }
                                    _ => {}
                                }
                            }
                        }
                        '*' => {
                            current_function = Function::Multiply(Box::new(current_function), Box::new(Function::from_token_stream(input, current_idx, string_to_variables, variables_to_string)));
                        }
                        '/' => {
                            current_function = Function::Multiply(Box::new(current_function), Box::new(Function::Power(Box::new(Function::from_token_stream(input, current_idx, string_to_variables, variables_to_string)), -1.0)));
                        }
                        '-' => {
                            is_negative = true;
                        }
                        _ => {}
                    }
                }
                TokenTree::Group(group) => {
                    let new_input = group.stream().into_iter().collect::<Vec<TokenTree>>();
                    if new_input.is_empty() {
                        continue;
                    }
                    current_function = Function::from_token_stream(&new_input, &mut 0, string_to_variables, variables_to_string);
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
    let mut string_to_variables: HashMap<String, usize> = HashMap::new();
    let mut variables_to_string: Vec<String> = Vec::new();
    let function = Function::from_token_stream(token_trees.split_at(4).1, &mut 0, &mut string_to_variables, &mut variables_to_string);
    let mut result = TokenStream::new();
    let mut to_add = Vec::new();
    to_add.push(TokenStream::from(TokenTree::Ident(Ident::new("fn", Span::call_site()))));
    to_add.push(TokenStream::from(TokenTree::Ident(Ident::new(&token_trees[0].to_string(), Span::call_site()))));
    let mut args = TokenStream::new();
    let mut to_add_args = Vec::new();
    for variable in variables_to_string.iter() {
        to_add_args.push(TokenTree::Ident(Ident::new(variable, Span::call_site())));
        to_add_args.push(TokenTree::Punct(Punct::new(':', Spacing::Alone)));
        to_add_args.push(TokenTree::Ident(Ident::new("f64", Span::call_site())));
        to_add_args.push(TokenTree::Punct(Punct::new(',', Spacing::Alone)));
    }
    args.extend(to_add_args);
    to_add.push(TokenStream::from(TokenTree::Group(Group::new(Delimiter::Parenthesis, args))));
    to_add.push(TokenStream::from(TokenTree::Punct(Punct::new('-', Spacing::Joint))));
    to_add.push(TokenStream::from(TokenTree::Punct(Punct::new('>', Spacing::Joint))));
    to_add.push(TokenStream::from(TokenTree::Ident(Ident::new("f64", Span::call_site()))));
    let variable_to_diff = &token_trees[2];
    let variable_numeric;
    match variable_to_diff {
        TokenTree::Ident(ident) => {
            variable_numeric = *string_to_variables.get(&ident.to_string()).unwrap_or(&0);
        }
        _ => {
            panic!("Expecting identifier");
        }
    }
    to_add.push(TokenStream::from(TokenTree::Group(Group::new(Delimiter::Brace, function.backwards(variable_numeric).tokenize(&variables_to_string)))));
    result.extend(to_add);
    result
}
