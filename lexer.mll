(* File lexer.mll *)
{
 open Parser  
 exception No_such_symbol
 let line_count = ref 1
}

let digit = ['0'-'9']
let id = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9']*

rule lexer = parse
| digit+ as num  { NUM (int_of_string num) }
| "if"                    { IF }
| "else"                  { ELSE }
| "while"                 { WHILE }
| "do"                    { DO }
| "for"                   { FOR }
| "scan"                  { SCAN }
| "sprint"                { SPRINT }
| "iprint"                { IPRINT }
| "int"                   { INT }
| "return"                { RETURN }
| "type"                  { TYPE }
| "void"                  { VOID }
| "break"                 { BREAK }
| id as text              { ID text }
| '\"'[^'\"']*'\"' as str { STR str }
| '='                     { ASSIGN }
| "+="                    { PLUSASSIGN }
| "=="                    { EQ }
| "!="                    { NEQ }
| '>'                     { GT }
| '<'                     { LT }
| ">="                    { GE }
| "<="                    { LE }
| '+'                     { PLUS }
| "++"                    { POSTINC }
| '-'                     { MINUS }
| '*'                     { TIMES }
| '^'                     { POW }
| '/'                     { DIV }
| '%'                     { MOD }
| '{'                     { LB  }
| '}'                     { RB  }
| '['                     { LS }
| ']'                     { RS }
| '('                     { LP  }
| ')'                     { RP  }
| ','                     { COMMA }
| ';'                     { SEMI }
| ".."                    { DOTS }
| [' ' '\t']         { lexer lexbuf }(* eat up whitespace *) 
| '\n'                    { (incr line_count; lexer lexbuf) }
| "//"                    { comment lexbuf }
| eof                     { raise End_of_file }
| _                       { raise No_such_symbol }

and comment = parse
| '\n'           { (incr line_count; lexer lexbuf) }    (* 改行が来たらメインの lexer ルールに戻る *)
| eof            { raise End_of_file }               (* ファイル末尾なら終了 *)
| _              { comment lexbuf }