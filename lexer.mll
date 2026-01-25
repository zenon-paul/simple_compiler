(* File lexer.mll *)
{
 open Parser  
 exception No_such_symbol
 let line_count = ref 1
 let last_lexeme = ref ""
}

let digit = ['0'-'9']
let id = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9']*

rule lexer = parse
| digit+ as num  { NUM (int_of_string num) }
| "if"                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            IF }
| "else"                  { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            ELSE }
| "while"                 { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            WHILE }
| "do"                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            DO }
| "for"                   { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            FOR }
| "scan"                  { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            SCAN }
| "sprint"                { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            SPRINT }
| "iprint"                { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            IPRINT }
| "int"                   { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            INT }
| "return"                { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            RETURN }
| "type"                  { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            TYPE }
| "void"                  { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            VOID }
| "break"                 { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            BREAK }
| id as text              { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            ID text }
| '\"'[^'\"']*'\"' as str { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            STR str }
| '='                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            ASSIGN }
| "+="                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            PLUSASSIGN }
| "=="                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            EQ }
| "!="                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            NEQ }
| '>'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            GT }
| '<'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            LT }
| ">="                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            GE }
| "<="                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            LE }
| '+'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            PLUS }
| "++"                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            POSTINC }
| '-'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            MINUS }
| '*'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            TIMES }
| '^'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            POW }
| '/'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            DIV }
| '%'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            MOD }
| '{'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            LB  }
| '}'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            RB }
| '['                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            LS }
| ']'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            RS }
| '('                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            LP }
| ')'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            RP }
| ','                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            COMMA }
| ';'                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            SEMI }
| ".."                    { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            DOTS }
| [' ' '\t']         { lexer lexbuf }(* eat up whitespace *) 
| '\n'                    { (incr line_count; lexer lexbuf) }
| "//"                    { comment lexbuf }
| eof                     { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            raise End_of_file }
| _                       { 
                            last_lexeme := Lexing.lexeme lexbuf;
                            raise No_such_symbol }

and comment = parse
| '\n'           { (incr line_count; lexer lexbuf) }    (* 改行が来たらメインの lexer ルールに戻る *)
| eof            { raise End_of_file }               (* ファイル末尾なら終了 *)
| _              { comment lexbuf }