{
}

%tokentype { Token }

%token
  ',' { TokComma }
  ';' { TokSemi }
  int { TokInt $$ }

%%

Embraced(o,s) :: { Int }
  : o s o { $2 }

Exp :: { Int }
  : int               { $1 }
  | Embraced(',', Exp) { $1 }
  | Embraced(';', Exp) { $1 }

{
data Token
  = TokComma
  | TokSemi
  | TokInt Int
  deriving (Show, Eq, Ord)
}
