### An overview of the changes respecting the original project

### Main.hs

Was mainly let the same, changed a little the way of printing the circuit. Parser was not changed, only changed that in tuples always it was structured (ctx,term) as appeared on a derivation.

### CreateDerivation.hs

I changed the program so now accepts any gate and in particular any arity, therefore in ``buildDerivationV`` and ``getGateType`` I made some changes so it accepts these modifications:

```hs
-- buildDerivationV before:
  TTensor t1 t2 tensorType ->   
    let t1Tree = buildDerivation prem t1
        t2Tree = buildDerivation prem t2
    in Node 
         { rootLabel = (prem, TV (TTensor t1 t2 tensorType) t, t)
         , subForest = [t1Tree, t2Tree] 
         }

-- buildDerivationV after:
  TTensor ts tensorType ->   
    Node 
      { rootLabel = (prem, TV (TTensor ts tensorType) t, t)
      , subForest = map (buildDerivation prem) ts
      }

-- getGateType before:
getGateType :: String -> Type
getGateType "CNOT" = 
  let qpair = TPair TQbit TQbit 
  in TFun qpair qpair                     -- (Q x Q) -> (Q x Q)
getGateType "M"      = TFun TQbit TBit
getGateType _      = TFun TQbit TQbit

-- getGateType after:
getGateType :: String -> [TypedTerm] -> Type -> Type
getGateType _ [arg] t = TFun (getTType arg) t
getGateType g args  _ = error ("getGateType: gate " ++ g ++ " with " ++ show (length args) ++ " arguments")
```

### TypeTree.hs

Here it's probably where most of the changes regarding accepting any gate with any arity are. Firstly when defining the data:

```hs
-- before:
data Type = TBit | TQbit | TFun Type Type | TPair Type Type
  deriving (Eq, Show)

-- after:
data Type = TBit | TQbit | TFun Type Type | TPair [Type]   
  deriving (Eq, Show)

-- before:
data Term 
  = App Term Term -- H(x) CNOT(x,y) 
  | Let Name Type Term Term -- let x = q1 in H(x)
  | Decomp Name Name Term Term  -- let <x,y> = t in t
  | If Term Term Term
  | New Int
  | Gate String [Term]          -- Per U(v1...vn) come H, X, CNOT
  | V Value
  deriving (Show)

-- after:
data Term 
  = App Term Term                       -- H(x) CNOT(x,y) 
  | Let Name Type Term Term             -- let x = q1 in H(x)
  | Decomp [Name] Term Term             -- let <x1,...,xn> = t in t
  | If Term Term Term
  | New Int
  | Gate Name [Term]                  -- U(v1...vn) such as H, X, CNOT
  | V Value
  deriving (Show)

-- before:
data Value
  = Var Name
  | Lambda Name Type Term
  | Tensor Term Term
  deriving (Show)

-- after:
data Value
  = Var Name
  | Lambda Name Type Term
  | Tensor [Term]                       
  deriving (Show)

-- before:
data TypedValue
  = TVar Name Type
  | TLambda Name Type TypedTerm Type  -- Lambda: arg, tipo_arg, corpo_tipizzato, tipo_totale
  | TTensor TypedTerm TypedTerm Type    -- Coppia di due termini tipizzati
  deriving (Show)

--after:
data TypedValue
  = TVar Name Type
  | TLambda Name Type TypedTerm Type    
  | TTensor [TypedTerm] Type            
  deriving (Show)

-- before:
data TypedTerm
  = TV TypedValue Type
  | TApp TypedTerm TypedTerm Type
  | TNew Int String Type
  | TGate String [TypedTerm] Type
  | TLet Name Type TypedTerm TypedTerm Type
  | TDecomp Name Name TypedTerm TypedTerm Type
  | TIf TypedTerm TypedTerm TypedTerm Type
  deriving (Show)

-- after:
data TypedTerm
  = TV TypedValue Type
  | TApp TypedTerm TypedTerm Type
  | TNew Int String Type
  | TGate String [TypedTerm] Type
  | TLet Name Type TypedTerm TypedTerm Type
  | TDecomp [Name] TypedTerm TypedTerm Type
  | TIf TypedTerm TypedTerm TypedTerm Type
  deriving (Show)
```

Secondly in the function ```annoateN```:

```hs
-- before:
        Tensor t1 t2 -> do
                    (tt1, ctx1) <- annotate ctx t1
                    (tt2, ctx2) <- annotate ctx1 t2
                    
                    let pairTy = TPair (getTType tt1) (getTType tt2)
                    
                    return (TV (TTensor tt1 tt2 pairTy) pairTy, ctx2)
-- after:
        Tensor ts -> do
            (ctxN, revTts, kN) <- foldM checkArg (ctx, [], k) ts
            let tts    = reverse revTts
                pairTy = TPair (map getTType tts)
            return (ctxN, TV (TTensor tts pairTy) pairTy, kN)

-- before:
    Gate name args -> do
        -- Funzione helper che processa la lista di argomenti
        (tArgs, ctxAfterArgs) <- annotateList ctx args
        let argTypes = map getTType tArgs
        -- Controlla se il gate esiste e che tipi restituisce
        retTy <- checkGate name argTypes 
        let finalArgs = case (name, tArgs) of
                ("CNOT", [arg1, arg2]) -> 
                    let pairTy = TPair (getTType arg1) (getTType arg2)
                    in [TV (TTensor arg1 arg2 pairTy) pairTy]
                _ -> tArgs
        return (TGate name finalArgs retTy, ctxAfterArgs)
-- after:
    Gate name args -> do
        (ctxAfterArgs, revArgs, k1) <- foldM checkArg (ctx, [], k) args
        -- reverse so it mantains order of appearence 
        let tArgs = reverse revArgs               
            argTypes = map getTType tArgs
        -- Checks whether the gate exists and which types it returns
        retTy <- checkGate name argTypes 
        -- A gate with several inputs takes them as one tuple
        let finalArgs = case tArgs of
                []  -> []
                [a] -> [a]
                _   -> [TV (TTensor tArgs (TPair argTypes)) (TPair argTypes)]
        return (ctxAfterArgs, TGate name finalArgs retTy, k1)

```
Also added the function:
```hs
checkArg :: (Context, [TypedTerm], Int) -> Term -> Either String (Context, [TypedTerm], Int)
checkArg (c, acc, n) t = do
    (c', tt, n') <- annotateN n c t
    return (c', tt : acc, n')
```
And instead of stating acceptable gates by their name, just checks the structure:
```hs
-- before:
checkGate :: String -> [Type] -> Either String Type
checkGate name args = case (name, args) of
    -- Gate a 1 Qubit
    ("H", [TQbit])    -> Right TQbit
    ("X", [TQbit])    -> Right TQbit
    ("Z", [TQbit])    -> Right TQbit
    ("T", [TQbit])    -> Right TQbit
    ("Y", [TQbit])    -> Right TQbit

    -- Gate a 2 Qubit (CNOT)
    ("CNOT", [TQbit, TQbit]) -> Right (TPair TQbit TQbit)

    -- Gate di Misura (trasforma Qbit in Bit classico)
    ("M", [TQbit])    -> Right TBit

    -- Errori comuni
    ("CNOT", _) -> Left "CNOT richiede esattamente due argomenti di tipo Qbit."
    (n, _)      -> Left $ "Gate sconosciuto o argomenti errati per: " ++ n

-- after:
checkGate :: String -> [Type] -> Either String Type
checkGate name args
    | any (/= TQbit) args =
        Left $ "Gate " ++ name ++ ": every argument must be a qbit, received " ++ show args
    | name == "M" = case args of
        [_] -> Right TBit
        _   -> Left $ "M measures exactly one qubit, received " ++ show (length args) ++ " arguments"
    | otherwise = Right (tupleOf args)
```

### Lexer.hs

No changes.

### CircuitGraph.hs

- Cleaned data and types

What is still the same:

```hs
data Polarity = P | N deriving (Show, Eq)

emptyAddress :: Address
emptyAddress = Map.empty
```

What changed:

```hs
-- before 
data Position = L | R deriving (Show, Eq)
-- after
data Position = L | R | C Int deriving (Show, Eq) -- C i = component i of a tuple (to determine the control bit)

-- before
data PosInSeq = Concl | Prem String Int deriving (Show,Eq) =>
-- after
data Formula = InConcl | InPrem Name 
  deriving (Eq)

-- before
data Label = Lab Int deriving (Show,Eq)  =>
-- after
newtype Label = Lab Int deriving (Show, Eq, Ord)

-- before
type Token = (Id, Label, Address) =>
-- after
data Token = Token
  { tokPos   :: Pos
  , tokLabel :: Label
  , tokAddr  :: Address
  } deriving (Show)

-- before
type TokenLabelList = [(Id, Label)] =>
-- after
type TokenLabelList = [(Pos, Label)]

-- before
type Id = (TypedTerm, Polarity, [Position], PosInSeq, [PosInPi]) =>
-- after
data Pos = Pos
  { posNode :: Zipper
  , posOcc  :: Occ
  } deriving (Eq, Show)

-- before
type Circuit = [CablePair] =>
-- after
type Circuit = [Gate]

-- before
type CablePair = (Cable, Int)
data Cable 
  = LabelH Label Label Id
  | LabelX Label Label Id
  | LabelY Label Label Id
  | LabelZ Label Label Id
  | LabelT Label Label Id
  | LabelM Label Label Id
  | LabelI Label Label
  | LabelCNOT Label Label Id 
  deriving (Show) =>
-- after
-- allowing generic gates
data Gate = Wire String Label Label | MultiGate String [Label] [Label] | Cond Label Circuit Circuit

  deriving (Show, Eq)

-- before
data Rule
  = TLAMBDA Name
  | TGATE String [TypedTerm]
  | TTENSOR
  | TVAR Name
  | TAPP
  | TDECOMP Name Name
  | TLET Name
  | TIF
  deriving (Show)
-- after
data Rule = TLAMBDA Name | TGATE String [TypedTerm] | TTENSOR | TVAR Name | TAPP
            | TDECOMP [Name] | TLET Name | TIF
  deriving (Show)
```

What was added:

```hs
instance Show Formula where
  show InConcl    = "Concl"
  show (InPrem x) = "Prem " ++ show x

data Occ = Occ
  { occFormula :: Formula
  , occPath    :: [Position]
  , occPol     :: Polarity
  } deriving (Eq, Show)

data ExtCircuit
  = Leaf Circuit
  | Branch Circuit Label ExtCircuit ExtCircuit
  deriving (Show)

-- Configuration C = (pi, M, E)
data Config = Config
  { cfgTokens    :: [Token]
  , cfgCircuit   :: ExtCircuit
  , cfgNextLabel :: Int
  , cfgAsyncIfs  :: [([Int], Label)]  
  , cfgParked    :: [Token]            -- tokens of the `new` axioms inside a branch, waiting for their if to fire
  } deriving (Show)
```

What was deleted:

```hs
data TransformedGate
  = SingleGate String Label Label   -- Es. H, X, Y, Z, T con (LabelIn, LabelOut)
  | FullCNOT Label Label Label Label -- (ControlIn, ControlOut, TargetIn, TargetOut)
  | GateI Label Label                -- Gate Identità
  deriving (Show, Eq)

type FinalCircuit = [TransformedGate]

type DATA = [Id]

data TokenState = TokenState
  { tokens   :: [Token]
  , lastLabel :: Int
  } deriving (Show)
```

- Changed the way of travelling the derivation tree

I no longer use DATA, instead I implemented in ``DerivationZipper.hs`` a Zipper with functions to move and access the zipper in order to travel the tree better.

For more information on the Zipper structure, I recommend the [HaskellWiki page for Zipper](https://wiki.haskell.org/index.php?title=Zipper).

- ``startMachine``

Now when recieving the **TypeDerivation** it turns it into a **Zipper** with the ``fromTree function``. ``findInitials`` and ``addTokens`` are the same.

- ``runMachine``

Still uses stopCond to check if a token has arrived to the conclusion with positive polarity, but instead of letting one token travel until finishing and then the other, advances one step per token (``stepToken``). Also now checks if a token is waiting on a Gate of arity>1 or if-then-else so it does not advance and stays waiting for the other one to arrive. In particular I created the function loop to do these checks:

```hs
runLoop :: (Pos -> Bool) -> [Token] -> Config -> Either String ([Token], Config)
runLoop stopCond = loop
  where
    waiting c t = stopCond (tokPos t) || isJust (inMultiGate t) || isJust (blockedAtIf c t)
    go (done, c) t
      | waiting c t = Right (done ++ [t], c)
      | otherwise = do
          (t', c') <- stepToken t c
          return (done ++ [t'], c')
    loop toks c
      | all (stopCond . tokPos) toks = Right (toks, c)
      | otherwise = do
          (toks1, c1) <- foldM go ([], c) toks
          (toks2, c2) <- fireAllGates toks1 c1
          (toks3, c3) <- fireAllSyncIfs toks2 c2
          if map tokPos toks3 == map tokPos toks -- not a deadlock! asynchronous rule
            then do
              fired <- fireAsyncIf toks3 c3
              case fired of
                Just (toks4, c4) -> loop toks4 c4
                Nothing          -> Left ("Term wrongly typed: tokens waiting at " ++ show
                                          [ showPos (tokPos t) | t <- toks3, not (stopCond (tokPos t)) ])
```

The loop ensures all tokens move one step at a time at their given turn and checking that if from one state to another nothing changes there might be a deadlock and the asyncrhonous rule should take place since for well typed terms there is no deadlock.

Also in every turn, I check if there are tokens waiting at a Gate of arity>1 or if-then-else so the Gate or if-then-else can be added to the circuit (if not, it continues without doing anything). 

- ``stepToken``

Applies the rule for that token accordingly, distinguishing between rules like application, tensor, descomposition, etc and being on a Gate axiom (in which the gate is applied, except if is a CNOT which is take cared apart).

- ``readyToken``

Checks for tokens waiting either on a Gate of arity>1 or an if-then-else. Used in ``fireAllGates`` and ``fireAllIfs`` with the particular functions to check in each case.

- ``fireAllGates``

Checks if there are tokens waiting on a Gate of arity>1 (``readyToken``) and if there are, it returns the position of these tokens in the token list in format (z, idx) where z is the zipper and idx the list of positions of the tokens waiting. Once having the positions, calls ``fireGate`` for these exact positions which calls applyRule for the gate, advances two positions at one time (for both tokens to continue travelling) and adds the gate to the circuit. Then it changes the toks list so the tokens just processed are updated and calls ``fireAllGates`` again to check weather there are more tokens waiting.

- ``fireAllSyncIfs``

Checks if there are tokens waiting on an if-then-else (``readyToken``), in particular in the then and else gates, since the if rule automatically fires the conditional gate. Same as with ``fireAllGates``, recieves the position of the tokens waiting in a list of positions and calls ``fireSyncIf``. ``fireSyncIf`` recieves the zipper and runs each branch of the if-then-else (then and else respectively) using ``runBranch`` that simply calls then same function we were using for making tokens travel ``runLoop``, for the specific sub-tree of each branch. Then the tokens in **else** are renamed so it matches the counter of the tokens in **then**. The same is done for the **else** circuit. Also there's a check once the tokens in **else** are renamed that they match the tokens in **then**. Lastly the conditional Gate is created with the bitToken already processed, the circuit-then and the renamed circuit-else. 

- ``fireAsyncIf``

Is called when no other tokens can move (deadlock). Checks that the tokens are waiting at if, similar to before, but not in the branches but in the guard. Also, there's a modification in configuration to keep track of the tokens who were executed under an asynchronous rule and also "parked" ones for the bits defined as "new" in branches:

```hs
-- Configuration C = (pi, M, E)
data Config = Config
  { cfgTokens    :: [Token]
  , cfgCircuit   :: ExtCircuit
  , cfgNextLabel :: Int
  , cfgAsyncIfs  :: [([Int], Label)]  
  , cfgParked    :: [Token]            -- tokens of the `new` axioms inside a branch, waiting for their if to fire
  } deriving (Show)
```
Then after checking that there are tokens waiting at an if for the asynchronous rule to function, we duplicate the pertinent tokens (the ones with the same address, therefore in the if we are looking for). We make a copy for each on every branch True or False. Also I had to fix an error regarding "new" qubits in branches. For example for the following term:

\q: qbit. if M(q) then H(new 0) else new 1

What happened before was that ```findInitials``` created the three tokens from the start: q, new 0 and new 1. All three started moving through the tree and when arriving to new 1, since the token had "no gate to cross" it is already at the conclusion. ``applyIf`` in this case returned nothing since the token was only to get there through ``runBranch``. So for the synchronous rule, this term would have gotten Cond b [] [] which is of course wrong. However the Asynchronous rule, every token is duplicayed, the new 0 token would get a copy for when M(q) = False.

With the changes, only q token starts and the if fires. When q is already waiting at the guard, the new 0 token is realeased and so is the new 1.
