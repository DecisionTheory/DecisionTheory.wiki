```Haskell
class DT theory where
  type Model :: *
  action → outcome :: ???
  outcomes :: Model -> Action -> [Outcome]
  func :: Model - > a -> x
  probability :: Model -> Action -> History -> Outcome -> Probability
  

instance DT CDT where
   data Model = CausalGraph
   (→) = do1

instance DT EDT where
   data Model = BayesianNetwork
   (→) = cond

type Action = String
type Outcome = String
type Utility = Float
type History = [String]

type UtilityFunction = Outcome -> Utility

expectedUtility :: DT t => Model -> History -> UtilityFunction -> Action -> Utility
expectedUtility m h u a = sum (map p (outcomes m a))
   where p o = probability m a h o * u o

argmax :: (Action -> Utility) -> [Action] -> Action
argmax e = fst $ foldl1 max $ map (\a -> (a, e a))
  where max t1@(_,u1) t2@(_,u2) | u1 <= u2  = t1
                                | otherwise = t2

test = argmax f ["onebox", "twobox"]

Prelude> let argmax e as = fst $ foldl1 (\t1@(_,u1) t2@(_,u2) -> if u1 >= u2 then t1 else t2) (map (\a -> (a, e a)) as)
Prelude> argmax (\a -> if (a == "onebox") then 1000000 else 1000) ["onebox", "twobox"]
"onebox"


-- EDT
data Graph = ...

expected :: Graph -> Action -> Utility
expected g a = co

data Node = Distribution [(String,Float)]
          | Function (Graph -> String)

newcomb = [("predisposition",predisposition), ("accuracy", accuracy), ...]
  where action     = Distribution [("onebox", undefined), ("twobox", undefined)]
        accuracy   = Distribution [("accurate", 0.99), ("inaccurate", 0.01)]
        prediction = Function prediction_f
        prediction_f g | (find "predisposition" g) == "oneboxer" && (find "accuracy" g) == "accurate"   = "p1"
                       | (find "predisposition" g) == "twoboxer" && (find "accuracy" g) == "accurate"   = "p2"
                       | (find "predisposition" g) == "oneboxer" && (find "accuracy" g) == "inaccurate" = "p2"
                       | (find "predisposition" g) == "twoboxer" && (find "accuracy" g) == "inaccurate" = "p1"
        predisposition = Function predisposition_f
        predisposition_f g | (find "action" g) == "onebox" = "oneboxer"
                           | (find "action" g) == "twobox" = "twoboxer"
        box_b = Function box_b_f
        box_b_f g | (find "prediction" g) == "p1" = "full"
                  | (find "prediction" g) == "p2" = "empty"
        outcome = Function outcome_f
        outcome_f g | (find "action" g) == "onebox" && (find "box_b" g) == "full"  = "1f"
                    | (find "action" g) == "twobox" && (find "box_b" g) == "full"  = "2f"
                    | (find "action" g) == "onebox" && (find "box_b" g) == "empty" = "1e"
                    | (find "action" g) == "twobox" && (find "box_b" g) == "empty" = "2e"
        value   = Function value_f
        value_f g | (find "outcome" g) == "1f" = "1000000"
                  | (find "outcome" g) == "2f" = "1001000"
                  | (find "outcome" g) == "1e" = "0"
                  | (find "outcome" g) == "2e" = "1000"

data Found = ???

find :: String -> [(String, Node)] -> Found
find s [] = undefined
find s g@((s0,Function f):ns) | s == s0   = f g
                              | otherwise = find s ns
find s g@((s0,Distribution [(sA,_)]):ns) | s == s0   = sA
                                   s         | otherwise = find s ns

argmax (expected newcomb) "onebox" 

-- end EDT

cdtNewcomb :: CausalGraph

f = expectedUtility cdtNewcomb [] uf
  where uf "2f" = 1001000
        uf "1f" = 1000000
        uf "2e" = 1000
        uf "1e" = 0

f1 :: (a,b) -> c

f2 :: a -> b -> c


class Cardinal c where
  le :: c -> c -> Bool

class Cardinal i => Interval i where
  distance :: i -> i -> Float

class Interval o => Ordinal o where
  magnitude :: o -> Float


data NumericUtility = NU Float

instance Cardinal NumericUtility where
  le (NU a) (NU b) = a <= b

instance Interval NumericUtility where
  distance (NU a) (NU b) = a - b

instance Ordinal NumericUtility where
  magnitude (NU a) = a

f :: Cardinal c => c -> String

g :: Interval i => i -> i -> String
g i j = toString (distance i j)

```

@gusbicalho says:
> we were running into trouble with `find`
> I think we need to extend the type node to include the case where the node is set to a specific value.
> And we need to change the Function constructor to return a Distribution. (Either that, or we need a new kind of Graph with no non-deterministic nodes)
> ```Haskell
> data Node = Exactly String
>           | Distribution [(String,Float)]
>           | Function (Graph -> [(String,Float)])
> ```
> Then, what we need is a fn `withNode label g f` that does the following, depending on what the node labeled `label` is:
>   * if it is `Exactly v`, calls `f g v`
>   * if it is a Distribution, calls `f (replace g label (Exactly v)) v` for each possibility, and merges the results into a distribution
>   * if it is `Function h`, calls `withNode label (replace g label (Distribution (h g))) f
