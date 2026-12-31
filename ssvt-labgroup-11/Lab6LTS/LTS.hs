module LTS where
import Data.List

-- Types
type State = Integer
type Label = String
type LabeledTransition = (State, Label, State)
type Trace = [Label]
type LTS = ([State], [Label], [LabeledTransition], State)

-- Symbols
tau :: Label
tau = "tau"

delta :: Label
delta = "delta"

-- LTS's from Axini presentation
counterImpl :: LTS
counterImpl = ([1, 2, 3, 4], ["?coin", "!tea", "!coffee"], [(1, "?coin", 2), (2, "!tea", 3), (2, "!coffee", 4)], 1)
counterModel :: LTS
counterModel = ([1, 2, 3, 4, 5], ["?coin", "!tea", "!coffee"], [(1, "?coin", 2), (1, "?coin", 3), (2, "!tea", 4), (3, "!coffee", 5)], 1)

coffeeImpl1 :: LTS
coffeeImpl1 = createLTS [(1, "?coin", 2), (2, "!coffee", 3)]
coffeeModel1 :: LTS
coffeeModel1 = createLTS [(1, "?coin", 2), (2, "!tea", 3), (2, "!coffee", 4)]

coffeeModel2 :: LTS
coffeeModel2 = createLTS [(1, "?coin", 2), (2, "!coffee", 3)]
coffeeImpl2 :: LTS
coffeeImpl2 = createLTS [(1, "?coin", 2), (2, "!tea", 3), (2, "!coffee", 4)]

coffeeImpl3 :: LTS
coffeeImpl3 = createLTS [(1, "?coin", 2), (2, "!coffee", 3), (1, "?button", 2), (1, "?tea", 2)]
coffeeModel3 :: LTS
coffeeModel3 = createLTS [(1, "?coin", 2), (2, "!coffee", 3)]

coffeeImpl4 :: LTS
coffeeImpl4 = createLTS [(1, "?coin", 2), (2, "!coffee", 3)]
coffeeModel4 :: LTS
coffeeModel4 = createLTS [(1, "?button", 2), (2, "!tea", 3), (1, "?coin", 4), (4, "!coffee", 5)]

coffeeImpl5 :: LTS
coffeeImpl5 = createLTS [(1, "?coin", 2), (2, "!coffee", 3), (1, "?coin", 4)]
coffeeModel5 :: LTS
coffeeModel5 = createLTS [(1, "?coin", 2), (2, "!coffee", 3)]

coffeeImpl6 :: LTS
coffeeImpl6 = createLTS [(1, "?coin", 2), (1, "?coin", 3), (3, "!coffee", 4)]
coffeeModel6 :: LTS
coffeeModel6 = createLTS [(1, "?coin", 2), (2, tau, 3), (2, "!coffee", 3)]

-- LTS's from Tretmans paper
tretmanP :: LTS
tretmanP = createLTS [(0, "but", 1), (1, "liq", 2)]

tretmanQ :: LTS
tretmanQ = createLTS [(0, "but", 1), (1, "liq", 2), (1, "choc", 3)]

tretmanR :: LTS
tretmanR = createLTS [(0, "but", 1), (0, "but", 2), (1, "liq", 3), (2, "but", 4), (4, "choc", 5)]

tretmanU :: LTS
tretmanU = createLTS [(0, "but", 1), (1, "liq", 0), (1, "choc", 0)]

tretmanV :: LTS
tretmanV = createLTS [(0, "but", 1), (1, "liq", 0), (1, tau, 0)]

tretmanK1 :: LTS
tretmanK1 = createLTS [(0, "?but", 1), (1, "?but", 1), (1, "!liq", 2), (2, "?but", 2)]

tretmanK2 :: LTS
tretmanK2 = createLTS [(0, "?but", 1), (1, "?but", 1), (1, "!liq", 2), (2, "?but", 2), (1, "!choc", 3), (3, "?but", 3)]

tretmanK3 :: LTS
tretmanK3 = createLTS [(0, "?but", 1), (1, "?but", 1), (0, "?but", 2), (1, "!liq", 3), (2, "?but", 4), (4, "?but", 4), (4, "!choc", 5), (5, "?but", 5)]

tretmanI1 :: LTS
tretmanI1 = createLTS [(0, "?b", 0), (0, "?a", 1), (1, "?a", 1), (1, "?b", 1), (1, "!x", 2), (2, "?a", 2), (2, "?b", 2)]

tretmanI2 :: LTS
tretmanI2 = createLTS [(0, "?b", 0), (0, "?a", 1), (1, "?a", 1), (1, "?b", 1), (1, "!x", 2), (2, "?a", 2), (2, "?b", 2), (1, "!y", 3), (3, "?a", 3), (3, "?b", 3)]

tretmanI3 :: LTS
tretmanI3 = createLTS [(0, "?a", 1), (1, "?a", 1), (1, "?b", 1), (1, "!x", 2), (2, "?a", 2), (2, "?b", 2), (0, "?b", 3), (3, "?a", 3), (3, "?b", 3), (3, "!y", 4), (4, "?a", 4), (4, "?b", 4)]

tretmanI4 :: LTS
tretmanI4 = createLTS [(0, "?b", 0), (0, "?a", 1), (1, "?a", 1), (1, "?b", 1), (0, "?a", 2), (2, "?a", 2), (2, "?b", 2), (2, "!x", 3), (3, "?a", 3), (3, "?b", 3)]

tretmanS1 :: LTS
tretmanS1 = createLTS [(0, "?a", 1), (1, "!x", 2)]

tretmanS2 :: LTS
tretmanS2 = createLTS [(0, "?a", 1), (1, "!x", 2), (1, "!y", 3)]

tretmanS3 :: LTS
tretmanS3 = createLTS [(0, "?a", 1), (1, "!x", 2), (0, "?b", 3), (3, "!y", 4)]

tretmanS4 :: LTS
tretmanS4 = createLTS [(0, "?a", 1), (1, "!x", 2), (1, tau, 3)]

tretmanR1 :: LTS
tretmanR1 = createLTS [(0, "?but", 1), (1, "?but", 1), (0, "?but", 2), (1, "!liq", 3), (2, "?but", 4), (4, "?but", 4), (4, "!choc", 5), (5, "?but", 5), (4, "!lic", 6), (6, "?but", 6)]

tretmanR2 :: LTS
tretmanR2 = createLTS [(0, "?but", 1), (1, "?but", 1), (0, "?but", 2), (1, "!liq", 3), (2, "?but", 4), (4, "?but", 4), (4, "!choc", 5), (5, "?but", 5)]

-- Creates an LTS from a list of transitions. Assumes that this list describes all states and labels, and that the lowest numbered state is the initial state.
createLTS :: [LabeledTransition] -> LTS
createLTS transitions = (states, makeSet (map (\(_,label,_) -> label) transitions), makeSet transitions, head states)
      where states = makeSet (concatMap (\(from,_,to) -> [from, to]) transitions)

makeSet :: Ord a => [a] -> [a]
makeSet = sort . nub

-- Door implementations
doorImpl1 :: State -> Label -> (State, Label)
doorImpl1 0 "?close" = (1, "!closed")
doorImpl1 1 "?open" = (0, "!opened")
doorImpl1 1 "?lock" = (2, "!locked")
doorImpl1 2 "?unlock" = (1, "!unlocked")
doorImpl1 _ _ = error "Invalid command and/or state!"

doorImpl2 :: State -> Label -> (State, Label)
doorImpl2 0 "?close" = (1, "!opened")
doorImpl2 1 "?open" = (0, "!closed")
doorImpl2 1 "?lock" = (2, "!locked")
doorImpl2 2 "?unlock" = (1, "!unlocked")
doorImpl2 _ _ = error "Invalid command and/or state!"

doorImpl3 :: State -> Label -> (State, Label)
doorImpl3 0 "?close" = (1, "!closed")
doorImpl3 1 "?open" = (0, "!opened")
doorImpl3 1 "?lock" = (2, "!locked")
doorImpl3 2 "?unlock" = (2, "!unlocked")
doorImpl3 _ _ = error "Invalid command and/or state!"

doorImpl4 :: State -> Label -> (State, Label)
doorImpl4 0 "?close" = (1, "!closed")
doorImpl4 1 "?open" = (0, "!opened")
doorImpl4 1 "?unlock" = (2, "!locked")
doorImpl4 2 "?lock" = (1, "!unlocked")
doorImpl4 _ _ = error "Invalid command and/or state!"

doorImpl5 :: State -> Label -> (State, Label)
doorImpl5 0 "?close" = (1, "!closed")
doorImpl5 1 "?open" = (0, "!open")
doorImpl5 1 "?lock" = (2, "!locked")
doorImpl5 2 "?unlock" = (1, "!unlocked")
doorImpl5 _ _ = error "Invalid command and/or state!"

doorImpl6 :: State -> Label -> (State, Label)
doorImpl6 0 "?close" = (1, "!closed")
doorImpl6 1 "?open" = (3, "!opened")
doorImpl6 3 "?close" = (4, "!closed")
doorImpl6 4 "?open" = (5, "!opened")
doorImpl6 5 "?close" = (6, "!closed")
doorImpl6 6 "?open" = error "Door is stuck!"
doorImpl6 1 "?lock" = (2, "!locked")
doorImpl6 4 "?lock" = (2, "!locked")
doorImpl6 6 "?lock" = (2, "!locked")
doorImpl6 2 "?unlock" = (1, "!unlocked")
doorImpl6 _ _ = error "Invalid command and/or state!"

doorImpl7 :: State -> Label -> (State, Label)
doorImpl7 0 "?close" = (1, "!closed")
doorImpl7 1 "?open" = (0, "!opened")
doorImpl7 1 "?lock" = (2, "!locked")
doorImpl7 2 "?unlock" = (3, "!unlocked")
doorImpl7 4 "?close" = (5, "!closed")
doorImpl7 3 "?open" = (4, "!opened")
doorImpl7 3 "?lock" = (2, "!locked")
doorImpl7 5 "?open" = (0, "!opened")
doorImpl7 5 "?lock" = (6, "!locked")
doorImpl7 6 "?unlock" = error "Incorrect keycode!"
doorImpl7 _ _ = error "Invalid command and/or state!"

doorImpl8 :: State -> Label -> (State, Label)
doorImpl8 0 "?close" = (1, "!closed")
doorImpl8 1 "?open" = (0, "!opened")
doorImpl8 1 "?lock" = (2, "!locked")
doorImpl8 2 "?unlock" = (3, "!unlocked")
doorImpl8 4 "?close" = (5, "!closed")
doorImpl8 3 "?open" = (4, "!opened")
doorImpl8 3 "?lock" = (2, "!locked")
doorImpl8 5 "?open" = (6, "!opened")
doorImpl8 5 "?lock" = (2, "!locked")
doorImpl8 6 "?close" = (7, "!closed")
doorImpl8 7 "?lock" = (2, "!locked")
doorImpl8 7 "?close" = (2, "!closed")
doorImpl8 _ _ = error "Invalid command and/or state!"
