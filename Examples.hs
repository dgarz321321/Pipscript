module Main where

import Syntax
import Eval
import System.IO

{-
PipScript Example Program 1 (Raider Encounter):

QUEST "Raider Encounter" {
    SPECIAL health = 100;
    SPECIAL strength = 8;
    SAY "A raider approaches!";
    IF strength >= 7 {
        SAY "You defeated the raider!";
    } ELSE {
        SAY "The raider attacks!";
        SET health = health - 20;
    }
    CHOICE {
        "Search" -> {
            SAY "You found 25 caps!";
        }
        "Leave" -> {
            SAY "You walk away.";
        }
    }
}
-}

p1 :: Program
p1 = Program [ Quest "Raider Encounter"
    [ Special "health" 100
    , Special "strength" 8
    , Say "A raider approaches!"
    , IfElse (Compare
                 (Single (Variable "strength"))
                 GreaterEqual
                 (Single (Number 7)))
        [ Say "You defeated the raider!" ]
        [ Say "The raider attacks!"
        , Set "health" (Minus (Variable "health") (Single (Number 20)))
        ]
    , Choice
        [ Option "Search" [Say "You found 25 caps!"]
        , Option "Leave" [Say "You walk away."]
        ]
    ] ]

{-
PipScript Example Program 2 (Diamond City Market):

QUEST "Diamond City Market" {
    SPECIAL caps = 100;
    SAY "Welcome to the market!";
    CHOICE {
        "Buy Stimpak" -> {
            IF caps >= 50 {
                SET caps = caps - 50;
                SAY "You bought a Stimpak!";
            } ELSE {
                SAY "Not enough caps!";
            }
        }
        "Sell Junk" -> {
            SET caps = caps + 15;
            SAY "You earned 15 caps!";
        }
    }
}
-}

p2 :: Program
p2 = Program [ Quest "Diamond City Market"
    [ Special "caps" 100
    , Say "Welcome to the market!"
    , Choice
        [ Option "Buy Stimpak"
            [ IfElse (Compare
                         (Single (Variable "caps"))
                         GreaterEqual
                         (Single (Number 50)))
                [ Set "caps" (Minus (Variable "caps") (Single (Number 50)))
                , Say "You bought a Stimpak!"
                ]
                [ Say "Not enough caps!" ]
            ]
        , Option "Sell Junk"
            [ Set "caps" (Plus (Variable "caps") (Single (Number 15)))
            , Say "You earned 15 caps!"
            ]
        ]
    ] ]

{-
PipScript Example Program 3 (two quests, caps carry over):

QUEST "Scavenger Run" {
    SPECIAL caps = 10;
    CHOICE {
        "Search the ruins" -> {
            SET caps = caps + 50;
            SAY "You found 50 caps!";
        }
        "Head home" -> {
            SAY "You found nothing.";
        }
    }
}

QUEST "Doctor Visit" {
    IF caps >= 50 {
        SET caps = caps - 50;
        SAY "The doctor patches you up.";
    } ELSE {
        SAY "Come back with more caps.";
    }
}
-}

p3 :: Program
p3 = Program
    [ Quest "Scavenger Run"
        [ Special "caps" 10
        , Choice
            [ Option "Search the ruins"
                [ Set "caps" (Plus (Variable "caps") (Single (Number 50)))
                , Say "You found 50 caps!"
                ]
            , Option "Head home" [ Say "You found nothing." ]
            ]
        ]
    , Quest "Doctor Visit"
        [ IfElse (Compare
                     (Single (Variable "caps"))
                     GreaterEqual
                     (Single (Number 50)))
            [ Set "caps" (Minus (Variable "caps") (Single (Number 50)))
            , Say "The doctor patches you up."
            ]
            [ Say "Come back with more caps." ]
        ]
    ]

-- Print a program in PipScript syntax, then play it.
demo :: String -> Program -> IO ()
demo title program = do
    putStrLn ("===== " ++ title ++ " =====")
    printProgram program
    putStrLn ""
    putStrLn "----- Running -----"
    runProgram program
    putStrLn ""

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    demo "Program 1" p1
    demo "Program 2" p2
    demo "Program 3" p3
