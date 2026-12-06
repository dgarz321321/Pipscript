# PipScript

A Fallout-inspired programming language designed for creating text-based RPG quests and scenarios.

## 1. Language Design and Motivation

### What is the purpose of your language?

The purpose of PipScript is to create quests and scenarios for a command-line-style Fallout RPG game.

### What domain or types of problems is it designed for?

PipScript is designed for game development, specifically text-based RPGs. It allows programmers to create quests, character interactions, dialogue, and different outcomes based on player decisions.

### Why did you choose this particular design?

I chose this design because Fallout is something that interests me, and I wanted to work on a project that I enjoy. I also wanted to create something that helps programmers make fun games without having to write complicated code.

### What are the main features and constructs supported by your language?

PipScript will support the following features:

- **QUEST:** Defines a quest or scenario. A program can have one or more.
- **SPECIAL:** Creates variables such as health, strength, or caps.
- **SAY:** Displays dialogue or messages.
- **SET:** Updates variables during a quest.
- **IF / ELSE:** Allows different outcomes based on conditions.
- **CHOICE:** Allows players to make decisions that affect the quest.

## 2. Changes from Mid-Semester Feedback

A program can now contain more than one quest. Quests run from top to bottom, and variables carry over, so caps earned in one quest can be spent in a later one. A program still needs at least one quest.

## 3. Evaluation Rules

- `SPECIAL` creates a variable, or resets it if it already exists.
- `SET` and expressions require the variable to exist already; otherwise the program stops with an error.
- Expressions are evaluated left to right.
- `CHOICE` asks the player to type an option number and asks again on invalid input.

## 4. How to Run

```
runghc Examples.hs
```
