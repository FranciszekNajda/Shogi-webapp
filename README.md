# ul2025app84

## Proposal

## Play
Run the sbt --client start command at the project's root directory.
Open localhost:8080 on your browser.
Choose the Dobutsu Shogi app.
Insert your name and your opponent's name separated by a comma.
Share the link at the top of the page with your opponent (Make sure to be on the same network!)
Each one of you must choose a secret special card.
You can now play by clicking on your cards on the board and choosing one of the movement options.
When you capture a card it becomes availbe for you to use by selecting it from your hand.
You can also drop one of the captured cards or you special card (starting from the third turn for the special).
The goal is either to eat the opponent's lion or to reach the base line of your opponent with your lion.
you can promote a chick if it reaches the base line of your opponent into a chicken.
If your lion is in check you must make it safe.
Be mindful of your clock time as if it reachs 0 you lose.
You can play again by pressing the "New Game" button.

### User stories

As a player whose turn is to play, with my mouse I select the card I want to play.
As a player who selected a card to play, I can choose an available position with my mouse.
As a player who selected an available position with an opponent card on it, I want to eat the card.
As a player who ate opponent card, I want to see it in my not placed card.
As a player who made a move, I wait for my opponet to make a move.
As a player who put a chick in the opponent zone, I want it to become a chicken.
As a player who put a card from not placed cards, I want to put it on an empty spot.
As a player who played 3 times, I want to put my special card unknown for the opponent.
As a player who ate the opponent lion, I win the game.
As a player who put his lion in the opponent zone, I win the game.
As a player who reaching the end of the game, I want to know who won the game.

### Requirements

Cards should be displayed on a 3x4 game board.
A clock is initalized at 10mns for each player.
If a player's clock ends the player loose the game.
Clicking a card should show the moves available for this card.
Only one player at a time can make a move.
When a card is eaten, it should go to the opponent not placed cards.
A lion can move in all directions.
An elephant can move only in diagonale.
A girafe can move only front, back, left, and right.
A chick can only move forward.
A chicken can move in all direction except diagonal backwards.
At the 3rd round, a player can choose to place it special card.
The special card is a random card.
The opponent should not see a player special card.
Eating opponent lion makes a player win.
A player placing a lion in the opponent zone wins the game.
Once a player win the game, the game should stop.

### Roles

App logic: Mohamed Cherif Khellaf, Franciszek Tadeusz Najda
UI: Mehdi Anis Feddal, Ayoub Fechtane
Integration and testing: All team

### Mock-ups

![](mockups/app.png)