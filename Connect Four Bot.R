# Initialize the board
# the board is a 6x7 matrix containing only integers 0, 1, or 2
#   0 means a field is not taken
#   1 means this is player 1s piece
#   2 means this is player 2s piece
# the board starts out empty (all 0s)
initialize_board <- function() {
  matrix(0, nrow = 6, ncol = 7)
}

# Display the board in the console
# Argument:
#   board: a 6x7 matrix containing integers 0, 1, 2
# Return:
#  The same board
display_board <- function(board) {
  # feel free to add a nice plot here
  # this is totally optional and you will receive no credit for it
  print(board)
}

# Drop a piece into a column
# this is a function with arguments:
#   board: a 6x7 matrix containing integers 0, 1, 2
#   column: an integer between 1 and 7, the column that a piece is dropped into
#   player: integer 1 or 2, the player that dropped the piece
# this function returns the board with correct piece (1 or 2) dropped down into
# the correct column all the way down to the correct row.
# Notice that the columns fills up from row 6, then row 5, ..., and are full when 
# row 1 contains a piece.
# Return: the updated board
drop_piece <- function(board, column, player) {
  if (!(column %in% 1:7)) stop("column needs to be between 1 and 7.")
  # start checking in row 6, then row 5, ..., until row 1
  for (row in nrow(board):1) {
    # if this slot is still available
    if (board[row, column] == 0) {
      # fill it with the appropriate piece (1 or 2)
      board[row, column] <- player
      # output the updated board
      return(board)
    }
  }
  # throw an error message if the column is full already
  stop("Column is full!")
}




# Check for win condition
# Does a player have four in a row on the board? Check in vertical, horizontal,
# diagonal up, and diagonal down directions.
# arguments:
#  board: a 6x7 matrix containing integers 0, 1, 2
#  player: integer 1 or 2, the player for which to check if they won
# Return: logical (TRUE or FALSE) does this player have 4 in a row on the board?
check_winner <- function(board, player) {
  for (r in 1:6) {
    for (c in 1:4) {
      if (all(board[r,c:(c+3)] == player)){
        return(TRUE)
      }
    }
  }
  for (c in 1:7){
    for (r in 1:3) {
      if (all(board[r:(r+3), c] == player)){
        return(TRUE)
      }
    }
  }
  for (r in 1:3) {
    for (c in 1:4) {
      if(all(diag(board[r:(r+3), c:(c+3)]) == player)) {
        return(TRUE)
      }
    }
  }
  
  for (r in 4:6){
    for (c in 1:4) {
      if(all(diag(board[r:(r-3), c:(c+3)]) == player)) {
        return(TRUE)
      }
    }
  }
  return(FALSE)
}




# Main game loop
# This function simulates a Connect Four game where a human player competes against an bot.
# Arguments:
#   player_1_human: Logical (TRUE/FALSE). If TRUE, the human player is Player 1.
#                   Otherwise, the bot is Player 1.
# Returns:
#   A list containing the winner of the game ("Human", "Bot", or "Draw!") and the
#   total number of turns played.
play_connect_four <- function(player_1_human = TRUE) {
  board <- initialize_board() # Initialize the empty game board
  player_1_turn <- TRUE # Track whose turn it is (Player 1 starts)
  winner <- "undecided" # Track the game status
  n_turns <- 0 # Count the number of turns
  
  # play until someone wins or the board is filled up resulting in a draw
  while (winner == "undecided") {
    display_board(board) # Display the current board state
    n_turns <- n_turns + 1 # Increment the turn counter
    
    # Determine the current player
    if ((player_1_human & n_turns %% 2 == 1) |
        (!player_1_human & n_turns %% 2 == 0)) {
      current_player <- "Human"
    } else {
      current_player <- "Bot"
    }
    # and what piece they are using
    if (player_1_turn) {
      piece <- 1
    } else {
      piece <- 2
    }
    if (current_player == "Human") {
      # human's turn
      cat("Your turn player ", piece, " ! Choose a column (1-7): ")
      column <- -1
      # make sure the human player selects a valid column
      while (column < 1 || column > 7 || board[1, column] != 0) {
        column <- as.integer(readline())
        if (column < 1 || column > 7 || board[1, column] != 0) {
          cat("Invalid column. Try again.\n")
        }
      }
      board <- drop_piece(board = board, column = column, player = piece)
      if (check_winner(board = board, player = piece)) {
        display_board(board)
        cat("Congratulations! You win!\n")
        winner <- "Human"
      }
    } else {
      # bot's turn
      cat("Bot (Player ", piece,") is thinking...\n")
      Sys.sleep(1)
      column <- bot_minimax(board)
      board <- drop_piece(board = board, column = column, player = piece)
      if (check_winner(board = board, player = piece)) {
        display_board(board)
        cat("Bot (Player ", piece,") wins! Better luck next time.\n")
        winner <- "Bot"
      }
    }
    
    # Check for draw
    if (!any(board == 0)) {
      display_board(board)
      cat("It's a draw!\n")
      winner <- "Draw!"
    }
    
    # Alternate turns
    player_1_turn <- !player_1_turn
  }
  
  # Return the game results
  list(winner = winner,
       n_turns = n_turns)
}



# Bot created by generative AI
bot_minimax <- function(board){
  
  ROWS <- 6
  COLS <- 7
  EMPTY <- 0
  DEPTH <- 5
  
  count1 <- sum(board == 1)
  count2 <- sum(board == 2)
  
  if(count1 == count2){
    BOT <- 1
    OPP <- 2
  }else{
    BOT <- 2
    OPP <- 1
  }
  
  valid_locations <- function(board){
    which(board[1,] == EMPTY)
  }
  
  get_row <- function(board,col){
    for(r in ROWS:1){
      if(board[r,col] == EMPTY) return(r)
    }
  }
  
  drop_piece <- function(board,row,col,piece){
    board[row,col] <- piece
    board
  }
  
  winning_move <- function(board,piece){
    
    for(c in 1:(COLS-3))
      for(r in 1:ROWS)
        if(all(board[r,c:(c+3)] == piece)) return(TRUE)
    
    for(c in 1:COLS)
      for(r in 1:(ROWS-3))
        if(all(board[r:(r+3),c] == piece)) return(TRUE)
    
    for(c in 1:(COLS-3))
      for(r in 1:(ROWS-3))
        if(all(diag(board[r:(r+3),c:(c+3)]) == piece)) return(TRUE)
    
    for(c in 1:(COLS-3))
      for(r in 4:ROWS)
        if(all(diag(board[r:(r-3),c:(c+3)]) == piece)) return(TRUE)
    
    FALSE
  }
  
  evaluate_window <- function(window,piece){
    
    score <- 0
    opp <- ifelse(piece==BOT,OPP,BOT)
    
    if(sum(window==piece)==4) score <- score+100
    if(sum(window==piece)==3 && sum(window==EMPTY)==1) score <- score+5
    if(sum(window==piece)==2 && sum(window==EMPTY)==2) score <- score+2
    
    if(sum(window==opp)==3 && sum(window==EMPTY)==1) score <- score-4
    
    score
  }
  
  score_position <- function(board,piece){
    
    score <- 0
    
    center <- board[,4]
    score <- score + sum(center==piece)*3
    
    for(r in 1:ROWS){
      row <- board[r,]
      for(c in 1:(COLS-3)){
        window <- row[c:(c+3)]
        score <- score + evaluate_window(window,piece)
      }
    }
    
    for(c in 1:COLS){
      col <- board[,c]
      for(r in 1:(ROWS-3)){
        window <- col[r:(r+3)]
        score <- score + evaluate_window(window,piece)
      }
    }
    
    for(r in 1:(ROWS-3))
      for(c in 1:(COLS-3)){
        window <- c(board[r,c],board[r+1,c+1],board[r+2,c+2],board[r+3,c+3])
        score <- score + evaluate_window(window,piece)
      }
    
    for(r in 4:ROWS)
      for(c in 1:(COLS-3)){
        window <- c(board[r,c],board[r-1,c+1],board[r-2,c+2],board[r-3,c+3])
        score <- score + evaluate_window(window,piece)
      }
    
    score
  }
  
  terminal <- function(board){
    winning_move(board,BOT) || winning_move(board,OPP) || length(valid_locations(board))==0
  }
  
  minimax <- function(board,depth,alpha,beta,maximizing){
    
    valid <- valid_locations(board)
    
    if(depth==0 || terminal(board)){
      
      if(winning_move(board,BOT)) return(list(NULL,1e9))
      if(winning_move(board,OPP)) return(list(NULL,-1e9))
      
      return(list(NULL,score_position(board,BOT)))
    }
    
    if(maximizing){
      
      value <- -Inf
      best_col <- sample(valid,1)
      
      for(col in valid){
        
        row <- get_row(board,col)
        temp <- board
        temp <- drop_piece(temp,row,col,BOT)
        
        new_score <- minimax(temp,depth-1,alpha,beta,FALSE)[[2]]
        
        if(new_score > value){
          value <- new_score
          best_col <- col
        }
        
        alpha <- max(alpha,value)
        if(alpha >= beta) break
      }
      
      return(list(best_col,value))
      
    }else{
      
      value <- Inf
      best_col <- sample(valid,1)
      
      for(col in valid){
        
        row <- get_row(board,col)
        temp <- board
        temp <- drop_piece(temp,row,col,OPP)
        
        new_score <- minimax(temp,depth-1,alpha,beta,TRUE)[[2]]
        
        if(new_score < value){
          value <- new_score
          best_col <- col
        }
        
        beta <- min(beta,value)
        if(alpha >= beta) break
      }
      
      return(list(best_col,value))
    }
  }
  
  result <- minimax(board,DEPTH,-Inf,Inf,TRUE)
  
  return(result[[1]])
  
}