library(bslib)
library(shiny)

#Creating the Deck
suits <- c("Hearts", "Spades", "Clubs", "Diamonds")
ranks <- c("A", "2", "3", "4", "5", "6", "7", "8", "9", "10", "J", "Q", "K")

deck <- expand.grid(
  Suit = suits,
  Rank = ranks
)

deck$Color <- ifelse(
  deck$Suit %in% c("Hearts", "Diamonds"),
  "Red",
  "Black"
)

#Shuffle and Deal the cards

deal_cards <- function() {
  deck <- deck[sample(nrow(deck)),]
  tableau <- list()
  position <- 1
  
  for (i in 1:7) {
    tableau[[i]] <- deck[
      position:(position + i - 1),
    ]
    tableau[[i]]$FaceUp <- FALSE
    tableau[[i]]$FaceUp[nrow(tableau[[i]])] <- TRUE
    
    position <- position + i
  }
  stock <- deck [position:52, ]
  
  # Create four empty Foundation piles
  foundation <- lapply(suits, function(suit) {
    
    empty_pile <- deck[0, ]
    
    # Add the FaceUp column so cards can be stored correctly
    empty_pile$FaceUp <- logical(0)
    
    empty_pile
    
  })
  
  # Give each Foundation pile its suit name
  names(foundation) <- suits
  
  # Return all the piles for the new game
  list(
    Tableau = tableau,
    Stock = stock,
    Waste = data.frame(),
    Foundation = foundation
  )
}

#Board Design

ui <- fluidPage(
  
  titlePanel("Stan's Super Solitare"),
  
  tags$style(HTML("
    body {
      background-color: #00FFFF;
      color: black;
      }
                  
    .card {
  background-color: white;
  color: black;
  border: 2px solid black;
  border-radius: 8px;
  padding: 15px;
  margin: 5px;
  width: 65px;
  height: 90px;
  display: inline-block;
  text-align: center;
  font-size: 15px;
  cursor: pointer;
}

.card.selected {
  border: 4px solid yellow;
  background-color: lightyellow;
}
 ")),
  
  h3("This is Stan's Super Solitare!"),
  
  actionButton("new_game", "New Game"),
  
  br(), br(),
  
  fluidRow(
    
    column(
      4,
      h4("Stock Pile"),
      uiOutput("stock_display")
    ),
    
    column(
      4,
      h4("Waste Pile"),
      uiOutput("waste_display")
    ),
    
    column(
      4,
      h4("Foundation"),
      uiOutput("foundation_display")
    )
    
  ),
  
  hr(),
  
  h3("Stan's Seven Columns"),
  
  uiOutput("victory_screen"),
  
  uiOutput("game_board")
)

#Server Output


server <- function(input, output, session) {
  
  game <- reactiveVal(NULL)
  
  selected_card <- reactiveVal(NULL)
  
  
  # Track whether the player has won
  player_won <- reactiveVal(FALSE)
  
  
  # Start a new game
  observeEvent(input$new_game, {
    
    game(deal_cards())
    selected_card(NULL)
    
    
    # Display the victory screen
    output$victory_screen <- renderUI({
      
      if (player_won()) {
        
        div(
          style = "
        background-color: gold;
        color: black;
        padding: 30px;
        text-align: center;
        border: 4px solid black;
        border-radius: 15px;
        margin: 20px;
      ",
          
          h1("YOU WON!"),
          
          h2("Congratulations!"),
          
          h3("You completed Stan's Super Solitaire!"),
          
          p("All 52 cards have made it to the Foundation!"),
          
          actionButton(
            "new_game",
            "Play Again!",
            class = "btn-success"
          )
          
        )
        
      } else {
        
        NULL
        
      }
      
    })
    
    
    # Reset the victory tracker
    player_won(FALSE)
    
  })
  
  # Display the game board
  output$game_board <- renderUI({
    
    req(game())
    
    board <- game()$Tableau
    selected <- selected_card()
    
    fluidRow(
      
      lapply(1:7, function(i) {
        
        column(
          width = 12/7,
          
          h4(paste("Column", i)),
          
          if (nrow(board[[i]]) == 0) {
            
            actionButton(
              paste0("empty_", i),
              "Empty",
              class = "card"
            )
            
          } else {
            
            lapply(1:nrow(board[[i]]), function(j) {
              
              card <- board[[i]][j, ]
              
              is_selected <- !is.null(selected) &&
                selected$column == i &&
                selected$row == j
              
              if (card$FaceUp) {
                
                tags$button(
                  id = paste0("card_", i, "_", j),
                  type = "button",
                  class = if (is_selected) {
                    "card selected action-button"
                  } else {
                    "card action-button"
                  },
                  paste(card$Rank, card$Suit)
                )
                
              } else {
                
                div(
                  class = "card",
                  if (card$FaceUp) {
                    paste(card$Rank, card$Suit)
                  } else {
                    "?"
                  }
                )
                
              }
              
            })
            
          }
          
        )
        
      })
      
    )
    
  })
  
  # Display Stock Pile
  output$stock_display <- renderUI({
    
    req(game())
    
    actionButton(
      "draw_card",
      "Draw Card",
      class = "card"
    )
    
  })
  
  
  # Draw cards from Stock to Waste
  observeEvent(input$draw_card, {
    
    current <- game()
    
    if (is.null(current)) return()
    
    if (nrow(current$Stock) > 0) {
      
      # Take the first card from Stock
      new_card <- current$Stock[1, ]
      
      # Remove it from Stock
      current$Stock <- current$Stock[-1, , drop = FALSE]
      
      # Add it to Waste
      current$Waste <- rbind(
        current$Waste,
        new_card
      )
      
      # Update the game
      game(current)
      
      # Clear any previously selected card
      selected_card(NULL)
      
    } else if (nrow(current$Waste) > 0) {
      
      # Move Waste cards back into Stock
      current$Stock <- current$Waste[
        nrow(current$Waste):1,
        ,
        drop = FALSE
      ]
      
      # Empty the Waste pile
      current$Waste <- current$Waste[0, , drop = FALSE]
      
      # Update the game
      game(current)
      
      # Clear any previously selected card
      selected_card(NULL)
      
      showNotification("Stock pile recycled!")
      
    } else {
      
      showNotification("There are no cards left to recycle!")
      
    }
    
  }, ignoreInit = TRUE)
  
  
  # Display clickable Waste Pile
  output$waste_display <- renderUI({
    
    req(game())
    
    waste <- game()$Waste
    
    if (nrow(waste) == 0) {
      
      h4("Empty")
      
    } else {
      
      last_card <- waste[nrow(waste), ]
      
      actionButton(
        "waste_card",
        paste(last_card$Rank, last_card$Suit),
        class = "card"
      )
      
    }
    
  })
  
  # Display the four Foundation piles
  output$foundation_display <- renderUI({
    
    req(game())
    
    foundations <- game()$Foundation
    
    fluidRow(
      
      lapply(names(foundations), function(suit) {
        
        pile <- foundations[[suit]]
        
        column(
          width = 3,
          
          h4(suit),
          
          if (nrow(pile) == 0) {
            
            actionButton(
              inputId = paste0("foundation_", suit),
              label = "Empty",
              class = "card"
            )
            
          } else {
            
            last_card <- pile[nrow(pile), ]
            
            actionButton(
              inputId = paste0("foundation_", suit),
              label = paste(last_card$Rank, last_card$Suit),
              class = "card"
            )
            
          }
          
        )
        
      })
      
    )
    
  })
  
  # Move cards into Foundation piles
  for (s in suits) {
    
    local({
      
      suit_name <- s
      
      observeEvent(input[[paste0("foundation_", suit_name)]], {
        
        current <- game()
        
        if (is.null(current)) return()
        
        source <- selected_card()
        
        if (is.null(source)) {
          showNotification("Select a card first!")
          return()
        }
        
        board <- current$Tableau
        foundations <- current$Foundation
        
        
        # Get the selected card
        if (source$column == 0) {
          
          moving_card <- current$Waste[source$row, ]
          
        } else {
          
          # Only the top card of a Tableau column
          # can move to the Foundation
          if (source$row != nrow(board[[source$column]])) {
            
            showNotification(
              "Only the top card of a column can move to the Foundation."
            )
            
            return()
            
          }
          
          moving_card <- board[[source$column]][source$row, ]
          
        }
        
        
        # Make sure the moving card has a FaceUp column
        if (!"FaceUp" %in% names(moving_card)) {
          
          moving_card$FaceUp <- TRUE
          
        }
        
        
        # Check whether the card can move to the Foundation
        pile <- foundations[[suit_name]]
        
        can_move_to_foundation <- FALSE
        
        if (moving_card$Suit == suit_name) {
          
          if (nrow(pile) == 0) {
            
            # Empty piles only accept Aces
            can_move_to_foundation <- moving_card$Rank == "A"
            
          } else {
            
            # Get the last card in the Foundation pile
            top_card <- pile[nrow(pile), ]
            
            # Check whether the selected card is exactly one rank higher
            can_move_to_foundation <-
              match(moving_card$Rank, ranks) ==
              match(top_card$Rank, ranks) + 1
            
          }
          
        }       # Only move the card if the rules allow it
        if (can_move_to_foundation) {
          
          # Remove the card from its original location
          if (source$column == 0) {
            
            current$Waste <- current$Waste[-source$row, , drop = FALSE]
            
          } else {
            
            board[[source$column]] <-
              board[[source$column]][-source$row, , drop = FALSE]
            
            # Flip over the newly exposed card
            if (nrow(board[[source$column]]) > 0) {
              
              last_row <- nrow(board[[source$column]])
              
              board[[source$column]]$FaceUp[last_row] <- TRUE
              
            }
            
          }
          
          # Add the Ace to the Foundation pile
          foundations[[suit_name]] <-
            rbind(pile, moving_card)
          
          # Save the updated game
          current$Tableau <- board
          current$Foundation <- foundations
          
          
          game(current)
          
          selected_card(NULL)
          
          showNotification("Card moved to Foundation!")
          
          # Check whether the player has won
          
          if (check_for_win(current)) {
            
            player_won(TRUE)
            
            showNotification(
              "Congratulations! You won!",
              type = "message"
            )
            
          }
          
          
          
        } else {
          
          showNotification(
            "That card cannot be moved to this Foundation pile."
          )
          
        }
        
      }, ignoreInit = TRUE)
      
    })
    
  }
  
  
  # Listen for clicks on cards
  for (i in 1:7) {
    
    for (j in 1:52) {
      
      local({
        
        col <- i
        row <- j
        
        card_id <- paste0("card_", col, "_", row)
        
        observeEvent(input[[card_id]], {
          
          current <- game()
          
          if (is.null(current)) return()
          
          board <- current$Tableau
          
          if (nrow(board[[col]]) < row) return()
          
          if (!board[[col]]$FaceUp[row]) return()
          
          # Select a card
          if (is.null(selected_card())) {
            
            selected_card(list(
              column = col,
              row = row
            ))
            
          } else {
            
            source <- selected_card()
            
            # Clicking the same card deselects it
            if (source$column == col &&
                source$row == row) {
              
              selected_card(NULL)
              
              # Clicking another card in the same column
              # selects that card instead
            } else if (source$column == col) {
              
              selected_card(list(
                column = col,
                row = row
              ))
              
            } else {
              
              # Destination must be the top card
              if (row != nrow(board[[col]])) {
                
                showNotification(
                  "Select the top card of the destination column."
                )
                
                return()
                
              }
              
              # Get the moving cards
              if (source$column == 0) {
                
                # Waste contains only one moving card
                moving_cards <- current$Waste[
                  source$row, ,
                  drop = FALSE
                ]
                
              } else {
                
                # Get the selected card and everything below it
                moving_cards <- board[[source$column]][
                  source$row:nrow(board[[source$column]]),
                  ,
                  drop = FALSE
                ]
                
              }
              
              # Make sure every moving card has a FaceUp column
              if (!"FaceUp" %in% names(moving_cards)) {
                
                moving_cards$FaceUp <- TRUE
                
              }
              
              
              # Check whether the moving sequence is valid
              valid_sequence <- TRUE
              
              if (nrow(moving_cards) > 1) {
                
                for (k in 1:(nrow(moving_cards) - 1)) {
                  
                  if (!can_move(
                    moving_cards[k + 1, ],
                    moving_cards[k, ]
                  )) {
                    
                    valid_sequence <- FALSE
                    
                  }
                  
                }
                
              }
              
              if (!valid_sequence) {
                
                showNotification(
                  "These cards do not form a valid sequence!"
                )
                
                selected_card(NULL)
                
                return()
                
              }
              
              # Get the destination card
              destination <- board[[col]][
                nrow(board[[col]]), ]
              
              # Check whether the sequence can be placed here
              if (can_move(moving_cards[1, ], destination)) {
                
                # Remove cards from their original location
                if (source$column == 0) {
                  
                  current$Waste <- current$Waste[
                    -source$row, ,
                    drop = FALSE
                  ]
                  
                } else {
                  
                  if (source$row == 1) {
                    
                    board[[source$column]] <-
                      board[[source$column]][
                        0, ,
                        drop = FALSE
                      ]
                    
                  } else {
                    
                    board[[source$column]] <-
                      board[[source$column]][
                        1:(source$row - 1),
                        ,
                        drop = FALSE
                      ]
                    
                  }
                  
                  # Flip the newly uncovered card
                  if (nrow(board[[source$column]]) > 0) {
                    
                    last_row <- nrow(board[[source$column]])
                    
                    board[[source$column]]$FaceUp[last_row] <- TRUE
                    
                  }
                  
                }
                
                # Move the entire sequence
                board[[col]] <- rbind(
                  board[[col]],
                  moving_cards
                )
                
                # Update the game
                current$Tableau <- board
                
                game(current)
                
                selected_card(NULL)
                
                showNotification("Great move!")
                
              } else {
                
                showNotification(
                  "Sorry! That move is not allowed."
                )
                
              }
              
            }
            
          }
          
        }, ignoreInit = TRUE)
        
      })
      
    }
    
  }
  
  
  
  
  
  # Listen for clicks on empty columns
  for (i in 1:7) {
    
    local({
      
      col <- i
      
      empty_id <- paste0("empty_", col)
      
      observeEvent(input[[empty_id]], {
        
        current <- game()
        
        if (is.null(current)) return()
        
        source <- selected_card()
        
        if (is.null(source)) return()
        
        board <- current$Tableau
        
        # Make sure the destination is actually empty
        if (nrow(board[[col]]) > 0) return()
        
        # Get the moving cards
        if (source$column == 0) {
          
          # Waste contains only one moving card
          if (source$row > nrow(current$Waste)) return()
          
          moving_cards <- current$Waste[
            source$row, ,
            drop = FALSE
          ]
          
        } else {
          
          # Get the selected card and everything below it
          if (source$row > nrow(board[[source$column]])) return()
          
          moving_cards <- board[[source$column]][
            source$row:nrow(board[[source$column]]),
            ,
            drop = FALSE
          ]
          
        }
        
        
        # Make sure every moving card has a FaceUp column
        if (!"FaceUp" %in% names(moving_cards)) {
          
          moving_cards$FaceUp <- TRUE
          
        }
        
        
        # Check whether the sequence is valid
        valid_sequence <- TRUE
        
        if (nrow(moving_cards) > 1) {
          
          for (k in 1:(nrow(moving_cards) - 1)) {
            
            if (!can_move(
              moving_cards[k + 1, ],
              moving_cards[k, ]
            )) {
              
              valid_sequence <- FALSE
              
            }
            
          }
          
        }
        
        # The first card must be a King
        if (moving_cards$Rank[1] != "K") {
          
          showNotification(
            "Only a King can start a sequence in an empty column."
          )
          
          return()
          
        }
        
        # Reject invalid sequences
        if (!valid_sequence) {
          
          showNotification(
            "These cards do not form a valid sequence!"
          )
          
          return()
          
        }
        
        # Remove cards from their original location
        if (source$column == 0) {
          
          current$Waste <- current$Waste[
            -source$row, ,
            drop = FALSE
          ]
          
        } else {
          
          if (source$row == 1) {
            
            board[[source$column]] <-
              board[[source$column]][
                0, ,
                drop = FALSE
              ]
            
          } else {
            
            board[[source$column]] <-
              board[[source$column]][
                1:(source$row - 1),
                ,
                drop = FALSE
              ]
            
          }
          
          # Flip the newly uncovered card
          if (nrow(board[[source$column]]) > 0) {
            
            last_row <- nrow(board[[source$column]])
            
            board[[source$column]]$FaceUp[last_row] <- TRUE
            
          }
          
        }
        
        # Move the entire sequence into the empty column
        board[[col]] <- moving_cards
        
        # Update the game
        current$Tableau <- board
        
        game(current)
        
        selected_card(NULL)
        
        showNotification("Sequence moved successfully!")
        
      }, ignoreInit = TRUE)
      
    })
    
  }
  
  
  # Select the top Waste card
  observeEvent(input$waste_card, {
    
    current <- game()
    
    if (is.null(current)) return()
    
    if (nrow(current$Waste) > 0) {
      
      selected_card(list(
        column = 0,
        row = nrow(current$Waste)
      ))
      
    }
    
  })
  
}


# Check whether the player has won
check_for_win <- function(current_game) {
  
  total_foundation_cards <- sum(
    sapply(current_game$Foundation, nrow)
  )
  
  total_foundation_cards == 52
  
}


#Ability to move cards
can_move <- function(card1, card2) {
  
  opposite_colors <-
    card1$Color != card2$Color
  
  correct_rank <-
    match(card1$Rank, ranks) ==
    match(card2$Rank, ranks) - 1
  
  opposite_colors && correct_rank
  
}

shinyApp(ui = ui, server = server)