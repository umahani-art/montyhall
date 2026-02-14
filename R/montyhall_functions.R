#' Create a new Monty Hall Problem game
#'
#' `create_game()` generates a new game consisting of three doors:
#' two goats and one car in random positions.
#'
#' @return A character vector of length 3 indicating positions of goats and the car.
#' @examples
#' create_game()
#' @export
create_game <- function()
{
  a.game <- sample( x=c("goat","goat","car"), size=3, replace=FALSE )
  return( a.game )
}
#' Select a Door
#'
#' Randomly selects one of the three doors (1, 2, or 3).
#'
#' @return A single integer (1, 2, or 3) representing the contestant's first pick.
#' @examples
#' select_door()
#' @export
select_door <- function( )
{
  doors <- c(1,2,3)
  a.pick <- sample( doors, size=1 )
  return( a.pick )  # number between 1 and 3
}



#' Open a Goat Door
#'
#' Given the true game arrangement and the contestant's first pick, the host opens
#' one door that reveals a goat (and is not the contestant's door).
#'
#' @param game A character vector of length 3 containing exactly two "goat" and one "car".
#' @param a.pick An integer 1-3 indicating the contestant's initial door selection.
#' @return A single integer (1, 2, or 3) indicating which door the host opened.
#' @examples
#' g <- create_game()
#' p <- select_door()
#' open_goat_door(g, p)
#' @export
open_goat_door <- function( game, a.pick )
{
  doors <- c(1,2,3)

  # if contestant selected car, randomly select one of two goats
  if( game[ a.pick ] == "car" )
  {
    goat.doors <- doors[ game != "car" ]
    opened.door <- sample( goat.doors, size=1 )
  }

  # if contestant selected goat, host must open the other goat door
  if( game[ a.pick ] == "goat" )
  {
    opened.door <- doors[ game != "car" & doors != a.pick ]
  }

  return( opened.door ) # number between 1 and 3
}



#' Choose Final Door (Stay or Switch)
#'
#' Determines the contestant's final door choice after the host opens a goat door.
#' If `stay = TRUE` the contestant keeps the original door; if `stay = FALSE` they switch
#' to the only remaining unopened door.
#'
#' @param stay Logical. If TRUE, keep original door; if FALSE, switch.
#' @param opened.door Integer 1-3 for the door opened by the host.
#' @param a.pick Integer 1-3 for the contestant's original selection.
#' @return A single integer (1, 2, or 3) indicating the contestant's final pick.
#' @examples
#' g <- create_game()
#' p <- 1
#' o <- open_goat_door(g, p)
#' change_door(stay = TRUE, opened.door = o, a.pick = p)
#' change_door(stay = FALSE, opened.door = o, a.pick = p)
#' @export
change_door <- function( stay=T, opened.door, a.pick )
{
  doors <- c(1,2,3)

  if( stay )
  {
    final.pick <- a.pick
  }
  if( ! stay )
  {
    final.pick <- doors[ doors != opened.door & doors != a.pick ]
  }

  return( final.pick )  # number between 1 and 3
}



#' Determine Game Outcome
#'
#' Checks whether the contestant's final pick is the car (win) or a goat (lose).
#'
#' @param final.pick Integer 1-3 indicating the contestant's final door choice.
#' @param game A character vector of length 3 containing exactly two "goat" and one "car".
#' @return A character string: either "WIN" or "LOSE".
#' @examples
#' g <- c("goat","car","goat")
#' determine_winner(final.pick = 2, game = g)
#' determine_winner(final.pick = 1, game = g)
#' @export
determine_winner <- function( final.pick, game )
{
  if( game[ final.pick ] == "car" )
  {
    return( "WIN" )
  }
  if( game[ final.pick ] == "goat" )
  {
    return( "LOSE" )
  }
}



#' Play One Monty Hall Game
#'
#' Simulates a single Monty Hall game and returns outcomes for both strategies:
#' staying with the original pick and switching after the host reveals a goat.
#'
#' @return A data.frame with two rows (stay and switch) and their outcomes ("WIN"/"LOSE").
#' @examples
#' play_game()
#' @export
play_game <- function( )
{
  new.game <- create_game()
  first.pick <- select_door()
  opened.door <- open_goat_door( new.game, first.pick )

  final.pick.stay <- change_door( stay=T, opened.door, first.pick )
  final.pick.switch <- change_door( stay=F, opened.door, first.pick )

  outcome.stay <- determine_winner( final.pick.stay, new.game  )
  outcome.switch <- determine_winner( final.pick.switch, new.game )

  strategy <- c("stay","switch")
  outcome <- c(outcome.stay,outcome.switch)

  game.results <- data.frame( strategy, outcome, stringsAsFactors=F )
  return( game.results )
}

#' Select a Door
#' Play Many Monty Hall Games
#'
#' Repeats the Monty Hall simulation `n` times, returning a combined data.frame of outcomes.
#'
#' @param n Integer. Number of games to simulate.
#' @return A data.frame with 2*n rows and columns `strategy` and `outcome`.
#' @examples
#' results <- play_n_games(10)
#' head(results)
#' @export
play_n_games <- function( n=100 )
{
  results.list <- vector("list", length = n)

  for( i in seq_len(n) )
  {
    results.list[[ i ]] <- play_game()
  }

  results.df <- do.call(rbind, results.list)

  tab <- table(results.df$strategy, results.df$outcome)
  print(round(prop.table(tab, margin = 1), 2))

  return( results.df )
}
