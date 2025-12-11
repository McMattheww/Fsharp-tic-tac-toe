// For more information see https://aka.ms/fsharp-console-apps
open System
let rng = Random()

let rec print_board board i =
    match board with
    |[] -> Console.WriteLine("")
    | head :: rest ->
        if i < 2 then Console.Write($" \"{head}\" "); print_board rest (i + 1);

        else Console.WriteLine($" \"{head}\" "); print_board rest 0;


let rec player_turn board =
    Console.WriteLine("Player turn. Select space 1-9")
    let input = Console.ReadLine()
    match Int32.TryParse(input) with
    | true, num ->
        if List.item (num-1) board = 'X' || List.item (num-1) board = 'O' then
            Console.WriteLine($"Space {num} already occupied"); player_turn board
        else 
            List.mapi (fun index value -> if (num-1) = index then 'X' else value) board
            

    | _ -> Console.WriteLine("Try again"); player_turn board

let rec computer_turn board =
    let selection = rng.Next(0, 8)
    if List.item selection board = 'X' || List.item selection board = 'O' then computer_turn board
    else List.mapi (fun index value -> if selection = index then 'O' else value) board


let check_victory_player board =
    (List.item 0 board) = 'X' && (List.item 1 board) = 'X' && (List.item 2 board) = 'X' ||
    (List.item 3 board) = 'X' && (List.item 4 board) = 'X' && (List.item 5 board) = 'X' ||
    (List.item 6 board) = 'X' && (List.item 7 board) = 'X' && (List.item 8 board) = 'X' ||
    (List.item 0 board) = 'X' && (List.item 3 board) = 'X' && (List.item 6 board) = 'X' ||
    (List.item 1 board) = 'X' && (List.item 4 board) = 'X' && (List.item 7 board) = 'X' ||
    (List.item 2 board) = 'X' && (List.item 5 board) = 'X' && (List.item 8 board) = 'X' ||
    (List.item 0 board) = 'X' && (List.item 4 board) = 'X' && (List.item 8 board) = 'X' ||
    (List.item 2 board) = 'X' && (List.item 4 board) = 'X' && (List.item 6 board) = 'X'

let check_victory_computer board =
    (List.item 0 board) = 'O' && (List.item 1 board) = 'O' && (List.item 2 board) = 'O' ||
    (List.item 3 board) = 'O' && (List.item 4 board) = 'O' && (List.item 5 board) = 'O' ||
    (List.item 6 board) = 'O' && (List.item 7 board) = 'O' && (List.item 8 board) = 'O' ||
    (List.item 0 board) = 'O' && (List.item 3 board) = 'O' && (List.item 6 board) = 'O' ||
    (List.item 1 board) = 'O' && (List.item 4 board) = 'O' && (List.item 7 board) = 'O' ||
    (List.item 2 board) = 'O' && (List.item 5 board) = 'O' && (List.item 8 board) = 'O' ||
    (List.item 0 board) = 'O' && (List.item 4 board) = 'O' && (List.item 8 board) = 'O' ||
    (List.item 2 board) = 'O' && (List.item 4 board) = 'O' && (List.item 6 board) = 'O'

let check_tie board =
    List.isEmpty (List.filter (fun x -> x = ' ') board)


let rec play_game board =
    let newboard = (player_turn board)
    print_board newboard 0
    if check_victory_player newboard then
        Console.WriteLine("You win")
    elif check_tie newboard then
        Console.WriteLine("Tie")
    else
        Console.WriteLine("Computer Turn")
        let newboard2 = (computer_turn newboard)
        print_board newboard2 0
        if check_victory_computer newboard2 then
            Console.WriteLine("Computer wins")
        elif check_tie newboard2 then
            Console.WriteLine("Tie")
        else
            play_game newboard2
        
      
Console.WriteLine("Playing Tic-Tac-Toe")

let board: char list = [
    ' '; ' '; ' ';
    ' '; ' '; ' ';
    ' '; ' '; ' ';
]
print_board board 0

play_game board
