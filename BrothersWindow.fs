// Оганесян Микаэл, вариант 9

// Один из пяти братьев разбил окно. Андрей сказал: 
// Это или Витя, или Толя. Витя сказал: Это сделал не я и не Юра. 
// Дима сказал: Нет, один из них сказал правду, а другой неправду. 
// Юра сказал: Нет, Дима ты не прав. Их отец, которому, конечно 
// можно доверять, уверен, что не менее трех братьев сказали правду. 
// Кто разбил окно?

type Brother = 
    | Andrey
    | Vitya
    | Tolya
    | Dima
    | Yura

let allBrothers = [Andrey; Vitya; Tolya; Dima; Yura]

// Высказывание Андрея
let andreyStatement (guilty: Brother) =
    guilty = Vitya || guilty = Tolya

// Высказывание Вити
let vityaStatement (guilty: Brother) =
    guilty <> Vitya && guilty <> Yura

// Высказывание Димы
let dimaStatement (guilty: Brother) =
    let andreyTruth = andreyStatement guilty
    let vityaTruth = vityaStatement guilty
    andreyTruth <> vityaTruth

// Высказывание Юры
let yuraStatement (guilty: Brother) =
    let dimaTruth = dimaStatement guilty
    not dimaTruth

// Подсчет кол-ва правд
let countTruthfulStatements (guilty: Brother) =
    let statements = [
        andreyStatement guilty
        vityaStatement guilty
        dimaStatement guilty
        yuraStatement guilty
    ]
    statements |> List.filter id |> List.length


let solve () =
    let candidates = 
        allBrothers
        |> List.map (fun guilty ->
            let truthfulCount = countTruthfulStatements guilty
            printfn "%A: %d правдивых" guilty truthfulCount
            (guilty, truthfulCount))
    
    printfn "Фильтрация >= 3 правдивых"
    let solutions = candidates |> List.filter (fun (_, count) -> count >= 3)
    printfn "Итого: %d" (List.length solutions)
    solutions

let printResult (guilty: Brother) =
    let andreyTruth = andreyStatement guilty
    let vityaTruth = vityaStatement guilty
    let dimaTruth = dimaStatement guilty
    let yuraTruth = yuraStatement guilty
    let truthfulCount = countTruthfulStatements guilty
    
    printfn ""
    printfn "Ответ: окно разбил %A" guilty
    printfn ""
    printfn "Проверка высказываний:"
    printfn "Андрей: %s" (if andreyTruth then "правда" else "ложь")
    printfn "Витя: %s" (if vityaTruth then "правда" else "ложь")
    printfn "Дима: %s" (if dimaTruth then "правда" else "ложь")
    printfn "Юра: %s" (if yuraTruth then "правда" else "ложь")
    printfn ""

[<EntryPoint>]
let main argv =
    let solutions = solve ()
    
    match solutions with
    | [] -> 
        printfn "Решение не найдено"
        1
    | [(guilty, count)] ->
        printResult guilty
        0
    | _ ->
        printfn "Нашлось несколько решений"
        solutions |> List.iter (fun (g, c) -> printfn "  %A (%d правдивых)" g c)
        1
