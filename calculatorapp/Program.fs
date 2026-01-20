       
module CalculatorDomain =

    type Calculate = CalculatorInput * CalculatorState -> CalculatorState     
    and CalculatorState = //состояния калькулятора
        | ZeroState of ZeroStateData 
        | AccumulatorState of AccumulatorStateData 
        | AccumulatorWithDecimalState of AccumulatorStateData 
        | ComputedState of ComputedStateData 
        | ErrorState of ErrorStateData
    and CalculatorInput =  // виды значений которые может принимать калькулятор
        | Zero 
        | Digit of NonZeroDigit
        | DecimalSeparator
        | MathOp of CalculatorMathOp
        | Equals 
        | Clear
        | Percent
        | Square
        | SquareRoot
        | Reciprocal
        | Negate
    and ZeroStateData = 
        PendingOp option
    and AccumulatorStateData = 
        {digits:DigitAccumulator; pendingOp:PendingOp option}
    and ComputedStateData = 
        {displayNumber:Number; pendingOp:PendingOp option}
    and ErrorStateData = 
        MathOperationError
    and DigitAccumulator = string
    and PendingOp = (CalculatorMathOp * Number)
    and Number = float
    and NonZeroDigit= 
        | One | Two | Three | Four 
        | Five | Six | Seven | Eight | Nine
    and CalculatorMathOp = 
        | Add | Subtract | Multiply | Divide
    and MathOperationResult = 
        | Success of Number 
        | Failure of MathOperationError
    and MathOperationError = 
        | DivideByZero
        | NegativeSquareRoot
        | InvalidOperation


    type AccumulateNonZeroDigit = NonZeroDigit * DigitAccumulator -> DigitAccumulator 
    type AccumulateZero = DigitAccumulator -> DigitAccumulator 
    type AccumulateSeparator = DigitAccumulator -> DigitAccumulator 
    type DoMathOperation = CalculatorMathOp * Number * Number -> MathOperationResult 
    type GetNumberFromAccumulator = AccumulatorStateData -> Number
    type DoUnaryOperation = CalculatorInput * Number -> MathOperationResult


    type GetDisplayFromState = CalculatorState -> string
    type GetPendingOpFromState = CalculatorState -> string

    type CalculatorServices = {
        accumulateNonZeroDigit : AccumulateNonZeroDigit 
        accumulateZero : AccumulateZero 
        accumulateSeparator : AccumulateSeparator
        doMathOperation : DoMathOperation 
        doUnaryOperation : DoUnaryOperation
        getNumberFromAccumulator : GetNumberFromAccumulator 
        getDisplayFromState : GetDisplayFromState 
        getPendingOpFromState : GetPendingOpFromState 
        }

     
[<AutoOpen>]
module CommonComputationExpressions =
    
    type MaybeBuilder() =
        member this.Bind(x, f) = Option.bind f x
        member this.Return(x) = Some x
   
    let maybe = new MaybeBuilder()
    //парсинг операций
        
module CalculatorImplementation =
    open CalculatorDomain


    let ifNone defaultValue input = 
        defaultArg input defaultValue 
    //получения числа с помощью сервиса
    let accumulateNonZeroDigit services digit accumulatorData =
        let digits = accumulatorData.digits
        let newDigits = services.accumulateNonZeroDigit (digit,digits)
        let newAccumulatorData = {accumulatorData with digits=newDigits}
        newAccumulatorData
    //получение нового числа если был 0
    let accumulateZero services accumulatorData =
        let digits = accumulatorData.digits
        let newDigits = services.accumulateZero digits
        let newAccumulatorData = {accumulatorData with digits=newDigits}
        newAccumulatorData
    //выделить число с плавающей точкой
    let accumulateSeparator services accumulatorData =
        let digits = accumulatorData.digits
        let newDigits = services.accumulateSeparator digits
        let newAccumulatorData = {accumulatorData with digits=newDigits}
        newAccumulatorData
    //состояние вычисления 
    let getComputationState services accumulatorStateData nextOp = 
        let getNewState displayNumber =
            let newPendingOp = 
                nextOp |> Option.map (fun op -> op,displayNumber )
            {displayNumber=displayNumber; pendingOp = newPendingOp }
            |> ComputedState
        //считываем текущее состояние есть число
        let currentNumber = 
            services.getNumberFromAccumulator accumulatorStateData 
        //считываем состояние число без операции
        let computeStateWithNoPendingOp = 
            getNewState currentNumber 

        maybe {
            let! (op,previousNumber) = accumulatorStateData.pendingOp //считываем число и операцию
            let result = services.doMathOperation(op,previousNumber,currentNumber)//применяем полученную операцию
            let newState =
                match result with
                | Success resultNumber ->
                    getNewState resultNumber  //если посчитали переходим в состояние число без операции
                | Failure error -> 
                    error |> ErrorState //если ошибка при рассчетах переходим в состояние ошибки
            return newState
            } |> ifNone computeStateWithNoPendingOp // если ничего то остаемся в состоянии число без операции

    let replacePendingOp (computedStateData:ComputedStateData) nextOp =  //замена текущей операции
        let newPending = maybe {
            let! existing,displayNumber  = computedStateData.pendingOp
            let! next = nextOp
            return next,displayNumber  
            }
        {computedStateData with pendingOp=newPending}
        |> ComputedState

    let handleUnaryOperation services input currentNumber = //унарная операция смены знака
        let result = services.doUnaryOperation(input, currentNumber)
        match result with
        | Success resultNumber ->
            {displayNumber=resultNumber; pendingOp=None} |> ComputedState
        | Failure error ->
            error |> ErrorState

    let handleZeroState services pendingOp input = //описания действий для состояния 0
        let accumulatorStateData = {digits=""; pendingOp=pendingOp}
        match input with
        | Zero -> 
            ZeroState pendingOp
        | Digit digit -> 
            accumulatorStateData 
            |> accumulateNonZeroDigit services digit 
            |> AccumulatorState
        | DecimalSeparator -> 
            accumulatorStateData 
            |> accumulateSeparator services 
            |> AccumulatorWithDecimalState
        | MathOp op -> 
            let nextOp = Some op
            let newState = getComputationState services accumulatorStateData nextOp 
            newState
        | Equals -> 
            let nextOp = None
            let newState = getComputationState services accumulatorStateData nextOp 
            newState
        | Clear -> 
            ZeroState None
        | Percent | Square | SquareRoot | Reciprocal | Negate ->
            handleUnaryOperation services input 0.0

    let handleAccumulatorState services stateData input = //описание действий для состояние действие
        match input with
        | Zero -> 
            stateData 
            |> accumulateZero services 
            |> AccumulatorState
        | Digit digit -> 
            stateData 
            |> accumulateNonZeroDigit services digit 
            |> AccumulatorState
        | DecimalSeparator -> 
            stateData 
            |> accumulateSeparator services 
            |> AccumulatorWithDecimalState
        | MathOp op -> 
            let nextOp = Some op
            let newState = getComputationState services stateData nextOp 
            newState
        | Equals -> 
            let nextOp = None
            let newState = getComputationState services stateData nextOp 
            newState
        | Clear -> 
            ZeroState None
        | Percent | Square | SquareRoot | Reciprocal | Negate ->
            let currentNumber = services.getNumberFromAccumulator stateData
            handleUnaryOperation services input currentNumber

    let handleAccumulatorWithDecimalState services stateData input = //описание действий для состояния числа с плавающей точкой
        match input with
        | Zero -> 
            stateData
            |> accumulateZero services 
            |> AccumulatorWithDecimalState
        | Digit digit -> 
            stateData
            |> accumulateNonZeroDigit services digit 
            |> AccumulatorWithDecimalState
        | DecimalSeparator -> 
            stateData 
            |> AccumulatorWithDecimalState
        | MathOp op -> 
            let nextOp = Some op
            let newState = getComputationState services stateData nextOp 
            newState
        | Equals -> 
            let nextOp = None
            let newState = getComputationState services stateData nextOp 
            newState
        | Clear -> 
            ZeroState None
        | Percent | Square | SquareRoot | Reciprocal | Negate ->
            let currentNumber = services.getNumberFromAccumulator stateData
            handleUnaryOperation services input currentNumber

    let handleComputedState services stateData input = //описывает действия для состояния вычисление
        let emptyAccumulatorStateData = {digits=""; pendingOp=stateData.pendingOp}
        match input with
        | Zero -> 
            ZeroState stateData.pendingOp
        | Digit digit -> 
            emptyAccumulatorStateData 
            |> accumulateNonZeroDigit services digit 
            |> AccumulatorState
        | DecimalSeparator -> 
            emptyAccumulatorStateData 
            |> accumulateSeparator services 
            |> AccumulatorWithDecimalState
        | MathOp op -> 
            let nextOp = Some op
            replacePendingOp stateData nextOp 
        | Equals -> 
            let nextOp = None
            replacePendingOp stateData nextOp 
        | Clear -> 
            ZeroState None
        | Percent | Square | SquareRoot | Reciprocal | Negate ->
            handleUnaryOperation services input stateData.displayNumber

    let handleErrorState stateData input = //действия для состояния ошибки
        match input with
        | Clear -> 
            ZeroState None
        | _ -> 
            ErrorState stateData
        
    let createCalculate (services:CalculatorServices) :Calculate = //сборка калькулятора
        let handleZeroState = handleZeroState services
        let handleAccumulator = handleAccumulatorState services
        let handleAccumulatorWithDecimal = handleAccumulatorWithDecimalState services
        let handleComputed = handleComputedState services
        let handleError = handleErrorState 

        fun (input,state) -> 
            match state with
            | ZeroState stateData-> 
                handleZeroState stateData input
            | AccumulatorState stateData -> 
                handleAccumulator stateData input
            | AccumulatorWithDecimalState stateData -> 
                handleAccumulatorWithDecimal stateData input
            | ComputedState stateData -> 
                handleComputed stateData input
            | ErrorState stateData -> 
                handleError stateData input

        
module CalculatorConfiguration =

    type Configuration = {
        decimalSeparator : string
        divideByZeroMsg : string
        negativeRootMsg : string
        maxDisplayLength: int
        }
        //задаем типы данных для ошибки и вывод значения
    let loadConfig() = {
        decimalSeparator = 
            System.Globalization.CultureInfo.CurrentCulture.NumberFormat.CurrencyDecimalSeparator
        divideByZeroMsg = "ERR-DIV0" 
        negativeRootMsg = "ERR-SQRT"
        maxDisplayLength = 15
        }
        
      
module CalculatorServices =
    open CalculatorDomain
    open CalculatorConfiguration

    let appendToAccumulator maxLen (accumulator:DigitAccumulator) appendCh = 
        if (accumulator.Length > maxLen) then
            accumulator
        else
            accumulator + appendCh

    let accumulateNonZeroDigit maxLen :AccumulateNonZeroDigit =  //парсим введенные числа из строки
        fun (digit, accumulator) ->
        let appendCh= 
            match digit with
            | One -> "1"
            | Two -> "2"
            | Three-> "3"
            | Four -> "4"
            | Five -> "5"
            | Six-> "6"
            | Seven-> "7"
            | Eight-> "8"
            | Nine-> "9"
        appendToAccumulator maxLen accumulator appendCh

    let accumulateZero maxLen :AccumulateZero =  //парсим введенные числа из строки
        fun accumulator ->
            appendToAccumulator maxLen accumulator "0"

    let accumulateSeparator maxLen :AccumulateSeparator =  //парсим плавающую точку
        fun accumulator ->
            let appendCh = 
                if accumulator = "" then "0." else "."
            appendToAccumulator maxLen accumulator appendCh

    let getNumberFromAccumulator :GetNumberFromAccumulator = //парсим значение вычиления
        fun accumulatorStateData ->
            let digits = accumulatorStateData.digits
            match System.Double.TryParse digits with
            | true, d -> d
            | false, _ -> 0.0

    let doMathOperation  :DoMathOperation = fun (op,f1,f2) -> //делаем вычисления
        match op with
        | Add -> Success (f1 + f2)
        | Subtract -> Success (f1 - f2)
        | Multiply -> Success (f1 * f2)
        | Divide -> 
            if f2 = 0.0 then
                Failure DivideByZero 
            else
                Success (f1 / f2)

    let doUnaryOperation :DoUnaryOperation = fun (input, number) -> //делаем унарные операции
        match input with
        | Percent -> Success (number / 100.0)
        | Square -> Success (number * number)
        | SquareRoot -> 
            if number < 0.0 then
                Failure NegativeSquareRoot
            else
                Success (sqrt number)
        | Reciprocal -> 
            if number = 0.0 then
                Failure DivideByZero
            else
                Success (1.0 / number)
        | Negate -> Success (-number)
        | _ -> Failure InvalidOperation

    let getDisplayFromState divideByZeroMsg negativeRootMsg :GetDisplayFromState = //создаем случаи ошибок
        
        let floatToString = sprintf "%g" 
        
        fun calculatorState ->
            match calculatorState with
            | ZeroState _ -> "0"
            | AccumulatorState stateData 
            | AccumulatorWithDecimalState stateData -> 
                stateData 
                |> getNumberFromAccumulator 
                |> floatToString 
            | ComputedState stateData -> 
                stateData.displayNumber
                 |> floatToString 
            | ErrorState stateData -> 
                match stateData with
                | DivideByZero -> divideByZeroMsg
                | NegativeSquareRoot -> negativeRootMsg
                | InvalidOperation -> "ERR-OP"

    let getPendingOpFromState :GetPendingOpFromState= //парсим строковые значения операций

        let opToString = function
            | Add -> "+" 
            | Subtract -> "-"
            | Multiply -> "*"  
            | Divide -> "/"

        let displayStringForPendingOp pendingOp =
            maybe {
                let! op, number = pendingOp 
                return sprintf "%g %s" number (opToString op)
                }
            |> defaultArg <| ""

        fun calculatorState ->
            match calculatorState with
            | ZeroState pendingOp -> 
                displayStringForPendingOp pendingOp 
            | AccumulatorState stateData 
            | AccumulatorWithDecimalState stateData -> 
                stateData.pendingOp 
                |> displayStringForPendingOp 
            | ComputedState stateData -> 
                stateData.pendingOp
                 |> displayStringForPendingOp 
            | ErrorState stateData -> 
                ""

    let createServices (config:Configuration) = { //присоединяем сущетсвующие сервисы
        accumulateNonZeroDigit = accumulateNonZeroDigit (config.maxDisplayLength)
        accumulateZero = accumulateZero (config.maxDisplayLength)
        accumulateSeparator = accumulateSeparator (config.maxDisplayLength)
        doMathOperation = doMathOperation
        doUnaryOperation = doUnaryOperation
        getNumberFromAccumulator = getNumberFromAccumulator 
        getDisplayFromState = getDisplayFromState (config.divideByZeroMsg) (config.negativeRootMsg)
        getPendingOpFromState = getPendingOpFromState
        }

        
module CalculatorUI =

    open System
    open System.Drawing
    open System.Windows.Forms
    open CalculatorDomain

    type CalculatorForm(initialState:CalculatorState, calculate:Calculate, getDisplay:GetDisplayFromState, getPendingOp:GetPendingOpFromState) as this = 
        inherit Form()

        // Modern color scheme
        let backgroundColor = Color.FromArgb(45, 45, 48)
        let displayBackgroundColor = Color.FromArgb(30, 30, 30)
        let displayForegroundColor = Color.White
        let numberButtonColor = Color.FromArgb(65, 65, 70)
        let numberButtonHoverColor = Color.FromArgb(85, 85, 90)
        let operationButtonColor = Color.FromArgb(0, 122, 204)
        let operationButtonHoverColor = Color.FromArgb(28, 151, 234)
        let specialButtonColor = Color.FromArgb(86, 156, 214)
        let specialButtonHoverColor = Color.FromArgb(104, 174, 234)

        // Constants
        let margin = 20
        let buttonDimension = 60
        let buttonPadding = 8
        let displayHeight = 80
        let doubleWidth = buttonDimension * 2 + buttonPadding

        let buttonSize = Size(buttonDimension, buttonDimension)
        let doubleWidthSize = Size(doubleWidth, buttonDimension)
        let decimalSeparator = System.Globalization.CultureInfo.CurrentCulture.NumberFormat.CurrencyDecimalSeparator

        let largeFont = new Font("Segoe UI", 16.f, FontStyle.Regular)
        let smallFont = new Font("Segoe UI", 10.f, FontStyle.Regular)
        let displayFont = new Font("Segoe UI", 24.f, FontStyle.Regular)

        // State
        let mutable state = initialState
        let mutable setDisplayedText = fun text -> ()
        let mutable setPendingOpText = fun text -> ()

        // Helper functions
        let getPos(row,col) = 
            let x = margin + (col * (buttonDimension + buttonPadding))
            let y = margin + displayHeight + (row * (buttonDimension + buttonPadding))
            Point(x,y)

        let handleInput input =
            let newState = calculate(input, state)
            state <- newState 
            setDisplayedText (getDisplay state)
            setPendingOpText (getPendingOp state)

        let createStyledButton text location size backColor =
            let button = new Button(Text=text, Size=size, Location=location, 
                                  BackColor=backColor, ForeColor=Color.White,
                                  FlatStyle=FlatStyle.Flat, Font=largeFont)
            button.FlatAppearance.BorderSize <- 0
            button.FlatAppearance.MouseOverBackColor <- 
                match backColor with
                | c when c = numberButtonColor -> numberButtonHoverColor
                | c when c = operationButtonColor -> operationButtonHoverColor
                | c when c = specialButtonColor -> specialButtonHoverColor
                | _ -> backColor
            button

        // Form setup
        do
            this.SetupForm()

        member this.SetupForm() = 
            this.Text <- "Modern Calculator"
            this.BackColor <- backgroundColor
            this.ForeColor <- Color.White
            this.FormBorderStyle <- FormBorderStyle.FixedDialog
            this.MaximizeBox <- false

            let clientSizeX = margin * 2 + (5 * buttonDimension) + (4 * buttonPadding)
            let clientSizeY = margin * 2 + displayHeight + (5 * (buttonDimension + buttonPadding))
            this.ClientSize <- Size(clientSizeX, clientSizeY)
            this.StartPosition <- FormStartPosition.CenterScreen

            // Enable keyboard input
            let keyPressHandler = new KeyPressEventHandler(fun obj e -> this.KeyPressHandler(e))
            this.KeyPress.AddHandler keyPressHandler 
            this.KeyPreview <- true

            this.CreateDisplay()
            this.CreateButtons()

        member this.CreateDisplay() = 
            let displayWidth = this.ClientSize.Width - margin * 2

            // Pending operation display
            let pendingOpLocation = Point(margin, margin)
            let pendingOpSize = Size(displayWidth, 25)
            let pendingOp = new Label(Text="", Size=pendingOpSize, Location=pendingOpLocation,
                                    TextAlign=ContentAlignment.MiddleRight, 
                                    BackColor=displayBackgroundColor,
                                    ForeColor=Color.LightGray,
                                    Font=smallFont)
            this.Controls.Add(pendingOp)

            setPendingOpText <- (fun text -> pendingOp.Text <- text)

            // Main display
            let displayLocation = Point(margin, margin + 25)
            let displaySize = Size(displayWidth, displayHeight - 25)
            let display = new Label(Text="0", Size=displaySize, Location=displayLocation,
                                  TextAlign=ContentAlignment.MiddleRight,
                                  BackColor=displayBackgroundColor,
                                  ForeColor=displayForegroundColor,
                                  Font=displayFont,
                                  BorderStyle=BorderStyle.FixedSingle)
            this.Controls.Add(display)

            setDisplayedText <- (fun text -> display.Text <- text)

        member this.CreateButtons() = 
            let addButton input (button:Button) =
                button.Click.Add(fun _ -> handleInput input)
                this.Controls.Add(button)

            // Row 1: Special operations
            let percentButton = createStyledButton "%" (getPos(0,0)) buttonSize specialButtonColor
            percentButton |> addButton Percent

            let squareButton = createStyledButton "x²" (getPos(0,1)) buttonSize specialButtonColor
            squareButton |> addButton Square

            let sqrtButton = createStyledButton "√" (getPos(0,2)) buttonSize specialButtonColor
            sqrtButton |> addButton SquareRoot

            let reciprocalButton = createStyledButton "1/x" (getPos(0,3)) buttonSize specialButtonColor
            reciprocalButton |> addButton Reciprocal

            let clearButton = createStyledButton "C" (getPos(0,4)) buttonSize operationButtonColor
            clearButton |> addButton Clear

            // Row 2: Numbers and basic operations
            let sevenButton = createStyledButton "7" (getPos(1,0)) buttonSize numberButtonColor
            sevenButton |> addButton (Digit Seven)

            let eightButton = createStyledButton "8" (getPos(1,1)) buttonSize numberButtonColor
            eightButton |> addButton (Digit Eight)

            let nineButton = createStyledButton "9" (getPos(1,2)) buttonSize numberButtonColor
            nineButton |> addButton (Digit Nine)

            let divideButton = createStyledButton "÷" (getPos(1,3)) buttonSize operationButtonColor
            divideButton |> addButton (MathOp Divide)

            let negateButton = createStyledButton "±" (getPos(1,4)) buttonSize operationButtonColor
            negateButton |> addButton Negate

            // Row 3
            let fourButton = createStyledButton "4" (getPos(2,0)) buttonSize numberButtonColor
            fourButton |> addButton (Digit Four)

            let fiveButton = createStyledButton "5" (getPos(2,1)) buttonSize numberButtonColor
            fiveButton |> addButton (Digit Five)

            let sixButton = createStyledButton "6" (getPos(2,2)) buttonSize numberButtonColor
            sixButton |> addButton (Digit Six)

            let multiplyButton = createStyledButton "×" (getPos(2,3)) buttonSize operationButtonColor
            multiplyButton |> addButton (MathOp Multiply)

            // Row 4
            let oneButton = createStyledButton "1" (getPos(3,0)) buttonSize numberButtonColor
            oneButton |> addButton (Digit One)

            let twoButton = createStyledButton "2" (getPos(3,1)) buttonSize numberButtonColor
            twoButton |> addButton (Digit Two)

            let threeButton = createStyledButton "3" (getPos(3,2)) buttonSize numberButtonColor
            threeButton |> addButton (Digit Three)

            let subtractButton = createStyledButton "−" (getPos(3,3)) buttonSize operationButtonColor
            subtractButton |> addButton (MathOp Subtract)

            let equalsButton = createStyledButton "=" (getPos(3,4)) (Size(buttonDimension, buttonDimension * 2 + buttonPadding)) operationButtonColor
            equalsButton |> addButton Equals

            // Row 5
            let zeroButton = createStyledButton "0" (getPos(4,0)) doubleWidthSize numberButtonColor
            zeroButton |> addButton Zero

            let decimalButton = createStyledButton decimalSeparator (getPos(4,2)) buttonSize numberButtonColor
            decimalButton |> addButton DecimalSeparator

            let addButtonControl = createStyledButton "+" (getPos(4,3)) buttonSize operationButtonColor
            addButtonControl |> addButton (MathOp Add)

        member this.KeyPressHandler(e:KeyPressEventArgs) =
            match e.KeyChar with
            | '0' -> handleInput Zero
            | '1' -> handleInput (Digit One)
            | '2' -> handleInput (Digit Two)
            | '3' -> handleInput (Digit Three)
            | '4' -> handleInput (Digit Four)
            | '5' -> handleInput (Digit Five)
            | '6' -> handleInput (Digit Six)
            | '7' -> handleInput (Digit Seven)
            | '8' -> handleInput (Digit Eight)
            | '9' -> handleInput (Digit Nine)
            | '.' | ',' -> handleInput DecimalSeparator
            | '+' -> handleInput (MathOp Add)
            | '-' -> handleInput (MathOp Subtract)
            | '/' -> handleInput (MathOp Divide)
            | '*' -> handleInput (MathOp Multiply)
            | '=' | '\n' | '\r' -> handleInput Equals
            | 'C' | 'c' -> handleInput Clear
            | '%' -> handleInput Percent
            | 's' | 'S' -> handleInput Square
            | 'r' | 'R' -> handleInput SquareRoot
            | 'i' | 'I' -> handleInput Reciprocal
            | 'n' | 'N' -> handleInput Negate
            | _ -> ()       

open CalculatorDomain
open System

let config = CalculatorConfiguration.loadConfig()
let services = CalculatorServices.createServices config 
let initialState = ZeroState None
let calculate = CalculatorImplementation.createCalculate services

let form = new CalculatorUI.CalculatorForm(initialState, calculate, services.getDisplayFromState, services.getPendingOpFromState)
form.ShowDialog()