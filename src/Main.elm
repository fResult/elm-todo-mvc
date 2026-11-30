module Main exposing (main, unwords)

import Browser
import Browser.Dom as Dom
import Dict exposing (Dict)
import Html exposing (Html, a, button, div, footer, h1, input, node, p, section, text, ul)
import Html.Attributes exposing (class, href, id, placeholder, rel, style, target, value)
import Html.Attributes.Aria exposing (ariaLabel)
import Html.Events exposing (onClick, onInput)
import Html.Events.Extra exposing (onEnter)
import Process
import Task as ElmTask
import TaskItem exposing (Task, TaskId, createTaskFor, editInputIdFor, isTaskActive, isTaskCompleted, setEditing, setEditingFor, toRenderedTaskItemWithCheckbox, toggleStatus, toggleWhenNotEditing, updateTaskText)
import Time


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( init, Cmd.none )
        , view = view
        , update = update
        , subscriptions = \_ -> Sub.none
        }



--------------
--- MODELS ---
--------------


init : Model
init =
    let
        initialTasks =
            Dict.fromList
                [ ( "1794737613522", { id = "1794737613522", text = "Redesign Website", completed = False, editing = False } )
                , ( "1794737200701", { id = "1794737200701", text = "Do some nerdy stuff", completed = True, editing = False } )
                , ( "1794737890123", { id = "1794737890123", text = "Buy milk and coffee beans", completed = False, editing = False } )
                , ( "1794738123456", { id = "1794738123456", text = "Write unit tests for Elm architecture", completed = False, editing = False } )
                , ( "1794739567890", { id = "1794739567890", text = "Review pull requests", completed = True, editing = False } )
                ]
    in
    { todoText = ""
    , tasks = initialTasks
    , visibility = AllTasks
    }


type alias Model =
    { todoText : String
    , tasks : Dict TaskId Task
    , visibility : TaskVisibility
    }


type TaskVisibility
    = AllTasks
    | ActiveTasks
    | CompletedTasks


type Msg
    = TodoTextInputChanged String
    | TaskCreateRequested
    | TaskCreated Task
    | TimeReceivedForNewTask Time.Posix
    | TaskStatusToggled TaskId Bool
    | TaskTextClicked TaskId
    | TaskDelayedToggle TaskId
    | TaskEditing TaskId
    | TaskEdited TaskId String
    | TaskEditCancelled TaskId
    | TaskRemoved TaskId
    | AllTasksDisplayed
    | ActiveTasksDisplayed
    | CompletedTasksDisplayed
    | CompletedTasksRemoved
    | NoOp



-------------
--- VIEWS ---
-------------


view : Model -> Html Msg
view model =
    let
        displayedTasks =
            filterTasks model.visibility (Dict.values model.tasks)

        taskMsgConfig =
            { onStatusToggled = TaskStatusToggled
            , onTextClicked = TaskTextClicked
            , onEditing = TaskEditing
            , onEdited = TaskEdited
            , onEditCancelled = TaskEditCancelled
            , onRemoved = TaskRemoved
            }
    in
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "align-items" "center"
        , style "justify-content" "center"
        ]
        [ h1
            [ style "font-size" "80px"
            , style "font-weight" "200"
            , style "color" "#B83F45"
            , style "text-transform" "lowercase"
            ]
            [ text "Todos" ]
        , section
            [ style "min-width" "375px"
            , style "display" "flex"
            , style "flex-direction" "column"
            , style "align-items" "center"
            , style "gap" "8px"
            ]
            [ node "style" [] [ text ".todo-text--input::placeholder { font-style: italic }" ]
            , input
                [ id "todo-text"
                , class "todo-text--input"
                , placeholder "What need to be done?"
                , ariaLabel "Todo Text"
                , style "padding" "0 1rem"
                , style "width" "100%"
                , style "height" "65px"
                , style "font-size" "1.5rem"
                , onInput TodoTextInputChanged
                , onEnter TaskCreateRequested
                , value model.todoText
                ]
                []
            , ul
                [ style "list-style" "none"
                , style "padding" "0"
                , style "display" "flex"
                , style "flex-direction" "column"
                , style "gap" "4px"
                , style "width" "100%"
                ]
                (List.map (toRenderedTaskItemWithCheckbox taskMsgConfig) displayedTasks)
            , div
                [ class "todo-list--footer"
                , style "width" "100%"
                , style "display" "flex"
                , style "justify-content" "space-between"
                , style "align-items" "center"
                ]
                [ p [ style "margin" "0" ] [ text (Dict.values model.tasks |> activeTasks |> itemsLeftMessage) ]
                , div [ class "button-group", style "display" "flex", style "align-items" "center" ]
                    [ button [ onClick AllTasksDisplayed ] [ text "All" ]
                    , button [ onClick ActiveTasksDisplayed ] [ text "Active" ]
                    , button [ onClick CompletedTasksDisplayed ] [ text "Completed" ]
                    ]
                , button
                    [ onClick CompletedTasksRemoved, hideWhenAllTasksActiveFor model.tasks ]
                    [ text "Clear completed" ]
                ]
            ]
        , footer [ style "color" "#4d4d4d", style "text-align" "center", style "margin" "65px auto 0", style "font-size" "0.75rem" ]
            [ p []
                [ text "Double-click to edit a todo" ]
            , p []
                [ text "Created by ", a [ href "https://github.com/fResult", target "_blank", rel "noopener noreferer", style "color" "inherit" ] [ text "fResult" ] ]
            , p []
                [ text "Part of ", a [ href "https://todomvc.com", target "_blank", rel "noopener noreferer", style "color" "inherit" ] [ text "TodoMVC" ] ]
            ]
        ]


hideWhenAllTasksActiveFor : Dict TaskId Task -> Html.Attribute Msg
hideWhenAllTasksActiveFor tasks =
    style "visibility"
        (if allTasksActive tasks then
            "hidden"

         else
            "visible"
        )



--------------
--- UPDATE ---
--------------


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        TaskStatusToggled targetId isChecked ->
            ( { model | tasks = toggleTaskStatusFor targetId isChecked model.tasks }, Cmd.none )

        TaskTextClicked targetId ->
            ( model, scheduleToggleFor targetId )

        TaskDelayedToggle targetId ->
            ( { model | tasks = toggleTaskWhenNotEditingFor targetId model.tasks }, Cmd.none )

        TodoTextInputChanged newText ->
            ( { model | todoText = newText }, Cmd.none )

        TaskCreateRequested ->
            if hasText model.todoText then
                ( model, Time.now |> ElmTask.perform TimeReceivedForNewTask )

            else
                ( model, Cmd.none )

        TimeReceivedForNewTask currentTime ->
            update (TaskCreated (prepareTask model.todoText currentTime)) model

        TaskCreated task ->
            ( { model | tasks = addTask task model.tasks, todoText = "" }, Cmd.none )

        TaskRemoved targetId ->
            ( { model | tasks = discardTaskFor targetId model.tasks }, Cmd.none )

        TaskEditing targetId ->
            ( { model | tasks = startEditingTaskFor targetId model.tasks }
            , focusTaskEditInputFor targetId
            )

        TaskEdited targetId newText ->
            ( { model | tasks = editTaskFor targetId newText model.tasks }, Cmd.none )

        TaskEditCancelled targetId ->
            ( { model | tasks = cancelEditingTaskFor targetId model.tasks }, Cmd.none )

        AllTasksDisplayed ->
            ( { model | visibility = AllTasks }, Cmd.none )

        ActiveTasksDisplayed ->
            ( { model | visibility = ActiveTasks }, Cmd.none )

        CompletedTasksDisplayed ->
            ( { model | visibility = CompletedTasks }, Cmd.none )

        CompletedTasksRemoved ->
            ( { model | tasks = discardCompletedTasks model.tasks }, Cmd.none )

        NoOp ->
            ( model, Cmd.none )



----------------
--- HANDLERS ---
----------------


filterTasks : TaskVisibility -> List Task -> List Task
filterTasks visibility tasks =
    case visibility of
        AllTasks ->
            tasks

        ActiveTasks ->
            activeTasks tasks

        CompletedTasks ->
            List.filter isTaskCompleted tasks


activeTasks : List Task -> List Task
activeTasks tasks =
    List.filter isTaskActive tasks


discardTaskFor : TaskId -> Dict TaskId Task -> Dict TaskId Task
discardTaskFor =
    Dict.remove


discardCompletedTasks : Dict TaskId Task -> Dict TaskId Task
discardCompletedTasks tasks =
    Dict.filter (always isTaskActive) tasks


toggleTaskStatusFor : String -> Bool -> Dict TaskId Task -> Dict TaskId Task
toggleTaskStatusFor targetId isChecked tasks =
    Dict.update targetId (toggleStatus isChecked) tasks


prepareTask : String -> Time.Posix -> Task
prepareTask todoText =
    flip createTaskFor todoText << idFromTime


addTask : Task -> Dict TaskId Task -> Dict TaskId Task
addTask newTask tasks =
    Dict.insert newTask.id newTask tasks


itemsLeftMessage : List Task -> String
itemsLeftMessage tasks =
    let
        count =
            List.length tasks

        words =
            [ String.fromInt count, pluralizeRegular "item" count, "left" ]
    in
    unwords words


allTasksActive : Dict TaskId Task -> Bool
allTasksActive =
    Dict.values >> List.all isTaskActive


startEditingTaskFor : TaskId -> Dict TaskId Task -> Dict TaskId Task
startEditingTaskFor targetId tasks =
    Dict.map (setEditingFor targetId) tasks


editTaskFor : TaskId -> String -> Dict TaskId Task -> Dict TaskId Task
editTaskFor targetId newText =
    Dict.update targetId (Maybe.map (updateTaskText newText))


cancelEditingTaskFor : TaskId -> Dict TaskId Task -> Dict TaskId Task
cancelEditingTaskFor targetId tasks =
    Dict.update targetId (setEditing False) tasks


focusTaskEditInputFor : TaskId -> Cmd Msg
focusTaskEditInputFor =
    editInputIdFor >> Dom.focus >> ElmTask.attempt (always NoOp)


scheduleToggleFor : TaskId -> Cmd Msg
scheduleToggleFor targetId =
    Process.sleep 200 |> ElmTask.perform (always (TaskDelayedToggle targetId))


toggleTaskWhenNotEditingFor : TaskId -> Dict TaskId Task -> Dict TaskId Task
toggleTaskWhenNotEditingFor targetId =
    Dict.update targetId (Maybe.map toggleWhenNotEditing)



-------------
--- UTILS ---
-------------


idFromTime : Time.Posix -> String
idFromTime =
    String.fromInt << Time.posixToMillis



{- flip from standard library was removed for some reasons -}


flip : (a -> b -> c) -> (b -> a -> c)
flip f a b =
    f b a


{-| Returns the word with a trailing "s" if count is not 1.

    NOTE: This is only for regular nouns that add "s" directly.
    DON'T use this for irregular words (e.g., child -> children, fish -> fish) or words requiring spelling rule changes (e.g., spy -> spies, bus -> buses).

-}
pluralizeRegular : String -> Int -> String
pluralizeRegular text count =
    if count == 1 then
        text

    else
        text ++ "s"


unwords : List String -> String
unwords =
    String.join " "


hasText : String -> Bool
hasText =
    not << String.isEmpty << stripped


stripped : String -> String
stripped =
    String.trim
