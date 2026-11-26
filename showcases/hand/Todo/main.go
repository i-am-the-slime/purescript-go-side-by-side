// A todo list in Bubble Tea: the list, a cursor, and a text input for a new todo. Each row is a
// model of its own, with its own Update.
package main

import (
	"fmt"
	"os"
	"slices"
	"strings"

	"charm.land/bubbles/v2/textinput"
	tea "charm.land/bubbletea/v2"
	"charm.land/lipgloss/v2"
)

type todo struct {
	text string
	done bool
}

type mode int

const (
	browsing mode = iota
	adding
)

// What a row asks the list to do. Rows can't call the list, so they return a command that
// sends one of these, and the list picks it up in its own Update.
type toggleMsg struct{ index int }
type deleteMsg struct{ index int }

// One row of the list. While it's selected, it toggles and deletes itself.
type todoItem struct {
	index    int
	todo     todo
	selected bool
}

func (item todoItem) Update(msg tea.Msg) (todoItem, tea.Cmd) {
	if !item.selected {
		return item, nil
	}
	if key, ok := msg.(tea.KeyPressMsg); ok {
		switch key.String() {
		case "space", "x":
			return item, send(toggleMsg{item.index})
		case "d":
			return item, send(deleteMsg{item.index})
		}
	}
	return item, nil
}

func (item todoItem) View() string {
	pointer := "  "
	if item.selected {
		pointer = accentStyle.Render("› ")
	}
	box, look := "[ ]", openStyle
	if item.todo.done {
		box, look = "[x]", finishedStyle
	}
	return pointer + look.Render(box+" "+item.todo.text)
}

func send(msg tea.Msg) tea.Cmd {
	return func() tea.Msg { return msg }
}

type model struct {
	todos  []todo
	cursor int
	mode   mode
	input  textinput.Model
}

func newModel() model {
	input := textinput.New()
	input.Placeholder = "What needs doing?"
	input.SetWidth(40)
	return model{
		todos: []todo{
			{text: "Port the bindings to googoo", done: true},
			{text: "Write the README"},
			{text: "Ship it"},
		},
		input: input,
	}
}

func (m model) Init() tea.Cmd {
	return textinput.Blink
}

func (m model) Update(msg tea.Msg) (tea.Model, tea.Cmd) {
	switch msg := msg.(type) {
	case tea.KeyPressMsg:
		if m.mode == adding {
			return m.updateAdding(msg)
		}
		return m.updateBrowsing(msg)
	case toggleMsg:
		m.todos[msg.index].done = !m.todos[msg.index].done
		return m, nil
	case deleteMsg:
		m.todos = slices.Delete(m.todos, msg.index, msg.index+1)
		m.cursor = max(0, min(m.cursor, len(m.todos)-1))
		return m, nil
	}
	var cmd tea.Cmd
	m.input, cmd = m.input.Update(msg)
	return m, cmd
}

func (m model) updateBrowsing(key tea.KeyPressMsg) (tea.Model, tea.Cmd) {
	switch key.String() {
	case "q":
		return m, tea.Quit
	case "up", "k":
		m.cursor = max(0, m.cursor-1)
	case "down", "j":
		m.cursor = min(len(m.todos)-1, m.cursor+1)
	case "c":
		m.todos = slices.DeleteFunc(m.todos, func(t todo) bool { return t.done })
		m.cursor = 0
	case "a":
		m.mode = adding
		return m, m.input.Focus()
	}
	return m, tea.Batch(m.forwardToRows(key)...)
}

func (m model) updateAdding(key tea.KeyPressMsg) (tea.Model, tea.Cmd) {
	switch key.String() {
	case "enter":
		if text := strings.TrimSpace(m.input.Value()); text != "" {
			m.todos = append(m.todos, todo{text: text})
		}
		m.input.Reset()
		m.input.Blur()
		m.mode = browsing
		return m, nil
	case "esc":
		m.input.Reset()
		m.input.Blur()
		m.mode = browsing
		return m, nil
	}
	var cmd tea.Cmd
	m.input, cmd = m.input.Update(key)
	return m, cmd
}

// The rows only hear about keys if the list passes them on. They're built afresh from m.todos,
// so only the commands they return matter.
func (m model) forwardToRows(msg tea.Msg) []tea.Cmd {
	var cmds []tea.Cmd
	for _, row := range m.rows() {
		_, cmd := row.Update(msg)
		cmds = append(cmds, cmd)
	}
	return cmds
}

func (m model) rows() []todoItem {
	rows := make([]todoItem, len(m.todos))
	for i, t := range m.todos {
		rows[i] = todoItem{index: i, todo: t, selected: i == m.cursor && m.mode == browsing}
	}
	return rows
}

func (m model) View() tea.View {
	return tea.NewView(pageStyle.Render(lipgloss.JoinVertical(lipgloss.Left,
		titleStyle.Render(" Todo "),
		"",
		m.itemsView(),
		"",
		m.footerView(),
	)))
}

func (m model) itemsView() string {
	if len(m.todos) == 0 {
		return hintStyle.Render("Nothing to do. Press a to add something.")
	}
	lines := make([]string, 0, len(m.todos))
	for _, item := range m.rows() {
		lines = append(lines, item.View())
	}
	return strings.Join(lines, "\n")
}

func (m model) footerView() string {
	if m.mode == adding {
		return m.input.View() + "\n" + hintStyle.Render("enter add · esc cancel")
	}
	done := 0
	for _, t := range m.todos {
		if t.done {
			done++
		}
	}
	return hintStyle.Render(fmt.Sprintf("%d of %d done · a add · x toggle · d delete · c clear done · q quit", done, len(m.todos)))
}

var (
	pageStyle     = lipgloss.NewStyle().Padding(1, 2)
	titleStyle    = lipgloss.NewStyle().Bold(true).Foreground(lipgloss.Color("#FFFAF1")).Background(lipgloss.Color("#6B50FF"))
	hintStyle     = lipgloss.NewStyle().Foreground(lipgloss.Color("#605F6B"))
	accentStyle   = lipgloss.NewStyle().Foreground(lipgloss.Color("#FF60FF")).Bold(true)
	finishedStyle = lipgloss.NewStyle().Foreground(lipgloss.Color("#858392")).Strikethrough(true)
	openStyle     = lipgloss.NewStyle().Foreground(lipgloss.Color("#DFDBDD"))
)

func main() {
	if _, err := tea.NewProgram(newModel()).Run(); err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}
