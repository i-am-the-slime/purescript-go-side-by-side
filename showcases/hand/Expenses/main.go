package main

import (
	"cmp"
	"encoding/csv"
	"fmt"
	"io"
	"os"
	"slices"
	"strconv"
	"strings"
	"time"
)

type Expense struct {
	Date     string
	Category Category
	Amount   Cents
	Note     string
}

type Category string

var categories = []Category{"groceries", "rent", "transport", "eating out", "fun"}

type Cents int

func (c Cents) String() string { return fmt.Sprintf("%d.%02d", c/100, c%100) }

// Problem is one thing wrong with one row.
type Problem struct {
	Line      int
	Complaint string
}

// Reads a month of expenses and prints what went where, or every row that's wrong.
func main() {
	expenses, problems, err := readExpenses("expenses.csv")
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
	if len(problems) > 0 {
		for _, problem := range problems {
			fmt.Fprintf(os.Stderr, "line %d: %s\n", problem.Line, problem.Complaint)
		}
		os.Exit(1)
	}
	fmt.Print(report(summarise(expenses)))
}

// readExpenses reads every row under the header, and every problem of every row.
func readExpenses(path string) ([]Expense, []Problem, error) {
	file, err := os.Open(path)
	if err != nil {
		return nil, nil, err
	}
	defer file.Close()
	reader := csv.NewReader(file)
	reader.FieldsPerRecord = -1
	if _, err := reader.Read(); err != nil {
		return nil, nil, err
	}
	var expenses []Expense
	var problems []Problem
	for {
		fields, err := reader.Read()
		if err == io.EOF {
			break
		}
		if err != nil {
			return nil, nil, err
		}
		line, _ := reader.FieldPos(0)
		expense, complaints := parseExpense(fields)
		for _, complaint := range complaints {
			problems = append(problems, Problem{line, complaint})
		}
		if len(complaints) == 0 {
			expenses = append(expenses, expense)
		}
	}
	return expenses, problems, nil
}

func parseExpense(fields []string) (Expense, []string) {
	if len(fields) != 4 {
		return Expense{}, []string{fmt.Sprintf("has %d fields, not 4", len(fields))}
	}
	date, category, amount, note := fields[0], Category(fields[1]), fields[2], fields[3]
	var complaints []string
	if _, err := time.Parse(time.DateOnly, date); err != nil {
		complaints = append(complaints, fmt.Sprintf("%q is not a date like 2026-11-24", date))
	}
	if !slices.Contains(categories, category) {
		complaints = append(complaints, fmt.Sprintf("%q is not a category", category))
	}
	cents, err := parseCents(amount)
	if err != nil {
		complaints = append(complaints, err.Error())
	}
	return Expense{date, category, cents, note}, complaints
}

func parseCents(text string) (Cents, error) {
	euros, cents, found := strings.Cut(text, ".")
	if !found || len(cents) != 2 || !isNumber(euros) || !isNumber(cents) {
		return 0, fmt.Errorf("%q is not an amount like 12.50", text)
	}
	e, _ := strconv.Atoi(euros)
	c, _ := strconv.Atoi(cents)
	return Cents(e*100 + c), nil
}

// isNumber is digits only: no sign, no blanks.
func isNumber(text string) bool {
	return text != "" && strings.Trim(text, "0123456789") == ""
}

type Spent struct {
	Category Category
	Amount   Cents
}

type Summary struct {
	PerCategory []Spent
	Total       Cents
	Biggest     *Expense
	Count       int
}

func summarise(expenses []Expense) Summary {
	summary := Summary{Count: len(expenses)}
	totals := map[Category]Cents{}
	for i, expense := range expenses {
		totals[expense.Category] += expense.Amount
		summary.Total += expense.Amount
		if summary.Biggest == nil || expense.Amount >= summary.Biggest.Amount {
			summary.Biggest = &expenses[i]
		}
	}
	for _, category := range categories {
		if totals[category] != 0 {
			summary.PerCategory = append(summary.PerCategory, Spent{category, totals[category]})
		}
	}
	slices.SortStableFunc(summary.PerCategory, func(a, b Spent) int { return cmp.Compare(b.Amount, a.Amount) })
	return summary
}

func report(summary Summary) string {
	var text strings.Builder
	fmt.Fprintf(&text, "%d expenses\n", summary.Count)
	for _, spent := range summary.PerCategory {
		share := fmt.Sprintf("%d%%", spent.Amount*100/summary.Total)
		fmt.Fprintf(&text, "%-12s%9s%6s\n", spent.Category, spent.Amount, share)
	}
	fmt.Fprintf(&text, "%-12s%9s\n", "total", summary.Total)
	if biggest := summary.Biggest; biggest != nil {
		fmt.Fprintf(&text, "%-12s%9s  %s on %s: %s\n", "biggest", biggest.Amount, biggest.Category, biggest.Date, biggest.Note)
	}
	return text.String()
}
