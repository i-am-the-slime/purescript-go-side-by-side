package main

import (
	"fmt"

	"perceus/common"
)

type Kind uint8

const (
	Add Kind = iota
	Mul
	Val
	Var
)

type Expr struct {
	kind Kind
	n    int
	l, r *Expr
}

func mkExpr(n, v int) *Expr {
	if n == 0 {
		if v == 0 {
			return &Expr{kind: Var, n: 1}
		}
		return &Expr{kind: Val, n: v}
	}
	return &Expr{kind: Add, l: mkExpr(n-1, v+1), r: mkExpr(n-1, max(v-1, 0))}
}

func eval(e *Expr) int {
	switch e.kind {
	case Var:
		return 0
	case Val:
		return e.n
	case Add:
		return eval(e.l) + eval(e.r)
	default:
		return eval(e.l) * eval(e.r)
	}
}

// reassoc makes every chain of sums (and of products) lean right, relinking the nodes in place.
func reassoc(e *Expr) *Expr {
	if e.kind != Add && e.kind != Mul {
		return e
	}
	l, r := reassoc(e.l), reassoc(e.r)
	if l.kind != e.kind {
		e.l, e.r = l, r
		return e
	}
	// l is already a right-leaning chain: hang e, holding its last operand and r, off its end.
	last := l
	for last.r.kind == e.kind {
		last = last.r
	}
	e.l, e.r = last.r, r
	last.r = e
	return l
}

func apply(kind Kind, a, b int) int {
	if kind == Add {
		return a + b
	}
	return a * b
}

// constFolding folds neighbouring constants, overwriting the nodes it folds.
func constFolding(e *Expr) *Expr {
	if e.kind != Add && e.kind != Mul {
		return e
	}
	x1, x2 := constFolding(e.l), constFolding(e.r)
	if x1.kind == Val {
		switch {
		case x2.kind == Val:
			*e = Expr{kind: Val, n: apply(e.kind, x1.n, x2.n)}
			return e
		case x2.kind == e.kind && x2.l.kind == Val:
			x2.l.n = apply(e.kind, x1.n, x2.l.n)
			return x2
		case x2.kind == e.kind && x2.r.kind == Val:
			x2.r.n = apply(e.kind, x1.n, x2.r.n)
			x2.l, x2.r = x2.r, x2.l
			return x2
		}
	}
	e.l, e.r = x1, x2
	return e
}

func main() {
	n := common.Arg(20)
	e := mkExpr(n, 1)
	before := eval(e)
	fmt.Printf("%d & %d\n", before, eval(constFolding(reassoc(e))))
}
