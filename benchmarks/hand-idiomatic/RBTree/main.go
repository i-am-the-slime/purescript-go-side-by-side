package main

import (
	"fmt"

	"perceus/common"
)

func main() {
	n := common.Arg(4200000)
	var t Tree
	for i := n; i > 0; i-- {
		t.Insert(i, i%10 == 0)
	}
	fmt.Println(t.CountTrue())
}

// Tree is a red-black tree that is updated in place.
type Tree struct {
	root *node
}

type node struct {
	key                 int
	value               bool
	red                 bool
	left, right, parent *node
}

// Insert sets the value for key, adding the key if it is new.
func (t *Tree) Insert(key int, value bool) {
	var parent *node
	for n := t.root; n != nil; {
		parent = n
		switch {
		case key < n.key:
			n = n.left
		case key > n.key:
			n = n.right
		default:
			n.value = value
			return
		}
	}
	n := &node{key: key, value: value, red: true, parent: parent}
	switch {
	case parent == nil:
		t.root = n
	case key < parent.key:
		parent.left = n
	default:
		parent.right = n
	}
	t.fixAfterInsert(n)
}

func (t *Tree) fixAfterInsert(n *node) {
	for n.parent != nil && n.parent.red {
		parent, grandparent := n.parent, n.parent.parent
		if parent == grandparent.left {
			if uncle := grandparent.right; uncle != nil && uncle.red {
				parent.red, uncle.red, grandparent.red = false, false, true
				n = grandparent
				continue
			}
			if n == parent.right {
				n = parent
				t.rotateLeft(n)
				parent = n.parent
			}
			parent.red, grandparent.red = false, true
			t.rotateRight(grandparent)
		} else {
			if uncle := grandparent.left; uncle != nil && uncle.red {
				parent.red, uncle.red, grandparent.red = false, false, true
				n = grandparent
				continue
			}
			if n == parent.left {
				n = parent
				t.rotateRight(n)
				parent = n.parent
			}
			parent.red, grandparent.red = false, true
			t.rotateLeft(grandparent)
		}
	}
	t.root.red = false
}

func (t *Tree) rotateLeft(n *node) {
	r := n.right
	n.right = r.left
	if r.left != nil {
		r.left.parent = n
	}
	t.replace(n, r)
	r.left, n.parent = n, r
}

func (t *Tree) rotateRight(n *node) {
	l := n.left
	n.left = l.right
	if l.right != nil {
		l.right.parent = n
	}
	t.replace(n, l)
	l.right, n.parent = n, l
}

// replace puts child where n hangs from n's parent.
func (t *Tree) replace(n, child *node) {
	child.parent = n.parent
	switch {
	case n.parent == nil:
		t.root = child
	case n == n.parent.left:
		n.parent.left = child
	default:
		n.parent.right = child
	}
}

// CountTrue counts the keys whose value is true.
func (t *Tree) CountTrue() int {
	count := 0
	var walk func(*node)
	walk = func(n *node) {
		for ; n != nil; n = n.right {
			walk(n.left)
			if n.value {
				count++
			}
		}
	}
	walk(t.root)
	return count
}
