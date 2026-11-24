package main

import (
	"encoding/json"
	"fmt"
	"log"
	"net/http"
	"strconv"
	"sync"
)

type Book struct {
	ID     int    `json:"id"`
	Title  string `json:"title"`
	Author string `json:"author"`
	Year   int    `json:"year"`
}

type NewBook struct {
	Title  string `json:"title"`
	Author string `json:"author"`
	Year   int    `json:"year"`
}

type complaint struct {
	Error string `json:"error"`
}

// Shelf holds the books every handler shares.
type Shelf struct {
	mu    sync.RWMutex
	books []Book
}

// A shelf of books over HTTP: look one up, list an author's, put a new one on the shelf.
func main() {
	shelf := &Shelf{books: firstBooks}
	mux := http.NewServeMux()
	mux.HandleFunc("GET /books/{id}", shelf.getBook)
	mux.HandleFunc("GET /books", shelf.findBooks)
	mux.HandleFunc("POST /books", shelf.addBook)
	log.Println("listening on 8092")
	log.Fatal(http.ListenAndServe("127.0.0.1:8092", mux))
}

func (s *Shelf) getBook(w http.ResponseWriter, r *http.Request) {
	id, err := strconv.Atoi(r.PathValue("id"))
	if err != nil {
		writeJSON(w, http.StatusBadRequest, complaint{"id must be a number"})
		return
	}
	s.mu.RLock()
	defer s.mu.RUnlock()
	for _, book := range s.books {
		if book.ID == id {
			writeJSON(w, http.StatusOK, book)
			return
		}
	}
	writeJSON(w, http.StatusNotFound, complaint{fmt.Sprintf("There's no book %d", id)})
}

func (s *Shelf) findBooks(w http.ResponseWriter, r *http.Request) {
	author := r.URL.Query().Get("author")
	limit := 10
	if text := r.URL.Query().Get("limit"); text != "" {
		if n, err := strconv.Atoi(text); err == nil {
			limit = n
		}
	}
	s.mu.RLock()
	defer s.mu.RUnlock()
	found := []Book{}
	for _, book := range s.books {
		if len(found) >= limit {
			break
		}
		if author == "" || book.Author == author {
			found = append(found, book)
		}
	}
	writeJSON(w, http.StatusOK, found)
}

func (s *Shelf) addBook(w http.ResponseWriter, r *http.Request) {
	var book NewBook
	if err := json.NewDecoder(http.MaxBytesReader(w, r.Body, 1<<20)).Decode(&book); err != nil {
		writeJSON(w, http.StatusBadRequest, complaint{err.Error()})
		return
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	for _, other := range s.books {
		if other.Title == book.Title && other.Author == book.Author {
			writeJSON(w, http.StatusConflict, complaint{book.Title + " is already on the shelf"})
			return
		}
	}
	added := Book{ID: len(s.books) + 1, Title: book.Title, Author: book.Author, Year: book.Year}
	s.books = append(s.books, added)
	writeJSON(w, http.StatusCreated, added)
}

func writeJSON(w http.ResponseWriter, status int, body any) {
	w.Header().Set("Content-Type", "application/json")
	w.WriteHeader(status)
	json.NewEncoder(w).Encode(body)
}

var firstBooks = []Book{
	{ID: 1, Title: "Dune", Author: "Frank Herbert", Year: 1965},
	{ID: 2, Title: "The Left Hand of Darkness", Author: "Ursula K. Le Guin", Year: 1969},
	{ID: 3, Title: "The Dispossessed", Author: "Ursula K. Le Guin", Year: 1974},
	{ID: 4, Title: "Neuromancer", Author: "William Gibson", Year: 1984},
}
