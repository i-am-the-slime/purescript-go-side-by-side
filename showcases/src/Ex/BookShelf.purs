module Ex.BookShelf (main) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Go.IO (launchIO_)
import Go.IO.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Yoga.Go.HTTP.Om (Handler, Host(..), Port(..), createServer, defaultServerOptions, handle, liftIO, listen, registerAPIWith, reject, respond)
import Yoga.Go.HTTP.Om.Route (GET, JSON, POST, Route)
import Yoga.HTTP.API.Path (type (/), type (:), type (:?))
import Yoga.Om (ask)

-- | A shelf of books over HTTP: look one up, list an author's, put a new one on the shelf.
main :: Effect Unit
main = launchIO_ do
  shelf <- newIORef firstBooks
  server <- createServer defaultServerOptions # liftEffect
  registerAPIWith @API { shelf } { getBook, findBooks, addBook } server # liftEffect
  address <- listen { host: Host "127.0.0.1", port: Port 8091 } server
  log ("listening on " <> show address.port)

type API = { getBook :: GetBook, findBooks :: FindBooks, addBook :: AddBook }

type GetBook = Route GET ("books" / "id" : Int) {} (ok :: { body :: Book }, notFound :: { body :: Complaint })

type FindBooks = Route GET ("books" :? { author :: String, limit :: Int }) {} (ok :: { body :: Array Book })

type AddBook = Route POST "books" { body :: JSON NewBook } (created :: { body :: Book }, conflict :: { body :: Complaint })

type Book = { id :: Int, title :: String, author :: String, year :: Int }

type NewBook = { title :: String, author :: String, year :: Int }

type Complaint = { error :: String }

-- | What every handler gets besides the request.
type OnTheShelf = (shelf :: IORef (Array Book))

getBook :: Handler GetBook OnTheShelf
getBook = handle do
  { path: { id }, shelf } <- ask
  books <- readIORef shelf # liftIO
  case Array.find (_.id >>> eq id) books of
    Just book -> respond @"ok" book
    Nothing -> reject @"notFound" { error: "There's no book " <> show id }

findBooks :: Handler FindBooks OnTheShelf
findBooks = handle do
  { query: { author, limit }, shelf } <- ask
  books <- readIORef shelf # liftIO
  respond @"ok" (Array.take (fromMaybe 10 limit) (Array.filter (writtenBy author) books))
  where
  writtenBy = maybe (const true) \name book -> book.author == name

addBook :: Handler AddBook OnTheShelf
addBook = handle do
  { body: newBook, shelf } <- ask
  shelved <- atomicModifyIORef' shelf (putOnShelf newBook) # liftIO
  case shelved of
    Just book -> respond @"created" book
    Nothing -> reject @"conflict" { error: newBook.title <> " is already on the shelf" }

-- | The shelf with the book on it, unless a book of that title by that author is there already.
putOnShelf :: NewBook -> Array Book -> Array Book /\ Maybe Book
putOnShelf { title, author, year } books =
  if Array.any sameBook books then books /\ Nothing else Array.snoc books book /\ Just book
  where
  sameBook other = other.title == title && other.author == author
  book = { id: Array.length books + 1, title, author, year }

firstBooks :: Array Book
firstBooks =
  [ { id: 1, title: "Dune", author: "Frank Herbert", year: 1965 }
  , { id: 2, title: "The Left Hand of Darkness", author: "Ursula K. Le Guin", year: 1969 }
  , { id: 3, title: "The Dispossessed", author: "Ursula K. Le Guin", year: 1974 }
  , { id: 4, title: "Neuromancer", author: "William Gibson", year: 1984 }
  ]
