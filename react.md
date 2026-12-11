---
category: framework
name: React
contributors:
    - ["Obaid Tariq", "https://aidevplanner.com/"]
filename: learnreact.jsx
---

React is a JavaScript library for building user interfaces out of
components. A component is a function that returns a description of
UI, written in JSX, a syntax extension that looks like HTML inside
JavaScript. React re-renders components when their data changes and
updates only the parts of the DOM that actually changed.

This tour assumes you already know modern JavaScript (ES modules,
arrow functions, destructuring, array methods) and basic HTML/CSS.

```jsx
// A component is a function whose name starts with a capital letter.
// It returns JSX. Lowercase tags are treated as HTML elements.
function Welcome() {
  return <h1>Hello, world!</h1>;
}

// Render a component into the page. In a real app this lives in
// your entry file (main.jsx) and everything else hangs off <App />.
import { createRoot } from "react-dom/client";

createRoot(document.getElementById("root")).render(<Welcome />);

/////////////////////////////////////////////////
// JSX
/////////////////////////////////////////////////

// JSX compiles to function calls. These two are equivalent:
//   <h1 className="big">Hi</h1>
//   jsx("h1", { className: "big", children: "Hi" })

// Differences from HTML:
// - class -> className, for -> htmlFor (reserved words in JS)
// - Attributes are camelCase: onclick -> onClick, tabindex -> tabIndex
// - Inline styles take an object, not a string
const header = (
  <h1 className="big" style={{ color: "tomato", fontSize: 24 }}>
    Hi
  </h1>
);

// Embed any JavaScript expression with curly braces.
const name = "Ada";
const greeting = <p>Hello, {name.toUpperCase()}!</p>;

// A component must return a single element. Use a fragment <>...</>
// to group siblings without adding a DOM node.
function Page() {
  return (
    <>
      <header>...</header>
      <main>...</main>
    </>
  );
}

// Comments inside JSX need braces: {/* like this */}

/////////////////////////////////////////////////
// Props: data passed from parent to child
/////////////////////////////////////////////////

// Props arrive as one object argument. Destructure what you need.
// Props are read-only: never mutate them.
function UserCard({ name, role = "member" }) {
  return (
    <div className="card">
      <strong>{name}</strong> ({role})
    </div>
  );
}

// Pass props like HTML attributes. Strings can use quotes,
// everything else needs braces.
const cards = (
  <>
    <UserCard name="Ada" role="admin" />
    <UserCard name="Grace" />
  </>
);

// Whatever you nest between the tags arrives as the `children` prop.
// This is how wrapper/layout components are built.
function Panel({ title, children }) {
  return (
    <section>
      <h2>{title}</h2>
      {children}
    </section>
  );
}

const panel = (
  <Panel title="Settings">
    <p>Anything can go in here.</p>
  </Panel>
);

/////////////////////////////////////////////////
// State: data a component remembers between renders
/////////////////////////////////////////////////

import { useState } from "react";

function Counter() {
  // useState returns [currentValue, setterFunction].
  // The argument is the initial value, used on the first render only.
  const [count, setCount] = useState(0);

  return (
    <button onClick={() => setCount(count + 1)}>
      Clicked {count} times
    </button>
  );
}

// Calling the setter schedules a re-render with the new value.
// The variable itself does not change during the current render.

// When the next value depends on the previous one, pass a function.
// This stays correct even if updates are batched together.
function Counter2() {
  const [count, setCount] = useState(0);
  const addThree = () => {
    setCount((c) => c + 1);
    setCount((c) => c + 1);
    setCount((c) => c + 1);
  };
  return <button onClick={addThree}>{count}</button>;
}

// State is immutable: create a new object/array instead of mutating.
// React compares by reference, so mutation may not trigger a render.
function TodoApp() {
  const [todos, setTodos] = useState([]);
  const [user, setUser] = useState({ name: "Ada", age: 36 });

  const add = (text) =>
    setTodos([...todos, { id: Date.now(), text, done: false }]);
  const toggle = (id) =>
    setTodos(
      todos.map((t) => (t.id === id ? { ...t, done: !t.done } : t))
    );
  const birthday = () => setUser({ ...user, age: user.age + 1 });

  return null; // rendering omitted
}

// Each component instance has its own independent state.
// Rendering <Counter /> twice gives you two separate counters.

/////////////////////////////////////////////////
// Events
/////////////////////////////////////////////////

function SearchBox() {
  const [query, setQuery] = useState("");

  // Handlers receive a synthetic event object, like the DOM event.
  // Pass the function, do not call it: onClick={handleClick},
  // not onClick={handleClick()} (that runs during render).
  const handleSubmit = (e) => {
    e.preventDefault(); // stop the browser reloading the page
    console.log("Searching for", query);
  };

  return (
    <form onSubmit={handleSubmit}>
      <input
        value={query}
        onChange={(e) => setQuery(e.target.value)}
        placeholder="Search..."
      />
      <button type="submit">Go</button>
    </form>
  );
}

// An input whose value comes from state is a "controlled" input:
// React is the single source of truth for what it shows.

/////////////////////////////////////////////////
// Rendering lists and conditionals
/////////////////////////////////////////////////

function ProductList({ products }) {
  return (
    <ul>
      {products.map((p) => (
        // Every item needs a stable, unique `key` so React can
        // track it between renders. Use an id from your data,
        // not the array index (indexes break when items reorder).
        <li key={p.id}>
          {p.name} - ${p.price}
        </li>
      ))}
    </ul>
  );
}

function Status({ user, loading }) {
  if (loading) return <p>Loading...</p>; // early return is fine
  return (
    <div>
      {/* && renders the right side only when the left is truthy.
          Beware: {count && <p/>} renders "0" when count is 0. */}
      {user.isAdmin && <span>Admin</span>}

      {/* Ternary for either/or */}
      {user ? <p>Welcome back</p> : <p>Please log in</p>}
    </div>
  );
}

/////////////////////////////////////////////////
// Effects: syncing with things outside React
/////////////////////////////////////////////////

import { useEffect } from "react";

// useEffect runs after render. Use it for fetching, subscriptions,
// timers, and manual DOM work - not for transforming data you
// already have (just compute that during render).
function UserProfile({ userId }) {
  const [user, setUser] = useState(null);

  useEffect(() => {
    let cancelled = false;
    fetch(`/api/users/${userId}`)
      .then((res) => res.json())
      .then((data) => {
        if (!cancelled) setUser(data);
      });
    // Cleanup runs before the effect re-runs and on unmount.
    // Here it prevents setting state from a stale request.
    return () => {
      cancelled = true;
    };
  }, [userId]); // dependency array: re-run when userId changes

  if (!user) return <p>Loading...</p>;
  return <h1>{user.name}</h1>;
}

// Dependency array cheat sheet:
//   useEffect(fn)        -> runs after every render
//   useEffect(fn, [])    -> runs once, after the first render
//   useEffect(fn, [a,b]) -> runs when a or b changes
// List everything from the component that the effect reads.

/////////////////////////////////////////////////
// Refs: values that persist without causing renders
/////////////////////////////////////////////////

import { useRef } from "react";

function TextInput() {
  const inputRef = useRef(null);

  // Attach with ref={...} to get the DOM node after render.
  return (
    <>
      <input ref={inputRef} />
      <button onClick={() => inputRef.current.focus()}>
        Focus the input
      </button>
    </>
  );
}

// Changing ref.current never triggers a re-render, which makes
// refs right for timer ids, previous values, and DOM nodes -
// and wrong for anything the UI displays (use state for that).

/////////////////////////////////////////////////
// Sharing state: lift it up, or use context
/////////////////////////////////////////////////

// If two siblings need the same data, move the state to their
// closest common parent and pass it down as props.
function TemperatureApp() {
  const [celsius, setCelsius] = useState(20);
  return (
    <>
      <input
        type="number"
        value={celsius}
        onChange={(e) => setCelsius(Number(e.target.value))}
      />
      <p>{(celsius * 9) / 5 + 32} F</p>
    </>
  );
}

// For data needed deep in the tree (theme, current user, locale),
// context avoids passing props through every level.
import { createContext, useContext } from "react";

const ThemeContext = createContext("light");

function Toolbar() {
  const theme = useContext(ThemeContext); // reads nearest provider
  return <div className={theme}>...</div>;
}

function App() {
  return (
    <ThemeContext.Provider value="dark">
      <Toolbar />
    </ThemeContext.Provider>
  );
}

// Context is for low-frequency, app-wide values. For complex
// client state, reach for a store library; for server data,
// a data-fetching library (caching, refetching, invalidation).

/////////////////////////////////////////////////
// useReducer: state with named transitions
/////////////////////////////////////////////////

import { useReducer } from "react";

function reducer(state, action) {
  switch (action.type) {
    case "increment":
      return { count: state.count + 1 };
    case "reset":
      return { count: 0 };
    default:
      throw new Error(`Unknown action: ${action.type}`);
  }
}

function ReducerCounter() {
  const [state, dispatch] = useReducer(reducer, { count: 0 });
  return (
    <button onClick={() => dispatch({ type: "increment" })}>
      {state.count}
    </button>
  );
}

/////////////////////////////////////////////////
// Custom hooks: reuse stateful logic
/////////////////////////////////////////////////

// A custom hook is just a function starting with "use" that
// calls other hooks. It shares logic, not state: each caller
// gets its own copy.
function useLocalStorage(key, initial) {
  const [value, setValue] = useState(() => {
    const saved = localStorage.getItem(key);
    return saved ? JSON.parse(saved) : initial;
  });

  useEffect(() => {
    localStorage.setItem(key, JSON.stringify(value));
  }, [key, value]);

  return [value, setValue];
}

// Usage looks exactly like useState:
//   const [theme, setTheme] = useLocalStorage("theme", "light");

/////////////////////////////////////////////////
// Rules of hooks
/////////////////////////////////////////////////

// 1. Only call hooks at the top level of a component or custom
//    hook. Never inside loops, conditions, or nested functions.
//    React tracks hooks by call order.
// 2. Only call hooks from React functions (components/hooks),
//    not from plain JavaScript functions or event handlers.

/////////////////////////////////////////////////
// Performance, briefly
/////////////////////////////////////////////////

import { memo, useMemo, useCallback } from "react";

// memo() skips re-rendering a component if its props are unchanged
// (shallow comparison). Worth it for expensive subtrees only.
const ExpensiveRow = memo(function ExpensiveRow({ row }) {
  return <li>{row.label}</li>;
});

// useMemo caches an expensive calculation between renders.
// useCallback caches a function identity, mainly so memo()
// children receiving it as a prop can actually skip rendering.
function Report({ rows, query }) {
  const filtered = useMemo(
    () => rows.filter((r) => r.label.includes(query)),
    [rows, query]
  );
  const handleSelect = useCallback((id) => {
    console.log("selected", id);
  }, []);
  return (
    <ul>
      {filtered.map((row) => (
        <ExpensiveRow key={row.id} row={row} />
      ))}
    </ul>
  );
}

// Measure before optimising: most apps never need any of this.

/////////////////////////////////////////////////
// Error boundaries
/////////////////////////////////////////////////

// Rendering errors in a component crash the whole tree unless an
// error boundary catches them. Boundaries are still class
// components (or use a small library such as react-error-boundary).
import { Component } from "react";

class ErrorBoundary extends Component {
  state = { hasError: false };
  static getDerivedStateFromError() {
    return { hasError: true };
  }
  componentDidCatch(error, info) {
    console.error(error, info);
  }
  render() {
    if (this.state.hasError) return <p>Something went wrong.</p>;
    return this.props.children;
  }
}

// Wrap risky subtrees: <ErrorBoundary><Widget /></ErrorBoundary>

/////////////////////////////////////////////////
// Where to go next
/////////////////////////////////////////////////

// - Official docs and tutorial: https://react.dev
// - New apps are usually started with a framework or build tool
//   such as Next.js or Vite, which handle routing, bundling and
//   server rendering. React itself is only the UI layer.
// - TypeScript pairs well with React: type your props with an
//   interface, e.g. function Card(props: { title: string }).
