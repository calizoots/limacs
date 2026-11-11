import { useState } from "react";

// Edit away: Vite reloads the page as you save (run "dev" in Emacs: SPC r r).
export default function App() {
  const [count, setCount] = useState(0);

  return (
    <main>
      <h1>{{name}}</h1>
      <p>Edit <code>src/App.tsx</code> and save.</p>
      <button onClick={() => setCount((n) => n + 1)}>clicked {count} times</button>
    </main>
  );
}
