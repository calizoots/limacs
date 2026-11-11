import { useEffect, useState } from "react";

type Note = { id: number; body: string };

// Talks to the Rust service through Vite's proxy (vite.config.ts): run
// "dev: web + api" in Emacs (SPC r r) to start both.
export default function App() {
  const [notes, setNotes] = useState<Note[]>([]);
  const [draft, setDraft] = useState("");
  const [error, setError] = useState<string | null>(null);

  async function load() {
    try {
      const res = await fetch("/api/notes");
      if (!res.ok) throw new Error(`${res.status} ${res.statusText}`);
      setNotes(await res.json());
      setError(null);
    } catch (e) {
      setError(`the api isn't answering (${e}); is "api" running?`);
    }
  }

  async function add(e: React.FormEvent) {
    e.preventDefault();
    if (!draft.trim()) return;
    await fetch("/api/notes", {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({ body: draft }),
    });
    setDraft("");
    load();
  }

  useEffect(() => {
    load();
  }, []);

  return (
    <main>
      <h1>{{name}}</h1>
      <form onSubmit={add}>
        <input value={draft} onChange={(e) => setDraft(e.target.value)} placeholder="a note" />
        <button>add</button>
      </form>
      {error && <p className="error">{error}</p>}
      <ul>
        {notes.map((note) => (
          <li key={note.id}>{note.body}</li>
        ))}
      </ul>
    </main>
  );
}
