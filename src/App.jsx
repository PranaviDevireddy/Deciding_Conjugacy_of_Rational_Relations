
import { useState } from "react";
import "./App.css";

const examples = [
  { label: "Select an example...", value: "" },
  { label: "(ab,ba)", value: "(ab,ba)" },
  { label: "(a,b)(ab,ba)*(c,d)", value: "(a,b)(ab,ba)*(c,d)" },
  { label: "(a,a)(a,a)*(a,a)", value: "(a,a)(a,a)*(a,a)" },
  { label: "(ab,b)(bab,abb)*(b,ab)", value: "(ab,b)(bab,abb)*(b,ab)" },
  { label: "(b,a)(ac,ca)*(ab,b)(bab,bab)*(ε,b)", value: "(b,a)(ac,ca)*(ab,b)(bab,bab)*(ε,b)" },
  { label: "(ε,c)(ab,ba)*(c,b)(ba,ab)*(b,ε)", value: "(ε,c)(ab,ba)*(c,b)(ba,ab)*(b,ε)" },
];

export default function App() {
  const [text, setText] = useState("");
  const [result, setResult] = useState("");
  const [loading, setLoading] = useState(false);

  async function handleSubmit() {
    if (!text.trim()) {
      setResult("Please enter a relation or select an example.");
      return;
    }

    setLoading(true);
    setResult("");

    try {
      const response = await fetch(
        `${import.meta.env.VITE_API_URL}/solve`,
        {
          method: "POST",
          headers: {
            "Content-Type": "application/json"
          },
          body: JSON.stringify({ relation: text })
        }
      );

      const data = await response.json();

      if (!response.ok) {
        throw new Error(data.error || "Request failed");
      }

      setResult(data.result ?? "No result returned");
    } catch (error) {
      setResult("Error: " + error.message);
    } finally {
      setLoading(false);
    }
  }

  return (
    <div className="main">
      <div className="left">
        <h1>Deciding Conjugacy of Rational Relations</h1>
      </div>

      <div className="right">
        <h2>Enter Rational Relation</h2>

        <input
            list="relation-examples"
            value={text}
            onChange={(e) => {
              setText(e.target.value);
              setResult("");
            }}
            onKeyDown={(e) => {
              if (e.key === "Enter" && !loading) {
                e.preventDefault();
                handleSubmit();
              }
            }}
            placeholder="Enter a relation or select an example"
          />

        <datalist id="relation-examples">
          {examples.slice(1).map((example) => (
            <option
              key={example.value}
              value={example.value}
            />
          ))}
        </datalist>

        <button
          type="button"
          onClick={handleSubmit}
          disabled={loading}
        >
          {loading ? "Solving..." : "Submit"}
        </button>

        {result !== "" && (
          <div className="result">
            <h3>Result</h3>
            <pre>{result}</pre>
          </div>
        )}
      </div>
    </div>
  );
}
