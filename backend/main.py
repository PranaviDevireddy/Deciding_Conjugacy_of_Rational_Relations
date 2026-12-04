
from flask import Flask, request, jsonify
from flask_cors import CORS
import subprocess
import os

app = Flask(__name__)
CORS(app)

BASE_DIR = os.path.dirname(os.path.abspath(__file__))

EXECUTABLE = os.path.join(BASE_DIR, "new_sumfree")

@app.route("/solve", methods=["POST"])
def solve():
    data = request.get_json(silent=True) or {}
    relation = data.get("relation", "")

    if not isinstance(relation, str) or not relation.strip():
        return jsonify({"error": "Enter a relation"}), 400

    if not os.path.isfile(EXECUTABLE):
        return jsonify({
            "error": "Haskell executable not found. Compile new_sumfree.hs first."
        }), 500

    try:
        result = subprocess.run(
            [EXECUTABLE],
            input=relation,
            capture_output=True,
            text=True,
            timeout=10,
            cwd=BASE_DIR
        )

        if result.returncode != 0:
            return jsonify({
                "error": result.stderr.strip() or "Haskell program failed"
            }), 500

        return jsonify({"result": result.stdout.strip()})

    except subprocess.TimeoutExpired:
        return jsonify({"error": "Computation timed out"}), 500
    except Exception as e:
        return jsonify({"error": str(e)}), 500

if __name__ == "__main__":
    app.run(
        host="0.0.0.0",
        port=int(os.environ.get("PORT", 5000)),
        debug=False
    )