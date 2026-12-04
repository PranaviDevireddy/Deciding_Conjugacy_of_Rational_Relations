# Deciding Conjugacy of Rational Relations

A web-based application for deciding conjugacy of rational relations, combining a Haskell-based computation engine with a Flask backend and a React frontend.

## Live Demo

**[Visit the Website](https://rational-relations-frontend.onrender.com/)**

## Overview

This project provides a web interface for checking conjugacy of rational relations. Users can enter a relation through the frontend, which sends the input to a Flask backend. The backend executes the Haskell program and returns the computation result to the frontend.

## Tech Stack

- **Frontend:** React, JavaScript, Vite, HTML, CSS
- **Backend:** Python, Flask, Flask-CORS
- **Computation Engine:** Haskell
- **Deployment:** Render
- **Version Control:** Git and GitHub

## Project Architecture

```text
User
  |
  v
React Frontend
  |
  | POST /solve
  v
Flask Backend
  |
  | Executes Haskell program
  v
Haskell Computation Engine
  |
  | Returns result
  v
Flask Backend
  |
  v
React Frontend
```

## Project Structure

```text
Deciding_Conjugacy_of_Rational_Relations/
│
├── backend/
│   ├── main.py
│   ├── new_sumfree.hs
│   └── requirements.txt
│
├── src/
│   ├── App.jsx
│   ├── App.css
│   ├── index.css
│   └── main.jsx
│
├── public/
├── index.html
├── package.json
├── package-lock.json
├── vite.config.js
├── Dockerfile
├── .dockerignore
└── README.md
```

## Running Locally

### Prerequisites

- Node.js and npm
- Python 3
- GHC (Glasgow Haskell Compiler)

### 1. Clone the Repository

```bash
git clone https://github.com/PranaviDevireddy/Deciding_Conjugacy_of_Rational_Relations.git

cd Deciding_Conjugacy_of_Rational_Relations
```

### 2. Set Up the Backend

```bash
cd backend

python3 -m venv .venv
source .venv/bin/activate

pip install -r requirements.txt
```

Compile the Haskell program:

```bash
ghc -O2 -o new_sumfree new_sumfree.hs
```

Start the Flask backend:

```bash
python3 main.py
```

The backend runs locally at:

```text
http://127.0.0.1:5000
```

### 3. Set Up the Frontend

Open another terminal and navigate to the project root.

Install dependencies:

```bash
npm install
```

Create a `.env` file in the project root:

```env
VITE_API_URL=http://127.0.0.1:5000
```

Start the development server:

```bash
npm run dev
```

Open the local URL displayed by Vite in your browser.

## Deployment

The application is deployed using Render:

- **Frontend:** Render Static Site
- **Backend:** Render Web Service using Docker
- **Haskell:** Compiled during the Docker build process

The frontend communicates with the deployed Flask backend through the `VITE_API_URL` environment variable.

## Repository

[GitHub – Deciding Conjugacy of Rational Relations](https://github.com/PranaviDevireddy/Deciding_Conjugacy_of_Rational_Relations)

---

**Developed as a project on Deciding Conjugacy of Rational Relations.**
