
FROM python:3.11-slim

RUN apt-get update && \
    apt-get install -y --no-install-recommends ghc && \
    rm -rf /var/lib/apt/lists/*

WORKDIR /app

COPY backend/requirements.txt ./backend/requirements.txt
RUN pip install --no-cache-dir -r backend/requirements.txt

COPY backend/main.py ./backend/main.py
COPY backend/new_sumfree.hs ./backend/new_sumfree.hs

RUN mkdir -p /tmp/ghc-build && \
    ghc -O2 -outputdir /tmp/ghc-build \
    -o /app/backend/new_sumfree \
    /app/backend/new_sumfree.hs

EXPOSE 10000

CMD ["sh", "-c", "gunicorn --bind 0.0.0.0:${PORT:-10000} --chdir backend main:app"]
