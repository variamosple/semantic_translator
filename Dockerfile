# Use the official slim Python image
FROM python:3.12-slim

# Prevent Python from writing .pyc files and buffer logs
ENV PYTHONDONTWRITEBYTECODE=1 \
    PYTHONUNBUFFERED=1

# Install required packages
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
    wget \
    unzip \
    ca-certificates \
    minizinc \
    swi-prolog \
    # Clean up
    && rm -rf /var/lib/apt/lists/* \
    # The manual of SWI-Prolog is not used, and holds example SSL keys that
    # the image check reports.
    && rm -rf /usr/share/swi-prolog/doc

# Set the working directory
WORKDIR /app

# Create a non-root user
RUN useradd --create-home --shell /bin/bash appuser

# Install Python dependencies
COPY requirements.txt .
RUN pip install --no-cache-dir -r requirements.txt

# Copy the application (excluding ignored files in .dockerignore)
COPY . .

# The code stays owned by root: the service account can read it, not change it.
# It writes only in /tmp (solver programs, UVL files).
RUN chmod -R u=rwX,go=rX /app

# Switch to non-root user
USER appuser

EXPOSE 5000
# Bind, workers, the 270 s timeout and the process group of each worker:
# gunicorn.conf.py (EV-123).
CMD ["gunicorn", "--config=gunicorn.conf.py", "app:app"]
