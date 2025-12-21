FROM daewok/sbcl:latest

RUN apt-get update && apt-get install -y \
    curl \
    git \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app

ARG APP_PORT=8080
ENV PORT=${APP_PORT}

# Install Quicklisp
RUN curl -O https://beta.quicklisp.org/quicklisp.lisp && \
    sbcl --non-interactive \
         --load quicklisp.lisp \
         --eval "(quicklisp-quickstart:install)" \
         --eval "(let ((ql-util::*quicklisp-home* (merge-pathnames \"quicklisp/\" (user-homedir-pathname)))) (ql-util:without-prompting (ql:add-to-init-file)))"

# Copy the ASD file first to leverage Docker cache for dependencies
COPY wordle-solver.asd ./

COPY src/ ./src/
COPY data/ ./data/
COPY static/ ./static/
COPY start.lisp ./

# Link to local-projects so Quicklisp can find wordle-solver
RUN ln -s /app /root/quicklisp/local-projects/wordle-solver

# Pre-load dependencies into the image
RUN sbcl --non-interactive \
         --eval "(ql:quickload :wordle-solver)"

EXPOSE ${PORT}

CMD ["sbcl", "--load", "start.lisp"]
