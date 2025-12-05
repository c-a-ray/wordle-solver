FROM clfoundation/sbcl:latest

RUN apt-get update && apt-get install -y wget curl && \
    rm -rf /var/lib/apt/lists/*

WORKDIR /app

COPY . .

RUN wget https://beta.quicklisp.org/quicklisp.lisp && \
    echo '(quicklisp-quickstart:install)' > setup-quicklisp.lisp && \
    echo '(let ((init-file (merge-pathnames ".sbclrc" (user-homedir-pathname))))' >> setup-quicklisp.lisp && \
    echo '  (with-open-file (stream init-file :direction :output :if-does-not-exist :create :if-exists :append)' >> setup-quicklisp.lisp && \
    echo '    (format stream "~%;;; The following lines added by quicklisp setup~%")' >> setup-quicklisp.lisp && \
    echo '    (format stream "#-quicklisp~%")' >> setup-quicklisp.lisp && \
    echo '    (format stream "(let ((quicklisp-init (merge-pathnames \\"quicklisp/setup.lisp\\" (user-homedir-pathname))))~%")' >> setup-quicklisp.lisp && \
    echo '    (format stream "  (when (probe-file quicklisp-init)~%")' >> setup-quicklisp.lisp && \
    echo '    (format stream "    (load quicklisp-init)))~%")))' >> setup-quicklisp.lisp && \
    echo '(quit)' >> setup-quicklisp.lisp && \
    sbcl --load quicklisp.lisp --load setup-quicklisp.lisp && \
    mkdir -p /root/.config/common-lisp/source-registry.conf.d/ && \
    echo '(:tree "/app/")' > /root/.config/common-lisp/source-registry.conf.d/wordle-solver.conf

EXPOSE 8080

CMD ["sbcl", "--load", "/root/.sbclrc", "--load", "start.lisp"]