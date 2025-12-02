FROM racket/racket:8.18

RUN raco pkg install --auto --no-docs rosette z3

WORKDIR /app

COPY app/ /app

RUN raco make serverlet.rkt

ENV PORT=8080

EXPOSE 8080

CMD ["racket", "serverlet.rkt"]