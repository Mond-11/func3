FROM haskell:9.8-slim

ENV LANG=C.UTF-8

WORKDIR /app
COPY Main.hs textbook.txt ./

RUN ghc -O2 Main.hs -o textproc

CMD ["./textproc"]