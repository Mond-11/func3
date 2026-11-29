docker build -t lab3-text .
docker run --rm -it -v "$(pwd)/out:/app/out" lab3-text