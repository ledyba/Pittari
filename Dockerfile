# FIXME: Would like use alpine.

FROM rust:latest as builder
WORKDIR /usr/src/app

RUN apt-get update \
 && apt-get -y install --no-install-recommends pkg-config libssl-dev git

COPY . .
RUN cargo install --locked --path crates/pittari-web --bin pittari-web

FROM rust:slim

COPY --from=builder /usr/local/cargo/bin/pittari-web /usr/local/bin/pittari
EXPOSE 3000

CMD ["pittari"]
