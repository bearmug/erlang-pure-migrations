REBAR = rebar3
DOCKER = docker
CONTAINER_POSTGRES = postgres-migration-test-container
CONTAINER_MYSQL = mysql-migration-test-container

all: clean code-checks test cover

travis: all coveralls

local: format db-bounce all db-down

clean:
	$(REBAR) clean
	rm -rf ./_build/default/lib/pure_migrations
	rm -rf ./_build/test/lib/pure_migrations

compile:
	$(REBAR) compile

code-checks: compile
	$(REBAR) dialyzer
	$(REBAR) as lint lint

test: compile
	$(REBAR) as test do ct -v

cover:
	$(REBAR) as test cover --min_coverage=100 -v

coveralls:
	$(REBAR) as test coveralls send

format:
	$(REBAR) fmt

postgres-up:
	@docker compose up postgres -d

postgres-down:
	@docker compose down postgres -v

mysql-up:
	@docker compose up mysql -d

mysql-wait:
	while ! docker exec -it mysql-migration-test-container mysqladmin ping --silent; do \
        echo "mysql image starting, wait for 1 second..."; \
        sleep 1; \
    done; done

mysql-down:
	@docker compose down mysql -v

db-bounce: postgres-down mysql-down postgres-up mysql-up mysql-wait

db-down: postgres-down mysql-down
