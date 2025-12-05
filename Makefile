.PHONY: build start stop restart logs clean setup

# Create .env file if it doesn't exist
setup:
	@if [ ! -f .env ]; then \
		cp .env.example .env; \
		echo ".env file created from example. Edit as needed."; \
	else \
		echo ".env file already exists."; \
	fi

# Build all Docker images
build: setup
	docker-compose build

# Start services
start: setup
	docker-compose up -d
	@BACKEND_PORT=$$(grep BACKEND_PORT .env 2>/dev/null | cut -d '=' -f2 || echo 8080); \
	FRONTEND_PORT=$$(grep FRONTEND_PORT .env 2>/dev/null | cut -d '=' -f2 || echo 3000); \
	echo "Wordle Solver started!"; \
	echo "Frontend available at: http://localhost:$$FRONTEND_PORT"; \
	echo "Backend API available at: http://localhost:$$BACKEND_PORT"

# Stop services
stop:
	docker-compose down

# Restart services
restart: stop start

# View logs
logs:
	docker-compose logs -f

# Remove containers, volumes, and images
clean:
	docker-compose down --rmi all --volumes --remove-orphans