##
## EPITECH PROJECT, 2024
## B-FUN-400-LYN-4-1-wolfram-marin.lagie
## File description:
## Makefile
##

BINARY_PATH := $(shell stack path --local-install-root)
NAME = wolfram

all:
	stack build
	cp $(BINARY_PATH)/bin/$(NAME)-exe ./$(NAME)

clean:
	stack clean

fclean: clean
	rm -f $(NAME)
	rm -rf .stack-work

re: fclean all
