##
## EPITECH PROJECT, 2025
## B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
## File description:
## Makefile
##

NAME	= mypandoc

all:
	stack build
	# Utilise des guillemets pour échapper les caractères spéciaux dans les chemins
	cp "$$(stack path --local-install-root)/bin/mypandoc-exe" ./$(NAME)

clean:
	stack clean

fclean: clean
	rm -f $(NAME)

re: fclean all

.PHONY: all clean fclean re

run-examples:
	./mypandoc -i examples/syntaxe.md -f json -o examples/output.json
		./mypandoc -i examples/syntaxe.md -f xml -o examples/output.xml