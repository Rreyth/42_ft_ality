MAKEFLAGS			:= --no-print-directory
.DEFAULT_GOAL		:= all

#=================================COMPILATION==================================#
GHC					:= ghc
GHCFLAGS			:=	-Wall -O2 \
						-package containers \
						-package sdl2 \
						-package sdl2-ttf \
						-package linear \
						-package vector \
						-package StateVar \
						-package text \
						-package directory \
						-I$(HOME)/.local/include \
						-L$(HOME)/.local/lib \
						-lSDL2 -lSDL2_ttf

#=====================================NAME=====================================#
NAME				:= ft_ality

#==================================DIRECTORIES=================================#
SRC_DIR				:= srcs

#====================================TARGETS===================================#
HS					:= $(shell find $(SRC_DIR) -name '*.hs')
MAIN				:= ft_ality.hs

#====================================COLORS====================================#
NOC					:= \033[0m
BOLD				:= \033[1m
UNDERLINE			:= \033[4m
BLINK				:= \e[5m
BLACK				:= \033[1;30m
RED					:= \e[1m;31m;
GREEN				:= \e[1m;32m;
YELLOW				:= \e[1m;33m;
RED					:= \e[1m\e[38;5;196m
GREEN				:= \e[1m\e[38;5;76m
YELLOW				:= \e[1m\e[38;5;220m
BLUE				:= \e[1m\e[38;5;33m
VIOLET				:= \033[1;35m
CYAN				:= \033[1;36m
WHITE				:= \033[1;37m

#=====================================RULES====================================#

$(NAME): $(MAIN) $(HS)
	@echo "$(BLUE)Compiling project...$(VIOLET)"
	@$(GHC) $(GHCFLAGS) -outputdir build -o $(NAME) $(MAIN) $(HS)
	@echo "$(GREEN)Done$(NOC)"

all : $(NAME)

bonus : $(NAME)

clean :
	@echo "$(RED)Deleting objects$(NOC)"
	@rm -rf build 2>/dev/null || echo -n
	@rm -f *.hi *.o
	@find . -name "*.hi" -delete
	@find . -name "*.o" -delete

fclean : clean
	@echo "$(RED)Deleting binary$(NOC)"
	@rm -f $(NAME)

re :
	@clear
	@make fclean
	@make

.PHONY : $(NAME) all clean fclean re bonus
