NAME = prog

CAMLOPT = ocamlopt
CAMLFLAGS = -I $(OBJS_DIR)/srcs -I +unix unix.cmxa

SRCS =	srcs/micronap.ml 

OBJS_DIR = objs

OBJS = $(SRCS:%.ml=$(OBJS_DIR)/%.cmx)

all : $(NAME)

$(OBJS_DIR)/%.cmx : %.ml
	@mkdir -p $(dir $@)
	@$(CAMLOPT) $(CAMLFLAGS) -c $< -o $@

$(NAME) : $(OBJS)
	@$(CAMLOPT) $(CAMLFLAGS) -o $(NAME) $(OBJS)
	@echo "Compiled !"

clean :
	rm -rf $(OBJS_DIR)

fclean : clean
	rm -f $(NAME)

re : fclean all

.PHONY : all clean fclean re