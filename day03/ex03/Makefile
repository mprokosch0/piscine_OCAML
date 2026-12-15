NAME = prog

OCAMLOPT = ocamlopt
OCAMLFLAGS = -I $(OBJS_DIR)/srcs

SRCS =	srcs/Deck.ml \
		srcs/main.ml

INTERFACES = srcs/Deck.mli

OBJS_DIR = objs

OBJS = $(SRCS:%.ml=$(OBJS_DIR)/%.cmx)

CMIS = $(INTERFACES:%.mli=$(OBJS_DIR)/%.cmi)

all : $(NAME)

$(OBJS_DIR)/%.cmi: %.mli
	@mkdir -p $(dir $@)
	$(OCAMLOPT) $(OCAMLFLAGS) -c $< -o $@

$(OBJS_DIR)/%.cmx : %.ml
	@mkdir -p $(dir $@)
	@$(OCAMLOPT) $(OCAMLFLAGS) -c $< -o $@

$(OBJS_DIR)/srcs/Deck.cmx : $(OBJS_DIR)/srcs/Deck.cmi
$(OBJS_DIR)/srcs/main.cmx : $(OBJS_DIR)/srcs/Deck.cmi $(OBJS_DIR)/srcs/Deck.cmx

$(NAME) : $(OBJS)
	@$(OCAMLOPT) $(OCAMLFLAGS) -o $(NAME) $(OBJS)
	@echo "Compiled !"

clean :
	rm -rf $(OBJS_DIR)

fclean : clean
	rm -f $(NAME)

re : fclean all

.PHONY : all clean fclean re