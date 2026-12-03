.PHONY: default install update uninstall clean sync check

# User directory of native messaging manifests of Mozilla, which Firefox and
# LibreWolf both read
ifeq ($(shell uname -s),Darwin)
NATIVE_MESSAGING_HOSTS := $(HOME)/Library/Application Support/Mozilla/NativeMessagingHosts
else
NATIVE_MESSAGING_HOSTS := $(HOME)/.mozilla/native-messaging-hosts
endif

default:
	@# vim-plug
	@if [ ! -f ~/.config/vim/autoload/plug.vim ]; then \
		echo "vim-plug not found. Installing..."; \
		curl -fLo ~/.config/vim/autoload/plug.vim --create-dirs \
			https://raw.githubusercontent.com/junegunn/vim-plug/master/plug.vim; \
	else \
		echo "vim-plug is already installed."; \
	fi
	@# Tmux Plugin Manager
	@if [ ! -d ~/.local/share/tmux/plugins/tpm ]; then \
		echo "TPM not found. Installing..."; \
		git clone https://github.com/tmux-plugins/tpm ~/.local/share/tmux/plugins/tpm; \
	else \
		echo "TPM is already installed."; \
	fi

install:
	stow .

update:
	@# ff2mpv; on NixOS the browser wrapper links the manifest itself and
	@# ff2mpv-rust is not on PATH, and the manifest is replaced rather than
	@# written through, in case it is such a link into the store
	@if command -v ff2mpv-rust >/dev/null; then \
		mkdir -p "$(NATIVE_MESSAGING_HOSTS)" && \
		ff2mpv-rust manifest > "$(NATIVE_MESSAGING_HOSTS)/ff2mpv.json.tmp" && \
		mv -f "$(NATIVE_MESSAGING_HOSTS)/ff2mpv.json.tmp" \
			"$(NATIVE_MESSAGING_HOSTS)/ff2mpv.json" && \
		echo "Wrote $(NATIVE_MESSAGING_HOSTS)/ff2mpv.json"; \
	else \
		echo "ff2mpv-rust not found, skipping its manifest."; \
	fi

uninstall:
	stow -D .

clean:
	rm -rf flake.lock

sync:
	git pull

check:
	tests/check
