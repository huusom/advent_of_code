ROOT_DIR:=$(shell dirname $(realpath $(firstword $(MAKEFILE_LIST))))
DEVCONTAINER=/home/huusom/.config/Code/User/globalStorage/ms-vscode-remote.remote-containers/cli-bin/devcontainer

.EXPORT_ALL_VARIABLES:
DOCKER_HOST=unix:///run/user/1000/docker.sock

.PHONY devcontainer:
   
devcontainer:
	$(DEVCONTAINER) open $(ROOT_DIR)



