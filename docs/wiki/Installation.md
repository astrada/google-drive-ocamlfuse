Here you can find instructions on how to install `google-drive-ocamlfuse`. You can choose one of the following methods.

## PPA repository (Ubuntu)

I've set up a [PPA repository](https://launchpad.net/~alessandro-strada/+archive/ppa) where I've uploaded .deb packages for Ubuntu. To install the software using this method, run the following commands:

    sudo add-apt-repository ppa:alessandro-strada/ppa
    sudo apt-get update
    sudo apt-get install google-drive-ocamlfuse

### PPA repository (beta versions)

This [PPA repository](https://launchpad.net/~alessandro-strada/+archive/ubuntu/google-drive-ocamlfuse-beta) hosts versions from [beta branch](https://github.com/astrada/google-drive-ocamlfuse/tree/beta). These are experimental versions, to test new functionalities. If you want to install them, run the following commands:

    sudo add-apt-repository ppa:alessandro-strada/google-drive-ocamlfuse-beta
    sudo apt-get update
    sudo apt-get install google-drive-ocamlfuse

## Docker

There is Docker [image](https://hub.docker.com/r/maltokyo/docker-google-drive-ocamlfuse) maintained by [maltokyo](https://github.com/maltokyo).

## Arch Linux

`google-drive-ocamlfuse` is available in the [AUR](https://aur.archlinux.org/packages/google-drive-ocamlfuse/) (thanks to [mlq](http://pwmt.org/) for uploading the package). To install it, run:

    yaourt -S google-drive-ocamlfuse

## Debian Trixie

1. Run `sudo apt install software-properties-common dirmngr`

2. As root, create the file `/usr/share/keyrings/alessandro-strada-ubuntu-ppa-plucky.sources` and write the following lines:

    `Types:      deb`  
    `URIs:       https://ppa.launchpadcontent.net/alessandro-strada/ppa/ubuntu`  
    `Suites:     plucky`  
    `Components: main`  
    `Enabled:    yes`  
    `Signed-By:  /usr/share/keyrings/9ea4d6fca5d37a5d1ca9c09aad5f235df639b041.asc`  
  
    `Types:      deb-src`  
    `URIs:       https://ppa.launchpadcontent.net/alessandro-strada/ppa/ubuntu`  
    `Suites:     plucky`  
    `Components: main`  
    `Enabled:    yes`  
    `Signed-By:  /usr/share/keyrings/9ea4d6fca5d37a5d1ca9c09aad5f235df639b041.asc`  

3. Then you need to add the key otherwise the command **apt update** will not take the new sourcelist into account.

    Go to Ubuntu's OpenPGP keyserver: https://keyserver.ubuntu.com/

    Search for this public key: AD5F235DF639B041

    Click on the link to download the ASC file.

    As root, copy the ASC file into /usr/share/keyrings/

    `sudo cp ~/Downloads/9ea4d6fca5d37a5d1ca9c09aad5f235df639b041.asc /usr/share/keyrings/`  

4. Run `sudo apt update`
5. Run `sudo apt install google-drive-ocamlfuse`

## Debian Bookworm

1. Run `sudo apt install software-properties-common dirmngr`

2. As root, create the file `/etc/apt/sources.list.d/alessandro-strada-ubuntu-ppa-jammy.list` and write the following lines:

    `deb http://ppa.launchpad.net/alessandro-strada/ppa/ubuntu jammy main`  
    `deb-src http://ppa.launchpad.net/alessandro-strada/ppa/ubuntu jammy main`  

3. Then you need to add the key otherwise the command **apt update** will not take the new sourcelist into account.

    Go to Ubuntu's OpenPGP keyserver: https://keyserver.ubuntu.com/

    Search for this public key: AD5F235DF639B041

    Click on the link to download the ASC file.

    As root, copy the ASC file into /etc/apt/trusted.gpg.d/

    `sudo cp ~/Downloads/9ea4d6fca5d37a5d1ca9c09aad5f235df639b041.asc /etc/apt/trusted.gpg.d/`  

4. Run `sudo apt update`
5. Run `sudo apt install google-drive-ocamlfuse`

## Gentoo

Unless you are on a testing (`~amd64`) branch, add the following packages to `/etc/portage/package.accept_keywords`:
```
sys-fs/google-drive-ocamlfuse
dev-ml/gapi-ocaml
dev-ml/fuse3
dev-ml/ocaml-sqlite3
dev-ml/tiny_httpd
dev-ml/hmap
dev-ml/iostream
```

After that, just run `emerge -av sys-fs/google-drive-ocamlfuse`

## Installing from source

If you are using a different distribution or you want to build the package from source, you may want to use OPAM (an OCaml package manager). If you are on a Debian Jessie, check out these instructions (contributed by Martin Gallant): [[How to install from source on Debian Jessie]].

Source builds require libfuse 3 development headers. Install your
distribution's FUSE 3 development package first, for example `libfuse3-dev` on
Debian/Ubuntu or `fuse3-devel` on Fedora.

### Installing with OPAM

This is a generic guide - for OS-specific instruction, see further below.

1. Install `OPAM` (http://opam.ocaml.org/doc/Install.html)

1. Start OPAM

        opam init

1. Update OPAM

        opam update

1. Install `google-drive-ocamlfuse`

        opam install google-drive-ocamlfuse

### Installing with OPAM on macOS

If you have problem installing on macOS, with an error like this:

    [ERROR] The compilation of conf-gmp-powm-sec failed at "sh -exc cc -c $CFLAGS -I/usr/local/include test.c".

You should install gmp this way (before retrying installing google-drive-ocamlfuse):

    env CFLAGS="-I/opt/local/include/" opam install conf-gmp-powm-sec.1

See issue [#357](https://github.com/astrada/google-drive-ocamlfuse/issues/357).

### Installing with OPAM on Debian/Raspbian

Installing OPAM on Debian/Raspbian can be a little difficult, because the default settings are to use the legacy resolver `aspcud` that doesn't work well with OPAM 2.0. The workaround is to use the `mccs` solver (disinstalling `aspcud`), like this:

    sudo apt install opam mccs
    sudo apt remove aspcud
    opam init --solver=mccs
    opam switch create 4.09.0
    eval $(opam env)
    opam depext google-drive-ocamlfuse
    opam install google-drive-ocamlfuse

### Building from a source checkout on Debian Trixie

These steps build the current source tree in a dedicated OPAM switch, without
using the PPA. Tested on LMDE 7 (based on Debian 13).

1. Install OPAM and the development packages:

        sudo apt install --no-install-recommends git build-essential opam libfuse3-dev libcurl4-gnutls-dev libsqlite3-dev libgmp-dev zlib1g-dev pkg-config m4

1. Clone the repository (add `-b beta` to build the beta version):

        git clone https://github.com/astrada/google-drive-ocamlfuse.git
        cd google-drive-ocamlfuse

1. Initialise OPAM and create the switch:

        opam init --bare --no-setup
        opam switch create gdfuse ocaml-base-compiler.5.3.0 --no-switch

1. Install the OCaml dependencies:

        opam install . --switch=gdfuse --deps-only --with-test --no-depexts

1. Build, test, and install the executable in `~/.local/bin`:

        opam exec --switch=gdfuse -- dune build @install
        opam exec --switch=gdfuse -- dune runtest
        opam exec --switch=gdfuse -- dune install --prefix ~/.local --sections bin google-drive-ocamlfuse

With `--no-depexts`, OPAM doesn't install missing system packages. If a
dependency fails to build because a library is missing, install the
corresponding `-dev` package and run the command again.

### Installing with OPAM on Fedora Linux

Also works on Nobara Linux and Ultramarine Linux. Last tested on Fedora 43.

1. As root, install OPAM and google-drive-ocamlfuse dependencies:

        sudo dnf install opam fuse3-devel gmp-devel libcurl-devel sqlite-devel

2. Initialise OPAM on your own user profile:

        opam init

You may be asked questions during initialisation, and will have to interact to continue.

3. Install google-drive-ocamlfuse through opam

        opam install google-drive-ocamlfuse

4. Evaluate your environment to add your new install to your `$PATH`

        eval $(opam env --switch=default)

You will now be able to run `google-drive-ocamlfuse`.


### Installing with OPAM on Gentoo

Installing with OPAM on Gentoo can be achieved, but there are issues. Give this a try:

    emerge sys-fs/fuse:3                                   #Needs FUSE version 3
    emerge dev-db/sqlite:3                                 #Needs sqlite version 3
    echo -e 'dev-ml/* ~amd64\t\t\t#Needed to install google-drive-ocamlfuse\n' >> /etc/portage/package.accept_keywords
    emerge  dev-ml/opam
    emerge --unmerge ocamlbuild                            #Prevent installation error
    export OPAM_USER_PATH_RO=/rw/usrlocal:/root            #Allow install as root
    opam init
    opam install google-drive-ocamlfuse
    opam install google-drive-ocamlfuse  --destdir /usr/local/
    opam uninstall google-drive-ocamlfuse/

### Installing with Flakes on NixOS

This repository provides a Flake that builds from source using opam-nix

1. Modify your configuration.nix to enable Flakes

```
{
  
  ...

  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];

  environment.systemPackages = with pkgs; [

    ...

    git
  ];
}
```
2. Rebuild (`nixos-rebuild switch`)
3. Add this flake to your system packages
```
{
  environment.systemPackages = with pkgs; [

    ...

    (builtins.getFlake "github:astrada/google-drive-ocamlfuse").packages.x86_64-linux.default
  ];
}
```
4. Rebuild again

### Installing with OPAM on AWS Linux

Contributed by [ngr](https://github.com/ngr).

    # Connect CentOS repository. It will work for Amazon-Linux.
    sudo wget http://download.opensuse.org/repositories/home:ocaml/CentOS_7/home:ocaml.repo -P /etc/yum.repos.d/

    # Install Ocaml and required dependencies.
    sudo yum install opam ocaml gcc gcc-c++ m4 make ocamldoc ocaml-camlp4-devel ncurses-devel

    opam init
    opam update
    opam install depext
    opam depext google-drive-ocamlfuse
    opam install google-drive-ocamlfuse
