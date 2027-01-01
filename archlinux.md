# Arch Linux

Commands to get an arch linux up and running.

Follow top to bottom on a new machine.

# Part 1: Base install

## Backup

Take backup from settings in stash docker

## Setup install env

```bash
loadkeys us

timedatectl set-ntp true
```

## Setup disk

### Partition by hand

1. fdisk can handle all parittion tables

   ```bash
   fdisk /dev/sda # check 'm' for 'g', 'n' , 't',  and set EFI
   ```

   For Fomating USB

   ```bash
   fdisk /dev/sda # check m for defintions, sequence is 'g' 'n' 't' 20, mkfs.ntfs /dev/sdx
   ```

2. gdisk is specifically for GPT so lets use gdisk

   ```text
   gdisk /dev/sda  # enter console
   o  # new table
   n  # new partition
   <enter> # choose default for initial values
   +512M   # size of boot partition
   ef00    # type : EFI
   now make second,third partition etc
   n .. etc etc
   ```

3. Or script it with sgdisk, as below.

### Partition with sgdisk: for VMs

```bash
sgdisk -o /dev/sda
sgdisk -n 0:0:+512M /dev/sda # /boot partition
sgdisk -n 0:0:0     /dev/sda # /home partition
sgdisk -L
sgdisk -t 1:ef00 /dev/sda
sgdisk -t 2:8300 /dev/sda
```

### Partition with sgdisk: for bare metal

```bash
sgdisk -o /dev/sda
sgdisk -n 0:0:+512M /dev/sda  # /boot partition
sgdisk -n 0:0:+16G  /dev/sda  # SWAP partition : 2*RAM (not needed if you have enough ram)
sgdisk -n 0:0:+100G /dev/sda  # / (root) partition (50GB looks very fine here)
sgdisk -n 0:0:0     /dev/sda  # /home partition remaining space (make sure atleast 50GB)
sgdisk -L
sgdisk -t 1:ef00 /dev/sda
sgdisk -t 2:8200 /dev/sda     # only if partition 2 is swap
sgdisk -p /dev/sda            # print partition table
```

Sample structure:

```text
sda1   512MB   EFI_system(ef00)  /boot
sda2   16G     LINUX_swap        SWAP
sda3   100G    Linux_filesystem  /
sda4   rem     Linux_filesystem  /home
```

## Encrypt disk

dm-crypt ( cli --> cryptsetup )

<https://wiki.archlinux.org/index.php/Dm-crypt/Device_encryption>

```bash
cryptsetup -v luksFormat $device_name
# e.g: cryptsetup -v luksFormat /dev/sdc

cryptsetup open $device_name $dm_name
# e.g: cryptsetup open /dev/sdc cryptexternal
```

## Format and mount

```bash
boot=/dev/sda1
root=/dev/sda3   # /dev/mapper/cryptroot in encrypted system
home=/dev/sda4   # /dev/mapper/crypthome
mkfs.fat -F32 $boot #EFI
mkfs.ext4 $root
mkfs.ext4 $home
mount $root /mnt
mkdir /mnt/boot
mkdir /mnt/home
mount $boot /mnt/boot
mount $home /mnt/home

mkswap /dev/sda2
swapon /dev/sda2
```

## Setup network

Use iwctl to setup wifi

```text
iwctl
[iwd] help
[iwd] device list
[iwd] station device(wlan0) scan
[iwd] station device(wlan0) get-networks
[iwd] station device(wlan0) connect SSID
```

## Mirrors

use reflector to fix the mirrorlist

```bash
pacman -S reflector
reflector --sort rate --protocol https --save /etc/pacman.d/mirrorlist
```

Or rank mirrors:

```bash
sudo cp /etc/pacman.d/mirrorlist  /etc/pacman.d/mirrorlist.bkp
sudo sed -i 's/^#Server/Server/' /etc/pacman.d/mirrorlist.bkp
sudo bash -c 'rankmirrors -n 6 /etc/pacman.d/mirrorlist.bkp > /etc/pacman.d/mirrorlist'
```

## Install the base system

```bash
sudo sed 's/^#TotalD/TotalD/' -i /etc/pacman.conf
sudo sed 's/^#MAKEFLAGS.*/MAKEFLAGS="-j'$(nproc)'"/' -i /etc/makepkg.conf
# also PKGEXT='.pkg.tar' to not compress
pacstrap /mnt base base-devel linux linux-firmware
# if required : 
#    pacman -S archlinux-keyring && pacman -Syy
genfstab -U /mnt >> /mnt/etc/fstab
arch-chroot /mnt
```

## Timezone and locale

```bash
# Set timezone
ln -sf /usr/share/zoneinfo/Region/City /etc/localtime
# e.g: ln -sf /usr/share/zoneinfo/Europe/London /etc/localtime
# e.g: ln -sf /usr/share/zoneinfo/Asia/Kolkata /etc/localtime

# uncomment en_US in locale.gen
sed -r -i'.bak' 's/#(en_US.*)/\1/' /etc/locale.gen
locale-gen
# VVI else special characters wont be reco in vim and tmux
bash -c 'echo "LANG=en_US.UTF-8" > /etc/locale.conf'
bash -c 'echo "KEYMAP=us" > /etc/vconsole.conf'
```

## Root password and NetworkManager

```bash
passwd  # change root password
# VVVI : network
pacman -S networkmanager network-manager-applet dhcpcd
# install pre-req for NetworkManager
pacman -S dialog wpa_supplicant ifplugd
systemctl enable NetworkManager
systemctl enable wpa_supplicant
nm-applet
```

## Encrypted initramfs

for encrypted initramfs:

- <https://wiki.archlinux.org/index.php/Dm-crypt/Device_encryption#Unlocking_the_root_partition_at_boot>
- <https://wiki.archlinux.org/index.php/Dm-crypt/System_configuration>
  in section "With a keyfile stored on an external media"

```bash
vi /etc/mkinitcpio.conf
```

```bash
MODULES=(vfat)

HOOKS=(base udev autodetect keyboard keymap consolefont modconf block encrypt lvm2 filesystems fsck)
```

## Bootloader

use systemd-boot

```bash
# setup systemd-boot bootloader
bootctl --path=/boot install
# make conf file (https://wiki.archlinux.org/index.php/Systemd-boot#Configuration)
cat <<EOF > /boot/loader/loader.conf
default  arch.conf
timeout  4
console-mode max
editor   1               # to edit the kernal parameters
EOF
# this will help in getting PARTUUID into arch.conf
# blkid -s PARTUUID -o value $root >> /boot/loader/entries/arch.conf
# run it after creating arch.conf below, then move the value into <device-UUID>
# if encrypted, use the partition itself (e.g. /dev/sda3), not /dev/mapper/cryptroot
# https://wiki.archlinux.org/index.php/Dm-crypt/Encrypting_an_entire_system#Configuring_the_boot_loader
# see section on configuring bootloader
cat <<EOF > /boot/loader/entries/arch.conf
title Arch Linux
linux /vmlinuz-linux
initrd /initramfs-linux.img
options cryptdevice=PARTUUID=<device-UUID>:cryptroot cryptkey=/dev/sdb1:vfat:/keys/secretkey root=/dev/mapper/cryptroot
# for non encrypted
# options root=LABEL=arch_os rw
# options root=PARTUUID=xxxx-xxx rw
EOF


# dd bs=512 count=4 if=/dev/random of=/crypto_keyfile.bin
# chmod 000 /crypto_keyfile.bin
# chmod 600 /boot/initramfs-linux*
# cryptsetup luksAddKey /dev/sdX# /crypto_keyfile.bin

edit /etc/crypttab

mkinitcpio -p linux

exit # exit chroot
umount -R /mnt
```

AT THIS POINT REBOOT and login to the new os on hard disk

## First boot

```bash
# change default boot to HARD DISK
# systemctl reboot
echo "nameserver 192.168.0.1" >> /etc/resolv.conf
sed 's/^#TotalD/TotalD/' -i /etc/pacman.conf

# connect to internet
systemctl start NetworkManager
nmcli device wifi list
nmcli device wifi connect $SSID_or_BSSID password $PASSWORD

pacman -Syu
pacman -S sudo

bash -c 'echo "kernel.sysrq=1" >> /etc/sysctl.d/99-sysctl.conf'
# echo "rivendell" > /etc/hostname
hostnamectl set-hostname rivendell-london
# others: mirkwood-work-laptop, thanal-home, bonjikka-nuc
# enable wired-network through netctl if necesary
cp /etc/netctl/examples/ethernet-dhcp /etc/netctl/ethernet
sed -i 's/eth0/enp0s3/' /etc/netctl/ethernet
# edit ethernet link name
ping google.com
```

## User creation

<https://github.com/jasonh9/codeetuts/wiki/Creating-users-on-Arch-Linux>

```bash
visudo
# uncomment `%wheel ALL=(ALL) ALL` -> Make members of group wheel sudoers
useradd -m -G wheel -s /bin/bash murali
# Add user to group `users`
gpasswd -a murali users
passwd murali
ln -s /usr/share/zoneinfo/Reginon/City /etc/localtime
hwclock --systohc
# to make pacman and yay work behind proxy
sudo sh -c 'echo Defaults env_keep += \"http_proxy https_proxy ftp_proxy\" >> /etc/sudoers'
```

## BTRFS

```bash
pacman -S btrfs-progs arch-install-scripts
# Use raid1 for both data and metadata
mkfs.btrfs -m raid1 -d raid1 /dev/sdb /dev/sdc
mount -t btrfs -o subvol=/ /dev/sdb /data
# default subvolume
btrfs subvolume show /data
sudo btrfs filesystem show #no arg required
```

How to create subvolume

```bash
btrfs subvolume create /data/murali

# mout subvolume or snapshot
mount -t btrfs -o subvol=murali /dev/sdb /home/murali/data00
chown murali:murali -R /home/murali/data00
genfstab -U / > /tmp/genfstab.tmp

sudo btrfs subvolume list /data
```

df for brtfs

```bash
btrfs filesystem usage /data
# one more usage alias
btrfs filesystem df /data
# more
btrfs device usage /data
btrfs filesystem du /data
```

FYI to convert btrfs back to single(FYI not required during setup)

```bash
btrfs balance start -f -sconvert=single -mconvert=single -dconvert=single <mount>
btrfs device remove <drive> <mount>
```

## Basic utilities

INSTALL BASIC STUFF TMUX VIM ZSH etc

```bash
sudo pacman --noconfirm -S \
  fakeroot git jshon wget make pkgconf \
  autoconf automake patch expac zsh tmux   \
  python gvim neovim gnu-free-fonts binutils
```

## X server

INSTALL BASIC XSERVER WITH AWESOME

```bash
sudo pacman --noconfirm -S \
  alsa-utils xorg-server xorg-xinit xorg-apps mesa awesome \
  xf86-video-vesa xterm kitty rxvt-unicode xsel xclip xf86-input-synaptics xf86-video-intel \
  xf86-input-libinput

lspci | grep VGA # to see the graphics driver
pacman -Ss xf86-video | less # and install the direver of g-card
# startx should work now
```

## Setup yay

```bash
mkdir ~/yay_install && cd ~/yay_install
wget https://aur.archlinux.org/cgit/aur.git/snapshot/yay.tar.gz
tar zxvf yay.tar.gz
cd yay && makepkg
sudo pacman -U yay*.pkg.tar.zst --noconfirm
mkdir ~/data00/src && cd ~/data00/src
```

## Window manager

### Option 1 : get all your confing in one shot

```bash
git clone 'https://github.com/muralisc/dotfiles'
./dotfiles/install.sh
```

install.sh only fetches zsh plugins for now: to link the config files, uncomment
`symlink_files` at the bottom of it first

### Option 2: test awesomewm

```bash
sudo pacman -S awesome
echo "exec awesome" > ~/.xinitrc
startx
```

check journalctl if errors

### Option 3: bspwm

```bash
yay -S bspwm sxhkd

install -Dm755 /usr/share/doc/bspwm/examples/bspwmrc ~/.config/bspwm/bspwmrc
install -Dm644 /usr/share/doc/bspwm/examples/sxhkdrc ~/.config/sxhkd/sxhkdrc
echo "exec bspwm 1> ~/.bspwm.out 2> ~/.bspwm.err" > ~/.xinitrc
startx
```

once barebones is working,

- LINK .xprofile from muralisc/dotfiles
- LINK .xinitrc from muralisc/dotfiles

Check  ~/.bspwm.out  ~/.bspwm.err for issues

### Change virtual terminal

```bash
chvt
```

### Auto-login

enable auto-login - use sddm

```bash
yay -S sddm
systemctl enable sddm.service
```

### Setup AWESOME WM

```bash
yay -S vicious light-git rxvt-unicode urxvt-perls urxvt-resize-font-git urxvt-vtwheel --noconfirm
# i love conveniance: alt-tab, lock , menu
pushd /tmp
  git clone https://github.com/Boruch-Baum/morc_menu/
  pushd morc_menu
  sudo make install
  popd
popd
# install morc_menu from github
git clone https://github.com/Boruch-Baum/morc_menu /tmp/morc_menu
# Read  :  https://wiki.archlinux.org/index.php/xdg-menu#xdg_menu
yay -S --noconfirm dmenu2 rofi-git i3lock archlinux-xdg-menu
sudo systemctl reboot
# check awesome working
```

## Laptop lid

prevent suspend when lid is closed

```bash
sudo sed -i 's/#HandleLidSwitch=.*/HandleLidSwitch=ignore/' /etc/systemd/logind.conf
```

# Part 2: Apps

## Fonts

Good font is very important

```bash
yay -S --noconfirm ttf-ubuntu-font-family
# needed for bold
yay -S --noconfirm ttf-dejavu
# Another font of choice
# Fira Mono from firefox
yay -S ttf-fira-mono ttf-crimson-pro ttf-fira-code
# Lot of fonts patched with some icons(4GB), or clone github and just install "FiraCode Nerd Font"
y -S ttf-firacode-nerd otf-firamono-nerd
# Some good icons in here:
yay -S woff2-font-awesome
# To See font charmap
yay -S font-manager
```

## Audio

just get the audio working !!!

pipewire replaces pulseaudio: pipewire-pulse gives the pulse-compat socket,
pipewire-alsa gives ALSA-app compat, pipewire-jack gives jack-app compat,
wireplumber is the session manager. Do NOT also install pulseaudio/pulseaudio-alsa -
running real pulseaudio alongside pipewire makes them fight over the ALSA device
(broke chrome/youtube playback on rivendell-laptop, 2026-07)

```bash
yay -S --noconfirm pavucontrol pipewire pipewire-alsa pipewire-pulse pipewire-jack wireplumber
yay -S --noconfirm pa-applet-git # for onscreen vol control ; talks fine to pipewire-pulse's pulse-compat socket
yay -S --noconfirm alsa-utils  # for alsamixer
```

## Bluetooth and wifi

```bash
# bluetooth wifi
yay -S --noconfirm bluez iw blueman-git bluez-utils
# use --experimental in bluetooth service

# when things break down ( for external wifi dongle)
yay -S --noconfirm mt7601u-git
```

## Graphics

```bash
# i love more beauty ; graphics stuff
yay -S --noconfirm bumblebee nvidia lib32-mesa-libgl lib32-nvidia-utils bbswitch
y -S lib32-nvidia-utils nvidia lib32-nvidia-libgl steam
yay -S radeon-profile
```

## Screen

```bash
y -S redshift
# accessibility when i am sitting faar away
yay -S --noconfirm xzoom
y -S xzoom rxvt-unicode-truecolor
```

## Keyboard, mouse and touchpad

```bash
# i dont like mouse
# keynav is deprecated, warpd is better
yay -S --noconfirm warpd-git keynav-git
# vimium for linux
https://github.com/AlfredoSequeida/hints
# but for gaming mouse is needed, add solar for connecting logitech unifying mouse
yay -S --noconfirm solaar
# i like to type better; keylogger ;)
yay -S --noconfirm logkeys-git
y -S onboard # on screen keyboard
go install -tags portal,x11 github.com/unrud/remote-touchpad@latest
xkeysnail
yay -S autokey-gtk
# m17n Multilingualization
```

### Enable touch pad clicks

- 1 left clicnk
- 2 middle click
- 3 right click

From terminal

```text
Option "TapButton2" "3"
Option "TapButton3" "2"
```

Permanantly, in `/usr/share/X11/xorg.conf.d/*synaptics.conf`

```text
Option "TapButton2" "3"
Option "TapButton3" "2"
```

## Desktop

```bash
yay -S dunst
# i love beauty
yay -S --noconfirm picom lxappearance
# beautiful icon and mouse
yay -S --noconfirm adwaita-x-dark-and-light-theme bibata-cursor-theme numix-icon-theme-git
# for the tinkering me
yay -S --noconfirm xorg-xprop xorg-xev xorg-xwininfo
```

### Awesome menu

use xdg_menu for archmenu.lua for awesoem wm

```bash
# https://wiki.archlinux.org/index.php/Xdg-menu#Awesome
xdg_menu --format awesome --root-menu /etc/xdg/menus/arch-applications.menu >~/.config/awesome/archmenu.lua
```

### OPENBOX

```bash
y -S archlinux-xdg-menu
y -S xdg-utils-mimeo
y -S tint2
y -S dockbarx
```

## Disks and USB

### Disk usage

DISK DATA ANALYSERS - nnn, ncdu(backup)

- du-dust is not reccursive
- dua-cli do not have spwan shell at current dir

```bash
y -S nnn ncdu
# ncdu as backup
# nnn -T a  -> same purpose as `dua i`
# in ranger -> `vdcv` to get size in folder and `os` to sort by size
y -S dua-cli # -- command line fize size analyse
rmlint # remove duplicate files
```

### Disk health

```bash
# smartmontools
sudo smartctl -a /dev/sda  # disk tools
```

### USB, phone and boot

```bash
# usb device automount using ( devmon )
yay -S --noconfirm udiskie
# when friends who use windows comes over, exfat for (linux macos)usb with files > 4GB
yay -S --noconfirm ntfs-3g exfat-utils
# MOBILE
yay -S --noconfirm jmtpfs
# Edit the UEFI menu
yay -S --noconfirm efibootmgr
```

## Monitoring

```bash
# System Metrics monitors
yay -S --noconfirm htop glances vnstat
yay -S netdata
# monitor network for threats 
nethogs
bandwhich
# get system configuration
yay -S inxi
yay -S lnav
# web interface for system health
docker run -d --restart="always" -p 61208-61209:61208-61209 -e TZ="${TZ}" -e GLANCES_OPT="-w" -v /var/run/docker.sock:/var/run/docker.sock:ro -v /run/user/1000/podman/podman.sock:/run/user/1000/podman/podman.sock:ro --pid host nicolargo/glances:latest-full
```

## Cron and time sync

```bash
# for crontabs
yay -S --noconfirm cronie
sudo systemctl enable cronie
# setup ntp to sync time
yay -S ntp
sudo systemctl enable ntpd
sudo systemctl start ntpd
```

## Network and file sharing

```bash
# Use ufw for main desktop as it cannot connect to 5G!
ufw

# enable syncthing
yay -S --noconfirm syncthing syncthing-gtk
# remote tools ( use tigervnc/barrier instead of KVM switch for keyboard and mouse sharing )
yay -S --noconfirm tigervnc

# use smb instead of sshfs
yay -S --noconfirm samba
systemctl enable smb.service
systemctl start smb.service
```

## Command line basics

```bash
# most basic stuff
# unrar is very helpful exp in coverting .cbr to .jpg
yay -S --noconfirm \
  sed rsync tar gzip unrar gawk \
  gcc gdb gnuplot grep groff openssh unzip
systemctl enable sshd.service

# For easy file renaming
yay -S --noconfirm perl-rename vimv nomino # See other renamers in https://github.com/yaa110/nomino/wiki/Benchmark
y -S dateutils # for datediff
# generic colorizer
y -S grc
```

see cheat sheets for more commands

## Shell

```bash
# get
git clone https://github.com/akinomyoga/ble.sh ~/src/ble.sh
git clone https://github.com/zsh-users/zsh-autosuggestions
```

### Directory jumping

```bash
y -S --noconfirm zoxide # alternatives (see below): 
```

`<tool>(stars)`

- clvv/fasd (archived) (adv: fasd offers word completion!!!)
- wting/autojump(15.8k), 
- ajeetdsouza/zoxide(13.3k) -> 40k now
- rupa/z(15.9k)
- marlonrichert/zsh-autocomplete(4.5k)

## File managers

```bash
# Filemanagers - RANGER and nnn , neovim(oil.nvim)
yay -S --noconfirm \
	ranger-git w3m ffmpeg ffmpegthumbnailer \
        imagemagick mediainfo ueberzug #(https://github.com/jstkdng/ueberzugpp)

# A filemanager
yay -S --noconfirm thunar #didnt like pcmanfm
yay -S --noconfirm tumbler # thunar thumbnail service

# preview files using fzf (even images in ssh)
# $ fzf --header 'E to edit' --preview='pistol {}' --bind 'E:execute(vi {})'
go install github.com/doronbehar/pistol/cmd/pistol@latest
yay -S chafa # pistol-git
```

## Languages

```bash
# Install lang support
yay -S --noconfirm nodejs npm go
# i have java ; but we need it anyway :(
yay -S --noconfirm jre8-openjdk

# install RUST
curl https://sh.rustup.rs -sSf | sh
```

## Git and diff

```bash
# for terminal git and git-gui, use tig(and not magit), it supports good diffs, also Gittyup and gitfiend
yay -S --noconfirm tk
# git ui -> FredrikNoren/ungit
sudo npm install -g ungit

cargo install \
    fd-find ripgrep git-delta difftastic
# difftastic = diff-so-fancy > icdiff > git-delta > git diff
y -S clang icdiff diff-so-fancy # clang includes clang-format
# get diff-so-fancy
git clone https://github.com/so-fancy/diff-so-fancy ~/src/diff-so-fancy
```

## Editors and AI

```bash
yay -S --noconfirm \
        code # visual studio code for Claude.ai integration

# Markdown preview
npm install -g vmd
```

Model favorites

- openrouter/deepseek/deepseek-v4.1-flash-1214 (favorite)
- openrouter/qwen/qwen4-35b-a3b (favorite)

## Security

- <https://2buntu.com/articles/1503/pgp-and-ssh-keys-generate-export-backup-and-restore>
- <http://www.integralist.co.uk/posts/security-basics.html>
- <https://alexcabal.com/creating-the-perfect-gpg-keypair>

```bash
yay -S --noconfirm gnupg pass
# extenstion for firefox
yay -S --noconfirm browserpass browserpass-firefox
# store system secrets
yay -S libsecret seahorse
```

### Restore gpg keys and pass

```bash
# get the gpg file from location
# check pass in mobile for the password
gpg --decrypt file.gpg > file.tar
# Bad session key error is due to wrong password
tar xf $filename_tar

gpg --list-keys # see theLinuxCommand line for details
gpg --edit-key $key_id # then trust and quit

# for pass
REPONAME=""
git clone https://bitbucket.org/muralisc/$REPONAME
mv $REPONAME .password-store
```

## Mail and accounting

```bash
# email clients
yay -S neomutt
# i need to send mail notifications  for my projects
y -S msmtp
# accounting
yay -S --noconfirm ledger
```

## Browser

```bash
# Using chromium for passkeys
yay -S --noconfirm yajl chromium 
```

Firefox nays

- firefox do not support easy opening of profiles !!
- Not easy to search tabs, can be solved with vimium though

Chrome

- Chrome do not support bookmark sync ! - fixed with browser-bookmark.md in obsidian ?

## Documents and notes

```bash
# i love to learn
# install zathura for backup, use firefox for normal usage, it even shows comments
yay -S --noconfirm zathura zathura-pdf-poppler zathura-ps # pdfunite is part of poppler and is used often by me
yay -S --noconfirm anki
yay -S obsidian noto-fonts-emoji-blob
yay -S libreoffice-fresh
xournalpp
# parse pdf table ; useful for getting tables from
https://github.com/tabulapdf/tabula
```

## Images

```bash
# for the creative me
yay -S --noconfirm inkscape gimp
# view images , manipulate image metadata
y -S sxiv feh qimgv perl-image-exiftool
art-rawconverter # port of rawtherapee with exifsupport
rawtherapee # what is better here: good export settings
darktable # can export CR3 with metadata, but no good export settings.
```

### Photomanagement

Tried

- photonix # ( because it lets me keep the folder structure )
  - browser app is not good, videos are not indexed :(
- photoprism 
  - used to keep crashing :( 
  - but now this is better

current:

- <https://github.com/immich-app/immich> # - sync images to server
- pigallery2 # for folder acceess, also used by memory script
  - from https://github.com/pluja/Selfhosted-Google-Photos-Alternative)
  - https://github.com/bpatrik/pigallery2#11-install-and-run-with-docker-recommended
  - personal repository: 
  - https://github.com/muralisc/pigallery2-photos

## Music and video

```bash
# movies tv songs, mp3 tag
yay -S --noconfirm mpd mpc ncmpcpp mpv quodlibet beets puddletag # quodlibet includes exfalso
systemctl --user start mpd
# get mpv script
curl -o ~/.config/mpv/scripts/delete_file.lua \
https://raw.githubusercontent.com/zenyd/mpv-scripts/master/delete_file.lua
# old stuff
yay -S --noconfirm subliminal # subtitle stuff
y -S mkvtoolnix-cli # for use with gerbera, mux the srt(subtitle) so that it can be easily shown
```

### Video editing

```bash
yay -S --noconfirm kdenlive kdebase-runtime
# for icons use oxygen theme in kdenlive menu > settings > icon theme
# CHECKOUT OLIVE video editor
```

### Screen recording and streaming

```bash
# screen recorder
y -Syy simplescreenrecorder
y -S obs-studio nginx-rtmp-sergey-git
# Connect camera to linux as web cam
# https://www.crackedthecode.co/how-to-use-your-dslr-as-a-webcam-in-linux/
# show keys pressed screen record
y -S key-mon
# for key display while editing
https://github.com/wavexx/screenkey
```

### Self hosted music

song player - self hosted : https://github.com/basings/selfhosted-music-overview

- ampache <https://github.com/ampache/ampache>
  - best search
- airsonic <https://github.com/airsonic-advanced/airsonic-advanced>
  - Advanced serach avaialable, but no serch for playcount
- Gonic <https://github.com/sentriz/gonic>
  - only server 
  - no web ui
- Navidrome <https://github.com/navidrome/navidrome>
  - With LLM: Very good smart playlists
  - Manually: rudimentary search

iOS clients

- Amperfy
  - better for creating playlists: allows duplicate songs
  - remembers previously played songs, so you can go back
- Aura
  - no duplicates in playlists
  - doesn't remember previous songs (can't go back)

Android Client

- Tempus

Google TV Client

- NaviDream

## Downloads

```bash
#linux commandline dcpp client
yay -S --noconfirm ncdc
# torrent search
https://github.com/baairon/torlink
```

## Self hosted and other

```bash
# file browsers
https://github.com/sigoden/dufs - # useondemand docker
https://github.com/restic/restic # backup to s3
https://github.com/opf/openproject-deploy # trac user management is tricy
    docker-compose -p openproject up -d
https://github.com/muralisc/personal_metrics.git
https://github.com/trailofbits/algo
electrum
```

# About this file

Converted from the old `bin/archlinux` script (plan from 2026-12-30). Still to do:

- Phase 2: prune likely dead items (netctl, bumblebee, urxvt, synaptics) and
  compare with what is installed on rivendell
- Phase 3: maybe the same for bin/macos and bin/android, as their own files

Decided against: separate package lists + a diff script (every app in two places)
