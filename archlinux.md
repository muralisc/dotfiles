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
sgdisk -t 1:ef00
sgdisk -t 2:8300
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
sgdisk -t 2:8200 /dev/sda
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
# blkid -s PARTUUID -o value $root >> /boot/loader/enrtries/arch.conf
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
hostnamectl set-hostname (rivendell-london) (mirkwood-work-laptop) (thanal-home) (bonjikka-nuc)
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
  fakeroot git jshon wget make pkg-config \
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
