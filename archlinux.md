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
