# dotfiles

My dotfiles leverage [chezmoi](https://www.chezmoi.io/) to manage:

* MacOS work machine
* WSL2 Ubuntu system under Windows 11
* Fedora homelab server

I previously use Linux as my primary machine and under those circumstances I rolled with a minimal [Fedora](https://fedoraproject.org/) setup.
I now use [Homebrew](https://brew.sh/) as the package manager on MacOS and WSL.
This is purely for the convenience of having identical Emacs versions since I'm often using features from the most recent release.
In all cases I've slowly steered away from super complex configurations in favor of using default functionality.
Low-config, composable tools have become increasingly valuable as life pressures restrict time to fiddle.

## MacOS work machine
Not much to say here... chezmoi takes care of installing [Homebrew](https://brew.sh/) packages and global [mise](https://mise.jdx.dev/) tool versions.
It also manages my `zshrc`, `psqlrc` git and ssh configs.
There is some additional corporate configuration that must be done manually on a fresh install.
In particular install the following app via IRU:

* Claude
* Docker Desktop
* Ghostty
* Google Chrome
* Google Drive
* Slack

## Windows Host and WSL2
I don't manage the host Windows 11 system with chezmoi because configuration is minimal and I only install a few packages using Winget.

> [!NOTE]
> You may need to update the Windows Store before Winget works properly.


``` powershell
winget install Bitwarden.Bitwarden
winget install Anthropic.Claude
winget install Google.Chrome
winget install Discord.Discord
winget install Valve.Steam
```

Then setup WSL2 which defaults to Ubuntu.
A few other linux distros are supported but Canonical works closely with Microsoft for WSL so it is probably the most stable.

``` powershell
wsl --install
```

After setting up a username and password, you'll need to restart before using your Linux subsystem.
Once inside, you can install Chezmoi and initialize with this repository directly:

``` shell
sudo snap refresh
sudo snap install chezmoi --classic
chezmoi init https://github.com/xcapaldi/dotfiles.git
```

## Chrome extensions
Personal Chrome extensions live in `chrome-extensions/`.
chezmoi ignores this directory, so Chrome loads each extension from the source directory.

* `conventional-comments` adds a [Conventional Comments](https://conventionalcomments.org/) label toolbar to GitHub and GitLab comment boxes.

To load an extension:

1. Open `chrome://extensions`.
2. Turn on **Developer mode**.
3. Click **Load unpacked**.
4. Press **Cmd+Shift+G**, paste the path (for example `~/.local/share/chezmoi/chrome-extensions/conventional-comments`) and click **Select**.
   The file picker hides dot directories, so type the path.

After you change an extension, click the reload icon on its card in `chrome://extensions` and refresh the page.

## Claude (Code)

When possible add a [Claude Code Marketplace](https://code.claude.com/docs/en/plugins/create-marketplace) directly to `settings.json` in `extraKnownMarketplaces`.
Claude Code is then responsible for updating the plugins contained.
This is especially important for Claude Code because plugins can contain MCP server definitions, Skills, Hooks, Agents and [Mods](https://code.claude.com/docs/en/plugins/mods/overview).
Other coding harnesses don't support this layout (or even Mods at all).
For the occasional skill or tooling not exposed as part of a marketplace, use [Chezmoi](https://www.chezmoi.io/user-guide/include-files-from-elsewhere/)'s `.chezmoiexternal.toml` to manage those skills or resources.
Github CLI has [it's own tool](https://cli.github.com/manual/gh_skill), `gh skill`, which is useful for `gh skill preview` and `gh skill publish` but since it only works with Github, we rely on Chezmoi for more generic management.
In addition, we can have our own marketplace for personal plugins we may want to manage via that interface.

## Homelab

### OS and tools
Install [Fedora Server (44)](https://fedoraproject.org/server/) with no `root` user AND with encrypted harddrive.
This will automatically run [Cockpit](https://cockpit-project.org) which is very nice for remote management.

Can access Cockpit UI at `https://ip-address-of-machine:9090`.

Install [Docker](https://docs.docker.com/engine/install/fedora/#set-up-the-repository)
- Set up the repository: `sudo dnf config-manager addrepo --from-repofile https://download.docker.com/linux/fedora/docker-ce.repo`
- Install latest version: `sudo dnf install docker-ce docker-ce-cli containerd.io docker-buildx-plugin docker-compose-plugin`
- Start docker engine automatically: `sudo systemctl enable --now docker`

### Immich
Install [Immich](https://docs.immich.app/overview/quick-start/).
Follow the [post-install guide](https://docs.immich.app/install/post-install):

- Navigate to `http://<machine-ip-address>:2283` and create an admin user.

### Backups

I want to backup Immich's database and the raw images to my desktop.
In the future I may want a 2-way synchronization for my recipe store.
I tried Syncthing but found it far to complex.
Since this is a local network I'll just rely on shared drives

#### Samba

```sh
sudo dnf install samba
sudo systemctl enable --now smb
```

#### Define the share

`sudo vi /etc/samba/smb.conf` and append at the bottom:

```
[immich]
    path = /home/admin/immich-app/library
    browseable = yes
    read only = yes
    valid users = admin
```

#### Allow SELinux to serve it

```sh
sudo setsebool -P samba_export_all_ro on
```

#### Set a Samba password

```sh
sudo smbpasswd -a admin
```

#### Open the firewall

```sh
sudo firewall-cmd --permanent --add-service=samba
sudo firewall-cmd --reload
```

#### Test and restart

```sh
sudo testparm
sudo systemctl restart smb
```

#### Map it on Windows

On the desktop go to Explorer -> This PC -> Map network drive -> `\\server-ip\immich` -> tick "Connect using different credentials" and "Reconnect at sign-in".
Enter the Samba username and password from step 5.
Confirm you can see `library`, `upload` and `backups`.

#### Create the copy script

Save the following as `immich-backup.bat`:

```
robocopy \\server-ip\immich\library C:\Users\xavie\immich-backup\library /E /XO /R:2 /W:5 /LOG+:C:\Users\xavie\immich-backup\log.txt
robocopy \\server-ip\immich\upload C:\Users\xavie\immich-backup\upload /E /XO /R:2 /W:5 /LOG+:C:\Users\xavie\immich-backup\log.txt
robocopy \\server-ip\immich\backups C:\Users\xavie\immich-backup\backups /E /XO /R:2 /W:5 /LOG+:C:\Users\xavie\immich-backup\log.txt
```

#### Run it once by hand for the bulk backup

#### Schedule it

In Task Scheduler -> Create Basic Task -> Daily -> Start a program -> point to `immich-backup.bat`.
Leave it on "Run only when user is logged in".
Once the task is created, edit it and under Properties -> Settings, enable "Run task as soon as possible after a scheduled start is missed".

### Recipe collection (2-way share)

The Immich share above is read-only and one-way (homelab to desktop).
For the recipe collection I want both machines to edit the same files directly, so there is no sync step and no risk of conflicting copies.
This reuses the Samba server set up for Immich; just add a second, writable share.

#### Create the folder

```sh
mkdir -p /home/admin/recipes
```

#### Define the share

`sudo vi /etc/samba/smb.conf` and append at the bottom:

```
[recipes]
    path = /home/admin/recipes
    browseable = yes
    read only = no
    valid users = admin
```

#### Allow SELinux to serve it read-write

```sh
sudo setsebool -P samba_export_all_rw on
```

#### Test and restart

```sh
sudo testparm
sudo systemctl restart smb
```

The firewall rule for Samba is already open from the Immich setup, so no change is needed there.

#### Map it on Windows

On the desktop go to Explorer -> This PC -> Map network drive -> `\\server-ip\recipes` -> tick "Connect using different credentials" and "Reconnect at sign-in".
Enter the same Samba username and password used for the Immich share.
Edit recipes directly on this drive from the desktop; the homelab sees the same files immediately since it is one shared folder, not a copy.

