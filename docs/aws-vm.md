---
layout: default
title: Running on an AWS VM
nav_order: 14
---

# Running CytoGateR on an AWS virtual machine

CytoGateR can run on a cloud VM (an EC2 instance) instead of a laptop. You still use it in
your web browser. The VM's CPUs and memory do the work, and nothing runs on your own computer.
This page covers AWS, but the setup script works on any Ubuntu 24.04 x86_64 VM.

## What gets faster, and what does not

- **Several jobs at once.** Clustering, t-SNE/UMAP and Bonsai run in background R workers.
  The laptop setup has 2. The VM gets half its vCPUs (8 on a 16-vCPU VM), so several analyses,
  or several lab members, can run at the same time without waiting.
- **Bigger files and samples.** More memory means larger event samples and t-SNE/UMAP runs
  that would not fit on a laptop.
- **Bonsai** runs natively on Linux with MPI (no WSL). One Bonsai run is no faster above
  4 MPI processes (see `BONSAI_USER_SETUP_INSTRUCTIONS.md`). On a VM it gains from a faster CPU
  and from running alongside other jobs, not from extra cores.

## Quick start: the lab's machine

Created 2026-12-23 in the USask AWS account with `deploy/aws/terraform`: `m7i.4xlarge` (16 vCPU,
64 GB, US$0.90 per hour while on), Amazon Linux 2023, CytoGateR in Docker with Bonsai. Use it from WSL.

**Once per computer** (Ubuntu/WSL), install AWS's Session Manager plugin, which makes the
connection. It works from anywhere, not only campus:

```bash
curl -fsSo /tmp/smp.deb https://s3.amazonaws.com/session-manager-downloads/plugin/latest/ubuntu_64bit/session-manager-plugin.deb
sudo dpkg -i /tmp/smp.deb
```

**Each time**, from the CytoGateR folder:

```bash
aws sso login                          # when the sign-in has expired
bash deploy/aws/cytogater.sh start
bash deploy/aws/cytogater.sh open      # keep open; browse to http://localhost:3838
bash deploy/aws/cytogater.sh stop      # when finished: billing per hour ends
```

Closing the browser or the tunnel does **not** turn the machine off. Close CytoGateR on your own
computer first if it already uses port 3838.

### Installing a new version

Follow the [release runbook](release-runbook.md): build, push to ECR, install, check, roll back. It also
covers the load balancer in front of the machine, which gives the app a public web address.

To change the size, edit `instance_type` in `deploy/aws/terraform/main.tf` and run `terraform plan`,
then `terraform apply`, in that folder (first time on a computer: create `state.s3.tfbackend` with the
state bucket's settings and run `terraform init -backend-config=state.s3.tfbackend`).
`terraform destroy` deletes the machine and everything on it, but not the ECR repository, which was made
by hand. A new machine needs Bonsai's code in `/opt/bonsai` (see below) before `update`.

The rest of this page explains setting up a machine by hand.

## 1. Before you start

- **Data rules.** Check with the University of Saskatchewan (ICT / research computing) which
  data may be stored on this AWS account. Use the Canada (Central) region, `ca-central-1`,
  so data stays in Canada. If the FCS files are from patients, ask before uploading any.
- **Cost.** You pay for every hour the VM runs, including idle hours. **Stop** the VM in the
  EC2 console when you finish. Stopped, it costs only its disk (about US$8/month for 100 GB).
  Ask whoever manages the account to set a budget alert.

## 2. Create the VM (EC2 console)

In the AWS console, region **Canada (Central)**, go to **EC2 > Launch instance**:

| Setting | Value |
|---|---|
| Name | `cytogater` |
| Image (AMI) | **Ubuntu Server 24.04 LTS**, architecture **64-bit (x86)** |
| Instance type | `m7i.4xlarge` (16 vCPU, 64 GB): recommended. For a first test: `m7i.2xlarge` (8 vCPU, 32 GB) |
| Key pair | Create one (RSA, `.pem`), and keep the downloaded file safe |
| Network | `Primary_VPC`, `Public_Subnet_1A`, public IP on. Security group allowing **SSH (port 22) from campus only** (`128.233.0.0/16`). Open no other ports |
| IAM instance profile | `DefaultEC2InstanceProfile` (created by the university) |
| Storage | 100 GB gp3 |

Use x86 (`m7i`, `c7i`, `r7i`), not ARM (`m7g`, Graviton): the prebuilt R packages the
setup uses are for x86. For more memory per CPU (very large files) choose `r7i.4xlarge`
(16 vCPU, 128 GB). Look up current hourly prices on the EC2 pricing page for `ca-central-1`.

If the university gives you access through its own sign-in (AWS IAM Identity Center / SSO),
or blocks launching instances, ask its cloud team to create the VM with the settings above.

**SSH works from the campus network only.** The university's network rules block it from elsewhere, and
the USask VPN does not reach AWS machines (USask AWS `terraform-tutorial`, step 1).

## 3. Install with Docker (recommended)

For the lab's own machine use ECR instead ("Installing a new version" above). This is for any other VM.

The [`Dockerfile`](https://github.com/Helmy-Lab/CytoGateR/blob/main/Dockerfile) packs R, every package, Bonsai's Python environment and the app into one
image, which runs the same on any x86_64 Linux machine with Docker. It contains no FCS data and no
Bonsai code. On your computer, from the CytoGateR folder:

```bash
docker build -t cytogater .
docker save cytogater | gzip > cytogater.tar.gz      # about 1 GB
scp -i <key> cytogater.tar.gz deploy/docker/run.sh <user>@<public address>:
```

`<user>` is `ec2-user` on Amazon Linux and `ubuntu` on Ubuntu. On the VM, install Docker
(Amazon Linux: `sudo dnf install -y docker && sudo systemctl enable --now docker`; Ubuntu:
`sudo apt install -y docker.io`), then:

```bash
sudo docker load -i cytogater.tar.gz
sudo bash run.sh
```

For Bonsai, put its code in `/opt/bonsai` (see below) before `run.sh`; it is mounted read-only.
`run.sh` also lifts a stack-size limit that Docker on Amazon Linux sets and Bonsai needs raised.
The image takes about 4 GB of disk, plus the 1 GB file, so give the VM at least 20 GB.

| Task | Command (on the VM) |
|---|---|
| Show the log | `sudo docker logs -f cytogater` |
| Restart | `sudo docker restart cytogater` |
| Update | load the new image, then `sudo bash run.sh` |
| Change workers | `sudo CYTOGATER_WORKERS=6 bash run.sh` |

To run the tests inside the image: `docker build --target test -t cytogater-test .` then
`docker run --rm cytogater-test`.

## 3b. Or install without Docker (Ubuntu 24.04)

Connect from PowerShell on your computer (the address is the instance's **Public IPv4
address** in the EC2 console):

```powershell
ssh -i C:\path\to\cytogater-key.pem ubuntu@<public address>
```

On the VM:

```bash
curl -fsSLO https://raw.githubusercontent.com/Helmy-Lab/CytoGateR/main/deploy/aws/setup_vm.sh
sudo bash setup_vm.sh
```

Add `BRANCH=<branch>` before `bash` to install a branch other than `main`. The script takes
about 15-25 minutes. It installs R and all packages, puts the app in `/opt/cytogater`, and
starts it as a service that comes back after every reboot.

### Bonsai (optional)

Bonsai's code is not downloaded automatically (CC-BY-NC-4.0 licence; see `docs/bonsai.md`).
Download it from Zenodo (<https://doi.org/10.5281/zenodo.20370956>), then copy it to the VM
and run the script again:

```powershell
scp -i C:\path\to\cytogater-key.pem -r C:\path\to\Bonsai-data-representation ubuntu@<public address>:/tmp/bonsai
```

```bash
sudo mv /tmp/bonsai /opt/bonsai
sudo bash setup_vm.sh
```

## 4. Use it

Open an SSH tunnel from your computer and leave the window open while you work:

```powershell
ssh -i C:\path\to\cytogater-key.pem -N -L 3838:127.0.0.1:3838 ubuntu@<public address>
```

Then browse to <http://localhost:3838>. The app listens on the VM only, so the tunnel, which
needs the key, is the only way in. Each lab member who should use it needs SSH access
(their own key, added to `~/.ssh/authorized_keys` on the VM).

The public address changes every time the VM is stopped and started. Attach an **Elastic IP**
if you want a fixed one.

## 5. Look after it (install without Docker)

| Task | Command (on the VM) |
|---|---|
| Show the app's log | `journalctl -u cytogater -f` |
| Restart the app | `sudo systemctl restart cytogater` |
| Update to the latest code | `sudo bash setup_vm.sh` (same `BRANCH=` as before) |
| Change workers / Bonsai cores | `sudo nano /home/cytogater/.Renviron`, then restart |
| Update Ubuntu and R packages | `sudo apt update && sudo apt upgrade` |

Settings in `/home/cytogater/.Renviron`:

- `CYTOGATER_WORKERS`: background R workers shared by all users (default: half the vCPUs).
  Each one is a separate R process with its own copy of the data, so lower it if the VM runs
  out of memory.
- `CYTOGATER_BONSAI_CORES`: MPI processes per Bonsai run (default 4).
- `CYTOGATER_BONSAI_CPUS`: CPU cores for trees above 1,000 cells (default: all).

If you change the instance type, run `sudo bash setup_vm.sh` again so these values follow the
new vCPU count.

## Opening it to the lab without SSH (later)

To give the lab a normal web address with a password, put a web server with HTTPS and sign-in
(for example nginx with the university's single sign-on, or Posit Connect) in front of the app,
and open port 443. Agree this with the university's ICT security team first: the app has no
login of its own.
