---
layout: default
title: Release runbook
nav_order: 15
---

# Runbook: release a new version of CytoGateR on AWS

Builds a new Docker image, stores it in ECR, and installs it on the EC2 machine behind the load
balancer. Allow about 30 minutes. **Users lose their sessions in step 6**, so agree a time first.

```
Browser          --> Load balancer :443 --> EC2 machine :3838 --> CytoGateR container
Your laptop      --> ECR (image) --------> EC2 machine downloads it
```

| What | Value |
|---|---|
| AWS account / region | `318710736219` / `ca-central-1` |
| EC2 machine | `cytogater`, `i-0b46868abf53a74b7`, `m7i.4xlarge` |
| Image repository (ECR) | `318710736219.dkr.ecr.ca-central-1.amazonaws.com/cytogater` |
| Load balancer (ALB) | `arn:aws:elasticloadbalancing:ca-central-1:318710736219:loadbalancer/app/cytogater/4cd913c48d258aa0` |
| Target group | `cytogater-web`: machine on port 3838, health check `GET /` expects 200 |
| App address | <https://cytogater.servicehosting.ca> (open to everyone) |
| Certificate (ACM) | `arn:aws:acm:ca-central-1:318710736219:certificate/1b35b56d-ad3e-4951-ab64-51774c0c5a38` |

## Before you start

You need:

- Ubuntu (WSL) with the AWS CLI, and an AWS sign-in with the `Usask_Power_User` role
- Docker Desktop, open
- AWS's Session Manager plugin, only for the direct connection under "If something goes wrong"

Run every command in **Ubuntu (WSL)**, from the CytoGateR folder:

```bash
cd /mnt/c/Users/Abdo/Documents/CytoGateR
aws sso login --profile default      # open the link it prints in your browser
```

The commands use `docker.exe` because plain `docker` cannot reach Docker Desktop from this Ubuntu.

## 1. Choose the version number

Versions are `MAJOR.MINOR.PATCH`. Never reuse a number.

| Change | Example | From 0.1.0 to |
|---|---|---|
| Bug fix only | Fix a plot error | `0.1.1` |
| New feature | Add a clustering method | `0.2.0` |
| First official release, or a change that breaks how people use it | Thesis version | `1.0.0` |

See what already exists:

```bash
aws ecr list-images --repository-name cytogater --region ca-central-1 --filter tagStatus=TAGGED --query 'imageIds[].imageTag' --output text
```

The steps below use `0.2.0` as the example. Set yours once; keep the same window open:

```bash
VERSION=0.2.0
```

## 2. Commit the code

The image is built from the files on your computer, committed or not. Commit first, so that every
version can be traced to its code. This should print nothing:

```bash
git status --short
```

## 3. Build and test

```bash
docker.exe build -t cytogater .
docker.exe build --target test -t cytogater-test .
docker.exe run --rm cytogater-test
```

**Stop if a test fails.** Skipped tests are normal: Bonsai's need its code, which is not in the image.

## 4. Upload the image to ECR

```bash
bash deploy/docker/push_ecr.sh "$VERSION"
```

It ends with `Pushed.` It refuses a version that already exists.

Mark the same code in git:

```bash
git tag "v$VERSION"
git push origin "v$VERSION"
```

## 5. Turn the machine on

```bash
bash deploy/aws/cytogater.sh start
```

Skip this if `bash deploy/aws/cytogater.sh status` says `running`. If it was off, wait about a minute.

## 6. Install the version

Tell users first: this restarts the app.

```bash
bash deploy/aws/cytogater.sh update "$VERSION"
```

It should end with `Version 0.2.0 is running.` If the download fails, the old version keeps running.

## 7. Check it

1. Wait for the load balancer. After a restart this takes up to about 3 minutes:

   ```bash
   bash deploy/aws/cytogater.sh status
   ```

   Go on when it says `Load balancer sees the app as: healthy`.
2. Open <https://cytogater.servicehosting.ca>.
3. Upload `tests/testthat/test_PBMC_10k_v2.fcs`, click **Run Analysis**, and check that the QC table
   and the t-SNE plot appear.
4. Choose **Bonsai** under **05 Clustering Analysis** and click **Run Clustering** (a separate button from
   Run Analysis). After about 2 minutes the **Bonsai Tree** tab should show the tree.

## 8. Finish

Tell users it is ready. When nobody needs the app, turn the machine off:

```bash
bash deploy/aws/cytogater.sh stop
```

The machine costs about US$0.90 per hour while on. While it is off, the app address shows a 503 error.
The load balancer is billed separately, all the time, even while the machine is off.

## Roll back

Install the previous version. It is still in ECR, so nothing needs building:

```bash
bash deploy/aws/cytogater.sh update 0.1.0
```

Then repeat step 7.

## If something goes wrong

| What you see | What to do |
|---|---|
| `Token has expired` or `No CytoGateR machine found` | `aws sso login --profile default` |
| `No local image. Is Docker running?` | Open Docker Desktop, then repeat step 3 |
| `Version ... is already in ECR` | Choose a higher number |
| `The stub received bad data` | Use `push_ecr.sh`, not `docker login` by hand |
| `update` fails right after `start` | Wait a minute and run it again |
| Page does not load at all (times out) | Check that the machine is on with `status`, then try the direct connection below |
| Upload fails with `403 Forbidden` | The web firewall is blocking it: check that the upload exemption is still there ("Web firewall" below) |
| 502 or 504 error | The app is starting or has stopped. Run `status`; if it stays unhealthy, read the log or roll back |
| 503 error | The machine is off, or not registered with the load balancer. Run `status` |
| `unhealthy` for over 5 minutes | Run `update` again. It opens port 3838 to the load balancer |

**Read the app's log.** Open a shell on the machine:

```bash
aws ssm start-session --target i-0b46868abf53a74b7 --region ca-central-1 --profile default
```

Then, on the machine: `sudo docker logs --tail 100 cytogater`

**Direct connection**, which skips the load balancer. Keep the window open and
browse to <http://localhost:3838>:

```bash
bash deploy/aws/cytogater.sh open
```

## Load balancer setup (done 2026-12-23)

`deploy/aws/terraform/main.tf` gives the load balancer its own firewall group, lets only the load
balancer reach the app's port, registers the machine, and sets the idle timeout to 1 hour (at the
default 60 seconds, Shiny users are disconnected). HTTPS (port 443) serves the app; HTTP (port 80) only
redirects to it. The target group and the certificate were made by hand and are not in Terraform.

To change it, edit `main.tf`, then:

```bash
cd deploy/aws/terraform
terraform plan
```

Run `terraform apply` only if the plan shows what you expect. If it says `must be replaced` or
`destroy`, stop. `terraform destroy` deletes the machine **and** the load balancer, and its address.

### Domain and certificate

`servicehosting.ca` is in Route 53 in **another AWS account**; its admin keeps two records for this app:

| Record | Type | Purpose |
|---|---|---|
| `cytogater` | CNAME | Points to the load balancer |
| `_1971e483218848e2ddedcc158b0766dd.cytogater` | CNAME | Proves control of the name. **Never delete it:** AWS needs it to renew the certificate |

The certificate runs to 2027-07-09 and AWS renews it by itself while that second record exists. If the load
balancer is ever recreated, its address changes and the first record must be updated.

### Web firewall (AWS WAF)

The load balancer was created with a web firewall, `CreatedByALB-cytogater`, using three AWS rule sets. Its
`AWSManagedRulesCommonRuleSet` blocks any request over about 8 KB, which stopped every file upload. Since
2026-12-23 that rule set has a scope-down statement that skips `POST` requests to
`^/session/[0-9a-f]+/upload/[0-9a-f]+$`, Shiny's upload address. The other two rule sets still check uploads,
and all three check everything else. The firewall is not in Terraform: if it is recreated, add the exemption
again. Changes take a minute or two to reach the load balancer.

## Security: public data only

- **Anyone on the internet can open and use the app.** It has no login. This was chosen because all data
  in it is public. To limit it again, set `app_cidrs` in `main.tf` (campus is `128.233.0.0/16`).
- **Uploads are encrypted up to the load balancer (HTTPS)**, then travel as HTTP inside the private
  network to the machine. With no login, still never upload patient, unpublished or other sensitive data.
- Everyone shares one machine, so a heavy job by one visitor slows down the others.
