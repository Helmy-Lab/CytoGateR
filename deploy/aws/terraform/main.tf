# One EC2 machine for CytoGateR in the USask AWS account, in the network the
# university's landing zone created. Steps: docs/aws-vm.md.

terraform {
  required_version = ">= 1.11"
  required_providers {
    aws = {
      source  = "hashicorp/aws"
      version = "~> 6.0"
    }
  }
  # Bucket and key come from state.s3.tfbackend (not in git).
  backend "s3" {}
}

provider "aws" {
  region = "ca-central-1"
  default_tags {
    tags = { Project = "cytogater", Terraform = "True" }
  }
}

variable "instance_type" {
  description = "Must be x86_64 (m7i, r7i, c7i, ...), not ARM"
  type        = string
  default     = "m7i.4xlarge"
}

variable "disk_gb" {
  type    = number
  default = 60
}

variable "ssh_public_key_path" {
  type    = string
  default = "~/.ssh/tftutorial.pub"
}

variable "campus_cidr" {
  description = "USask campus network, the only addresses allowed to SSH"
  type        = string
  default     = "128.233.0.0/16"
}

variable "app_cidrs" {
  description = "Networks allowed to open the app through the load balancer. Open to everyone: the app has no login and holds public data only"
  type        = list(string)
  default     = ["0.0.0.0/0"]
}

variable "domain" {
  description = "Public name of the app. Its DNS record is in the servicehosting.ca zone, in another AWS account"
  type        = string
  default     = "cytogater.servicehosting.ca"
}

data "aws_vpc" "primary" {
  filter {
    name   = "tag:Name"
    values = ["Primary_VPC"]
  }
}

data "aws_subnet" "public_1a" {
  vpc_id = data.aws_vpc.primary.id
  filter {
    name   = "tag:Name"
    values = ["Public_Subnet_1A"]
  }
}

data "aws_ssm_parameter" "al2023" {
  name = "/aws/service/ami-amazon-linux-latest/al2023-ami-kernel-default-x86_64"
}

resource "aws_key_pair" "cytogater" {
  key_name   = "cytogater-key"
  public_key = file(pathexpand(var.ssh_public_key_path))
}

# The app has no login, so its port 3838 is open to the load balancer only.
resource "aws_security_group" "cytogater" {
  name        = "cytogater"
  description = "CytoGateR: SSH from campus only" # changing this text would replace the group
  vpc_id      = data.aws_vpc.primary.id
  tags        = { Name = "cytogater" }
}

resource "aws_vpc_security_group_ingress_rule" "ssh_campus" {
  security_group_id = aws_security_group.cytogater.id
  description       = "SSH from campus"
  ip_protocol       = "tcp"
  from_port         = 22
  to_port           = 22
  cidr_ipv4         = var.campus_cidr
}

resource "aws_vpc_security_group_egress_rule" "https" {
  security_group_id = aws_security_group.cytogater.id
  description       = "HTTPS out: packages, S3, Systems Manager"
  ip_protocol       = "tcp"
  from_port         = 443
  to_port           = 443
  cidr_ipv4         = "0.0.0.0/0"
}

resource "aws_instance" "cytogater" {
  ami                         = data.aws_ssm_parameter.al2023.insecure_value
  instance_type               = var.instance_type
  subnet_id                   = data.aws_subnet.public_1a.id
  vpc_security_group_ids      = [aws_security_group.cytogater.id]
  associate_public_ip_address = true
  key_name                    = aws_key_pair.cytogater.key_name
  iam_instance_profile        = "DefaultEC2InstanceProfile" # lets Systems Manager connect

  metadata_options {
    http_endpoint = "enabled"
    http_tokens   = "required"
  }

  root_block_device {
    volume_type = "gp3"
    volume_size = var.disk_gb
    encrypted   = true
  }

  user_data = <<-EOT
    #!/bin/bash
    dnf install -y docker && systemctl enable --now docker
  EOT

  tags = { Name = "cytogater" }

  lifecycle {
    # Neither may replace the machine: a new Amazon Linux image, or being stopped
    # (a stopped machine has no public IP, which looks like a changed setting).
    ignore_changes = [ami, associate_public_ip_address]
  }
}

# ---- Load balancer ----
# Made in the console on 2026-12-23 with its listener (HTTP 80) and target group
# (cytogater-web). The load balancer and the listener are imported here; the target
# group, the web firewall (WAF) and the certificate are still managed by hand.

import {
  to = aws_lb.cytogater
  id = "arn:aws:elasticloadbalancing:ca-central-1:318710736219:loadbalancer/app/cytogater/4cd913c48d258aa0"
}

import {
  to = aws_lb_listener.http
  id = "arn:aws:elasticloadbalancing:ca-central-1:318710736219:listener/app/cytogater/4cd913c48d258aa0/b03948a9c3ecdd78"
}

# Renews by itself as long as its validation CNAME stays in the servicehosting.ca zone.
data "aws_acm_certificate" "app" {
  domain      = var.domain
  statuses    = ["ISSUED"]
  most_recent = true
}

data "aws_subnet" "alb_1b" {
  id = "subnet-054763da8218d9ff6"
}

data "aws_lb_target_group" "web" {
  name = "cytogater-web"
}

resource "aws_security_group" "alb" {
  name        = "cytogater-alb"
  description = "CytoGateR load balancer"
  vpc_id      = data.aws_vpc.primary.id
  tags        = { Name = "cytogater-alb" }
}

resource "aws_vpc_security_group_ingress_rule" "alb_http" {
  for_each          = toset(var.app_cidrs)
  security_group_id = aws_security_group.alb.id
  description       = "App users"
  ip_protocol       = "tcp"
  from_port         = 80
  to_port           = 80
  cidr_ipv4         = each.value
}

resource "aws_vpc_security_group_ingress_rule" "alb_https" {
  for_each          = toset(var.app_cidrs)
  security_group_id = aws_security_group.alb.id
  description       = "App users, HTTPS"
  ip_protocol       = "tcp"
  from_port         = 443
  to_port           = 443
  cidr_ipv4         = each.value
}

resource "aws_vpc_security_group_egress_rule" "alb_to_app" {
  security_group_id            = aws_security_group.alb.id
  description                  = "To the app"
  ip_protocol                  = "tcp"
  from_port                    = 3838
  to_port                      = 3838
  referenced_security_group_id = aws_security_group.cytogater.id
}

resource "aws_vpc_security_group_ingress_rule" "app_from_alb" {
  security_group_id            = aws_security_group.cytogater.id
  description                  = "App, from the load balancer only"
  ip_protocol                  = "tcp"
  from_port                    = 3838
  to_port                      = 3838
  referenced_security_group_id = aws_security_group.alb.id
}

resource "aws_lb" "cytogater" {
  name               = "cytogater"
  load_balancer_type = "application"
  internal           = false
  subnets            = [data.aws_subnet.public_1a.id, data.aws_subnet.alb_1b.id]
  security_groups    = [aws_security_group.alb.id]
  # Shiny keeps one connection open per user; the default 60 s would drop it
  # whenever the page is quiet, for example during a long Bonsai run.
  idle_timeout = 3600
}

resource "aws_lb_listener" "https" {
  load_balancer_arn = aws_lb.cytogater.arn
  port              = 443
  protocol          = "HTTPS"
  ssl_policy        = "ELBSecurityPolicy-TLS13-1-2-2021-06"
  certificate_arn   = data.aws_acm_certificate.app.arn

  default_action {
    type             = "forward"
    target_group_arn = data.aws_lb_target_group.web.arn
  }
}

# Port 80 only sends visitors to the secure address. The host is fixed because the
# certificate does not cover the load balancer's own amazonaws.com name.
resource "aws_lb_listener" "http" {
  load_balancer_arn = aws_lb.cytogater.arn
  port              = 80
  protocol          = "HTTP"

  default_action {
    type = "redirect"
    redirect {
      host        = var.domain
      port        = "443"
      protocol    = "HTTPS"
      status_code = "HTTP_301"
    }
  }

  depends_on = [aws_lb_listener.https, aws_vpc_security_group_ingress_rule.alb_https]
}

resource "aws_lb_target_group_attachment" "cytogater" {
  target_group_arn = data.aws_lb_target_group.web.arn
  target_id        = aws_instance.cytogater.id
  port             = 3838
}

output "app_url" {
  value = "https://${var.domain}"
}

output "instance_id" {
  value = aws_instance.cytogater.id
}

output "public_ip" {
  description = "Changes when the machine is stopped and started"
  value       = aws_instance.cytogater.public_ip
}
