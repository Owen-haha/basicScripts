#!/usr/bin/perl -w
use strict;
die "Usage:\tperl $0 [*profile] [type(0:row|1:column)] [list] [reserved:1|deleted:0] [sort by list:1|not:0 (only works for column)] [out]
List file first column must be id\n" unless (@ARGV == 6);
my ($in, $type, $list, $keep_or_not, $colSort, $out) = (@ARGV);
my (@tmp) = ();
my (%list, @order) = ();

print STDERR "Program Start...\n";

open IN, $list || die $!;
while(<IN>) {
	next if(/^#/);
	chomp;
	@tmp = split /\s+/;
	$list{$tmp[0]}++;
	push @order,$tmp[0];
}
###print STDERR join(",",@order),"\n";
close IN;
if ($in =~ /\.gz/) { open IN,"gzip -dc $in |"|| die $!;
} else { open IN,$in || die $!;}
open OUT,"> $out" || die $!;
if($type == 0) {
	my $head = <IN>;
	print OUT $head;
	while(<IN>) {
		chomp;
		@tmp = split /\t+/;
		next if ($keep_or_not==1 && !exists $list{$tmp[0]});
		next if ($keep_or_not==0 && exists $list{$tmp[0]});
		print OUT "$_\n";
		delete $list{$tmp[0]};
	}
	@tmp = keys %list;
	print STDERR "No available information list:\n",join("\n",@tmp),"\n";
}
if($type == 1) {
	my (@outOrder) = ();
	chomp(my $head = <IN>);
	$head =~ s/^\s+//;
	@tmp = split /\t+/,$head;
	my (%used,@info) = ();
	foreach(0 .. $#tmp) {
		next if ($keep_or_not==1 && !exists $list{$tmp[$_]});
		next if ($keep_or_not==0 && exists $list{$tmp[$_]});
		$used{$tmp[$_]} = $_;
		push @outOrder, $_; ## locus info
	}
	if($colSort) {
		@outOrder = ();
		foreach(@order) {
			push @outOrder, $used{$_} if(exists $used{$_}); ## sorted locus info
		}
	}
	foreach(@outOrder) {    ## output info
		push @info, $tmp[$_];
	}
	print OUT "\t",join("\t",@info),"\n";
	while(<IN>) {
		chomp;
		@tmp = split /\t+/,$_;
		my $id = shift @tmp;
		my $n = @tmp;
		@info = ();
		foreach(@outOrder) {
			push @info, $tmp[$_];
		}
		print OUT "$id\t",join("\t",@info),"\n";
	}
}
close IN;
close OUT;
print STDERR "Program End!\n";

sub function{

}
