#!/usr/bin/perl -w
use strict;
die "Usage:\tperl $0 [query] [query column(0,1,2...)] [subject] [subject column(0,1,2...)] [separator(blank|table)] [out]\n" unless (@ARGV == 6);
my ($query,$column1,$subject,$column2, $sep, $out) = (@ARGV);
my (@tmp, %id, @out_order, %content) = ();

print STDERR "Program Start...\n";

open IN,$query || die $!;
while(<IN>) {
	chomp;
	if($sep eq "blank") {
		@tmp = split /\s+/;
	} elsif($sep eq "table") {
		@tmp = split /\t+/;
	} else {
		print STDERR "Unvalid separator parameter!!!\nThe saparator should be \"blank\" or \"table\"\n";
	}
	$id{$tmp[$column1]} = $_;
	push @out_order, $tmp[$column1];
}
close IN;
open IN,$subject || die $!;
open OUT,"> $out" || die $!;
while(<IN>) {
	chomp;
	next if(/^\s*$/);
	if($sep eq "blank") {
		@tmp = split /\s+/;
	} elsif($sep eq "table") {
		@tmp = split /\t+/;
	} else {
		print STDERR "Unvalid separator parameter!!!\nThe saparator should be \"blank\" or \"table\"\n";
	}
	unless(defined $id{$tmp[$column2]}) {
		print OUT "$_\n";
	}
}
close OUT;
print STDERR "Program End!\n";

sub function{

}
